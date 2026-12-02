use std::fs;
use std::path::{Path, PathBuf};
use std::time::Duration;

use serde_json::Value;
use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::net::TcpStream;
use tokio_tungstenite::tungstenite::protocol::WebSocketConfig;
use tokio_tungstenite::{MaybeTlsStream, WebSocketStream};

pub const DEFAULT_FALLBACK_HTTP_URL: &str = "http://127.0.0.1:9222/json/version";

pub const DEVTOOLS_PORT_PROFILES: &[&str] = &[
    "BraveSoftware/Brave-Browser/DevToolsActivePort",
    "google-chrome/DevToolsActivePort",
    "chromium/DevToolsActivePort",
    "microsoft-edge/DevToolsActivePort",
];

pub type UpstreamWs = WebSocketStream<MaybeTlsStream<TcpStream>>;

pub fn relay_ws_config() -> WebSocketConfig {
    let mut cfg = WebSocketConfig::default();
    cfg.max_message_size = Some(128 * 1024 * 1024);
    cfg.max_frame_size = Some(32 * 1024 * 1024);
    cfg
}

pub fn default_config_dirs() -> Vec<PathBuf> {
    let mut dirs = Vec::new();
    if let Ok(xdg) = std::env::var("XDG_CONFIG_HOME") {
        if !xdg.is_empty() {
            dirs.push(PathBuf::from(xdg));
        }
    }
    if let Ok(home) = std::env::var("HOME") {
        if !home.is_empty() {
            let dot_config = PathBuf::from(home).join(".config");
            if !dirs.iter().any(|d| d == &dot_config) {
                dirs.push(dot_config);
            }
        }
    }
    dirs
}

/// Parse a Chromium `DevToolsActivePort` file into a `ws://127.0.0.1:<port><path>` URL.
pub fn parse_devtools_active_port(contents: &str) -> Result<String, String> {
    let mut lines = contents.lines().map(str::trim).filter(|l| !l.is_empty());
    let port_str = lines
        .next()
        .ok_or_else(|| "DevToolsActivePort missing port on line 1".to_string())?;
    let port: u16 = port_str
        .parse()
        .map_err(|_| format!("invalid port in DevToolsActivePort: {port_str:?}"))?;
    if port == 0 {
        return Err("DevToolsActivePort port cannot be 0".to_string());
    }
    let ws_path = lines
        .next()
        .ok_or_else(|| "DevToolsActivePort missing WebSocket path on line 2".to_string())?;
    if !ws_path.starts_with('/') || ws_path.chars().any(char::is_whitespace) {
        return Err(format!(
            "invalid WebSocket path in DevToolsActivePort: {ws_path:?}"
        ));
    }
    Ok(format!("ws://127.0.0.1:{port}{ws_path}"))
}

/// Discover candidate `DevToolsActivePort` WebSocket URLs in browser priority order.
pub fn discover_devtools_port_candidates(config_dirs: &[PathBuf]) -> Vec<(PathBuf, String)> {
    let mut out = Vec::new();
    let mut seen_urls = Vec::new();
    for dir in config_dirs {
        for rel in DEVTOOLS_PORT_PROFILES {
            let path = dir.join(rel);
            let Ok(contents) = fs::read_to_string(&path) else {
                continue;
            };
            let Ok(url) = parse_devtools_active_port(&contents) else {
                continue;
            };
            if !seen_urls.iter().any(|u| u == &url) {
                seen_urls.push(url.clone());
                out.push((path, url));
            }
        }
    }
    out
}

#[derive(Debug, PartialEq, Eq)]
struct ParsedHttpUrl {
    connect_addr: String,
    host_header: String,
    request_path: String,
}

fn parse_http_version_url(raw: &str) -> Result<ParsedHttpUrl, String> {
    let rest = raw
        .strip_prefix("http://")
        .ok_or_else(|| format!("expected http:// URL, got {raw:?}"))?;
    let (authority, path_and_query) = match rest.find('/') {
        Some(idx) => (&rest[..idx], &rest[idx..]),
        None => (rest, ""),
    };
    if authority.is_empty() || authority.contains('@') || authority.chars().any(char::is_whitespace)
    {
        return Err(format!("invalid HTTP authority in URL: {raw:?}"));
    }

    let (host, port) = if let Some(after_open) = authority.strip_prefix('[') {
        let close = after_open
            .find(']')
            .ok_or_else(|| format!("unclosed IPv6 literal in URL: {raw:?}"))?;
        let ipv6 = &after_open[..close];
        let remainder = &after_open[close + 1..];
        let port = if remainder.is_empty() {
            80
        } else if let Some(port_str) = remainder.strip_prefix(':') {
            port_str
                .parse::<u16>()
                .map_err(|_| format!("invalid port in URL: {raw:?}"))?
        } else {
            return Err(format!("invalid authority in URL: {raw:?}"));
        };
        (format!("[{ipv6}]"), port)
    } else if let Some((h, p)) = authority.rsplit_once(':') {
        let port = p
            .parse::<u16>()
            .map_err(|_| format!("invalid port in URL: {raw:?}"))?;
        (h.to_string(), port)
    } else {
        (authority.to_string(), 80)
    };

    if host.is_empty() {
        return Err(format!("empty host in URL: {raw:?}"));
    }

    let request_path = if path_and_query.is_empty() || path_and_query == "/" {
        "/json/version".to_string()
    } else {
        path_and_query.to_string()
    };

    let connect_addr = format!("{host}:{port}");
    let host_header = if port == 80 {
        host
    } else {
        format!("{host}:{port}")
    };

    Ok(ParsedHttpUrl {
        connect_addr,
        host_header,
        request_path,
    })
}

fn decode_chunked_body(mut input: &[u8]) -> Result<Vec<u8>, String> {
    let mut out = Vec::new();
    loop {
        let Some(pos) = input.windows(2).position(|w| w == b"\r\n") else {
            return Err("truncated chunked HTTP response".to_string());
        };
        let size_line =
            std::str::from_utf8(&input[..pos]).map_err(|_| "non-UTF-8 chunk size".to_string())?;
        let size_hex = size_line.split(';').next().unwrap_or("").trim();
        let size = usize::from_str_radix(size_hex, 16)
            .map_err(|_| format!("invalid HTTP chunk size: {size_hex:?}"))?;
        input = &input[pos + 2..];
        if size == 0 {
            break;
        }
        if input.len() < size + 2 || &input[size..size + 2] != b"\r\n" {
            return Err("truncated HTTP chunk payload".to_string());
        }
        out.extend_from_slice(&input[..size]);
        input = &input[size + 2..];
    }
    Ok(out)
}

/// Perform a minimal HTTP/1.1 GET against a Chromium `/json/version` endpoint and
/// return its `webSocketDebuggerUrl`.
pub async fn resolve_http_debugger_url(http_url: &str) -> Result<String, String> {
    let parsed = parse_http_version_url(http_url)?;
    let mut stream = tokio::time::timeout(
        Duration::from_secs(5),
        TcpStream::connect(&parsed.connect_addr),
    )
    .await
    .map_err(|_| format!("timed out connecting to {}", parsed.connect_addr))?
    .map_err(|e| format!("failed to connect to {}: {e}", parsed.connect_addr))?;

    let req = format!(
        "GET {} HTTP/1.1\r\nHost: {}\r\nConnection: close\r\nAccept: application/json\r\n\r\n",
        parsed.request_path, parsed.host_header
    );
    tokio::time::timeout(Duration::from_secs(5), stream.write_all(req.as_bytes()))
        .await
        .map_err(|_| format!("timed out writing HTTP request to {}", parsed.connect_addr))?
        .map_err(|e| {
            format!(
                "failed writing HTTP request to {}: {e}",
                parsed.connect_addr
            )
        })?;

    const MAX_BODY: usize = 1024 * 1024;
    let mut buf = Vec::new();
    let mut chunk = [0u8; 4096];
    loop {
        let n = tokio::time::timeout(Duration::from_secs(5), stream.read(&mut chunk))
            .await
            .map_err(|_| {
                format!(
                    "timed out reading HTTP response from {}",
                    parsed.connect_addr
                )
            })?
            .map_err(|e| {
                format!(
                    "failed reading HTTP response from {}: {e}",
                    parsed.connect_addr
                )
            })?;
        if n == 0 {
            break;
        }
        if buf.len() + n > MAX_BODY {
            return Err("upstream /json/version response exceeded 1 MiB".to_string());
        }
        buf.extend_from_slice(&chunk[..n]);
    }

    let Some(header_end) = buf.windows(4).position(|w| w == b"\r\n\r\n") else {
        return Err(
            "malformed HTTP response from upstream (missing header terminator)".to_string(),
        );
    };
    let head = std::str::from_utf8(&buf[..header_end])
        .map_err(|_| "non-UTF-8 HTTP response headers from upstream".to_string())?;
    let mut lines = head.split("\r\n");
    let status_line = lines
        .next()
        .ok_or_else(|| "empty HTTP response from upstream".to_string())?;
    let status_code: u16 = status_line
        .split_whitespace()
        .nth(1)
        .and_then(|s| s.parse().ok())
        .ok_or_else(|| format!("malformed HTTP status line: {status_line:?}"))?;
    if status_code != 200 {
        return Err(format!("upstream {http_url} returned HTTP {status_code}"));
    }

    let is_chunked = lines.any(|line| {
        line.split_once(':').is_some_and(|(k, v)| {
            k.trim().eq_ignore_ascii_case("transfer-encoding")
                && v.to_ascii_lowercase().contains("chunked")
        })
    });

    let raw_body = &buf[header_end + 4..];
    let body_bytes = if is_chunked {
        decode_chunked_body(raw_body)?
    } else {
        raw_body.to_vec()
    };

    let json: Value = serde_json::from_slice(&body_bytes)
        .map_err(|e| format!("failed to parse JSON from {http_url}: {e}"))?;
    let ws_url = json
        .get("webSocketDebuggerUrl")
        .and_then(Value::as_str)
        .ok_or_else(|| format!("missing webSocketDebuggerUrl in {http_url} response"))?;
    if !ws_url.starts_with("ws://") {
        return Err(format!(
            "unexpected webSocketDebuggerUrl scheme (expected ws://): {ws_url:?}"
        ));
    }
    Ok(ws_url.to_string())
}

async fn connect_ws(ws_url: &str) -> Result<UpstreamWs, String> {
    let (stream, _resp) = tokio::time::timeout(
        Duration::from_secs(10),
        tokio_tungstenite::connect_async_with_config(ws_url, Some(relay_ws_config()), true),
    )
    .await
    .map_err(|_| format!("timed out connecting upstream WebSocket {ws_url}"))?
    .map_err(|e| format!("failed to connect upstream WebSocket {ws_url}: {e}"))?;
    Ok(stream)
}

/// Resolve and establish the single upstream CDP WebSocket connection.
pub async fn connect_upstream(
    chrome_arg: Option<&str>,
    config_dirs: &[PathBuf],
    fallback_http_url: &str,
    verbose: bool,
) -> Result<(String, UpstreamWs), String> {
    if let Some(explicit) = chrome_arg {
        let ws_url = if explicit.starts_with("ws://") {
            explicit.to_string()
        } else if explicit.starts_with("http://") {
            resolve_http_debugger_url(explicit).await?
        } else {
            return Err(format!(
                "unsupported --chrome URL {explicit:?}; expected http:// or ws://"
            ));
        };
        let ws = connect_ws(&ws_url).await?;
        return Ok((ws_url, ws));
    }

    let mut errors = Vec::new();
    let candidates = discover_devtools_port_candidates(config_dirs);
    for (source_path, ws_url) in candidates {
        if verbose {
            eprintln!(
                "chrome-cdp-relay: trying upstream {} (from {})",
                ws_url,
                source_path.display()
            );
        }
        match connect_ws(&ws_url).await {
            Ok(ws) => return Ok((ws_url, ws)),
            Err(err) => {
                if verbose {
                    eprintln!(
                        "chrome-cdp-relay: skipping {}: {err}",
                        source_path.display()
                    );
                }
                errors.push(format!("{}: {err}", source_path.display()));
            }
        }
    }

    if verbose {
        eprintln!("chrome-cdp-relay: trying fallback {fallback_http_url}");
    }
    match resolve_http_debugger_url(fallback_http_url).await {
        Ok(ws_url) => match connect_ws(&ws_url).await {
            Ok(ws) => Ok((ws_url, ws)),
            Err(err) => {
                errors.push(format!("{fallback_http_url} -> {ws_url}: {err}"));
                Err(format!(
                    "unable to connect to upstream browser CDP endpoint:\n  - {}",
                    errors.join("\n  - ")
                ))
            }
        },
        Err(err) => {
            errors.push(format!("{fallback_http_url}: {err}"));
            Err(format!(
                "unable to connect to upstream browser CDP endpoint:\n  - {}",
                errors.join("\n  - ")
            ))
        }
    }
}

/// Helper for tests that check if a path matches one of the known browser profile paths.
pub fn profile_path(config_dir: &Path, profile_rel: &str) -> PathBuf {
    config_dir.join(profile_rel)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::state::random_hex;

    #[test]
    fn parses_devtools_active_port_with_or_without_trailing_newline() {
        let without_nl = "9222\n/devtools/browser/1234-5678";
        assert_eq!(
            parse_devtools_active_port(without_nl).unwrap(),
            "ws://127.0.0.1:9222/devtools/browser/1234-5678"
        );
        let with_crlf = "9223\r\n/devtools/browser/abcd\r\n";
        assert_eq!(
            parse_devtools_active_port(with_crlf).unwrap(),
            "ws://127.0.0.1:9223/devtools/browser/abcd"
        );
        assert!(parse_devtools_active_port("0\n/devtools/browser/a").is_err());
        assert!(parse_devtools_active_port("9222\nno-leading-slash").is_err());
        assert!(parse_devtools_active_port("notaport\n/devtools/browser/a").is_err());
    }

    #[test]
    fn discovers_browsers_in_priority_order() {
        let base = std::env::temp_dir().join(format!(
            "cdp-relay-discover-test-{}",
            random_hex(6).unwrap()
        ));
        let brave = base.join("BraveSoftware/Brave-Browser");
        let chrome = base.join("google-chrome");
        let edge = base.join("microsoft-edge");
        fs::create_dir_all(&brave).unwrap();
        fs::create_dir_all(&chrome).unwrap();
        fs::create_dir_all(&edge).unwrap();
        fs::write(
            brave.join("DevToolsActivePort"),
            "9222\n/devtools/browser/brave",
        )
        .unwrap();
        fs::write(
            chrome.join("DevToolsActivePort"),
            "9223\n/devtools/browser/chrome",
        )
        .unwrap();
        fs::write(
            edge.join("DevToolsActivePort"),
            "9224\n/devtools/browser/edge",
        )
        .unwrap();

        let found = discover_devtools_port_candidates(std::slice::from_ref(&base));
        let urls: Vec<&str> = found.iter().map(|(_, u)| u.as_str()).collect();
        assert_eq!(
            urls,
            vec![
                "ws://127.0.0.1:9222/devtools/browser/brave",
                "ws://127.0.0.1:9223/devtools/browser/chrome",
                "ws://127.0.0.1:9224/devtools/browser/edge",
            ]
        );
        let _ = fs::remove_dir_all(&base);
    }

    #[test]
    fn parses_http_version_urls() {
        let a = parse_http_version_url("http://127.0.0.1:9222").unwrap();
        assert_eq!(a.connect_addr, "127.0.0.1:9222");
        assert_eq!(a.request_path, "/json/version");

        let b = parse_http_version_url("http://127.0.0.1:9222/").unwrap();
        assert_eq!(b.request_path, "/json/version");

        let c = parse_http_version_url("http://[::1]:9222/json/version").unwrap();
        assert_eq!(c.connect_addr, "[::1]:9222");
        assert_eq!(c.host_header, "[::1]:9222");
        assert_eq!(c.request_path, "/json/version");
    }

    #[test]
    fn decodes_chunked_http_body() {
        let raw = b"4\r\n{\"a\"\r\n4\r\n: 1}\r\n0\r\n\r\n";
        let decoded = decode_chunked_body(raw).unwrap();
        assert_eq!(decoded, br#"{"a": 1}"#);
    }
}
