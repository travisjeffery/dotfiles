use std::io;
use std::pin::Pin;
use std::task::{Context, Poll};
use std::time::Duration;

use tokio::io::{AsyncRead, AsyncReadExt, AsyncWrite, AsyncWriteExt, ReadBuf};

pub const MAX_HTTP_HEADER_BYTES: usize = 16 * 1024;
pub const HTTP_READ_TIMEOUT: Duration = Duration::from_secs(10);

#[derive(Debug, Clone)]
pub struct ParsedHttpRequest {
    pub method: String,
    pub path: String,
    pub query: Option<String>,
    pub headers: Vec<(String, String)>,
    pub raw: Vec<u8>,
}

impl ParsedHttpRequest {
    pub fn header(&self, lower_name: &str) -> Option<&str> {
        self.headers
            .iter()
            .find(|(k, _)| k == lower_name)
            .map(|(_, v)| v.as_str())
    }

    pub fn headers_named<'a>(&'a self, lower_name: &'a str) -> impl Iterator<Item = &'a str> {
        self.headers
            .iter()
            .filter(move |(k, _)| k == lower_name)
            .map(|(_, v)| v.as_str())
    }

    pub fn has_header(&self, lower_name: &str) -> bool {
        self.headers.iter().any(|(k, _)| k == lower_name)
    }

    pub fn is_websocket_upgrade(&self) -> bool {
        let upgrade_ok = self.headers_named("upgrade").any(|val| {
            val.split(',')
                .any(|tok| tok.trim().eq_ignore_ascii_case("websocket"))
        });
        let conn_ok = self.headers_named("connection").any(|val| {
            val.split(',')
                .any(|tok| tok.trim().eq_ignore_ascii_case("upgrade"))
        });
        upgrade_ok && conn_ok
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HttpReject {
    pub status: u16,
    pub reason: &'static str,
    pub message: String,
    pub www_authenticate: bool,
}

impl HttpReject {
    pub fn bad_request(msg: impl Into<String>) -> Self {
        Self {
            status: 400,
            reason: "Bad Request",
            message: msg.into(),
            www_authenticate: false,
        }
    }

    pub fn unauthorized(msg: impl Into<String>) -> Self {
        Self {
            status: 401,
            reason: "Unauthorized",
            message: msg.into(),
            www_authenticate: true,
        }
    }

    pub fn forbidden(msg: impl Into<String>) -> Self {
        Self {
            status: 403,
            reason: "Forbidden",
            message: msg.into(),
            www_authenticate: false,
        }
    }

    pub fn not_found(msg: impl Into<String>) -> Self {
        Self {
            status: 404,
            reason: "Not Found",
            message: msg.into(),
            www_authenticate: false,
        }
    }

    pub fn method_not_allowed(msg: impl Into<String>) -> Self {
        Self {
            status: 405,
            reason: "Method Not Allowed",
            message: msg.into(),
            www_authenticate: false,
        }
    }

    pub fn misdirected(msg: impl Into<String>) -> Self {
        Self {
            status: 421,
            reason: "Misdirected Request",
            message: msg.into(),
            www_authenticate: false,
        }
    }

    pub fn headers_too_large() -> Self {
        Self {
            status: 431,
            reason: "Request Header Fields Too Large",
            message: "HTTP request headers exceeded size limit".to_string(),
            www_authenticate: false,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AuthInfo {
    pub via_query: bool,
}

/// Constant-time byte slice equality check for bearer tokens.
pub fn constant_time_eq(a: &[u8], b: &[u8]) -> bool {
    if a.len() != b.len() {
        return false;
    }
    let mut diff = 0u8;
    for (&x, &y) in a.iter().zip(b.iter()) {
        diff |= x ^ y;
    }
    std::hint::black_box(diff) == 0
}

pub fn percent_decode(input: &str) -> Result<String, String> {
    let bytes = input.as_bytes();
    let mut out = Vec::with_capacity(bytes.len());
    let mut i = 0;
    while i < bytes.len() {
        match bytes[i] {
            b'%' => {
                if i + 2 >= bytes.len() {
                    return Err("truncated percent-escape".to_string());
                }
                let hi = hex_nibble(bytes[i + 1])
                    .ok_or_else(|| "invalid hex in percent-escape".to_string())?;
                let lo = hex_nibble(bytes[i + 2])
                    .ok_or_else(|| "invalid hex in percent-escape".to_string())?;
                out.push((hi << 4) | lo);
                i += 3;
            }
            b => {
                out.push(b);
                i += 1;
            }
        }
    }
    String::from_utf8(out).map_err(|_| "non-UTF-8 percent-decoded string".to_string())
}

fn hex_nibble(b: u8) -> Option<u8> {
    match b {
        b'0'..=b'9' => Some(b - b'0'),
        b'a'..=b'f' => Some(b - b'a' + 10),
        b'A'..=b'F' => Some(b - b'A' + 10),
        _ => None,
    }
}

/// Validate that the `Host` header refers strictly to loopback (`127.0.0.1`,
/// `localhost`, or `[::1]`) and, when a port is present, matches `bound_port`.
pub fn is_valid_loopback_host(host_header: &str, bound_port: u16) -> bool {
    let trimmed = host_header.trim();
    if trimmed.is_empty() || trimmed.contains('@') || trimmed.chars().any(char::is_whitespace) {
        return false;
    }

    let (host, port_opt) = if let Some(after_open) = trimmed.strip_prefix('[') {
        let Some(close) = after_open.find(']') else {
            return false;
        };
        let ipv6 = &after_open[..close];
        let rest = &after_open[close + 1..];
        let port = if rest.is_empty() {
            None
        } else if let Some(p) = rest.strip_prefix(':') {
            let Ok(num) = p.parse::<u16>() else {
                return false;
            };
            Some(num)
        } else {
            return false;
        };
        (format!("[{ipv6}]"), port)
    } else if let Some((h, p)) = trimmed.rsplit_once(':') {
        let Ok(num) = p.parse::<u16>() else {
            return false;
        };
        (h.to_string(), Some(num))
    } else {
        (trimmed.to_string(), None)
    };

    let host_ok = host == "127.0.0.1" || host.eq_ignore_ascii_case("localhost") || host == "[::1]";
    if !host_ok {
        return false;
    }

    match port_opt {
        Some(p) => p == bound_port,
        None => true,
    }
}

/// Enforce `GET` method, loopback `Host`, absence of `Origin`, and bearer token auth.
pub fn validate_request_security(
    req: &ParsedHttpRequest,
    bound_port: u16,
    expected_token: Option<&str>,
) -> Result<AuthInfo, HttpReject> {
    if req.method != "GET" {
        return Err(HttpReject::method_not_allowed(format!(
            "method {} is not allowed; only GET is supported",
            req.method
        )));
    }

    // 1. Host header check (DNS rebinding protection).
    let host_headers: Vec<&str> = req.headers_named("host").collect();
    if host_headers.is_empty() {
        return Err(HttpReject::bad_request("missing Host header"));
    }
    if host_headers.len() > 1 {
        return Err(HttpReject::bad_request("duplicate Host header"));
    }
    if !is_valid_loopback_host(host_headers[0], bound_port) {
        return Err(HttpReject::misdirected(format!(
            "rejected non-loopback or mismatched Host header: {}",
            host_headers[0]
        )));
    }

    // 2. Origin header check (browser CSWSH / CSRF protection).
    if req.has_header("origin") {
        return Err(HttpReject::forbidden(
            "requests carrying a browser Origin header are rejected",
        ));
    }

    // 3. Bearer token authentication (unless --no-token was explicitly set).
    let Some(expected) = expected_token else {
        return Ok(AuthInfo { via_query: false });
    };

    let mut presented: Vec<String> = Vec::new();
    let mut via_query = false;

    if let Some(query) = req.query.as_deref() {
        for pair in query.split('&').filter(|s| !s.is_empty()) {
            let (raw_k, raw_v) = match pair.split_once('=') {
                Some((k, v)) => (k, v),
                None => (pair, ""),
            };
            if raw_k == "token" {
                let decoded = percent_decode(raw_v)
                    .map_err(|_| HttpReject::unauthorized("invalid token query encoding"))?;
                presented.push(decoded);
                via_query = true;
            }
        }
    }

    for auth in req.headers_named("authorization") {
        let trimmed = auth.trim();
        let Some((scheme, rest)) = trimmed.split_once(char::is_whitespace) else {
            return Err(HttpReject::unauthorized(
                "Authorization header must use Bearer scheme",
            ));
        };
        if !scheme.eq_ignore_ascii_case("bearer") {
            return Err(HttpReject::unauthorized(
                "Authorization header must use Bearer scheme",
            ));
        }
        let tok = rest.trim();
        if tok.is_empty() {
            return Err(HttpReject::unauthorized("empty Bearer token"));
        }
        presented.push(tok.to_string());
    }

    for tok in req.headers_named("x-cdp-relay-token") {
        let trimmed = tok.trim();
        if trimmed.is_empty() {
            return Err(HttpReject::unauthorized("empty x-cdp-relay-token header"));
        }
        presented.push(trimmed.to_string());
    }

    if presented.is_empty() {
        return Err(HttpReject::unauthorized("missing bearer token"));
    }

    for tok in &presented {
        if !constant_time_eq(tok.as_bytes(), expected.as_bytes()) {
            return Err(HttpReject::unauthorized("invalid bearer token"));
        }
    }

    Ok(AuthInfo { via_query })
}

pub fn parse_http_head(raw: Vec<u8>, header_end: usize) -> Result<ParsedHttpRequest, HttpReject> {
    let head = std::str::from_utf8(&raw[..header_end])
        .map_err(|_| HttpReject::bad_request("HTTP headers must be valid UTF-8"))?;
    let mut lines = head.split("\r\n");
    let req_line = lines
        .next()
        .ok_or_else(|| HttpReject::bad_request("empty HTTP request"))?;
    let mut parts = req_line.split(' ');
    let method = parts
        .next()
        .filter(|s| !s.is_empty())
        .ok_or_else(|| HttpReject::bad_request("malformed HTTP request line"))?
        .to_string();
    let target = parts
        .next()
        .filter(|s| !s.is_empty())
        .ok_or_else(|| HttpReject::bad_request("malformed HTTP request target"))?;
    let version = parts
        .next()
        .ok_or_else(|| HttpReject::bad_request("malformed HTTP version"))?;
    if parts.next().is_some() || !(version == "HTTP/1.1" || version == "HTTP/1.0") {
        return Err(HttpReject::bad_request("unsupported HTTP version"));
    }
    if !target.starts_with('/') || target.bytes().any(|b| b < 0x21 || b == 0x7f) {
        return Err(HttpReject::bad_request("invalid request target"));
    }

    let (path, query) = match target.split_once('?') {
        Some((p, q)) => (p.to_string(), Some(q.to_string())),
        None => (target.to_string(), None),
    };

    let mut headers = Vec::new();
    for line in lines {
        if line.is_empty() {
            continue;
        }
        if line.starts_with(' ') || line.starts_with('\t') {
            return Err(HttpReject::bad_request(
                "obsolete header folding is rejected",
            ));
        }
        let Some((name, val)) = line.split_once(':') else {
            return Err(HttpReject::bad_request("malformed HTTP header line"));
        };
        let name_trimmed = name.trim();
        if name_trimmed.is_empty() || name_trimmed.bytes().any(|b| b <= 0x20 || b >= 0x7f) {
            return Err(HttpReject::bad_request("invalid HTTP header name"));
        }
        headers.push((name_trimmed.to_ascii_lowercase(), val.trim().to_string()));
    }

    Ok(ParsedHttpRequest {
        method,
        path,
        query,
        headers,
        raw,
    })
}

/// Read an HTTP request head from `stream`, preserving any extra bytes read after
/// `\r\n\r\n` inside `ParsedHttpRequest::raw` for seamless WebSocket upgrades.
pub async fn read_http_request<S: AsyncRead + Unpin>(
    stream: &mut S,
) -> Result<Option<ParsedHttpRequest>, HttpReject> {
    let mut raw = Vec::with_capacity(1024);
    let mut buf = [0u8; 2048];
    let header_end = loop {
        if let Some(pos) = raw.windows(4).position(|w| w == b"\r\n\r\n") {
            break pos;
        }
        if raw.len() >= MAX_HTTP_HEADER_BYTES {
            return Err(HttpReject::headers_too_large());
        }
        let n = tokio::time::timeout(HTTP_READ_TIMEOUT, stream.read(&mut buf))
            .await
            .map_err(|_| HttpReject::bad_request("timed out reading HTTP request"))?
            .map_err(|_| HttpReject::bad_request("failed reading HTTP request"))?;
        if n == 0 {
            if raw.is_empty() {
                return Ok(None);
            }
            return Err(HttpReject::bad_request(
                "unexpected EOF before end of HTTP headers",
            ));
        }
        raw.extend_from_slice(&buf[..n]);
        if let Some(pos) = raw.windows(4).position(|w| w == b"\r\n\r\n") {
            if pos > MAX_HTTP_HEADER_BYTES {
                return Err(HttpReject::headers_too_large());
            }
            break pos;
        }
        if raw.len() > MAX_HTTP_HEADER_BYTES {
            return Err(HttpReject::headers_too_large());
        }
    };

    parse_http_head(raw, header_end).map(Some)
}

pub async fn write_json_response<S: AsyncWrite + Unpin>(
    stream: &mut S,
    status: u16,
    reason: &str,
    body: &str,
    www_authenticate: bool,
) -> io::Result<()> {
    let mut resp = format!(
        "HTTP/1.1 {status} {reason}\r\nContent-Type: application/json; charset=utf-8\r\nContent-Length: {}\r\nCache-Control: no-store\r\nConnection: close\r\n",
        body.len()
    );
    if www_authenticate {
        resp.push_str("WWW-Authenticate: Bearer realm=\"chrome-cdp-relay\"\r\n");
    }
    resp.push_str("\r\n");
    resp.push_str(body);
    stream.write_all(resp.as_bytes()).await?;
    stream.flush().await
}

pub async fn write_reject_response<S: AsyncWrite + Unpin>(
    stream: &mut S,
    reject: &HttpReject,
) -> io::Result<()> {
    let body = serde_json::json!({ "error": reject.message }).to_string();
    write_json_response(
        stream,
        reject.status,
        reject.reason,
        &body,
        reject.www_authenticate,
    )
    .await
}

/// Stream adapter that replays already-read prefix bytes before delegating reads
/// to the underlying `TcpStream`. Used to hand validated WebSocket upgrade requests
/// directly to `tokio-tungstenite`.
pub struct PrefixedStream<S> {
    prefix: Vec<u8>,
    pos: usize,
    inner: S,
}

impl<S> PrefixedStream<S> {
    pub fn new(prefix: Vec<u8>, inner: S) -> Self {
        Self {
            prefix,
            pos: 0,
            inner,
        }
    }
}

impl<S: AsyncRead + Unpin> AsyncRead for PrefixedStream<S> {
    fn poll_read(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &mut ReadBuf<'_>,
    ) -> Poll<io::Result<()>> {
        if self.pos < self.prefix.len() {
            let remaining = &self.prefix[self.pos..];
            let to_copy = remaining.len().min(buf.remaining());
            buf.put_slice(&remaining[..to_copy]);
            self.pos += to_copy;
            return Poll::Ready(Ok(()));
        }
        Pin::new(&mut self.inner).poll_read(cx, buf)
    }
}

impl<S: AsyncWrite + Unpin> AsyncWrite for PrefixedStream<S> {
    fn poll_write(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &[u8],
    ) -> Poll<io::Result<usize>> {
        Pin::new(&mut self.inner).poll_write(cx, buf)
    }

    fn poll_flush(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
        Pin::new(&mut self.inner).poll_flush(cx)
    }

    fn poll_shutdown(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
        Pin::new(&mut self.inner).poll_shutdown(cx)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn make_req(raw: &str) -> ParsedHttpRequest {
        let bytes = raw.as_bytes().to_vec();
        let end = bytes.windows(4).position(|w| w == b"\r\n\r\n").unwrap();
        parse_http_head(bytes, end).unwrap()
    }

    #[test]
    fn host_validation_accepts_loopback_and_rejects_rebinding() {
        assert!(is_valid_loopback_host("127.0.0.1:9333", 9333));
        assert!(is_valid_loopback_host("127.0.0.1", 9333));
        assert!(is_valid_loopback_host("localhost:9333", 9333));
        assert!(is_valid_loopback_host("LOCALHOST:9333", 9333));
        assert!(is_valid_loopback_host("[::1]:9333", 9333));
        assert!(is_valid_loopback_host("[::1]", 9333));

        assert!(!is_valid_loopback_host("evil.com:9333", 9333));
        assert!(!is_valid_loopback_host("127.0.0.1.evil.com:9333", 9333));
        assert!(!is_valid_loopback_host("127.0.0.2:9333", 9333));
        assert!(!is_valid_loopback_host("0.0.0.0:9333", 9333));
        assert!(!is_valid_loopback_host("127.0.0.1:9999", 9333));
        assert!(!is_valid_loopback_host("user@127.0.0.1:9333", 9333));
    }

    #[test]
    fn security_rejects_origin_header_even_from_localhost() {
        let req = make_req(
            "GET /json/version?token=abc HTTP/1.1\r\nHost: 127.0.0.1:9333\r\nOrigin: http://localhost:3000\r\n\r\n",
        );
        let err = validate_request_security(&req, 9333, Some("abc")).unwrap_err();
        assert_eq!(err.status, 403);
    }

    #[test]
    fn security_rejects_non_loopback_host() {
        let req =
            make_req("GET /json/version?token=abc HTTP/1.1\r\nHost: attacker.example:9333\r\n\r\n");
        let err = validate_request_security(&req, 9333, Some("abc")).unwrap_err();
        assert_eq!(err.status, 421);
    }

    #[test]
    fn security_accepts_all_three_token_mechanisms() {
        let tok = "s3cr3t";
        let q = make_req("GET /json/version?token=s3cr3t HTTP/1.1\r\nHost: 127.0.0.1:9333\r\n\r\n");
        let auth = validate_request_security(&q, 9333, Some(tok)).unwrap();
        assert!(auth.via_query);

        let b = make_req(
            "GET /json/version HTTP/1.1\r\nHost: 127.0.0.1:9333\r\nAuthorization: Bearer s3cr3t\r\n\r\n",
        );
        let auth = validate_request_security(&b, 9333, Some(tok)).unwrap();
        assert!(!auth.via_query);

        let h = make_req(
            "GET /json/version HTTP/1.1\r\nHost: 127.0.0.1:9333\r\nX-CDP-Relay-Token: s3cr3t\r\n\r\n",
        );
        let auth = validate_request_security(&h, 9333, Some(tok)).unwrap();
        assert!(!auth.via_query);

        let missing = make_req("GET /json/version HTTP/1.1\r\nHost: 127.0.0.1:9333\r\n\r\n");
        assert_eq!(
            validate_request_security(&missing, 9333, Some(tok))
                .unwrap_err()
                .status,
            401
        );

        let wrong = make_req(
            "GET /json/version HTTP/1.1\r\nHost: 127.0.0.1:9333\r\nAuthorization: Bearer wrong\r\n\r\n",
        );
        assert_eq!(
            validate_request_security(&wrong, 9333, Some(tok))
                .unwrap_err()
                .status,
            401
        );
    }

    #[test]
    fn security_allows_no_token_mode_when_explicitly_disabled() {
        let req = make_req("GET /json/version HTTP/1.1\r\nHost: 127.0.0.1:9333\r\n\r\n");
        assert!(validate_request_security(&req, 9333, None).is_ok());
    }
}
