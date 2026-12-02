use std::path::PathBuf;

pub const DEFAULT_PORT: u16 = 9333;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Config {
    pub chrome: Option<String>,
    pub port: u16,
    pub state_file: Option<PathBuf>,
    pub no_token: bool,
    pub no_focus: bool,
    pub emulate_focus: bool,
    pub exclude_urls: Vec<String>,
    pub include_urls: Vec<String>,
    pub verbose: bool,
}

impl Default for Config {
    fn default() -> Self {
        Self {
            chrome: None,
            port: DEFAULT_PORT,
            state_file: None,
            no_token: false,
            no_focus: false,
            emulate_focus: false,
            exclude_urls: Vec::new(),
            include_urls: Vec::new(),
            verbose: false,
        }
    }
}

#[derive(Debug, PartialEq, Eq)]
pub enum ParseOutcome {
    Run(Box<Config>),
    Help,
    Version,
}

pub fn usage() -> &'static str {
    concat!(
        "chrome-cdp-relay ",
        env!("CARGO_PKG_VERSION"),
        "\n\n",
        "Loopback Chrome DevTools Protocol (CDP) multiplexer daemon.\n\n",
        "USAGE:\n",
        "    chrome-cdp-relay [OPTIONS]\n\n",
        "OPTIONS:\n",
        "    --chrome <URL>         Upstream http:// or ws:// debugger URL\n",
        "                           (default: auto-discover DevToolsActivePort,\n",
        "                            fallback http://127.0.0.1:9222/json/version)\n",
        "    --port <PORT>          Loopback TCP port on 127.0.0.1 (default: 9333)\n",
        "    --state-file <PATH>    Path to write state.json (default:\n",
        "                           $XDG_RUNTIME_DIR/chrome-cdp-relay/state.json or\n",
        "                           ~/.cache/chrome-cdp-relay/state.json)\n",
        "    --no-token             Disable bearer token authentication (not recommended)\n",
        "    --no-focus             Prevent foregrounding the browser window:\n",
        "                           force background:true on Target.createTarget (unless\n",
        "                           newWindow:true) and no-op Target.activateTarget /\n",
        "                           Page.bringToFront\n",
        "    --emulate-focus        Send Emulation.setFocusEmulationEnabled(true) on\n",
        "                           attached page sessions (useful with --no-focus)\n",
        "    --exclude-url <REGEX>  Exclude targets whose URL matches REGEX (repeatable)\n",
        "    --include-url <REGEX>  Only expose targets whose URL matches REGEX (repeatable)\n",
        "    -v, --verbose          Enable verbose stderr logging\n",
        "    -h, --help             Print this help message\n",
        "    -V, --version          Print version\n"
    )
}

pub fn parse_args<I, S>(args: I) -> Result<ParseOutcome, String>
where
    I: IntoIterator<Item = S>,
    S: Into<String>,
{
    let mut cfg = Config::default();
    let mut iter = args.into_iter().map(Into::into);
    // Skip argv[0].
    let _program = iter.next();

    while let Some(arg) = iter.next() {
        let (flag, inline_val) = match arg.split_once('=') {
            Some((k, v)) if k.starts_with("--") => (k.to_string(), Some(v.to_string())),
            _ => (arg, None),
        };

        let take_value = |flag: &str,
                          inline: Option<String>,
                          iter: &mut dyn Iterator<Item = String>|
         -> Result<String, String> {
            match inline {
                Some(v) => Ok(v),
                None => iter
                    .next()
                    .ok_or_else(|| format!("missing value for {flag}")),
            }
        };

        match flag.as_str() {
            "-h" | "--help" => return Ok(ParseOutcome::Help),
            "-V" | "--version" => return Ok(ParseOutcome::Version),
            "--chrome" => {
                let val = take_value("--chrome", inline_val, &mut iter)?;
                if val.is_empty() {
                    return Err("--chrome value cannot be empty".to_string());
                }
                cfg.chrome = Some(val);
            }
            "--port" => {
                let val = take_value("--port", inline_val, &mut iter)?;
                cfg.port = val
                    .parse::<u16>()
                    .map_err(|_| format!("invalid --port value: {val}"))?;
            }
            "--state-file" => {
                let val = take_value("--state-file", inline_val, &mut iter)?;
                if val.is_empty() {
                    return Err("--state-file value cannot be empty".to_string());
                }
                cfg.state_file = Some(PathBuf::from(val));
            }
            "--no-token" => {
                if inline_val.is_some() {
                    return Err("--no-token does not take a value".to_string());
                }
                cfg.no_token = true;
            }
            "--no-focus" => {
                if inline_val.is_some() {
                    return Err("--no-focus does not take a value".to_string());
                }
                cfg.no_focus = true;
            }
            "--emulate-focus" => {
                if inline_val.is_some() {
                    return Err("--emulate-focus does not take a value".to_string());
                }
                cfg.emulate_focus = true;
            }
            "--exclude-url" => {
                let val = take_value("--exclude-url", inline_val, &mut iter)?;
                cfg.exclude_urls.push(val);
            }
            "--include-url" => {
                let val = take_value("--include-url", inline_val, &mut iter)?;
                cfg.include_urls.push(val);
            }
            "-v" | "--verbose" => {
                if inline_val.is_some() {
                    return Err("--verbose does not take a value".to_string());
                }
                cfg.verbose = true;
            }
            other => {
                return Err(format!("unknown argument: {other}"));
            }
        }
    }

    Ok(ParseOutcome::Run(Box::new(cfg)))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_defaults() {
        let out = parse_args(["chrome-cdp-relay"]).unwrap();
        let ParseOutcome::Run(cfg) = out else {
            panic!("expected Run");
        };
        assert_eq!(cfg.port, DEFAULT_PORT);
        assert!(cfg.chrome.is_none());
        assert!(!cfg.no_token);
        assert!(!cfg.no_focus);
        assert!(!cfg.emulate_focus);
        assert!(cfg.exclude_urls.is_empty());
        assert!(cfg.include_urls.is_empty());
    }

    #[test]
    fn parses_all_flags_and_equals_syntax() {
        let out = parse_args([
            "chrome-cdp-relay",
            "--chrome=ws://127.0.0.1:9222/devtools/browser/abc",
            "--port",
            "9444",
            "--state-file=/tmp/relay.json",
            "--no-token",
            "--no-focus",
            "--emulate-focus",
            "--exclude-url",
            "bank\\.example",
            "--exclude-url=mail\\.example",
            "--include-url",
            "^https://",
            "-v",
        ])
        .unwrap();
        let ParseOutcome::Run(cfg) = out else {
            panic!("expected Run");
        };
        assert_eq!(
            cfg.chrome.as_deref(),
            Some("ws://127.0.0.1:9222/devtools/browser/abc")
        );
        assert_eq!(cfg.port, 9444);
        assert_eq!(cfg.state_file, Some(PathBuf::from("/tmp/relay.json")));
        assert!(cfg.no_token);
        assert!(cfg.no_focus);
        assert!(cfg.emulate_focus);
        assert_eq!(cfg.exclude_urls, vec!["bank\\.example", "mail\\.example"]);
        assert_eq!(cfg.include_urls, vec!["^https://"]);
        assert!(cfg.verbose);
    }

    #[test]
    fn rejects_invalid_port_and_unknown_flag() {
        assert!(parse_args(["chrome-cdp-relay", "--port", "99999"]).is_err());
        assert!(parse_args(["chrome-cdp-relay", "--bogus"]).is_err());
        assert!(parse_args(["chrome-cdp-relay", "--chrome"]).is_err());
    }
}
