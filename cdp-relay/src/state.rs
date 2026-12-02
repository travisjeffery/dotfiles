use std::fs::{self, OpenOptions};
use std::io::Write;
use std::path::{Path, PathBuf};
use std::time::{SystemTime, UNIX_EPOCH};

use serde::{Deserialize, Serialize};

#[cfg(unix)]
use std::os::unix::fs::{OpenOptionsExt, PermissionsExt};

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq, Eq)]
pub struct RelayStateFile {
    pub pid: u32,
    pub host: String,
    pub port: u16,
    pub http_url: String,
    pub ws_url: String,
    pub token: Option<String>,
    pub token_required: bool,
    pub upstream_ws_url: String,
    pub started_at: String,
}

/// Generate `n_bytes` of cryptographic randomness and lowercase hex-encode it.
pub fn random_hex(n_bytes: usize) -> Result<String, String> {
    let mut buf = vec![0u8; n_bytes];
    getrandom::fill(&mut buf).map_err(|e| format!("getrandom failed: {e}"))?;
    let mut out = String::with_capacity(n_bytes * 2);
    for b in buf {
        use std::fmt::Write as _;
        let _ = write!(&mut out, "{b:02x}");
    }
    Ok(out)
}

pub fn default_state_file_path() -> Result<PathBuf, String> {
    if let Ok(runtime_dir) = std::env::var("XDG_RUNTIME_DIR") {
        if !runtime_dir.is_empty() {
            return Ok(PathBuf::from(runtime_dir)
                .join("chrome-cdp-relay")
                .join("state.json"));
        }
    }
    if let Ok(home) = std::env::var("HOME") {
        if !home.is_empty() {
            return Ok(PathBuf::from(home)
                .join(".cache")
                .join("chrome-cdp-relay")
                .join("state.json"));
        }
    }
    Err("neither XDG_RUNTIME_DIR nor HOME is set; pass --state-file explicitly".to_string())
}

/// Format a UNIX timestamp (seconds since 1970-01-01T00:00:00Z) as RFC 3339 UTC.
pub fn format_unix_rfc3339(secs: u64) -> String {
    let days = (secs / 86_400) as i64;
    let rem = secs % 86_400;
    let hour = rem / 3_600;
    let minute = (rem % 3_600) / 60;
    let second = rem % 60;

    // Howard Hinnant's civil_from_days algorithm (UTC Gregorian calendar).
    let z = days + 719_468;
    let era = if z >= 0 { z } else { z - 146_096 } / 146_097;
    let doe = (z - era * 146_097) as u64;
    let yoe = (doe - doe / 1_460 + doe / 36_524 - doe / 146_096) / 365;
    let y = yoe as i64 + era * 400;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let d = doy - (153 * mp + 2) / 5 + 1;
    let m = if mp < 10 { mp + 3 } else { mp - 9 };
    let year = if m <= 2 { y + 1 } else { y };

    format!("{year:04}-{m:02}-{d:02}T{hour:02}:{minute:02}:{second:02}Z")
}

pub fn now_rfc3339() -> String {
    let secs = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.as_secs())
        .unwrap_or(0);
    format_unix_rfc3339(secs)
}

/// Atomically write `state` to `path` with `0700` parent directory permissions and
/// `0600` file permissions.
pub fn write_state_file_atomic(path: &Path, state: &RelayStateFile) -> Result<(), String> {
    let parent = path.parent().ok_or_else(|| {
        format!(
            "state file path has no parent directory: {}",
            path.display()
        )
    })?;

    fs::create_dir_all(parent)
        .map_err(|e| format!("failed to create state dir {}: {e}", parent.display()))?;

    let meta = fs::symlink_metadata(parent)
        .map_err(|e| format!("failed to stat state dir {}: {e}", parent.display()))?;
    if meta.file_type().is_symlink() || !meta.is_dir() {
        return Err(format!(
            "state dir {} must be a real directory (not a symlink)",
            parent.display()
        ));
    }

    #[cfg(unix)]
    {
        fs::set_permissions(parent, fs::Permissions::from_mode(0o700))
            .map_err(|e| format!("failed to chmod 0700 {}: {e}", parent.display()))?;
    }

    let suffix = random_hex(8)?;
    let file_name = path
        .file_name()
        .and_then(|s| s.to_str())
        .unwrap_or("state.json");
    let tmp_path = parent.join(format!(".{file_name}.{suffix}.tmp"));

    let mut payload = serde_json::to_string_pretty(state)
        .map_err(|e| format!("failed to serialize state.json: {e}"))?;
    payload.push('\n');

    let mut opts = OpenOptions::new();
    opts.write(true).create_new(true);
    #[cfg(unix)]
    {
        opts.mode(0o600);
    }

    let write_res: Result<(), String> = (|| {
        let mut file = opts.open(&tmp_path).map_err(|e| {
            format!(
                "failed to create temp state file {}: {e}",
                tmp_path.display()
            )
        })?;
        #[cfg(unix)]
        {
            file.set_permissions(fs::Permissions::from_mode(0o600))
                .map_err(|e| format!("failed to chmod 0600 {}: {e}", tmp_path.display()))?;
        }
        file.write_all(payload.as_bytes())
            .map_err(|e| format!("failed to write temp state file: {e}"))?;
        file.sync_all()
            .map_err(|e| format!("failed to fsync temp state file: {e}"))?;
        drop(file);
        fs::rename(&tmp_path, path)
            .map_err(|e| format!("failed to rename state file into {}: {e}", path.display()))?;
        Ok(())
    })();

    if write_res.is_err() {
        let _ = fs::remove_file(&tmp_path);
    }
    write_res
}

/// Removes `state.json` on drop if it still matches this relay's `pid` and `ws_url`.
pub struct StateFileGuard {
    path: PathBuf,
    pid: u32,
    ws_url: String,
    cleaned: bool,
}

impl StateFileGuard {
    pub fn write(path: PathBuf, state: &RelayStateFile) -> Result<Self, String> {
        write_state_file_atomic(&path, state)?;
        Ok(Self {
            path,
            pid: state.pid,
            ws_url: state.ws_url.clone(),
            cleaned: false,
        })
    }

    pub fn path(&self) -> &Path {
        &self.path
    }

    pub fn cleanup(&mut self) {
        if self.cleaned {
            return;
        }
        self.cleaned = true;
        if let Ok(contents) = fs::read_to_string(&self.path) {
            if let Ok(current) = serde_json::from_str::<RelayStateFile>(&contents) {
                if current.pid == self.pid && current.ws_url == self.ws_url {
                    let _ = fs::remove_file(&self.path);
                }
            }
        }
    }
}

impl Drop for StateFileGuard {
    fn drop(&mut self) {
        self.cleanup();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rfc3339_formatting_matches_known_dates() {
        assert_eq!(format_unix_rfc3339(0), "1970-01-01T00:00:00Z");
        assert_eq!(format_unix_rfc3339(1_709_164_800), "2024-02-29T00:00:00Z");
        assert_eq!(format_unix_rfc3339(1_700_000_000), "2023-11-14T22:13:20Z");
    }

    #[test]
    fn random_hex_generates_unique_expected_length() {
        let a = random_hex(32).unwrap();
        let b = random_hex(32).unwrap();
        assert_eq!(a.len(), 64);
        assert_eq!(b.len(), 64);
        assert_ne!(a, b);
        assert!(a.chars().all(|c| matches!(c, '0'..='9' | 'a'..='f')));
    }

    #[test]
    fn atomic_state_file_enforces_0700_dir_and_0600_file_and_cleans_up() {
        let base =
            std::env::temp_dir().join(format!("cdp-relay-state-test-{}", random_hex(6).unwrap()));
        let state_path = base.join("chrome-cdp-relay").join("state.json");
        let state = RelayStateFile {
            pid: std::process::id(),
            host: "127.0.0.1".to_string(),
            port: 9333,
            http_url: "http://127.0.0.1:9333".to_string(),
            ws_url: "ws://127.0.0.1:9333/devtools/browser/test".to_string(),
            token: Some("deadbeef".to_string()),
            token_required: true,
            upstream_ws_url: "ws://127.0.0.1:9222/devtools/browser/up".to_string(),
            started_at: now_rfc3339(),
        };

        {
            let guard = StateFileGuard::write(state_path.clone(), &state).unwrap();
            assert!(guard.path().exists());

            #[cfg(unix)]
            {
                let dir_mode = fs::metadata(state_path.parent().unwrap())
                    .unwrap()
                    .permissions()
                    .mode()
                    & 0o777;
                let file_mode = fs::metadata(&state_path).unwrap().permissions().mode() & 0o777;
                assert_eq!(dir_mode, 0o700);
                assert_eq!(file_mode, 0o600);
            }

            let parsed: RelayStateFile =
                serde_json::from_str(&fs::read_to_string(&state_path).unwrap()).unwrap();
            assert_eq!(parsed, state);
        }

        assert!(!state_path.exists());
        let _ = fs::remove_dir_all(&base);
    }
}
