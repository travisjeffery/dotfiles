#!/usr/bin/env bash
# Automated tests for bin/chrome-cdp-mux-mcp using stubbed npx and curl
# binaries and isolated temporary XDG/HOME state directories.
# Usage: chrome-cdp-mux-mcp-test.sh [path/to/chrome-cdp-mux-mcp]

set -Eeuo pipefail

script_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
repo_root="$(cd -- "$script_dir/../.." && pwd)"
target_bin="${1:-$repo_root/bin/chrome-cdp-mux-mcp}"

work="$(mktemp -d)"
trap 'rm -rf -- "$work"' EXIT

core_bin="$work/core-bin"
mkdir -p "$core_bin"
for tool in bash env cat chmod mkdir mktemp printf rm jq python3; do
  if tool_path="$(command -v "$tool" 2>/dev/null)"; then
    ln -sf "$tool_path" "$core_bin/$tool"
  fi
done

pass=0
fail=0

assert_eq() {
  local name="$1" got="$2" want="$3"
  if [[ "$got" == "$want" ]]; then
    printf 'PASS: %s\n' "$name"
    pass=$((pass + 1))
  else
    printf 'FAIL: %s\n  want: %q\n  got:  %q\n' "$name" "$want" "$got" >&2
    fail=$((fail + 1))
  fi
}

assert_contains() {
  local name="$1" haystack="$2" needle="$3"
  if [[ "$haystack" == *"$needle"* ]]; then
    printf 'PASS: %s\n' "$name"
    pass=$((pass + 1))
  else
    printf 'FAIL: %s\n  expected substring: %q\n  in:                 %q\n' "$name" "$needle" "$haystack" >&2
    fail=$((fail + 1))
  fi
}

assert_not_contains() {
  local name="$1" haystack="$2" needle="$3"
  if [[ "$haystack" != *"$needle"* ]]; then
    printf 'PASS: %s\n' "$name"
    pass=$((pass + 1))
  else
    printf 'FAIL: %s\n  unexpected substring: %q\n  in:                   %q\n' "$name" "$needle" "$haystack" >&2
    fail=$((fail + 1))
  fi
}

case_idx=0
new_case() {
  case_idx=$((case_idx + 1))
  case_dir="$work/case-$case_idx"
  case_stubs="$case_dir/stubs"
  case_home="$case_dir/home"
  case_runtime="$case_dir/runtime"
  npx_log="$case_dir/npx.log"
  curl_args_log="$case_dir/curl-args.log"
  curl_stdin_log="$case_dir/curl-stdin.log"
  mkdir -p "$case_stubs" "$case_home" "$case_runtime"

  cat >"$case_stubs/npx" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
: >"$STUB_NPX_LOG"
for arg in "$@"; do
  printf '%s\n' "$arg" >>"$STUB_NPX_LOG"
done
EOF
  chmod +x "$case_stubs/npx"

  cat >"$case_stubs/curl" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
printf '%s\n' "$@" >"$STUB_CURL_ARGS_LOG"
if [[ "${STUB_CURL_READ_STDIN:-0}" == "1" ]]; then
  cat >"$STUB_CURL_STDIN_LOG"
fi
rc="${STUB_CURL_RC:-0}"
if [[ "$rc" != "0" ]]; then
  exit "$rc"
fi
printf '%s' "${STUB_CURL_BODY:-}"
EOF
  chmod +x "$case_stubs/curl"
}

run_wrapper() {
  local path_val="${OVERRIDE_PATH:-$case_stubs:$core_bin}"
  local extra_env=()
  if [[ "${UNSET_XDG_RUNTIME:-0}" != "1" ]]; then
    extra_env+=("XDG_RUNTIME_DIR=$case_runtime")
  fi
  if [[ -n "${CHROME_CDP_MUX_PORT:-}" ]]; then
    extra_env+=("CHROME_CDP_MUX_PORT=$CHROME_CDP_MUX_PORT")
  fi
  if [[ -n "${CHROME_CDP_MUX_STATE_FILE:-}" ]]; then
    extra_env+=("CHROME_CDP_MUX_STATE_FILE=$CHROME_CDP_MUX_STATE_FILE")
  fi
  if [[ -n "${CHROME_CDP_MUX_FALLBACK_USER_DATA_DIR:-}" ]]; then
    extra_env+=("CHROME_CDP_MUX_FALLBACK_USER_DATA_DIR=$CHROME_CDP_MUX_FALLBACK_USER_DATA_DIR")
  fi
  if [[ -n "${CHROME_CDP_MUX_MCP_PACKAGE:-}" ]]; then
    extra_env+=("CHROME_CDP_MUX_MCP_PACKAGE=$CHROME_CDP_MUX_MCP_PACKAGE")
  fi
  if [[ -n "${CHROME_CDP_MUX_NPX:-}" ]]; then
    extra_env+=("CHROME_CDP_MUX_NPX=$CHROME_CDP_MUX_NPX")
  fi

  local out_file="$case_dir/stdout"
  local err_file="$case_dir/stderr"
  set +e
  env -i \
    "PATH=$path_val" \
    "HOME=$case_home" \
    "STUB_NPX_LOG=$npx_log" \
    "STUB_CURL_ARGS_LOG=$curl_args_log" \
    "STUB_CURL_STDIN_LOG=$curl_stdin_log" \
    "STUB_CURL_RC=${STUB_CURL_RC:-0}" \
    "STUB_CURL_BODY=${STUB_CURL_BODY:-}" \
    "STUB_CURL_READ_STDIN=${STUB_CURL_READ_STDIN:-0}" \
    "${extra_env[@]}" \
    "$target_bin" "$@" >"$out_file" 2>"$err_file"
  run_rc=$?
  set -e
  run_out="$(cat "$out_file")"
  run_err="$(cat "$err_file")"
  npx_args=""
  if [[ -f "$npx_log" ]]; then
    npx_args="$(cat "$npx_log")"
  fi
  curl_args=""
  if [[ -f "$curl_args_log" ]]; then
    curl_args="$(cat "$curl_args_log")"
  fi
  curl_stdin=""
  if [[ -f "$curl_stdin_log" ]]; then
    curl_stdin="$(cat "$curl_stdin_log")"
  fi
}

# --- 1. Live cdp-mux on default port 9333 in XDG_RUNTIME_DIR with token + extra args ---
new_case
mkdir -p "$case_runtime/cdp-mux"
cat >"$case_runtime/cdp-mux/9333.json" <<'JSON'
{
  "pid": 1234,
  "port": 9333,
  "http_url": "http://127.0.0.1:9333",
  "ws_url": "ws://127.0.0.1:9333/devtools/browser",
  "token": "tok_secret_123",
  "upstream_url": "ws://127.0.0.1:9222/devtools/browser/brave-uuid"
}
JSON
STUB_CURL_RC=0 STUB_CURL_BODY='{"status":"ok","auth_enabled":true}' STUB_CURL_READ_STDIN=1 \
  run_wrapper --viewport 1440x900
assert_eq "live cdp-mux exits 0" "$run_rc" "0"
assert_eq "live cdp-mux emits no stray stdout" "$run_out" ""
assert_eq "live cdp-mux emits no stray stderr" "$run_err" ""
assert_eq "live cdp-mux passes exact npx args" "$npx_args" "$(printf '%s\n' \
  -y \
  chrome-devtools-mcp@1.10.1 \
  --wsEndpoint \
  'ws://127.0.0.1:9333/devtools/browser?token=tok_secret_123' \
  --no-usage-statistics \
  --no-performance-crux \
  --redactNetworkHeaders \
  --viewport \
  1440x900)"
assert_contains "status probe targets /cdp-mux/status" "$curl_args" "http://127.0.0.1:9333/cdp-mux/status"
assert_not_contains "status probe does not expose token in curl argv" "$curl_args" "tok_secret_123"
assert_contains "status probe passes Authorization Bearer header via stdin config" "$curl_stdin" 'header = "Authorization: Bearer tok_secret_123"'

# --- 2. Custom CHROME_CDP_MUX_PORT resolves <port>.json ---
new_case
mkdir -p "$case_runtime/cdp-mux"
cat >"$case_runtime/cdp-mux/9444.json" <<'JSON'
{
  "pid": 2345,
  "port": 9444,
  "http_url": "http://127.0.0.1:9444",
  "ws_url": "ws://127.0.0.1:9444/devtools/browser",
  "token": "port_tok_9444",
  "upstream_url": "ws://127.0.0.1:9222/devtools/browser/brave-uuid"
}
JSON
CHROME_CDP_MUX_PORT=9444 STUB_CURL_RC=0 STUB_CURL_BODY='{"status":"ok","auth_enabled":true}' STUB_CURL_READ_STDIN=1 \
  run_wrapper
assert_eq "custom port exits 0" "$run_rc" "0"
assert_contains "custom port probes 9444 /cdp-mux/status" "$curl_args" "http://127.0.0.1:9444/cdp-mux/status"
assert_contains "custom port passes 9444 wsEndpoint" "$npx_args" "ws://127.0.0.1:9444/devtools/browser?token=port_tok_9444"

# --- 3. Live cdp-mux discovered via ~/.cache fallback when XDG_RUNTIME_DIR is unset ---
new_case
mkdir -p "$case_home/.cache/cdp-mux"
cat >"$case_home/.cache/cdp-mux/9333.json" <<'JSON'
{
  "ws_url": "ws://127.0.0.1:9333/devtools/browser",
  "token": "cache_tok_456"
}
JSON
UNSET_XDG_RUNTIME=1 STUB_CURL_RC=0 STUB_CURL_BODY='{"status":"ok","auth_enabled":true}' STUB_CURL_READ_STDIN=1 \
  run_wrapper
assert_eq "cache fallback exits 0" "$run_rc" "0"
assert_contains "cache fallback derives http_url from ws_url" "$curl_args" "http://127.0.0.1:9333/cdp-mux/status"
assert_contains "cache fallback uses wsEndpoint with token" "$npx_args" "ws://127.0.0.1:9333/devtools/browser?token=cache_tok_456"

# --- 4. Live cdp-mux started with --no-token (token: null, auth_enabled: false) ---
new_case
mkdir -p "$case_runtime/cdp-mux"
cat >"$case_runtime/cdp-mux/9333.json" <<'JSON'
{
  "http_url": "http://127.0.0.1:9333",
  "ws_url": "ws://127.0.0.1:9333/devtools/browser",
  "token": null
}
JSON
STUB_CURL_RC=0 STUB_CURL_BODY='{"status":"ok","auth_enabled":false}' STUB_CURL_READ_STDIN=0 \
  run_wrapper
assert_eq "no-token cdp-mux exits 0" "$run_rc" "0"
assert_contains "no-token cdp-mux passes plain wsEndpoint" "$npx_args" "ws://127.0.0.1:9333/devtools/browser"
assert_not_contains "no-token cdp-mux omits ?token=" "$npx_args" "?token="

# --- 5. Tokenless state rejected if status says auth_enabled: true ---
new_case
mkdir -p "$case_runtime/cdp-mux"
cat >"$case_runtime/cdp-mux/9333.json" <<'JSON'
{
  "http_url": "http://127.0.0.1:9333",
  "ws_url": "ws://127.0.0.1:9333/devtools/browser",
  "token": null
}
JSON
STUB_CURL_RC=0 STUB_CURL_BODY='{"status":"ok","auth_enabled":true}' STUB_CURL_READ_STDIN=0 \
  run_wrapper
assert_eq "auth_enabled mismatch exits 0 via fallback" "$run_rc" "0"
assert_contains "auth_enabled mismatch falls back to --autoConnect" "$npx_args" "--autoConnect"

# --- 6. Missing state file falls back cleanly to Brave --autoConnect ---
new_case
run_wrapper --headless
assert_eq "missing state file exits 0" "$run_rc" "0"
assert_eq "missing state file falls back to Brave autoConnect" "$npx_args" "$(printf '%s\n' \
  -y \
  chrome-devtools-mcp@1.10.1 \
  --autoConnect \
  --userDataDir \
  "$case_home/.config/BraveSoftware/Brave-Browser" \
  --no-usage-statistics \
  --no-performance-crux \
  --redactNetworkHeaders \
  --headless)"
assert_eq "missing state file does not invoke curl" "$curl_args" ""

# --- 7. Stale state file (curl fails) falls back cleanly ---
new_case
mkdir -p "$case_runtime/cdp-mux"
cat >"$case_runtime/cdp-mux/9333.json" <<'JSON'
{
  "http_url": "http://127.0.0.1:9333",
  "ws_url": "ws://127.0.0.1:9333/devtools/browser",
  "token": "oldtok"
}
JSON
STUB_CURL_RC=7 STUB_CURL_READ_STDIN=1 run_wrapper
assert_eq "stale state file exits 0" "$run_rc" "0"
assert_contains "stale state file falls back to --autoConnect" "$npx_args" "--autoConnect"
assert_not_contains "stale state file does not use --wsEndpoint" "$npx_args" "--wsEndpoint"

# --- 8. Unhealthy status response (status != "ok") falls back cleanly ---
new_case
mkdir -p "$case_runtime/cdp-mux"
cat >"$case_runtime/cdp-mux/9333.json" <<'JSON'
{
  "http_url": "http://127.0.0.1:9333",
  "ws_url": "ws://127.0.0.1:9333/devtools/browser",
  "token": "tok"
}
JSON
STUB_CURL_RC=0 STUB_CURL_BODY='{"status":"degraded"}' STUB_CURL_READ_STDIN=1 run_wrapper
assert_eq "unhealthy status exits 0" "$run_rc" "0"
assert_contains "unhealthy status falls back to --autoConnect" "$npx_args" "--autoConnect"

# --- 9. Malformed JSON falls back cleanly ---
new_case
mkdir -p "$case_runtime/cdp-mux"
printf '{not valid json' >"$case_runtime/cdp-mux/9333.json"
run_wrapper
assert_eq "malformed JSON exits 0" "$run_rc" "0"
assert_contains "malformed JSON falls back to --autoConnect" "$npx_args" "--autoConnect"

# --- 10. Non-loopback ws_url is rejected without invoking curl ---
new_case
mkdir -p "$case_runtime/cdp-mux"
cat >"$case_runtime/cdp-mux/9333.json" <<'JSON'
{
  "http_url": "http://evil.example:9333",
  "ws_url": "ws://evil.example:9333/devtools/browser",
  "token": "tok"
}
JSON
STUB_CURL_RC=0 STUB_CURL_BODY='{"status":"ok","auth_enabled":true}' run_wrapper
assert_eq "non-loopback state exits 0" "$run_rc" "0"
assert_contains "non-loopback state falls back to --autoConnect" "$npx_args" "--autoConnect"
assert_eq "non-loopback state never invokes curl" "$curl_args" ""

# --- 11. Invalid token characters rejected without invoking curl ---
new_case
mkdir -p "$case_runtime/cdp-mux"
cat >"$case_runtime/cdp-mux/9333.json" <<'JSON'
{
  "http_url": "http://127.0.0.1:9333",
  "ws_url": "ws://127.0.0.1:9333/devtools/browser",
  "token": "bad token with spaces"
}
JSON
STUB_CURL_RC=0 STUB_CURL_BODY='{"status":"ok","auth_enabled":true}' run_wrapper
assert_eq "invalid token exits 0" "$run_rc" "0"
assert_contains "invalid token falls back to --autoConnect" "$npx_args" "--autoConnect"
assert_eq "invalid token never invokes curl" "$curl_args" ""

# --- 12. Invalid CHROME_CDP_MUX_PORT falls back cleanly ---
new_case
CHROME_CDP_MUX_PORT=99999 run_wrapper
assert_eq "out-of-range port exits 0" "$run_rc" "0"
assert_contains "out-of-range port falls back to --autoConnect" "$npx_args" "--autoConnect"

# --- 13. Custom state file, package, and ws_url with existing query string ---
new_case
custom_state="$case_dir/custom-state.json"
cat >"$custom_state" <<'JSON'
{
  "http_url": "http://127.0.0.1:9555/",
  "ws_url": "ws://127.0.0.1:9555/devtools/browser?mode=fast",
  "token": "qtok"
}
JSON
CHROME_CDP_MUX_STATE_FILE="$custom_state" \
  CHROME_CDP_MUX_MCP_PACKAGE="chrome-devtools-mcp@1.10.1" \
  STUB_CURL_RC=0 STUB_CURL_BODY='{"status":"ok","auth_enabled":true}' STUB_CURL_READ_STDIN=1 \
  run_wrapper
assert_eq "custom state file exits 0" "$run_rc" "0"
assert_contains "trailing slash trimmed on http_url status probe" "$curl_args" "http://127.0.0.1:9555/cdp-mux/status"
assert_contains "existing query string appends &token=" "$npx_args" "ws://127.0.0.1:9555/devtools/browser?mode=fast&token=qtok"

# --- 14. Custom fallback userDataDir override ---
new_case
CHROME_CDP_MUX_STATE_FILE="$case_dir/does-not-exist.json" \
  CHROME_CDP_MUX_FALLBACK_USER_DATA_DIR="$case_home/custom-brave" \
  run_wrapper
assert_eq "custom fallback dir exits 0" "$run_rc" "0"
assert_contains "custom fallback dir is passed to --userDataDir" "$npx_args" "$case_home/custom-brave"

# --- 15. Python3 fallback works when jq is unavailable ---
if command -v python3 >/dev/null 2>&1; then
  new_case
  no_jq_bin="$case_dir/no-jq-bin"
  mkdir -p "$no_jq_bin"
  for tool in bash env cat chmod mkdir mktemp printf rm python3; do
    if tool_path="$(command -v "$tool" 2>/dev/null)"; then
      ln -sf "$tool_path" "$no_jq_bin/$tool"
    fi
  done
  mkdir -p "$case_runtime/cdp-mux"
  cat >"$case_runtime/cdp-mux/9333.json" <<'JSON'
{
  "http_url": "http://127.0.0.1:9333",
  "ws_url": "ws://127.0.0.1:9333/devtools/browser",
  "token": "pytok789"
}
JSON
  OVERRIDE_PATH="$case_stubs:$no_jq_bin" \
    STUB_CURL_RC=0 STUB_CURL_BODY='{"status":"ok","auth_enabled":true}' STUB_CURL_READ_STDIN=1 \
    run_wrapper
  assert_eq "python3 fallback exits 0" "$run_rc" "0"
  assert_contains "python3 fallback resolves wsEndpoint with token" "$npx_args" "ws://127.0.0.1:9333/devtools/browser?token=pytok789"
fi

printf '\nchrome-cdp-mux-mcp-test: %d passed, %d failed\n' "$pass" "$fail"
(( fail == 0 ))
