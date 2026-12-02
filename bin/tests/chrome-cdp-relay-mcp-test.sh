#!/usr/bin/env bash
# Automated tests for bin/chrome-cdp-relay-mcp using stubbed npx and curl
# binaries and temporary XDG/HOME state directories.
# Usage: chrome-cdp-relay-mcp-test.sh [path/to/chrome-cdp-relay-mcp]

set -Eeuo pipefail

script_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
repo_root="$(cd -- "$script_dir/../.." && pwd)"
target_bin="${1:-$repo_root/bin/chrome-cdp-relay-mcp}"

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
  local runtime_arg=()
  if [[ "${UNSET_XDG_RUNTIME:-0}" != "1" ]]; then
    runtime_arg=("XDG_RUNTIME_DIR=$case_runtime")
  fi

  local out_file="$case_dir/stdout"
  local err_file="$case_dir/stderr"
  set +e
  env -i \
    "PATH=$path_val" \
    "HOME=$case_home" \
    "${runtime_arg[@]}" \
    "STUB_NPX_LOG=$npx_log" \
    "STUB_CURL_ARGS_LOG=$curl_args_log" \
    "STUB_CURL_STDIN_LOG=$curl_stdin_log" \
    "STUB_CURL_RC=${STUB_CURL_RC:-0}" \
    "STUB_CURL_BODY=${STUB_CURL_BODY:-}" \
    "STUB_CURL_READ_STDIN=${STUB_CURL_READ_STDIN:-0}" \
    ${CHROME_CDP_RELAY_STATE_FILE:+"CHROME_CDP_RELAY_STATE_FILE=$CHROME_CDP_RELAY_STATE_FILE"} \
    ${CHROME_CDP_RELAY_FALLBACK_USER_DATA_DIR:+"CHROME_CDP_RELAY_FALLBACK_USER_DATA_DIR=$CHROME_CDP_RELAY_FALLBACK_USER_DATA_DIR"} \
    ${CHROME_CDP_RELAY_MCP_PACKAGE:+"CHROME_CDP_RELAY_MCP_PACKAGE=$CHROME_CDP_RELAY_MCP_PACKAGE"} \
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

# --- 1. Live relay in XDG_RUNTIME_DIR with token + extra forwarded args ---
new_case
mkdir -p "$case_runtime/chrome-cdp-relay"
cat >"$case_runtime/chrome-cdp-relay/state.json" <<'JSON'
{
  "pid": 1234,
  "host": "127.0.0.1",
  "port": 9333,
  "http_url": "http://127.0.0.1:9333",
  "ws_url": "ws://127.0.0.1:9333/devtools/browser/relay-abc",
  "token": "tok_secret_123",
  "token_required": true
}
JSON
STUB_CURL_RC=0 STUB_CURL_BODY='{"ok":true}' STUB_CURL_READ_STDIN=1 \
  run_wrapper --viewport 1440x900
assert_eq "live relay exits 0" "$run_rc" "0"
assert_eq "live relay emits no stray stdout" "$run_out" ""
assert_eq "live relay emits no stray stderr" "$run_err" ""
assert_eq "live relay passes exact npx args" "$npx_args" "$(printf '%s\n' \
  -y \
  chrome-devtools-mcp@1.10.1 \
  --wsEndpoint \
  'ws://127.0.0.1:9333/devtools/browser/relay-abc?token=tok_secret_123' \
  --no-usage-statistics \
  --no-performance-crux \
  --redactNetworkHeaders \
  --viewport \
  1440x900)"
assert_contains "status probe targets /cdp-relay/status" "$curl_args" "http://127.0.0.1:9333/cdp-relay/status"
assert_not_contains "status probe does not expose token in curl argv" "$curl_args" "tok_secret_123"
assert_contains "status probe passes Authorization Bearer header via stdin config" "$curl_stdin" 'header = "Authorization: Bearer tok_secret_123"'

# --- 2. Live relay discovered via ~/.cache fallback when XDG_RUNTIME_DIR is unset ---
new_case
mkdir -p "$case_home/.cache/chrome-cdp-relay"
cat >"$case_home/.cache/chrome-cdp-relay/state.json" <<'JSON'
{
  "ws_url": "ws://127.0.0.1:9444/devtools/browser/cache-id",
  "token": "cache_tok_456",
  "token_required": true
}
JSON
UNSET_XDG_RUNTIME=1 STUB_CURL_RC=0 STUB_CURL_BODY='{"ok":true}' STUB_CURL_READ_STDIN=1 \
  run_wrapper
assert_eq "cache fallback exits 0" "$run_rc" "0"
assert_contains "cache fallback derives http_url from ws_url" "$curl_args" "http://127.0.0.1:9444/cdp-relay/status"
assert_contains "cache fallback uses wsEndpoint with token" "$npx_args" "ws://127.0.0.1:9444/devtools/browser/cache-id?token=cache_tok_456"

# --- 3. Live relay started with --no-token (token: null, token_required: false) ---
new_case
mkdir -p "$case_runtime/chrome-cdp-relay"
cat >"$case_runtime/chrome-cdp-relay/state.json" <<'JSON'
{
  "http_url": "http://127.0.0.1:9333",
  "ws_url": "ws://127.0.0.1:9333/devtools/browser/notok",
  "token": null,
  "token_required": false
}
JSON
STUB_CURL_RC=0 STUB_CURL_BODY='{"ok":true}' STUB_CURL_READ_STDIN=0 \
  run_wrapper
assert_eq "no-token relay exits 0" "$run_rc" "0"
assert_contains "no-token relay passes plain wsEndpoint" "$npx_args" "ws://127.0.0.1:9333/devtools/browser/notok"
assert_not_contains "no-token relay omits ?token=" "$npx_args" "?token="

# --- 4. Relay not running (no state.json) falls back cleanly to --autoConnect ---
new_case
run_wrapper --headless
assert_eq "missing state.json exits 0" "$run_rc" "0"
assert_eq "missing state.json falls back to Brave autoConnect" "$npx_args" "$(printf '%s\n' \
  -y \
  chrome-devtools-mcp@1.10.1 \
  --autoConnect \
  --userDataDir \
  "$case_home/.config/BraveSoftware/Brave-Browser" \
  --no-usage-statistics \
  --no-performance-crux \
  --redactNetworkHeaders \
  --headless)"
assert_eq "missing state.json does not invoke curl" "$curl_args" ""

# --- 5. Stale state.json (curl status check fails) falls back cleanly ---
new_case
mkdir -p "$case_runtime/chrome-cdp-relay"
cat >"$case_runtime/chrome-cdp-relay/state.json" <<'JSON'
{
  "http_url": "http://127.0.0.1:9333",
  "ws_url": "ws://127.0.0.1:9333/devtools/browser/stale",
  "token": "oldtok",
  "token_required": true
}
JSON
STUB_CURL_RC=7 STUB_CURL_READ_STDIN=1 run_wrapper
assert_eq "stale state.json exits 0" "$run_rc" "0"
assert_contains "stale state.json falls back to --autoConnect" "$npx_args" "--autoConnect"
assert_not_contains "stale state.json does not use --wsEndpoint" "$npx_args" "--wsEndpoint"

# --- 6. Unhealthy status response (ok: false) falls back cleanly ---
new_case
mkdir -p "$case_runtime/chrome-cdp-relay"
cat >"$case_runtime/chrome-cdp-relay/state.json" <<'JSON'
{
  "http_url": "http://127.0.0.1:9333",
  "ws_url": "ws://127.0.0.1:9333/devtools/browser/unhealthy",
  "token": "tok",
  "token_required": true
}
JSON
STUB_CURL_RC=0 STUB_CURL_BODY='{"ok":false}' STUB_CURL_READ_STDIN=1 run_wrapper
assert_eq "unhealthy status falls back cleanly" "$run_rc" "0"
assert_contains "unhealthy status uses --autoConnect" "$npx_args" "--autoConnect"

# --- 7. Malformed JSON in state.json falls back cleanly ---
new_case
mkdir -p "$case_runtime/chrome-cdp-relay"
printf '{not valid json' >"$case_runtime/chrome-cdp-relay/state.json"
run_wrapper
assert_eq "malformed state.json exits 0" "$run_rc" "0"
assert_contains "malformed state.json falls back to --autoConnect" "$npx_args" "--autoConnect"

# --- 8. Non-loopback ws_url in state.json is rejected without probing ---
new_case
mkdir -p "$case_runtime/chrome-cdp-relay"
cat >"$case_runtime/chrome-cdp-relay/state.json" <<'JSON'
{
  "http_url": "http://evil.example:9333",
  "ws_url": "ws://evil.example:9333/devtools/browser/bad",
  "token": "tok",
  "token_required": true
}
JSON
STUB_CURL_RC=0 STUB_CURL_BODY='{"ok":true}' run_wrapper
assert_eq "non-loopback state.json exits 0" "$run_rc" "0"
assert_contains "non-loopback state.json falls back to --autoConnect" "$npx_args" "--autoConnect"
assert_eq "non-loopback state.json never invokes curl" "$curl_args" ""

# --- 9. Missing token when token_required is true falls back cleanly ---
new_case
mkdir -p "$case_runtime/chrome-cdp-relay"
cat >"$case_runtime/chrome-cdp-relay/state.json" <<'JSON'
{
  "http_url": "http://127.0.0.1:9333",
  "ws_url": "ws://127.0.0.1:9333/devtools/browser/missingtok",
  "token": null,
  "token_required": true
}
JSON
STUB_CURL_RC=0 STUB_CURL_BODY='{"ok":true}' run_wrapper
assert_eq "missing required token falls back cleanly" "$run_rc" "0"
assert_contains "missing required token uses --autoConnect" "$npx_args" "--autoConnect"

# --- 10. Custom env overrides + ws_url with existing query string ---
new_case
custom_state="$case_dir/custom-state.json"
cat >"$custom_state" <<'JSON'
{
  "http_url": "http://127.0.0.1:9555",
  "ws_url": "ws://127.0.0.1:9555/devtools/browser/q?mode=fast",
  "token": "qtok",
  "token_required": true
}
JSON
CHROME_CDP_RELAY_STATE_FILE="$custom_state" \
  CHROME_CDP_RELAY_MCP_PACKAGE="chrome-devtools-mcp@1.10.1" \
  STUB_CURL_RC=0 STUB_CURL_BODY='{"ok":true}' STUB_CURL_READ_STDIN=1 \
  run_wrapper
assert_eq "custom state file exits 0" "$run_rc" "0"
assert_contains "existing query string appends &token=" "$npx_args" "ws://127.0.0.1:9555/devtools/browser/q?mode=fast&token=qtok"

# --- 11. Custom fallback userDataDir override when relay is down ---
new_case
CHROME_CDP_RELAY_STATE_FILE="$case_dir/does-not-exist.json" \
  CHROME_CDP_RELAY_FALLBACK_USER_DATA_DIR="$case_home/custom-brave" \
  run_wrapper
assert_eq "custom fallback dir exits 0" "$run_rc" "0"
assert_contains "custom fallback dir is passed to --userDataDir" "$npx_args" "$case_home/custom-brave"

# --- 12. Python3 fallback works when jq is unavailable ---
if command -v python3 >/dev/null 2>&1; then
  new_case
  no_jq_bin="$case_dir/no-jq-bin"
  mkdir -p "$no_jq_bin"
  for tool in bash env cat chmod mkdir mktemp printf rm python3; do
    if tool_path="$(command -v "$tool" 2>/dev/null)"; then
      ln -sf "$tool_path" "$no_jq_bin/$tool"
    fi
  done
  mkdir -p "$case_runtime/chrome-cdp-relay"
  cat >"$case_runtime/chrome-cdp-relay/state.json" <<'JSON'
{
  "http_url": "http://127.0.0.1:9333",
  "ws_url": "ws://127.0.0.1:9333/devtools/browser/py-fallback",
  "token": "pytok789",
  "token_required": true
}
JSON
  OVERRIDE_PATH="$case_stubs:$no_jq_bin" \
    STUB_CURL_RC=0 STUB_CURL_BODY='{"ok":true}' STUB_CURL_READ_STDIN=1 \
    run_wrapper
  assert_eq "python3 fallback exits 0" "$run_rc" "0"
  assert_contains "python3 fallback resolves wsEndpoint with token" "$npx_args" "ws://127.0.0.1:9333/devtools/browser/py-fallback?token=pytok789"
fi

printf '\nchrome-cdp-relay-mcp-test: %d passed, %d failed\n' "$pass" "$fail"
(( fail == 0 ))
