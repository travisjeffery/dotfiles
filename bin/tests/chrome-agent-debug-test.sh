#!/usr/bin/env bash
# Automated tests for bin/chrome-agent-debug using stubbed system commands
# (pgrep, ss, setsid, omarchy-cmd-default-browser) and fake profile directories.
# Usage: chrome-agent-debug-test.sh [path/to/chrome-agent-debug]

set -Eeuo pipefail

script_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
repo_root="$(cd -- "$script_dir/../.." && pwd)"
target_bin="${1:-$repo_root/bin/chrome-agent-debug}"

work="$(mktemp -d)"
trap 'rm -rf -- "$work"' EXIT

# Minimal isolated PATH containing only the core POSIX tools chrome-agent-debug needs,
# so real host browsers, pgrep, ss, setsid, and omarchy-cmd-default-browser never leak in.
core_bin="$work/core-bin"
mkdir -p "$core_bin"
for util in awk basename bash cat env grep head mv tr; do
  util_path="$(command -v "$util")"
  ln -s "$util_path" "$core_bin/$util"
done

pass=0
fail=0
case_id=0

assert_eq() {
  local label="$1" got="$2" want="$3"
  if [[ "$got" == "$want" ]]; then
    printf 'ok   %s\n' "$label"
    pass=$((pass + 1))
  else
    printf 'FAIL %s: got %q, want %q\n' "$label" "$got" "$want" >&2
    fail=$((fail + 1))
  fi
}

assert_contains() {
  local label="$1" haystack="$2" needle="$3"
  if grep -qF -- "$needle" <<<"$haystack"; then
    printf 'ok   %s\n' "$label"
    pass=$((pass + 1))
  else
    printf 'FAIL %s: expected output to contain %q, got:\n%s\n' "$label" "$needle" "$haystack" >&2
    fail=$((fail + 1))
  fi
}

assert_not_contains() {
  local label="$1" haystack="$2" needle="$3"
  if ! grep -qF -- "$needle" <<<"$haystack"; then
    printf 'ok   %s\n' "$label"
    pass=$((pass + 1))
  else
    printf 'FAIL %s: expected output NOT to contain %q, got:\n%s\n' "$label" "$needle" "$haystack" >&2
    fail=$((fail + 1))
  fi
}

# Set up a fresh isolated test case environment:
#   case_dir, case_home, case_stubs, launch_log
new_case() {
  case_id=$((case_id + 1))
  case_dir="$work/case-$case_id"
  case_home="$case_dir/home"
  case_stubs="$case_dir/stubs"
  launch_log="$case_dir/launch.log"
  mkdir -p "$case_home" "$case_stubs"
  : >"$launch_log"

  # Default stubbed pgrep: matches lines in STUB_PROCS (newline-separated fake cmdlines).
  cat >"$case_stubs/pgrep" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
pattern=""
while (( $# > 0 )); do
  case "$1" in
    -f) shift ;;
    --) shift; pattern="${1:-}"; break ;;
    *) pattern="$1"; break ;;
  esac
done
if [[ -z "${STUB_PROCS:-}" || -z "$pattern" ]]; then
  exit 1
fi
grep -Eq -- "$pattern" <<<"$STUB_PROCS"
EOF
  chmod +x "$case_stubs/pgrep"

  # Default stubbed ss: checks sport filter against STUB_SS_LINES.
  cat >"$case_stubs/ss" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
filter=""
for arg in "$@"; do
  if [[ "$arg" == sport\ =\ :* ]]; then
    filter="${arg#sport = :}"
  fi
done
if [[ -z "${STUB_SS_LINES:-}" ]]; then
  exit 0
fi
if [[ -n "$filter" ]]; then
  grep -E ":${filter}([[:space:]]|$)" <<<"$STUB_SS_LINES" || true
else
  printf '%s\n' "$STUB_SS_LINES"
fi
EOF
  chmod +x "$case_stubs/ss"

  # Stubbed setsid: records detached launch and exits immediately without invoking real browser.
  cat >"$case_stubs/setsid" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
if [[ "${1:-}" == "-f" ]]; then
  shift
fi
printf 'setsid:%s\n' "$*" >>"$STUB_LAUNCH_LOG"
EOF
  chmod +x "$case_stubs/setsid"
}

make_browser_stub() {
  local name="$1"
  cat >"$case_stubs/$name" <<EOF
#!/usr/bin/env bash
printf 'direct:%s %s\n' "$name" "\$*" >"\$STUB_LAUNCH_LOG.tmp"
mv "\$STUB_LAUNCH_LOG.tmp" "\$STUB_LAUNCH_LOG"
EOF
  chmod +x "$case_stubs/$name"
}

make_default_browser_stub() {
  local value="$1"
  cat >"$case_stubs/omarchy-cmd-default-browser" <<EOF
#!/usr/bin/env bash
printf '%s\n' "$value"
EOF
  chmod +x "$case_stubs/omarchy-cmd-default-browser"
}

make_port_file() {
  local dir="$1" port="$2"
  mkdir -p "$dir"
  printf '%s\n/devtools/browser/fake-guid\n' "$port" >"$dir/DevToolsActivePort"
}

# Wait briefly for backgrounded direct browser stub to flush its log line.
wait_for_launch_log() {
  local i
  for (( i = 0; i < 50; i++ )); do
    if [[ -s "$launch_log" ]]; then
      return 0
    fi
    sleep 0.02
  done
  return 0
}

# Run target_bin in the current isolated case environment.
# Captures run_rc, run_out, run_err.
run_target() {
  local out_file="$case_dir/stdout" err_file="$case_dir/stderr"
  local env_args=(
    "HOME=$case_home"
    "PATH=$case_stubs:$core_bin"
    "STUB_PROCS=${STUB_PROCS:-}"
    "STUB_SS_LINES=${STUB_SS_LINES:-}"
    "STUB_LAUNCH_LOG=$launch_log"
  )
  if [[ -n "${CHROME_AGENT_BROWSER+x}" ]]; then
    env_args+=("CHROME_AGENT_BROWSER=$CHROME_AGENT_BROWSER")
  fi
  if [[ -n "${CHROME_AGENT_BIN+x}" ]]; then
    env_args+=("CHROME_AGENT_BIN=$CHROME_AGENT_BIN")
  fi
  if [[ -n "${CHROME_AGENT_PROFILE+x}" ]]; then
    env_args+=("CHROME_AGENT_PROFILE=$CHROME_AGENT_PROFILE")
  fi
  set +e
  env -i "${env_args[@]}" bash "$target_bin" "$@" >"$out_file" 2>"$err_file"
  run_rc=$?
  set -e
  run_out="$(cat "$out_file")"
  run_err="$(cat "$err_file")"
}

# --- 1. Brave auto-detect via omarchy-cmd-default-browser + status ON (127.0.0.1) ---
new_case
make_default_browser_stub "brave-browser.desktop"
make_port_file "$case_home/.config/BraveSoftware/Brave-Browser" "9222"
STUB_PROCS="/opt/brave-bin/brave --ozone-platform=wayland"
STUB_SS_LINES="LISTEN 0 10 127.0.0.1:9222 0.0.0.0:*"
run_target status
assert_eq "brave default status ON exits 0" "$run_rc" "0"
assert_contains "brave default status ON reports Brave and listener" "$run_out" "ON: Brave remote debugging is listening on: 127.0.0.1:9222"
assert_contains "brave default status ON mentions off command" "$run_out" "chrome-agent-debug off"
assert_eq "brave default status ON has empty stderr" "$run_err" ""

# --- 2. Default subcommand (no args) behaves as status ---
run_target
assert_eq "default subcommand exits 0" "$run_rc" "0"
assert_contains "default subcommand reports ON" "$run_out" "ON: Brave remote debugging is listening on: 127.0.0.1:9222"

# --- 3. IPv6 localhost ([::1]) and dual-stack localhost accepted ---
new_case
make_default_browser_stub "brave-browser.desktop"
make_port_file "$case_home/.config/BraveSoftware/Brave-Browser" "9222"
STUB_PROCS="/opt/brave-bin/brave"
STUB_SS_LINES=$'LISTEN 0 10 127.0.0.1:9222 0.0.0.0:*\nLISTEN 0 10 [::1]:9222 [::]:*'
run_target status
assert_eq "dual-stack localhost exits 0" "$run_rc" "0"
assert_contains "dual-stack lists both addresses cleanly" "$run_out" "ON: Brave remote debugging is listening on: 127.0.0.1:9222, [::1]:9222"
assert_eq "dual-stack has empty stderr" "$run_err" ""

# --- 4. Non-localhost listener triggers WARNING and exits 1 ---
new_case
make_default_browser_stub "brave-browser.desktop"
make_port_file "$case_home/.config/BraveSoftware/Brave-Browser" "9222"
STUB_PROCS="/opt/brave-bin/brave"
STUB_SS_LINES="LISTEN 0 10 0.0.0.0:9222 0.0.0.0:*"
run_target status
assert_eq "0.0.0.0 listener exits 1" "$run_rc" "1"
assert_contains "0.0.0.0 listener warns on stderr" "$run_err" "WARNING: the debugging port is reachable beyond localhost."

# --- 5. Mixed localhost + non-localhost listener still warns and exits 1 ---
new_case
make_default_browser_stub "brave-browser.desktop"
make_port_file "$case_home/.config/BraveSoftware/Brave-Browser" "9222"
STUB_PROCS="/opt/brave-bin/brave"
STUB_SS_LINES=$'LISTEN 0 10 127.0.0.1:9222 0.0.0.0:*\nLISTEN 0 10 [::]:9222 [::]:*'
run_target status
assert_eq "mixed listener exits 1" "$run_rc" "1"
assert_contains "mixed listener warns on stderr" "$run_err" "WARNING: the debugging port is reachable beyond localhost."

# --- 6. Status off: not running ---
new_case
make_default_browser_stub "brave-browser.desktop"
STUB_PROCS=""
STUB_SS_LINES=""
run_target status
assert_eq "brave not running exits 0" "$run_rc" "0"
assert_eq "brave not running message" "$run_out" "off: Brave is not running."

# --- 7. Status off: running without remote debugging ---
new_case
make_default_browser_stub "brave-browser.desktop"
STUB_PROCS="/opt/brave-bin/brave --no-default-browser-check"
STUB_SS_LINES=""
run_target status
assert_eq "brave without port file exits 0" "$run_rc" "0"
assert_eq "brave without port file message" "$run_out" "off: Brave is running without remote debugging."

# --- 8. Status off: stale DevToolsActivePort ---
new_case
make_default_browser_stub "brave-browser.desktop"
make_port_file "$case_home/.config/BraveSoftware/Brave-Browser" "9222"
STUB_PROCS="/opt/brave-bin/brave"
STUB_SS_LINES=""
run_target status
assert_eq "stale port file exits 0" "$run_rc" "0"
assert_contains "stale port file message" "$run_out" "off: stale $case_home/.config/BraveSoftware/Brave-Browser/DevToolsActivePort (nothing listening on 9222)."

# --- 9. Status invalid DevToolsActivePort ---
new_case
make_default_browser_stub "brave-browser.desktop"
make_port_file "$case_home/.config/BraveSoftware/Brave-Browser" "not-a-port"
STUB_PROCS="/opt/brave-bin/brave"
STUB_SS_LINES=""
run_target status
assert_eq "invalid port file exits 1" "$run_rc" "1"
assert_contains "invalid port file stderr" "$run_err" "off: invalid"

# --- 10. Auto-detect Brave via running process when omarchy-cmd-default-browser is absent ---
new_case
STUB_PROCS="/opt/brave-bin/brave --flag"
STUB_SS_LINES=""
run_target status
assert_eq "running brave auto-detect exits 0" "$run_rc" "0"
assert_eq "running brave auto-detect selects Brave" "$run_out" "off: Brave is running without remote debugging."

# --- 11. Auto-detect Brave when default browser is Firefox but Brave is running ---
new_case
make_default_browser_stub "firefox.desktop"
STUB_PROCS="/opt/brave-bin/brave --flag"
STUB_SS_LINES=""
run_target status
assert_eq "firefox default + running brave selects Brave" "$run_out" "off: Brave is running without remote debugging."

# --- 12. Auto-detect Brave via profile presence when nothing is running ---
new_case
mkdir -p "$case_home/.config/BraveSoftware/Brave-Browser"
STUB_PROCS=""
STUB_SS_LINES=""
run_target status
assert_eq "brave-only profile selects Brave" "$run_out" "off: Brave is not running."

# --- 13. Auto-detect Chrome via omarchy-cmd-default-browser ---
new_case
make_default_browser_stub "google-chrome.desktop"
STUB_PROCS=""
STUB_SS_LINES=""
run_target status
assert_eq "chrome default selects Chrome" "$run_out" "off: Chrome is not running."

# --- 14. Auto-detect Chrome via running process ---
new_case
STUB_PROCS="/opt/google/chrome/chrome --flag"
STUB_SS_LINES=""
run_target status
assert_eq "running chrome selects Chrome" "$run_out" "off: Chrome is running without remote debugging."

# --- 15. Clean fallback to Chrome when nothing identifies Brave exclusively ---
new_case
make_browser_stub "brave"
make_browser_stub "google-chrome-stable"
STUB_PROCS=""
STUB_SS_LINES=""
run_target status
assert_eq "ambiguous binaries fall back to Chrome" "$run_out" "off: Chrome is not running."

new_case
mkdir -p "$case_home/.config/BraveSoftware/Brave-Browser" "$case_home/.config/google-chrome"
make_browser_stub "brave"
make_browser_stub "google-chrome-stable"
STUB_PROCS=""
STUB_SS_LINES=""
run_target status
assert_eq "both profiles present falls back to Chrome" "$run_out" "off: Chrome is not running."

# --- 16. Both Brave and Chrome running: picks the one with DevToolsActivePort ---
new_case
make_port_file "$case_home/.config/BraveSoftware/Brave-Browser" "9333"
STUB_PROCS=$'/opt/brave-bin/brave\n/opt/google/chrome/chrome'
STUB_SS_LINES="LISTEN 0 10 127.0.0.1:9333 0.0.0.0:*"
run_target status
assert_eq "both running prefers active Brave port file" "$run_rc" "0"
assert_contains "both running reports Brave ON" "$run_out" "ON: Brave remote debugging is listening on: 127.0.0.1:9333"

# --- 17. Explicit CHROME_AGENT_BROWSER=chrome overrides Brave default ---
new_case
make_default_browser_stub "brave-browser.desktop"
make_port_file "$case_home/.config/google-chrome" "9224"
STUB_PROCS=$'/opt/brave-bin/brave\n/opt/google/chrome/chrome'
STUB_SS_LINES="LISTEN 0 10 127.0.0.1:9224 0.0.0.0:*"
CHROME_AGENT_BROWSER=chrome run_target status
assert_eq "CHROME_AGENT_BROWSER=chrome exits 0" "$run_rc" "0"
assert_contains "CHROME_AGENT_BROWSER=chrome reports Chrome" "$run_out" "ON: Chrome remote debugging is listening on: 127.0.0.1:9224"

# --- 18. Explicit CHROME_AGENT_BROWSER=brave overrides Chrome default and CHROME_AGENT_BIN hint ---
new_case
make_default_browser_stub "google-chrome.desktop"
make_browser_stub "google-chrome-stable"
STUB_PROCS=""
STUB_SS_LINES=""
CHROME_AGENT_BROWSER=brave run_target status
assert_eq "CHROME_AGENT_BROWSER=brave reports Brave" "$run_out" "off: Brave is not running."

CHROME_AGENT_BROWSER=brave CHROME_AGENT_BIN="$case_stubs/google-chrome-stable" run_target on
assert_eq "CHROME_AGENT_BROWSER=brave wins over CHROME_AGENT_BIN basename" "$(cat "$launch_log")" "setsid:$case_stubs/google-chrome-stable brave://inspect/#remote-debugging"

new_case
make_default_browser_stub "brave-browser.desktop"
STUB_PROCS=""
STUB_SS_LINES=""
CHROME_AGENT_BROWSER=auto run_target status
assert_eq "CHROME_AGENT_BROWSER=auto runs auto-detection" "$run_out" "off: Brave is not running."

# --- 19. Explicit CHROME_AGENT_PROFILE override ---
new_case
make_default_browser_stub "brave-browser.desktop"
custom_profile="$case_dir/custom-profile"
make_port_file "$custom_profile" "9444"
STUB_PROCS="/opt/brave-bin/brave"
STUB_SS_LINES="LISTEN 0 10 127.0.0.1:9444 0.0.0.0:*"
CHROME_AGENT_PROFILE="$custom_profile" run_target status
assert_eq "CHROME_AGENT_PROFILE exits 0" "$run_rc" "0"
assert_contains "CHROME_AGENT_PROFILE uses custom port" "$run_out" "ON: Brave remote debugging is listening on: 127.0.0.1:9444"

# --- 20. Invalid CHROME_AGENT_BROWSER exits 2 ---
new_case
STUB_PROCS=""
STUB_SS_LINES=""
CHROME_AGENT_BROWSER=firefox run_target status
assert_eq "invalid CHROME_AGENT_BROWSER exits 2" "$run_rc" "2"
assert_contains "invalid CHROME_AGENT_BROWSER reports error" "$run_err" "unsupported CHROME_AGENT_BROWSER: firefox"

# --- 21. Command dispatch: Brave `on` when already running (direct launch) ---
new_case
make_default_browser_stub "brave-browser.desktop"
make_browser_stub "brave"
STUB_PROCS="/opt/brave-bin/brave"
STUB_SS_LINES=""
run_target on
wait_for_launch_log
assert_eq "brave on (running) exits 0" "$run_rc" "0"
assert_contains "brave on prints toggle URL" "$run_out" "Opened brave://inspect/#remote-debugging in Brave"
assert_contains "brave on prints enable guidance" "$run_out" "Brave asks you to Allow each agent connection"
assert_eq "brave on (running) dispatches directly" "$(cat "$launch_log")" "direct:brave brave://inspect/#remote-debugging"

# --- 22. Command dispatch: Brave `on` when not running (setsid launch) ---
new_case
make_default_browser_stub "brave-browser.desktop"
make_browser_stub "brave"
STUB_PROCS=""
STUB_SS_LINES=""
run_target on
assert_eq "brave on (stopped) exits 0" "$run_rc" "0"
assert_eq "brave on (stopped) dispatches via setsid" "$(cat "$launch_log")" "setsid:brave brave://inspect/#remote-debugging"

# --- 23. Brave binary fallback: brave-browser when brave is absent ---
new_case
make_default_browser_stub "brave-browser.desktop"
make_browser_stub "brave-browser"
STUB_PROCS=""
STUB_SS_LINES=""
run_target on
assert_eq "brave-browser fallback exits 0" "$run_rc" "0"
assert_eq "brave-browser fallback dispatches brave-browser" "$(cat "$launch_log")" "setsid:brave-browser brave://inspect/#remote-debugging"

# --- 24. Brave binary fallback: /opt/brave-bin/brave when present and neither bin on PATH ---
if [[ -x /opt/brave-bin/brave ]]; then
  new_case
  make_default_browser_stub "brave-browser.desktop"
  STUB_PROCS=""
  STUB_SS_LINES=""
  run_target on
  assert_eq "/opt/brave-bin/brave fallback exits 0" "$run_rc" "0"
  assert_eq "/opt/brave-bin/brave fallback dispatches via setsid" "$(cat "$launch_log")" "setsid:/opt/brave-bin/brave brave://inspect/#remote-debugging"
fi

# --- 25. Command dispatch: Chrome `off` via explicit CHROME_AGENT_BROWSER=chrome ---
new_case
make_default_browser_stub "brave-browser.desktop"
make_browser_stub "google-chrome-stable"
STUB_PROCS="/opt/google/chrome/chrome"
STUB_SS_LINES=""
CHROME_AGENT_BROWSER=chrome run_target off
wait_for_launch_log
assert_eq "chrome off (running) exits 0" "$run_rc" "0"
assert_contains "chrome off opens chrome toggle URL" "$run_out" "Opened chrome://inspect/#remote-debugging in Chrome"
assert_contains "chrome off mentions quitting Chrome" "$run_out" "quit Chrome completely"
assert_eq "chrome off dispatches google-chrome-stable" "$(cat "$launch_log")" "direct:google-chrome-stable chrome://inspect/#remote-debugging"

# --- 26. Explicit CHROME_AGENT_BIN override (and known basename detection) ---
new_case
make_default_browser_stub "brave-browser.desktop"
make_browser_stub "google-chrome-stable"
STUB_PROCS=""
STUB_SS_LINES=""
CHROME_AGENT_BIN="$case_stubs/google-chrome-stable" run_target off
assert_eq "CHROME_AGENT_BIN chrome override exits 0" "$run_rc" "0"
assert_contains "CHROME_AGENT_BIN chrome basename selects Chrome URL" "$run_out" "Opened chrome://inspect/#remote-debugging in Chrome"
assert_eq "CHROME_AGENT_BIN dispatches exact bin" "$(cat "$launch_log")" "setsid:$case_stubs/google-chrome-stable chrome://inspect/#remote-debugging"

# --- 27. Explicit CHROME_AGENT_BIN with neutral name keeps auto-detected Brave ---
new_case
make_default_browser_stub "brave-browser.desktop"
make_browser_stub "my-custom-launcher"
STUB_PROCS=""
STUB_SS_LINES=""
CHROME_AGENT_BIN="$case_stubs/my-custom-launcher" run_target on
assert_eq "neutral CHROME_AGENT_BIN exits 0" "$run_rc" "0"
assert_eq "neutral CHROME_AGENT_BIN uses Brave URL" "$(cat "$launch_log")" "setsid:$case_stubs/my-custom-launcher brave://inspect/#remote-debugging"

# --- 28. Missing browser binary on `on` fails cleanly ---
new_case
make_default_browser_stub "brave-browser.desktop"
STUB_PROCS=""
STUB_SS_LINES=""
CHROME_AGENT_BIN="$case_stubs/does-not-exist" run_target on
assert_eq "missing binary exits 1" "$run_rc" "1"
assert_contains "missing binary error on stderr" "$run_err" "Brave binary not found: $case_stubs/does-not-exist"
assert_not_contains "missing binary does not claim Opened" "$run_out" "Opened"

# --- 29. Usage, --help, unknown command, extra args ---
new_case
STUB_PROCS=""
STUB_SS_LINES=""
run_target --help
assert_eq "--help exits 0" "$run_rc" "0"
assert_contains "--help prints usage" "$run_out" "usage: chrome-agent-debug [on|off|status]"
assert_contains "--help documents CHROME_AGENT_BROWSER" "$run_out" "CHROME_AGENT_BROWSER"

run_target bogus
assert_eq "unknown subcommand exits 2" "$run_rc" "2"
assert_contains "unknown subcommand prints usage to stderr" "$run_err" "usage: chrome-agent-debug [on|off|status]"

run_target status extra
assert_eq "extra argument exits 2" "$run_rc" "2"
assert_contains "extra argument prints usage to stderr" "$run_err" "usage: chrome-agent-debug [on|off|status]"

printf '\nchrome-agent-debug-test: %d passed, %d failed\n' "$pass" "$fail"
(( fail == 0 ))
