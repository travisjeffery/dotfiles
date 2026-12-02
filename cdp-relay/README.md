# chrome-cdp-relay

A minimal, loopback-only Rust Chrome DevTools Protocol (CDP) multiplexer daemon.
It maintains **one** upstream WebSocket connection to Brave or Chrome's remote
debugging endpoint and multiplexes it safely across multiple concurrent clients
(`chrome-devtools-mcp`, Playwright, custom scripts) so the browser only prompts
once to allow remote debugging.

## Features

- **Single upstream connection** with automatic discovery:
  1. Explicit `--chrome <http://...|ws://...>` URL if provided.
  2. `DevToolsActivePort` under `$XDG_CONFIG_HOME` / `~/.config` in order:
     - `BraveSoftware/Brave-Browser/DevToolsActivePort`
     - `google-chrome/DevToolsActivePort`
     - `chromium/DevToolsActivePort`
     - `microsoft-edge/DevToolsActivePort`
     (stale closed ports are skipped automatically).
  3. Fallback to `http://127.0.0.1:9222/json/version`.
  Exits non-zero cleanly when the upstream browser connection drops so systemd
  can restart it.
- **Strict loopback security:**
  - Binds exclusively to `127.0.0.1:<port>` (default `9333`).
  - Rejects non-loopback or mismatched `Host` headers (`HTTP 421`) to defend
    against DNS rebinding.
  - Rejects any HTTP or WebSocket request carrying a browser `Origin` header
    (`HTTP 403`) to prevent cross-site WebSocket hijacking / CSRF.
  - Generates a 256-bit cryptographically random bearer token (`getrandom`) on
    every run (unless `--no-token` is explicitly passed), written atomically
    with `0600` file permissions inside a `0700` directory at
    `$XDG_RUNTIME_DIR/chrome-cdp-relay/state.json` (falling back to
    `~/.cache/chrome-cdp-relay/state.json`).
  - Accepts the token via `?token=`, `Authorization: Bearer <token>`, or
    `x-cdp-relay-token: <token>` using constant-time verification.
- **Full CDP multiplexing & client isolation:**
  - Remaps JSON-RPC `id`s per client so colliding client request IDs never
    interfere.
  - Tracks attached `sessionId`s (including nested child sessions and
    multiplexed browser-level `Target.setAutoAttach` / `Target.setDiscoverTargets`)
    and enforces strict per-client ownership on commands and events.
  - Tracks browser contexts created via `Target.createBrowserContext` and
    detaches/disposes only that client's sessions and contexts on disconnect.
  - Blocks `Browser.close` from clients (returns `{}` without forwarding) so
    closing a client never quits the browser.
  - Synthesizes `GET /json/version`, `GET /json/list` (from upstream
    `Target.getTargets`), and `GET /cdp-relay/status`, plus supports both
    `/devtools/browser/<id>` and `/devtools/page/<targetId>` WebSocket paths.
- **Optional focus & URL guards:**
  - `--no-focus`: forces `background: true` on `Target.createTarget` unless
    `newWindow: true`, and answers `Target.activateTarget` and
    `Page.bringToFront` with `{}` without foregrounding the browser.
  - `--emulate-focus`: sends `Emulation.setFocusEmulationEnabled({ enabled: true })`
    on attached page sessions (pairs cleanly with `--no-focus`).
  - `--exclude-url <regex>` / `--include-url <regex>` (repeatable): filters
    targets out of `Target.getTargets`, `/json/list`, `Target.target*` events,
    `Target.attachToTarget`, auto-attach, and `/devtools/page/<targetId>`.

## Build & Install

Requires a Rust stable toolchain (edition 2021, `rustc` 1.85+).

```sh
cd cdp-relay
cargo build --release
install -Dm755 target/release/chrome-cdp-relay ~/.local/bin/chrome-cdp-relay
```

If your shell's default `cargo` points at an older toolchain, prefix with
`rustup run stable`:

```sh
rustup run stable cargo build --release --manifest-path cdp-relay/Cargo.toml
install -Dm755 cdp-relay/target/release/chrome-cdp-relay ~/.local/bin/chrome-cdp-relay
```

## CLI Flags

```text
chrome-cdp-relay [OPTIONS]

  --chrome <URL>         Upstream http:// or ws:// debugger URL
  --port <PORT>          Loopback TCP port on 127.0.0.1 (default: 9333)
  --state-file <PATH>    Custom path for state.json
  --no-token             Disable bearer token auth (not recommended)
  --no-focus             Keep tabs in background and suppress focus-stealing calls
  --emulate-focus        Enable Emulation.setFocusEmulationEnabled on attached pages
  --exclude-url <REGEX>  Exclude targets matching REGEX (repeatable)
  --include-url <REGEX>  Only expose targets matching REGEX (repeatable)
  -v, --verbose          Verbose stderr logging
  -h, --help             Print help
  -V, --version          Print version
```

### Example

```sh
chrome-cdp-relay \
  --port 9333 \
  --no-focus \
  --emulate-focus \
  --exclude-url 'https://(bank|mail)\.example\.com'
```

## `state.json` & Endpoints

While running, the relay writes `state.json` atomically (`0700` dir / `0600` file):

```json
{
  "pid": 12345,
  "host": "127.0.0.1",
  "port": 9333,
  "http_url": "http://127.0.0.1:9333",
  "ws_url": "ws://127.0.0.1:9333/devtools/browser/<relay-id>",
  "token": "<64-hex-chars>",
  "token_required": true,
  "upstream_ws_url": "ws://127.0.0.1:9222/devtools/browser/<browser-id>",
  "started_at": "2026-12-02T18:30:00Z"
}
```

HTTP endpoints (all enforce loopback `Host`, reject `Origin`, and require the
bearer token unless `--no-token` is set):

- `GET /json/version` — browser version metadata and `webSocketDebuggerUrl`
- `GET /json/list` (alias `GET /json`) — URL-filtered target list
- `GET /cdp-relay/status` — JSON health and active client/session/context counts

## MCP Wrapper (`bin/chrome-cdp-relay-mcp`)

`bin/chrome-cdp-relay-mcp` reads `state.json`, verifies liveness via
`GET /cdp-relay/status` (passing the bearer token over stdin to `curl -K -` so
it never appears in process arguments), and `exec`s:

```sh
npx -y chrome-devtools-mcp@1.10.1 \
  --wsEndpoint "<ws_url>?token=<token>" \
  --no-usage-statistics \
  --no-performance-crux \
  --redactNetworkHeaders
```

When the relay is not running (or `state.json` is absent/stale), it falls back
cleanly to:

```sh
npx -y chrome-devtools-mcp@1.10.1 \
  --autoConnect \
  --userDataDir "$HOME/.config/BraveSoftware/Brave-Browser" \
  --no-usage-statistics \
  --no-performance-crux \
  --redactNetworkHeaders
```

Environment overrides for `bin/chrome-cdp-relay-mcp`:

- `CHROME_CDP_RELAY_STATE_FILE` — explicit `state.json` path
- `CHROME_CDP_RELAY_FALLBACK_USER_DATA_DIR` — fallback browser profile directory
- `CHROME_CDP_RELAY_MCP_PACKAGE` — npm package spec (default `chrome-devtools-mcp@1.10.1`)
- `CHROME_CDP_RELAY_NPX` — path to `npx` binary (default `npx`)

## Systemd User Service

`.config/systemd/user/chrome-cdp-relay.service` runs `~/.local/bin/chrome-cdp-relay`
within the user's graphical session and restarts automatically when the browser
opens or restarts:

```sh
systemctl --user daemon-reload
systemctl --user enable --now chrome-cdp-relay.service
systemctl --user status chrome-cdp-relay.service
```

To customize flags without editing the unit file, create
`~/.config/chrome-cdp-relay.env`:

```sh
CHROME_CDP_RELAY_ARGS="--no-focus --emulate-focus"
```

## Testing

```sh
# Rust unit and mock-upstream integration tests
cd cdp-relay
cargo test
cargo clippy --all-targets -- -D warnings
cargo fmt --check

# MCP wrapper shell tests & static analysis
bash -n ../bin/chrome-cdp-relay-mcp ../bin/tests/chrome-cdp-relay-mcp-test.sh
shellcheck ../bin/chrome-cdp-relay-mcp ../bin/tests/chrome-cdp-relay-mcp-test.sh
../bin/tests/chrome-cdp-relay-mcp-test.sh
```
