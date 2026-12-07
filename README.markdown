Hey, these are [@travisjeffery's](http://twitter.com/travisjeffery) dotfiles.

I use Emacs and Arch Linux.

I've published this in the hopes that someone finds them useful.

Installation with [GNU Stow](https://www.gnu.org/software/stow/):

``` sh
git clone https://github.com/travisjeffery/dotfiles
cd dotfiles
mise trust .config/mise/config.toml
stow -v -t ~ .
mise install
```

## MCP servers through mcp-mux

Remote OAuth MCP servers and shared local Streamable HTTP MCP servers go through [mcp-mux](https://github.com/travisjeffery/mcp-mux), one local daemon on `http://127.0.0.1:9444/<name>/mcp`. Agents (pi, Codex, Claude Code, Muse, Antigravity) then stop racing each other on OAuth refresh-token rotation and stop spawning duplicate per-session stdio subprocesses.

``` sh
cargo install --git https://github.com/travisjeffery/mcp-mux     # ~/.cargo/bin/mcp-mux
install -m 0600 ~/.config/mcp-mux/config.example.toml ~/.config/mcp-mux/config.toml
$EDITOR ~/.config/mcp-mux/config.toml                             # one [upstreams.<name>] per server
systemctl --user daemon-reload
systemctl --user enable --now mcp-mux.service
mcp-mux login <name>                                               # once per OAuth server, in the browser
mcp-mux status
mcp-mux-route --dry-run
mcp-mux-route                                                      # URL-matched clients -> http://127.0.0.1:9444/<name>/mcp
mcp-mux-route --route-stdio --upstream memory --upstream slack     # migrate named stdio entries too
```

Optional shared local Streamable HTTP services are also provided as hardened user units (`slack-mcp-server.service` on `127.0.0.1:9445` using mode `0600` `~/.config/slack-mcp-server/slack.env` + `api-key`, and `playwright-mcp.service` on `127.0.0.1:9446` with `--shared-browser-context`) so one daemon and cache serve every agent behind `mcp-mux`.

`mcp-mux-route` rewrites client entries whose URL matches a configured upstream in `~/.pi/agent/mcp.json`, `~/.gemini/config/mcp_config.json`, `~/.config/muse/settings.json`, `~/.claude.json` and `~/.codex/config.toml`. Pass `--route-stdio` (typically with `--upstream <name>`) to also migrate named stdio entries to `mcp-mux`, stripping `command`/`args`/`env`/`cwd` so raw credentials leave client configs. Each routed entry gets the local URL and the local bearer token (`mcp-mux token`) as a static `Authorization` header. It skips upstreams that still need a login, leaves unmatched stdio servers and servers with their own token alone, writes `0600` files after a `0600` backup, and never prints tokens or URLs. Run it again after adding an upstream, and restart running clients to pick up the change. `mcp-mux-route --revert` points routed entries back at the upstream URLs.

The real `config.toml` and `slack.env` stay out of git; only the examples are tracked.

## Agent browser access

Agents get two browsers:

- **Playwright, separate profile.** `@playwright/mcp` with `--user-data-dir ~/.local/share/muse/playwright-profile`. Sign in once with `npx --yes --package @playwright/cli@0.1.22 playwright-cli open --browser chrome --persistent --profile ~/.local/share/muse/playwright-profile --headed <url>`, then `playwright-cli close` before an agent uses it (Chrome locks the profile).
- **Your real Brave or Chrome, opt-in.** `chrome-devtools-mcp --autoConnect` attaches to your everyday Brave or Chrome profile, but only while you have remote debugging turned on. `chrome-agent-debug` (installed under `bin/` via Stow) works for both browsers—it auto-detects Brave vs Chrome (falling back to Chrome) and honors `CHROME_AGENT_BROWSER=brave|chrome`, `CHROME_AGENT_BIN`, and `CHROME_AGENT_PROFILE`:

  ``` sh
  chrome-agent-debug on       # opens brave://inspect/#remote-debugging (or chrome://...); enable it there
  chrome-agent-debug status   # shows whether it is on and that it listens on localhost only
  chrome-agent-debug off      # disable it there, or quit the browser completely
  ```

  Chromium 136+ (Brave and Chrome) ignores `--remote-debugging-port` on the default profile, so there is no launcher flag. The browser's own toggle binds to 127.0.0.1 and asks you to Allow each new connection.

  **Risk while it is on:** any local process can drive the browser through the port, and the agent can act on every site you are signed in to. Deny connection prompts you did not start, and turn it off when you are done.

MCP entries (for example `~/.config/muse/settings.json`, `mcpServers`; use absolute paths):

``` json
"playwright": {"command": "npx", "args": ["-y", "@playwright/mcp@0.0.83", "--browser", "chrome",
  "--user-data-dir", "/home/<you>/.local/share/muse/playwright-profile",
  "--output-dir", "/home/<you>/.cache/muse/playwright-output"]},
"chrome-devtools": {"command": "npx", "args": ["-y", "chrome-devtools-mcp@1.10.1", "--autoConnect",
  "--userDataDir", "/home/<you>/.config/BraveSoftware/Brave-Browser",
  "--no-usage-statistics", "--no-performance-crux", "--redactNetworkHeaders"]}
```

The Brave `chrome-devtools` entry points `--userDataDir` at `~/.config/BraveSoftware/Brave-Browser` (expanded to an absolute path). For Google Chrome instead of Brave, replace `"--userDataDir", "/home/<you>/.config/BraveSoftware/Brave-Browser"` with `"--channel", "stable"`:

``` json
"chrome-devtools": {"command": "npx", "args": ["-y", "chrome-devtools-mcp@1.10.1", "--autoConnect",
  "--channel", "stable", "--no-usage-statistics", "--no-performance-crux", "--redactNetworkHeaders"]}
```
