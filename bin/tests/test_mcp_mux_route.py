"""Unit tests for bin/mcp-mux-route.

Run: python3 -m unittest discover -s bin/tests -p 'test_*.py' -v
"""

import http.server
import json
import os
import stat
import subprocess
import sys
import tempfile
import threading
import tomllib
import unittest

REPO_ROOT = os.path.normpath(
    os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..")
)
ROUTE_BIN = os.path.join(REPO_ROOT, "bin", "mcp-mux-route")

TOKEN = "synthetic-local-token-0123456789abcdef"
ALPHA_URL = "https://alpha.example.com/mcp"
BETA_URL = "https://beta.example.net/v1/mcp"
STATIC_SECRET = "Token synthetic-static-secret-7777"


class StatusServer:
    """Minimal stand-in for mcp-mux's /mcp-mux/status endpoint."""

    def __init__(self, states, token=TOKEN):
        outer = self
        self.requests = 0

        class Handler(http.server.BaseHTTPRequestHandler):
            def do_GET(self):
                outer.requests += 1
                if (
                    self.path != "/mcp-mux/status"
                    or self.headers.get("Authorization") != f"Bearer {token}"
                ):
                    self.send_response(401)
                    self.end_headers()
                    return
                body = json.dumps(
                    {"upstreams": {n: {"state": s} for n, s in states.items()}}
                ).encode()
                self.send_response(200)
                self.send_header("Content-Type", "application/json")
                self.send_header("Content-Length", str(len(body)))
                self.end_headers()
                self.wfile.write(body)

            def log_message(self, *args):
                pass

        self.httpd = http.server.HTTPServer(("127.0.0.1", 0), Handler)
        self.port = self.httpd.server_address[1]
        self.thread = threading.Thread(target=self.httpd.serve_forever, daemon=True)

    def __enter__(self):
        self.thread.start()
        return self

    def __exit__(self, *exc):
        self.httpd.shutdown()
        self.httpd.server_close()


class RouteTestCase(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory(prefix="mcp-mux-route-test-")
        self.root = self._tmp.name
        self.config = os.path.join(self.root, "config.toml")
        self.token_file = os.path.join(self.root, "token")
        with open(self.token_file, "w") as f:
            f.write(TOKEN + "\n")
        os.chmod(self.token_file, 0o600)
        self.write_config(9444)

    def tearDown(self):
        self._tmp.cleanup()

    def write_config(self, port):
        with open(self.config, "w") as f:
            f.write(
                f"port = {port}\n\n"
                f'[upstreams.alpha]\nurl = "{ALPHA_URL}"\n\n'
                f'[upstreams.beta]\nurl = "{BETA_URL}"\n'
            )
        os.chmod(self.config, 0o600)

    def run_route(self, *args, status=False):
        base = ["--config", self.config, "--token-file", self.token_file]
        if not status:
            base.append("--no-status-check")
        r = subprocess.run(
            [sys.executable, ROUTE_BIN, *base, *args],
            check=False,
            capture_output=True,
            text=True,
            timeout=30,
        )
        combined = r.stdout + r.stderr
        self.assertNotIn(TOKEN, combined)
        self.assertNotIn(STATIC_SECRET, combined)
        self.assertNotIn("http://", combined)
        self.assertNotIn("https://", combined)
        return r

    def path(self, name):
        return os.path.join(self.root, name)

    def write_json(self, name, obj, mode=0o600):
        p = self.path(name)
        with open(p, "w") as f:
            json.dump(obj, f, indent=2)
            f.write("\n")
        os.chmod(p, mode)
        return p

    def read_json(self, p):
        with open(p) as f:
            return json.load(f)

    def backups(self, p):
        d, base = os.path.split(p)
        return sorted(f for f in os.listdir(d) if f.startswith(base + ".bak-mcp-mux-"))

    def mode(self, p):
        return stat.S_IMODE(os.stat(p).st_mode)


class TestJsonClients(RouteTestCase):
    def sample(self):
        return {
            "keep": {"top": True},
            "mcpServers": {
                "alpha": {"url": ALPHA_URL + "/", "oauth": {"clientName": "x"}},
                "beta-renamed": {
                    "type": "http",
                    "url": BETA_URL,
                    "headers": {"X-Extra": "1"},
                },
                "static": {
                    "url": "https://alpha.example.com/mcp",
                    "headers": {"authorization": STATIC_SECRET},
                },
                "stdio": {"command": "npx", "args": ["-y", "something"]},
                "other-local": {"url": "http://127.0.0.1:9223/mcp"},
                "unrelated": {"url": "https://unrelated.example.org/mcp"},
            },
            "projects": {
                "/work/project": {
                    "mcpServers": {"alpha": {"type": "http", "url": ALPHA_URL}}
                },
                "/work/empty": {"allowedTools": []},
            },
        }

    def test_routes_by_url_with_0600_backup_and_idempotence(self):
        client = self.write_json("client.json", self.sample(), mode=0o644)
        r = self.run_route("--client", client)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("updated", r.stdout)
        self.assertIn("routed", r.stdout)
        self.assertIn("skipped (sends its own Authorization header)", r.stdout)

        out = self.read_json(client)
        servers = out["mcpServers"]
        self.assertEqual(out["keep"], {"top": True})
        self.assertEqual(
            servers["alpha"],
            {
                "url": "http://127.0.0.1:9444/alpha/mcp",
                "oauth": {"clientName": "x"},
                "headers": {"Authorization": f"Bearer {TOKEN}"},
            },
        )
        self.assertEqual(
            servers["beta-renamed"],
            {
                "type": "http",
                "url": "http://127.0.0.1:9444/beta/mcp",
                "headers": {"X-Extra": "1", "Authorization": f"Bearer {TOKEN}"},
            },
        )
        original = self.sample()["mcpServers"]
        for name in ("static", "stdio", "other-local", "unrelated"):
            self.assertEqual(servers[name], original[name], name)
        self.assertEqual(
            out["projects"]["/work/project"]["mcpServers"]["alpha"]["url"],
            "http://127.0.0.1:9444/alpha/mcp",
        )
        self.assertEqual(list(servers), list(original), "entry order is preserved")

        self.assertEqual(self.mode(client), 0o600)
        backups = self.backups(client)
        self.assertEqual(len(backups), 1)
        self.assertEqual(self.mode(self.path(backups[0])), 0o600)
        with open(self.path(backups[0])) as f:
            self.assertEqual(json.load(f), self.sample())

        r2 = self.run_route("--client", client)
        self.assertEqual(r2.returncode, 0, r2.stderr)
        self.assertTrue(r2.stdout.splitlines()[0].endswith(": unchanged"), r2.stdout)
        self.assertEqual(len(self.backups(client)), 1)

    def test_server_url_key_and_token_rotation(self):
        client = self.write_json(
            "mcp_config.json",
            {"mcpServers": {"alpha": {"serverUrl": ALPHA_URL, "disabled": False}}},
        )
        self.assertEqual(self.run_route("--client", client).returncode, 0)
        self.assertEqual(
            self.read_json(client)["mcpServers"]["alpha"],
            {
                "serverUrl": "http://127.0.0.1:9444/alpha/mcp",
                "disabled": False,
                "headers": {"Authorization": f"Bearer {TOKEN}"},
            },
        )
        with open(self.token_file, "w") as f:
            f.write("rotated-token\n")
        r = self.run_route("--client", client)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("updated    alpha", r.stdout)
        self.assertNotIn("rotated-token", r.stdout + r.stderr)
        self.assertEqual(
            self.read_json(client)["mcpServers"]["alpha"]["headers"],
            {"Authorization": "Bearer rotated-token"},
        )

    def test_port_change_after_revert(self):
        client = self.write_json(
            "client.json", {"mcpServers": {"alpha": {"url": ALPHA_URL}}}
        )
        self.assertEqual(self.run_route("--client", client).returncode, 0)
        # Only the configured port counts as local, so revert before changing it.
        self.assertEqual(self.run_route("--client", client, "--revert").returncode, 0)
        self.write_config(9555)
        self.assertEqual(self.run_route("--client", client).returncode, 0)
        self.assertEqual(
            self.read_json(client)["mcpServers"]["alpha"]["url"],
            "http://127.0.0.1:9555/alpha/mcp",
        )

    def test_revert_restores_upstream_urls(self):
        client = self.write_json("client.json", self.sample())
        self.assertEqual(self.run_route("--client", client).returncode, 0)
        r = self.run_route("--client", client, "--revert")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("reverted", r.stdout)
        out = self.read_json(client)
        servers = out["mcpServers"]
        self.assertEqual(
            servers["alpha"], {"url": ALPHA_URL, "oauth": {"clientName": "x"}}
        )
        self.assertEqual(
            servers["beta-renamed"],
            {"type": "http", "url": BETA_URL, "headers": {"X-Extra": "1"}},
        )
        self.assertEqual(servers["static"], self.sample()["mcpServers"]["static"])
        self.assertEqual(
            out["projects"]["/work/project"]["mcpServers"]["alpha"]["url"], ALPHA_URL
        )

    def test_upstream_filter_and_unknown_upstream(self):
        client = self.write_json("client.json", self.sample())
        r = self.run_route("--client", client, "--upstream", "beta")
        self.assertEqual(r.returncode, 0, r.stderr)
        servers = self.read_json(client)["mcpServers"]
        self.assertEqual(servers["alpha"]["url"], ALPHA_URL + "/")
        self.assertEqual(
            servers["beta-renamed"]["url"], "http://127.0.0.1:9444/beta/mcp"
        )

        r2 = self.run_route("--client", client, "--upstream", "gamma")
        self.assertEqual(r2.returncode, 1)
        self.assertIn("unknown upstream", r2.stderr)

    def test_dry_run_writes_nothing(self):
        client = self.write_json("client.json", self.sample(), mode=0o644)
        with open(client) as f:
            before = f.read()
        r = self.run_route("--client", client, "--dry-run")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("would-update", r.stdout)
        with open(client) as f:
            self.assertEqual(f.read(), before)
        self.assertEqual(self.mode(client), 0o644)
        self.assertEqual(self.backups(client), [])

    def test_symlink_is_preserved(self):
        real = self.write_json(
            "real.json", {"mcpServers": {"alpha": {"url": ALPHA_URL}}}
        )
        link = self.path("link.json")
        os.symlink(real, link)
        self.assertEqual(self.run_route("--client", link).returncode, 0)
        self.assertTrue(os.path.islink(link))
        self.assertEqual(
            self.read_json(real)["mcpServers"]["alpha"]["url"],
            "http://127.0.0.1:9444/alpha/mcp",
        )

    def test_bad_client_fails_without_blocking_others(self):
        bad = self.path("bad.json")
        with open(bad, "w") as f:
            f.write("{not json")
        good = self.write_json(
            "good.json", {"mcpServers": {"alpha": {"url": ALPHA_URL}}}
        )
        r = self.run_route("--client", bad, "--client", good)
        self.assertEqual(r.returncode, 1)
        self.assertIn("not valid JSON", r.stderr)
        with open(bad) as f:
            self.assertEqual(f.read(), "{not json")
        self.assertEqual(
            self.read_json(good)["mcpServers"]["alpha"]["url"],
            "http://127.0.0.1:9444/alpha/mcp",
        )

    def test_unchanged_routed_file_is_tightened_to_0600(self):
        client = self.write_json(
            "client.json", {"mcpServers": {"alpha": {"url": ALPHA_URL}}}
        )
        self.assertEqual(self.run_route("--client", client).returncode, 0)
        os.chmod(client, 0o644)
        r = self.run_route("--client", client)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("permissions tightened", r.stdout)
        self.assertEqual(self.mode(client), 0o600)

    def test_missing_token_file(self):
        os.unlink(self.token_file)
        client = self.write_json(
            "client.json", {"mcpServers": {"alpha": {"url": ALPHA_URL}}}
        )
        r = self.run_route("--client", client)
        self.assertEqual(r.returncode, 1)
        self.assertIn("token file not found", r.stderr)
        self.assertEqual(
            self.read_json(client)["mcpServers"]["alpha"]["url"], ALPHA_URL
        )


class TestStatusCheck(RouteTestCase):
    def test_skips_upstreams_that_need_login(self):
        with StatusServer({"alpha": "ready", "beta": "needs_login"}) as srv:
            self.write_config(srv.port)
            client = self.write_json(
                "client.json",
                {
                    "mcpServers": {
                        "alpha": {"url": ALPHA_URL},
                        "beta": {"url": BETA_URL},
                    }
                },
            )
            r = self.run_route("--client", client, status=True)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(srv.requests, 1)
        self.assertIn("not routing beta: needs_login", r.stderr)
        servers = self.read_json(client)["mcpServers"]
        self.assertEqual(
            servers["alpha"]["url"], f"http://127.0.0.1:{srv.port}/alpha/mcp"
        )
        self.assertEqual(servers["beta"], {"url": BETA_URL})

    def test_refuses_when_mux_is_not_running(self):
        with StatusServer({}) as srv:
            port = srv.port
        self.write_config(port)
        client = self.write_json(
            "client.json", {"mcpServers": {"alpha": {"url": ALPHA_URL}}}
        )
        r = self.run_route("--client", client, status=True)
        self.assertEqual(r.returncode, 1)
        self.assertIn("not answering", r.stderr)
        self.assertEqual(
            self.read_json(client)["mcpServers"]["alpha"]["url"], ALPHA_URL
        )


CODEX_TOML = f"""model = "example"

# keep this comment
[mcp_servers.alpha]
url = "{ALPHA_URL}"

[mcp_servers.alpha.tools.search]
approval_mode = "approve"

[mcp_servers.beta]
url = "{BETA_URL}"
http_headers = {{ "X-Extra" = "1" }}
startup_timeout_sec = 30.0

[mcp_servers.static]
url = "{ALPHA_URL}"
bearer_token_env_var = "STATIC_TOKEN"

[mcp_servers.stdio]
command = "npx"
args = [
  "-y",
  "something",
]

[projects."/work/project"]
trust_level = "trusted"
"""


class TestCodexToml(RouteTestCase):
    def write_toml(self, text=CODEX_TOML):
        p = self.path("config.toml.client.toml")
        with open(p, "w") as f:
            f.write(text)
        os.chmod(p, 0o600)
        return p

    def test_routes_and_reverts_only_the_edited_lines(self):
        client = self.write_toml()
        r = self.run_route("--client", client)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("skipped (sends its own Authorization header)", r.stdout)
        with open(client) as f:
            text = f.read()
        data = tomllib.loads(text)
        original = tomllib.loads(CODEX_TOML)
        servers = data["mcp_servers"]
        self.assertEqual(servers["alpha"]["url"], "http://127.0.0.1:9444/alpha/mcp")
        self.assertEqual(
            servers["alpha"]["http_headers"], {"Authorization": f"Bearer {TOKEN}"}
        )
        self.assertEqual(
            servers["alpha"]["tools"], original["mcp_servers"]["alpha"]["tools"]
        )
        self.assertEqual(
            servers["beta"]["http_headers"],
            {"X-Extra": "1", "Authorization": f"Bearer {TOKEN}"},
        )
        self.assertEqual(servers["beta"]["startup_timeout_sec"], 30.0)
        self.assertEqual(servers["static"], original["mcp_servers"]["static"])
        self.assertEqual(servers["stdio"], original["mcp_servers"]["stdio"])
        self.assertEqual(data["projects"], original["projects"])
        self.assertIn("# keep this comment\n", text)
        self.assertEqual(len(text.splitlines()), len(CODEX_TOML.splitlines()) + 1)
        self.assertEqual(self.mode(client), 0o600)
        self.assertEqual(len(self.backups(client)), 1)

        r2 = self.run_route("--client", client)
        self.assertEqual(r2.returncode, 0, r2.stderr)
        self.assertTrue(r2.stdout.splitlines()[0].endswith(": unchanged"), r2.stdout)

        r3 = self.run_route("--client", client, "--revert")
        self.assertEqual(r3.returncode, 0, r3.stderr)
        with open(client) as f:
            self.assertEqual(f.read(), CODEX_TOML)

    def test_refuses_header_subtable(self):
        text = CODEX_TOML.replace(
            f'[mcp_servers.alpha]\nurl = "{ALPHA_URL}"\n',
            f'[mcp_servers.alpha]\nurl = "{ALPHA_URL}"\n\n[mcp_servers.alpha.http_headers]\nX-Other = "2"\n',
        )
        client = self.write_toml(text)
        r = self.run_route("--client", client, "--upstream", "alpha")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("skipped (url or http_headers not inline in its table)", r.stdout)
        with open(client) as f:
            self.assertEqual(f.read(), text)


class TestRouteStdio(RouteTestCase):
    def write_local_config(self, port=9444):
        with open(self.config, "w") as f:
            f.write(
                f"port = {port}\n\n"
                f'[upstreams.alpha]\nurl = "{ALPHA_URL}"\n\n'
                '[upstreams.localmem]\nurl = "http://127.0.0.1:8766/mcp"\n'
                'auth = "headers"\n'
                'headers = { "X-API-Key" = "synthetic" }\n\n'
                '[upstreams.chat]\nurl = "http://127.0.0.1:9445/mcp"\n'
                'auth = "headers"\n'
                'headers = { Authorization = "Bearer synthetic" }\n\n'
                '[upstreams.docs]\nurl = "https://docs.example.com/mcp"\n'
                'auth = "none"\n'
            )
        os.chmod(self.config, 0o600)

    def test_stdio_ignored_by_default_even_when_name_matches(self):
        self.write_local_config()
        client = self.write_json(
            "mcp.json",
            {
                "mcpServers": {
                    "localmem": {"command": "/usr/local/bin/localmem-stdio"},
                    "chat": {
                        "type": "stdio",
                        "command": "npx",
                        "args": ["-y", "chat-mcp@1.0.0"],
                        "env": {"CHAT_TOKEN": STATIC_SECRET},
                    },
                }
            },
        )
        r = self.run_route("--client", client)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertTrue(r.stdout.splitlines()[0].endswith(": unchanged"), r.stdout)
        servers = self.read_json(client)["mcpServers"]
        self.assertEqual(
            servers["localmem"]["command"], "/usr/local/bin/localmem-stdio"
        )
        self.assertEqual(servers["chat"]["env"]["CHAT_TOKEN"], STATIC_SECRET)

    def test_route_stdio_json_styles_and_secret_removal(self):
        self.write_local_config()
        pi_client = self.write_json(
            "mcp.json",
            {
                "mcpServers": {
                    "alpha": {
                        "url": "http://127.0.0.1:9444/alpha/mcp",
                        "headers": {"Authorization": f"Bearer {TOKEN}"},
                    },
                    "localmem": {"command": "/usr/local/bin/localmem-stdio"},
                    "chat": {
                        "type": "stdio",
                        "command": "npx",
                        "args": ["-y", "chat-mcp@1.0.0", "--transport", "stdio"],
                        "env": {"CHAT_TOKEN": STATIC_SECRET},
                        "cwd": "/tmp",
                    },
                    "keep-stdio": {"command": "npx", "args": ["-y", "other"]},
                }
            },
            mode=0o644,
        )
        agy_client = self.write_json(
            "mcp_config.json",
            {
                "mcpServers": {
                    "alpha": {
                        "serverUrl": "http://127.0.0.1:9444/alpha/mcp",
                        "headers": {"Authorization": f"Bearer {TOKEN}"},
                        "disabled": False,
                    },
                    "chat": {
                        "command": "npx",
                        "args": ["-y", "chat-mcp@1.0.0"],
                        "env": {"CHAT_TOKEN": STATIC_SECRET},
                        "disabled": False,
                        "disabledTools": ["chat_delete"],
                    },
                }
            },
        )
        claude_client = self.write_json(
            ".claude.json",
            {
                "mcpServers": {
                    "alpha": {
                        "type": "http",
                        "url": "http://127.0.0.1:9444/alpha/mcp",
                        "headers": {"Authorization": f"Bearer {TOKEN}"},
                    },
                    "localmem": {
                        "type": "stdio",
                        "command": "/usr/local/bin/localmem-stdio",
                        "args": [],
                        "env": {},
                    },
                }
            },
        )

        r = self.run_route(
            "--route-stdio",
            "--upstream",
            "localmem",
            "--upstream",
            "chat",
            "--client",
            pi_client,
            "--client",
            agy_client,
            "--client",
            claude_client,
        )
        self.assertEqual(r.returncode, 0, r.stderr)

        pi_servers = self.read_json(pi_client)["mcpServers"]
        self.assertEqual(
            pi_servers["localmem"],
            {
                "url": "http://127.0.0.1:9444/localmem/mcp",
                "headers": {"Authorization": f"Bearer {TOKEN}"},
            },
        )
        self.assertEqual(
            pi_servers["chat"],
            {
                "url": "http://127.0.0.1:9444/chat/mcp",
                "headers": {"Authorization": f"Bearer {TOKEN}"},
            },
        )
        self.assertEqual(
            pi_servers["keep-stdio"], {"command": "npx", "args": ["-y", "other"]}
        )
        self.assertEqual(self.mode(pi_client), 0o600)
        self.assertEqual(len(self.backups(pi_client)), 1)

        agy_servers = self.read_json(agy_client)["mcpServers"]
        self.assertEqual(
            agy_servers["chat"],
            {
                "serverUrl": "http://127.0.0.1:9444/chat/mcp",
                "headers": {"Authorization": f"Bearer {TOKEN}"},
                "disabled": False,
                "disabledTools": ["chat_delete"],
            },
        )

        claude_servers = self.read_json(claude_client)["mcpServers"]
        self.assertEqual(
            claude_servers["localmem"],
            {
                "type": "http",
                "url": "http://127.0.0.1:9444/localmem/mcp",
                "headers": {"Authorization": f"Bearer {TOKEN}"},
            },
        )

        # Idempotent on re-run.
        r2 = self.run_route(
            "--route-stdio",
            "--upstream",
            "localmem",
            "--upstream",
            "chat",
            "--client",
            pi_client,
            "--client",
            agy_client,
            "--client",
            claude_client,
        )
        self.assertEqual(r2.returncode, 0, r2.stderr)
        for line in r2.stdout.splitlines():
            if line.endswith(": unchanged") or not line.startswith("  "):
                self.assertTrue(line.endswith(": unchanged"), r2.stdout)

    def test_route_stdio_respects_status_check(self):
        with StatusServer({"localmem": "static", "chat": "needs_login"}) as srv:
            self.write_local_config(srv.port)
            client = self.write_json(
                "mcp.json",
                {
                    "mcpServers": {
                        "localmem": {"command": "/usr/local/bin/localmem-stdio"},
                        "chat": {"command": "npx", "args": ["-y", "chat-mcp"]},
                    }
                },
            )
            r = self.run_route("--route-stdio", "--client", client, status=True)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("not routing chat: needs_login", r.stderr)
        servers = self.read_json(client)["mcpServers"]
        self.assertEqual(
            servers["localmem"]["url"], f"http://127.0.0.1:{srv.port}/localmem/mcp"
        )
        self.assertEqual(
            servers["chat"], {"command": "npx", "args": ["-y", "chat-mcp"]}
        )

    def test_route_stdio_codex_toml_preserves_settings_and_strips_env_subtable(self):
        self.write_local_config()
        text = f"""model = "example"

# keep this comment
[mcp_servers.docs]
url = "https://docs.example.com/mcp"

[mcp_servers.localmem]
command = "/usr/local/bin/localmem-stdio"
disabled_tools = ["localmem_delete", "localmem_cleanup"]

[mcp_servers.chat]
command = "npx"
args = [
  "-y",
  "chat-mcp@1.0.0",
  "--transport",
  "stdio",
]
env_vars = ["EXTRA_VAR"]
startup_timeout_sec = 30.0

[mcp_servers.chat.env]
CHAT_TOKEN = "{STATIC_SECRET}"

[mcp_servers.keep_stdio]
command = "uvx"
args = ["other-mcp"]
"""
        client = self.path("codex.toml")
        with open(client, "w") as f:
            f.write(text)
        os.chmod(client, 0o600)

        r = self.run_route("--route-stdio", "--client", client)
        self.assertEqual(r.returncode, 0, r.stderr)
        with open(client) as f:
            after = f.read()
        self.assertNotIn(STATIC_SECRET, after)
        self.assertIn("# keep this comment\n", after)
        data = tomllib.loads(after)
        servers = data["mcp_servers"]
        self.assertEqual(
            servers["docs"],
            {
                "url": "http://127.0.0.1:9444/docs/mcp",
                "http_headers": {"Authorization": f"Bearer {TOKEN}"},
            },
        )
        self.assertEqual(
            servers["localmem"],
            {
                "url": "http://127.0.0.1:9444/localmem/mcp",
                "http_headers": {"Authorization": f"Bearer {TOKEN}"},
                "disabled_tools": ["localmem_delete", "localmem_cleanup"],
            },
        )
        self.assertEqual(
            servers["chat"],
            {
                "url": "http://127.0.0.1:9444/chat/mcp",
                "http_headers": {"Authorization": f"Bearer {TOKEN}"},
                "startup_timeout_sec": 30.0,
            },
        )
        self.assertEqual(
            servers["keep_stdio"], {"command": "uvx", "args": ["other-mcp"]}
        )

        # Idempotent on second run.
        r2 = self.run_route("--route-stdio", "--client", client)
        self.assertEqual(r2.returncode, 0, r2.stderr)
        self.assertTrue(r2.stdout.splitlines()[0].endswith(": unchanged"), r2.stdout)

    def test_revert_ignores_unmigrated_stdio(self):
        self.write_local_config()
        client = self.write_json(
            "mcp.json",
            {
                "mcpServers": {
                    "localmem": {"command": "/usr/local/bin/localmem-stdio"},
                }
            },
        )
        r = self.run_route("--route-stdio", "--revert", "--client", client)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertTrue(r.stdout.splitlines()[0].endswith(": unchanged"), r.stdout)
        self.assertEqual(
            self.read_json(client)["mcpServers"]["localmem"],
            {"command": "/usr/local/bin/localmem-stdio"},
        )


if __name__ == "__main__":
    unittest.main()
