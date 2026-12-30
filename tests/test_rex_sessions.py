#!/usr/bin/env python3
"""Exercise session tools with a stateful Rex CLI stub, without switching sessions."""

import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]

STUB = r'''#!/usr/bin/env python3
import json
import os
from pathlib import Path
import sys

name = Path(sys.argv[0]).name
args = sys.argv[1:]
with open(os.environ["TEST_LOG"], "a") as log:
    log.write(json.dumps([name, *args]) + "\n")
if name == "rex":
    if args[:1] == ["--timeout"]:
        args = args[2:]
    host = None
    if args[:1] == ["-S"]:
        host, args = args[1], args[2:]
    if host == "down":
        sys.exit(3)
    if host and args == ["ls", "--json"]:
        print(json.dumps({"sessions": [{"session_id": "session:remote", "label": "shared"}]}))
        sys.exit()
    if host:
        assert args[:4] == ["-C", "laptop", "do", "session.select"], args
        sys.exit()

    if args[0] == "do" and os.getenv("REX_CLIENT"):
        with open(os.environ["TEST_LOG"], "a") as log:
            log.write(json.dumps(["client", os.environ["REX_CLIENT"]]) + "\n")
    if args[0] == os.getenv("TEST_FAIL"):
        sys.exit(7)
    state = Path(os.environ["TEST_STATE"])
    sessions = json.loads(state.read_text())
    if args == ["ls", "--json"]:
        print(json.dumps({"sessions": sessions}))
    elif args[0] == "new":
        assert args[2] == "--cwd" and args[4] == "--json", args
        session = {"session_id": "session:new", "label": args[1]}
        sessions.append(session)
        state.write_text(json.dumps(sessions))
        print(json.dumps({"session_id": session["session_id"], "initial_windows": []}))
    elif args == ["block", "call", "size"]:
        print(json.dumps({"owner": os.getenv("TEST_OWNER")}))
    elif args[:2] == ["do", "session.select"]:
        assert any("session_id=" + s["session_id"] == args[2] for s in sessions), args
    elif args[0] == "do" and args[2:4] == ["--action", "popup"]:
        pass
    elif args == ["hosts", "--json"]:
        print(json.dumps({"hosts": [{"host": {"label": "down"}}, {"host": {"label": "studio"}}]}))
    elif args == ["client", "ls", "--json"]:
        clients = [
            {"client_id": "client:other", "info": {"kind": "app", "label": "desktop"},
             "principal": {"transport": "tailscale"}},
            {"client_id": "client:unnamed", "principal": {"transport": "unix"}},
            {"client_id": "client:owner", "info": {"kind": "app", "label": "laptop"},
             "principal": {"transport": "tailscale"}},
            {"client_id": "client:cli", "info": {"kind": "cli"}, "principal": {"transport": "unix"}},
        ]
        for client_id in os.getenv("TEST_LOCAL_APPS", "").split():
            clients.append({"client_id": client_id, "info": {"kind": "app", "label": client_id},
                            "principal": {"transport": "unix"}})
        print(json.dumps({"clients": clients}))
    elif args[0] == "kill":
        assert any(s["session_id"] == args[1] for s in sessions), args
        state.write_text(json.dumps([s for s in sessions if s["session_id"] != args[1]]))
    else:
        raise AssertionError(args)
elif name == "is-dark-theme":
    sys.exit(1)
elif name == "fzf":
    rows = sys.stdin.read().splitlines()
    Path(os.environ["TEST_INPUT"]).write_text("\n".join(rows))
    chosen = [row for row in rows if row.split("\t")[0] == os.getenv("TEST_CHOICE")]
    if not chosen:
        sys.exit(130)
    print(chosen[0])
elif name == "tmux":
    if args[0] == "has-session":
        sys.exit(1)
elif name == "herdr":
    if args == ["workspace", "list"]:
        print(json.dumps({"result": {"workspaces": [{"workspace_id": "w1", "label": os.environ["TEST_LABEL"]}]}}))
'''


class RexSessions(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.build = tempfile.TemporaryDirectory(prefix="rex-session-build-")
        cls.addClassCleanup(cls.build.cleanup)
        cls.binary = Path(cls.build.name) / "mux-session-name"
        subprocess.run(
            ["go", "build", "-o", str(cls.binary), "./cmd/mux-session-name"],
            cwd=ROOT, check=True, capture_output=True, text=True,
        )

    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix="rex-session-test-")
        self.addCleanup(self.temp.cleanup)
        self.home = Path(self.temp.name).resolve()
        self.bin = self.home / "bin"
        self.bin.mkdir()
        stub = self.bin / "stub"
        stub.write_text(STUB.replace("#!/usr/bin/env python3", f"#!{sys.executable}", 1))
        stub.chmod(0o755)
        for name in ["rex", "tmux", "herdr", "is-dark-theme", "fzf"]:
            (self.bin / name).symlink_to(stub)
        (self.bin / "mux-session-name").symlink_to(self.binary)
        for name in ["tnew", "rex-do", "mux-backend", "tmux-terminate-session"]:
            (self.bin / name).symlink_to(ROOT / ".bin" / name)
        self.state = self.home / "sessions.json"
        self.state.write_text("[]")
        self.log = self.home / "commands.jsonl"
        self.log.touch()
        self.input = self.home / "fzf-input"
        self.env = dict(os.environ)
        for name in ["TMUX", "HERDR_ENV", "REX_BLOCK", "REX_CLIENT", "REX_POPUP", "REX_SERVER"]:
            self.env.pop(name, None)
        self.env.update(
            PATH=f"{self.bin}:{self.env['PATH']}", SESSION_BACKEND="rex",
            TEST_LOG=str(self.log), TEST_STATE=str(self.state),
            TEST_INPUT=str(self.input),
        )
        self.worktree = self.home / "project-feature.with: spaces"
        self.label = f"{self.home.name}/project-feature-with-spaces"
        self.env["TEST_LABEL"] = self.label
        self.select = ["rex", "do", "session.select", "session_id=session:new"]

    def run_tool(self, tool, *args, success=True):
        command = [str(ROOT / ".bin" / tool), *map(str, args)]
        result = subprocess.run(
            command, cwd=self.home, env=self.env, stdin=subprocess.DEVNULL,
            capture_output=True, text=True, timeout=10,
        )
        if success:
            self.assertEqual(result.returncode, 0, result.stderr)
        else:
            self.assertNotEqual(result.returncode, 0, result.stdout)
        return result

    def commands(self):
        return [json.loads(line) for line in self.log.read_text().splitlines()]

    def seed(self, *sessions):
        self.state.write_text(json.dumps(list(sessions)))

    def assert_popup(self, command):
        self.assertEqual(
            command, [
                "rex", "do", str(Path.home() / ".config/rex/init.lua"), "--action", "popup",
                f"command={ROOT / '.bin/tmux-session-history'}",
            ],
        )

    def choose_in_popup(self, choice):
        self.seed({"session_id": "session:local", "label": "shared"})
        self.env.update(
            REX_BLOCK="block:popup", REX_POPUP="1", REX_CLIENT="client:owner", TEST_CHOICE=choice,
        )
        self.log.write_text("")
        self.run_tool("tmux-session-history")

    def test_picker_lists_every_reachable_host(self):
        self.choose_in_popup("")

        self.assertEqual(self.input.read_text().splitlines(), [
            "shared\tsession:local\t",
            "shared (studio)\tsession:remote\tstudio",
        ])
        self.assertFalse(any("do" in command for command in self.commands()))

    def test_picker_selects_in_the_app_that_opened_the_popup(self):
        self.choose_in_popup("shared")
        self.assertEqual(self.commands()[-2:], [
            ["rex", "do", "session.select", "session_id=session:local"],
            ["client", "client:owner"],
        ])

        self.choose_in_popup("shared (studio)")
        self.assertEqual(self.commands()[-1], [
            "rex", "-S", "studio", "-C", "laptop",
            "do", "session.select", "session_id=session:remote",
        ])

    def test_create_reuse_and_remove(self):
        self.run_tool("tnew", self.worktree)
        self.assertTrue(self.worktree.is_dir())
        self.assertEqual(self.commands(), [
            ["rex", "ls", "--json"],
            ["rex", "new", self.label, "--cwd", str(self.worktree), "--json"],
            ["rex", "client", "ls", "--json"],
            self.select,
        ])

        self.log.write_text("")
        self.run_tool("tnew", self.worktree)
        self.run_tool("worktrunk-session-hook", "pre-start", self.worktree)
        self.assertEqual(self.commands(), [
            ["rex", "ls", "--json"],
            ["rex", "client", "ls", "--json"],
            self.select,
        ] * 2)

        self.worktree.rmdir()
        self.run_tool("worktrunk-session-hook", "post-remove", self.worktree)
        self.run_tool("worktrunk-session-hook", "post-remove", self.worktree)
        self.assertEqual(json.loads(self.state.read_text()), [])
        self.assertEqual(self.commands().count(["rex", "kill", "session:new"]), 1)

    def test_hook_create_and_exact_label_removal(self):
        unrelated = {"session_id": "session:unrelated", "label": self.label + "-other"}
        self.seed(unrelated)
        self.run_tool("worktrunk-session-hook", "pre-start", self.worktree)
        self.assertIn(
            ["rex", "new", self.label, "--cwd", str(self.worktree), "--json"],
            self.commands(),
        )

        self.seed(unrelated,
                  {"session_id": "session:one", "label": self.label},
                  {"session_id": "session:two", "label": self.label})
        self.run_tool("worktrunk-session-hook", "post-remove", self.worktree)
        self.assertEqual(json.loads(self.state.read_text()), [unrelated])

    def test_rex_terminal_detection(self):
        self.env.pop("SESSION_BACKEND")
        self.env["REX_BLOCK"] = "block:current"

        self.run_tool("tnew", self.worktree)
        self.assertEqual(self.commands()[-1], self.select)

        self.run_tool("tmux-session-history")
        self.assert_popup(self.commands()[-1])

    def test_actions_target_the_block_owner(self):
        self.env["REX_BLOCK"] = "block:current"
        self.env["TEST_OWNER"] = "client:owner"
        for tool, args in [
            ("tnew", [self.worktree]),
            ("worktrunk-session-hook", ["pre-start", self.worktree]),
            ("tmux-session-history", []),
        ]:
            with self.subTest(tool=tool):
                self.log.write_text("")
                self.run_tool(tool, *args)
                self.assertEqual(self.commands()[-1], ["client", "client:owner"])

        self.env["REX_CLIENT"] = "client:chosen"
        self.log.write_text("")
        self.run_tool("tmux-session-history")
        self.assert_popup(self.commands()[-2])
        self.assertEqual(self.commands()[-1], ["client", "client:chosen"])
        self.assertNotIn(["rex", "block", "call", "size"], self.commands())

    def test_actions_target_the_local_app_outside_rex(self):
        self.env["TEST_LOCAL_APPS"] = "client:local"
        self.run_tool("tnew", self.worktree)
        self.assertEqual(self.commands()[-2:], [self.select, ["client", "client:local"]])

        for local_apps in ["", "client:local client:beta"]:
            with self.subTest(local_apps=local_apps):
                self.env["TEST_LOCAL_APPS"] = local_apps
                self.log.write_text("")
                self.run_tool("tnew", self.worktree)
                self.assertEqual(self.commands()[-1], self.select)

    def test_nested_backends_keep_precedence(self):
        for marker, value, backend in [("TMUX", "/tmp/tmux", "tmux"), ("HERDR_ENV", "1", "herdr")]:
            with self.subTest(backend=backend):
                self.env["REX_BLOCK"] = "block:outer"
                self.env[marker] = value
                self.log.write_text("")
                self.run_tool("tnew", self.worktree)
                self.assertTrue(self.commands())
                self.assertTrue(all(cmd[0] == backend for cmd in self.commands()))
                self.env.pop(marker)

    def test_server_errors_do_not_create_or_select(self):
        self.env["TEST_FAIL"] = "ls"
        for tool, args in [
            ("tnew", [self.worktree]),
            ("worktrunk-session-hook", ["pre-start", self.worktree]),
            ("worktrunk-session-hook", ["post-remove", self.worktree]),
        ]:
            with self.subTest(tool=tool, args=args):
                self.log.write_text("")
                self.run_tool(tool, *args, success=False)
                self.assertEqual(self.commands(), [["rex", "ls", "--json"]])

    def test_create_failure_does_not_select(self):
        self.env["TEST_FAIL"] = "new"
        for tool, args in [
            ("tnew", [self.worktree]),
            ("worktrunk-session-hook", ["pre-start", self.worktree]),
        ]:
            with self.subTest(tool=tool):
                self.log.write_text("")
                self.run_tool(tool, *args, success=False)
                self.assertFalse(any(cmd[:2] == ["rex", "do"] for cmd in self.commands()))


if __name__ == "__main__":
    unittest.main()
