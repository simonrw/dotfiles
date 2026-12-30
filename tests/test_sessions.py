"""Check which session the tools act on, using a private tmux server."""

import os
import subprocess
from pathlib import Path

import pytest

BIN = Path(__file__).resolve().parents[1] / ".bin"
MARKERS = ["TMUX", "TMUX_PANE", "HERDR_ENV", "REX_BLOCK", "REX_CLIENT", "SESSION_BACKEND"]


@pytest.fixture(scope="session")
def session_name_binary(tmp_path_factory):
    directory = tmp_path_factory.mktemp("bin")
    subprocess.run(
        ["go", "build", "-o", directory, "./cmd/mux-session-name"],
        cwd=BIN.parent,
        check=True,
    )
    return directory


@pytest.fixture
def run(session_name_binary, tmp_path_factory):
    # the default temporary directory is too long for a socket path
    socket_directory = tmp_path_factory.mktemp("s")
    env = {name: value for name, value in os.environ.items() if name not in MARKERS}
    env.update(
        PATH=f"{session_name_binary}:{BIN}:{env['PATH']}",
        SESSION_BACKEND="tmux",
        TMUX_TMPDIR=str(socket_directory),
        SHELL="/bin/sh",
    )

    def run(*command, **extra_env):
        result = subprocess.run(
            command,
            env=env | extra_env,
            stdin=subprocess.DEVNULL,
            capture_output=True,
            text=True,
            timeout=20,
        )
        assert result.returncode == 0, result.stderr
        return result.stdout.splitlines()

    run("tmux", "-f", "/dev/null", "new-session", "-d", "-s", "unrelated")
    yield run
    run("tmux", "kill-server")


def sessions(run):
    return set(run("tmux", "ls", "-F", "#S"))


@pytest.mark.parametrize(
    "env, expected",
    [
        ({}, "herdr"),
        ({"SESSION_BACKEND": "rex"}, "rex"),
        ({"SESSION_BACKEND": "rex", "TMUX": "socket"}, "tmux"),
        ({"SESSION_BACKEND": "tmux", "REX_BLOCK": "block"}, "rex"),
        ({"SESSION_BACKEND": "rex", "HERDR_ENV": "1"}, "herdr"),
        ({"TMUX": "socket", "REX_BLOCK": "block"}, "tmux"),
    ],
)
def test_running_multiplexer_beats_default(env, expected):
    base = {name: value for name, value in os.environ.items() if name not in MARKERS}

    output = subprocess.check_output([BIN / "mux-backend"], env=base | env, text=True)

    assert output.strip() == expected


def test_unknown_default_is_rejected():
    env = {"PATH": os.environ["PATH"], "SESSION_BACKEND": "screen"}

    result = subprocess.run([BIN / "mux-backend"], env=env, capture_output=True, text=True)

    assert result.returncode != 0
    assert "screen" in result.stderr


def test_tnew_does_not_reuse_a_session_with_a_longer_name(run, tmp_path):
    label = f"{tmp_path.name}/app"

    run("tnew", str(tmp_path / "app-feature"))
    run("tnew", str(tmp_path / "app"))
    run("tnew", str(tmp_path / "app"))

    assert sessions(run) == {"unrelated", label, f"{label}-feature"}


def test_removing_a_worktree_keeps_sessions_with_longer_names(run, tmp_path):
    worktree = str(tmp_path / "app")
    label = f"{tmp_path.name}/app"
    run("worktrunk-session-hook", "pre-start", f"{worktree}-feature")

    run("worktrunk-session-hook", "post-remove", worktree)
    assert sessions(run) == {"unrelated", f"{label}-feature"}

    run("worktrunk-session-hook", "post-remove", f"{worktree}-feature")
    assert sessions(run) == {"unrelated"}


def test_tnew_types_a_command_into_a_new_tab(run, tmp_path):
    output = tmp_path / "output"
    script = f'printf "%s\\n" "$PWD" "$1" > {output}; tmux wait-for -S done'

    run("tnew", str(tmp_path / "app"), "--", "sh", "-c", script, "_", "two words")
    run("tmux", "wait-for", "done")

    assert output.read_text().splitlines() == [str(tmp_path / "app"), "two words"]
    windows = run("tmux", "list-windows", "-t", f"={tmp_path.name}/app")
    assert len(windows) == 2


def test_nvimreview_opens_a_pr_in_the_session_of_its_checkout(run, tmp_path):
    checkout = tmp_path / "owner/repo"
    log = tmp_path / "log"
    for name, body in [
        ("listprojects", f"echo {tmp_path}/other/thing; echo {checkout}"),
        ("tnew", f'printf "%s\\n" "$@" > {log}'),
    ]:
        script = tmp_path / name
        script.write_text(f"#!/bin/sh\n{body}\n")
        script.chmod(0o755)

    url = "https://github.com/owner/repo/pull/12"
    run(str(BIN / "nvimreview"), url, PATH=f"{tmp_path}:{os.environ['PATH']}")

    assert log.read_text().splitlines() == [str(checkout), "--", "nvimreview", "12"]
