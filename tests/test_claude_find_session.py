#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""Run claude-find-session against stub hostname, hansard and ssh commands. The
search itself has its tests in hansard's repository."""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
from pathlib import Path

import pytest

BIN = Path(__file__).resolve().parents[1] / "bin"
# hansard prints each of its arguments on a line. ssh runs the command as the
# other machine would, whose name is the first argument.
STUBS = {
    "hostname": 'echo "$MACHINE"\n',
    "hansard": 'printf \'%s\\n\' "$@"\nexit "${STATUS:-0}"\n',
    "ssh": 'MACHINE="$1" CLAUDE_CODE_SESSION_ID= exec "$SHELL_THERE" -c "$2"\n',
}


@pytest.fixture
def stubs(tmp_path: Path) -> Path:
    for name, body in STUBS.items():
        stub = tmp_path / name
        stub.write_text(f"#!/usr/bin/env bash\n{body}")
        stub.chmod(0o755)
    return tmp_path


def find(
    stubs: Path, machine: str, *args: str, **env: str
) -> subprocess.CompletedProcess[str]:
    path = f"{stubs}:{BIN}:{os.environ['PATH']}"
    return subprocess.run(
        [str(BIN / "claude-find-session"), *args],
        # A home without a .zshenv, which would put the real hansard first.
        env={**os.environ, "HOME": str(stubs), "PATH": path, "MACHINE": machine}
        | {"SHELL_THERE": "bash"}
        | env,
        capture_output=True,
        text=True,
        check=False,
    )


def test_on_weddle_hansard_gets_the_arguments_as_they_are(stubs: Path) -> None:
    result = find(stubs, "weddle", "fly", "two words", "--days", "3")
    assert result.stdout.splitlines() == ["find", "fly", "two words", "--days", "3"]


@pytest.mark.parametrize("shell", ["bash", "zsh"])
def test_elsewhere_it_runs_on_weddle(stubs: Path, shell: str) -> None:
    if shutil.which(shell) is None:
        pytest.skip(f"no {shell}")
    terms = ["two words", "it's", '"$HOME"', "a\\b", "*", "café", ""]
    result = find(stubs, "Daysy", *terms, SHELL_THERE=shell)
    assert result.stdout.splitlines() == ["find", "--from", "daysy", *terms]


def test_the_session_that_searches_is_left_out(stubs: Path) -> None:
    result = find(stubs, "daysy", "fly", CLAUDE_CODE_SESSION_ID="abc")
    assert result.stdout.splitlines() == [
        "find",
        *["--from", "daysy", "--skip", "abc", "fly"],
    ]


@pytest.mark.parametrize("machine", ["weddle", "daysy"])
def test_the_exit_status_is_that_of_the_search(stubs: Path, machine: str) -> None:
    assert find(stubs, machine, "fly", STATUS="1").returncode == 1


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, "-n", "auto", "-q"]))
