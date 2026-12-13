#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""Run daysy-browser against stub ssh, scp, curl and agent-browser commands."""

from __future__ import annotations

import os
import subprocess
import sys
from pathlib import Path

import pytest

SCRIPT = Path(__file__).resolve().parents[1] / "bin" / "daysy-browser"

# Every stub logs its arguments, one call per line.
LOG = 'echo "$(basename "$0") $*" >>"$LOG"\n'
# Skips the options daysy-browser adds, leaving the command it ran.
AGENT_BROWSER = (
    LOG
    + """
while [[ "$1" == --* ]]; do [[ "$1" == --pin-tab ]] && shift || shift 2; done
if [[ -n "${TAB_GONE:-}" && ( "$1" == open || "$*" == "tab close" ) ]]; then
    echo "tab_gone: bound tab is gone" >&2
    exit 1
fi
echo "ran $*"
"""
)


@pytest.fixture
def stubs(tmp_path: Path) -> Path:
    stub_dir = tmp_path / "bin"
    stub_dir.mkdir()
    for name, body in {
        "hostname": "echo weddle\n",
        "curl": '[[ -z "${DOWN:-}" ]]\n',
        "ssh": LOG + '[[ -z "${DOWN:-}" ]]\n',
        "scp": LOG,
        "agent-browser": AGENT_BROWSER,
    }.items():
        stub = stub_dir / name
        stub.write_text(f"#!/usr/bin/env bash\n{body}")
        stub.chmod(0o755)
    return stub_dir


def run(stubs: Path, *args: str, **env: str) -> tuple[subprocess.CompletedProcess, str]:
    log = stubs.parent / "log"
    log.touch()
    result = subprocess.run(
        [str(SCRIPT), *args],
        env={
            **os.environ,
            "PATH": f"{stubs}:{os.environ['PATH']}",
            "LOG": str(log),
            **env,
        },
        capture_output=True,
        text=True,
        check=False,
    )
    return result, log.read_text()


def test_other_commands_go_to_the_named_session(stubs: Path) -> None:
    result, log = run(stubs, "concur", "click", "@e1")
    assert result.stdout == "ran click @e1\n"
    assert "--session concur --cdp" in log


def test_unreachable_daysy_fails_without_a_local_browser(stubs: Path) -> None:
    result, log = run(stubs, "concur", "open", "https://example.com", DOWN="1")
    assert result.returncode == 1
    assert "asleep or offline" in result.stderr
    assert "agent-browser" not in log


def test_open_replaces_a_tab_that_has_gone(stubs: Path) -> None:
    result, _ = run(stubs, "concur", "open", "https://example.com", TAB_GONE="1")
    assert result.returncode == 0
    assert result.stdout == "ran tab new https://example.com\n"


@pytest.mark.parametrize("env", [{}, {"TAB_GONE": "1"}])
def test_close_disconnects_whether_or_not_the_tab_is_open(
    stubs: Path, env: dict[str, str]
) -> None:
    result, log = run(stubs, "concur", "close", **env)
    assert result.returncode == 0
    assert result.stdout == "ran close\n"
    assert "tab close" in log


def test_upload_attaches_the_copies_sent_to_daysy(stubs: Path, tmp_path: Path) -> None:
    receipt = tmp_path / "my receipt.pdf"
    receipt.write_text("receipt")
    result, log = run(stubs, "concur", "upload", "#file", str(receipt))
    assert result.returncode == 0, result.stderr
    sent = next(line for line in log.splitlines() if line.startswith("scp"))
    staging = sent.split()[-2]
    assert result.stdout == f"ran upload #file {staging}/my receipt.pdf\n"
    assert not Path(staging).exists()


@pytest.mark.parametrize("args", [[], ["concur"], ["--session", "concur"]])
def test_missing_session_or_command_prints_usage(stubs: Path, args: list[str]) -> None:
    result, log = run(stubs, *args)
    assert result.returncode == 1
    assert "Usage: daysy-browser <session> <command>" in result.stdout
    assert log == ""


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, "-n", "auto", "-q"]))
