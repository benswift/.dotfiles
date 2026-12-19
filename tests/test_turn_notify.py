#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""Run bin/turn-notify against a fake notify-pushover and check what it sends."""

from __future__ import annotations

import json
import os
import subprocess
import sys
import time
from pathlib import Path

import pytest

SCRIPT = Path(__file__).resolve().parents[1] / "bin" / "turn-notify"

FAKE_NOTIFY = """#!/bin/sh
{
    printf '%s\\n' "$*"
    cat
    printf -- '---\\n'
} >>"$FAKE_LOG"
exit "${FAKE_EXIT:-0}"
"""


class Env:
    def __init__(self, root: Path) -> None:
        self.tmp = root / "tmp"
        self.tmp.mkdir()
        self.log = root / "notify.log"
        bindir = root / "bin"
        bindir.mkdir()
        fake = bindir / "notify-pushover"
        fake.write_text(FAKE_NOTIFY)
        fake.chmod(0o755)
        self.env = {
            "PATH": f"{bindir}:{os.environ['PATH']}",
            "HOME": str(root),
            "TMPDIR": str(self.tmp),
            "FAKE_LOG": str(self.log),
        }

    def run(
        self, agent: str, cmd: str, payload: dict[str, str], **extra: str
    ) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(SCRIPT), agent, cmd],
            input=json.dumps(payload),
            capture_output=True,
            text=True,
            check=False,
            env={**self.env, **extra},
        )

    def sent(self) -> str:
        return self.log.read_text() if self.log.exists() else ""


@pytest.fixture
def env(tmp_path: Path) -> Env:
    return Env(tmp_path)


def backdate(env: Env, name: str, seconds: int) -> None:
    (env.tmp / name).write_text(str(int(time.time()) - seconds))


def test_short_turn_sends_nothing(env: Env) -> None:
    payload = {"session_id": "s1", "cwd": "/work/proj"}
    assert env.run("claude", "start", payload).returncode == 0
    result = env.run("claude", "stop", payload)
    assert result.returncode == 0
    assert env.sent() == ""
    assert not (env.tmp / "claude-turn-s1").exists()


def test_long_claude_turn_sends_title(env: Env, tmp_path: Path) -> None:
    transcript = tmp_path / "t.jsonl"
    transcript.write_text(
        json.dumps({"type": "ai-title", "aiTitle": "Old title"})
        + "\n"
        + json.dumps({"type": "user"})
        + "\n"
        + json.dumps({"type": "ai-title", "aiTitle": "Fix the widget"})
        + "\n"
    )
    payload = {
        "session_id": "s1",
        "cwd": "/work/proj",
        "transcript_path": str(transcript),
    }
    backdate(env, "claude-turn-s1", 400)
    result = env.run("claude", "stop", payload)
    assert result.returncode == 0
    sent = env.sent()
    assert sent.count("---") == 1
    assert "Claude done:" in sent
    assert ":proj" in sent
    assert "Turn finished in 6m 4" in sent
    assert "Fix the widget" in sent
    assert "Old title" not in sent


def test_threshold_override(env: Env) -> None:
    payload = {"session_id": "s1", "cwd": "/work/proj"}
    backdate(env, "claude-turn-s1", 20)
    env.run("claude", "stop", payload, CLAUDE_NOTIFY_THRESHOLD="10")
    assert env.sent().count("---") == 1


def test_codex_stamps_by_turn_id(env: Env) -> None:
    payload = {"session_id": "s1", "turn_id": "t9", "cwd": "/work/codex-proj"}
    env.run("codex", "start", payload)
    assert (env.tmp / "codex-turn-t9").exists()
    backdate(env, "codex-turn-t9", 400)
    result = env.run("codex", "stop", payload)
    assert result.returncode == 0
    sent = env.sent()
    assert sent.count("---") == 1
    assert "Codex done:" in sent
    assert ":codex-proj" in sent


def test_codex_falls_back_to_session_id(env: Env) -> None:
    payload = {"session_id": "s2", "cwd": "/work/p"}
    env.run("codex", "start", payload)
    assert (env.tmp / "codex-turn-s2").exists()


def test_missing_stamp_is_harmless(env: Env) -> None:
    result = env.run("claude", "stop", {"session_id": "none", "cwd": "/x"})
    assert result.returncode == 0
    assert env.sent() == ""


def test_payload_without_session_is_harmless(env: Env) -> None:
    result = env.run("codex", "stop", {})
    assert result.returncode == 0
    assert env.sent() == ""


def test_notify_failure_reports_on_stderr_and_exits_zero(env: Env) -> None:
    payload = {"session_id": "s1", "cwd": "/work/proj"}
    backdate(env, "claude-turn-s1", 400)
    result = env.run("claude", "stop", payload, FAKE_EXIT="1")
    assert result.returncode == 0
    assert "notify-pushover failed" in result.stderr


@pytest.mark.parametrize(
    "args", [[], ["claude"], ["gemini", "start"], ["claude", "go"]]
)
def test_bad_usage(args: list[str]) -> None:
    result = subprocess.run(
        [str(SCRIPT), *args], input="{}", capture_output=True, text=True, check=False
    )
    assert result.returncode == 1
    assert "Usage" in result.stderr


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, "-q", "-n", "auto"]))
