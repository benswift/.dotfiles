#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""Feed bin/claude-git-guard hook payloads and check which it blocks."""

from __future__ import annotations

import json
import shutil
import subprocess
import sys
from pathlib import Path

import pytest

REPO = Path(__file__).resolve().parents[1]
SCRIPT = REPO / "bin" / "claude-git-guard"


def run(command: str) -> subprocess.CompletedProcess[str]:
    payload = json.dumps({"tool_name": "Bash", "tool_input": {"command": command}})
    return subprocess.run(
        [str(SCRIPT)], input=payload, capture_output=True, text=True, check=False
    )


BLOCKED = [
    "git push --force",
    "git push -f origin main",
    "git push -fu origin main",
    "git push origin main --force",
    "git push --force --force-if-includes",
    "git push origin +main",
    "git push --mirror",
    "git -C ~/repo push --force",
    "cd repo && git push --force",
    "git add .",
    "git add -A",
    "git add --all",
    "git add -Av",
    "git add -fA",
    "git add ./",
    'git add "."',
    "git add -u",
    "git add --update",
    "git add *",
    "git add -- .",
    "git commit -a -m x",
    "git commit -am x",
    "git commit --all -m x",
    "git --no-pager add -A",
    "git --git-dir=x add -A",
    "git -C x add -A",
    "git -c a=b add -A",
    "git -C private add .",
    "git add . && git commit -m wip",
    "(git add -A)",
    "{ git add .; }",
    "if x; then git add -A; fi",
    "env git add -A",
    "env FOO=1 git add .",
    "sudo git add .",
    "time git add .",
    "FOO=1 git add .",
    "/usr/bin/git add -A",
    'bash -c "git add -A"',
    "sh -c 'git add .'",
    'zsh -c "cd x && git push -f"',
    "echo $(git add -A)",
    "git stage -A",
    "git stage .",
    "git add ..",
    "git add ../",
    "git add :/",
    "git add -- :/",
    "git add ':(top)'",
    "git add ./*",
    "git add '**'",
    "git commit . -m x",
    "git commit -m x .",
    "git commit -m x -- .",
    "git commit -m x :/",
    "for d in a b; do git -C $d add -A; done",
    "command git add -A",
    "exec git push --force",
    "/usr/bin/env git add -A",
    "env -u FOO git add -A",
    "sudo -u ben git add -A",
    "nice git add -A",
    "nice -n 5 git add -A",
    "timeout 10 git push -f",
    "timeout -k 5 -s KILL 10 git push -f",
    "stdbuf -o L git add -A",
    "nohup setsid git push --force",
]

ALLOWED = [
    "",
    "git push",
    "git push origin main",
    "git push -u origin main",
    "git push --force-with-lease",
    "git push --force-with-lease=main origin main",
    "git push --force-with-lease origin main",
    "git push --force-if-includes",
    "git add file.txt",
    "git add src/",
    "git add -p file",
    "git add -p",
    "git add -- file.md",
    "git add .gitignore",
    "git add ./file",
    "git add ./bin/foo",
    "git add bin/foo tests/test_foo.py",
    'git commit -m "add -A support"',
    'git commit -m "a."',
    "git commit --amend",
    "git commit -m x -- file",
    'git commit -m "git commit -a"',
    "git status && git diff --stat",
    "git log --all",
    "git stash -u",
    "ls -f",
    "rg 'git add -A' .",
    "rg 'git add' .",
    'echo "git push --force"',
    'bash -c "git add file"',
    "env FOO=1 git status",
    "git stage file.txt",
    "git add .github",
    "git add ../sibling/file",
    "git add '*.md'",
    "git add :/README.md",
    "git push origin :old-branch",
    "git commit file.txt -m x",
    "git commit -m .",
    'git commit -m "-a"',
    "git commit -sm x",
    "git commit --fixup HEAD~1",
    "git commit --cleanup strip -m x",
    "timeout 10 git push",
    "nice -n 5 git status",
    "command -v git",
]


@pytest.mark.parametrize("command", BLOCKED)
def test_blocks(command: str) -> None:
    result = run(command)
    assert result.returncode == 2
    assert "claude-git-guard" in result.stderr


@pytest.mark.parametrize("command", ALLOWED)
def test_allows(command: str) -> None:
    result = run(command)
    assert result.returncode == 0, result.stderr


def test_commit_all_has_its_own_message() -> None:
    assert "git commit -a" in run("git commit -am x").stderr


@pytest.mark.parametrize("payload", ["", "not json", "[]", '{"tool_input": 3}'])
def test_blocks_a_payload_it_cannot_read(payload: str) -> None:
    result = subprocess.run(
        [str(SCRIPT)], input=payload, capture_output=True, text=True, check=False
    )
    assert result.returncode == 2
    assert "claude-git-guard" in result.stderr


def test_a_command_of_another_type_is_blocked() -> None:
    payload = json.dumps({"tool_input": {"command": ["git", "add", "-A"]}})
    result = subprocess.run(
        [str(SCRIPT)], input=payload, capture_output=True, text=True, check=False
    )
    assert result.returncode == 2


def test_the_registered_hook_blocks_when_the_guard_cannot_start(
    tmp_path: Path,
) -> None:
    """Without uv the script never runs, and the hook's command still exits 2."""
    settings = json.loads((REPO / "claude" / "settings.json").read_text())
    [command] = [
        hook["command"]
        for entry in settings["hooks"]["PreToolUse"]
        for hook in entry["hooks"]
        if "claude-git-guard" in hook["command"]
    ]
    home = tmp_path / "home"
    home.mkdir()
    (home / ".dotfiles").symlink_to(REPO)
    empty = tmp_path / "bin"
    empty.mkdir()
    sh = shutil.which("sh")
    assert sh
    result = subprocess.run(
        [sh, "-c", command],
        input=json.dumps({"tool_input": {"command": "ls"}}),
        capture_output=True,
        text=True,
        check=False,
        env={"PATH": str(empty), "HOME": str(home)},
    )
    assert result.returncode == 2


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, "-q", "-n", "auto"]))
