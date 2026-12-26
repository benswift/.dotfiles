#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""Run bin/sync-agent-config in a HOME of its own, against a `claude` that
records each call instead of making it."""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
from dataclasses import dataclass
from pathlib import Path

import pytest

SCRIPT = Path(__file__).resolve().parents[1] / "bin" / "sync-agent-config"
# uv itself, since mise's shim for it resolves nothing in a test's HOME.
UV = os.environ.get("UV") or shutil.which("uv")


def uv_says(*args: str) -> str:
    done = subprocess.run([str(UV), *args], capture_output=True, text=True, check=True)
    return done.stdout.strip()


SETTINGS = {
    "extraKnownMarketplaces": {
        "ben": {"source": {"source": "github", "repo": "ben/personal"}},
        "pinned": {"source": {"source": "github", "repo": "a/b", "ref": "v1"}},
        "git": {"source": {"source": "git", "url": "https://x/y.git", "ref": "v2"}},
    },
    "enabledPlugins": {"ben@ben": True, "off@ben": False, "tool@pinned": True},
}
INSTALLED = [
    {"id": "ben@ben", "scope": "user"},
    {"id": "off@ben", "scope": "project"},
    {"id": "theirs@builtin", "scope": "user"},
]
# Records its arguments, lists INSTALLED, and fails any call that names a
# word in the `failing` file beside it.
CLAUDE = """#!/bin/sh
here="$(dirname "$0")"
echo "$*" >>"$here/calls"
for word in $(cat "$here/failing" 2>/dev/null); do
    case " $* " in *" $word "*) echo "details"; echo "$word is broken" >&2; exit 1 ;; esac
done
[ "$*" != "plugin list --json" ] || cat "$here/installed.json"
"""


@dataclass
class Machine:
    home: Path
    stubs: Path
    env: dict[str, str]

    @property
    def skills(self) -> Path:
        return self.home / ".claude" / "plugins" / "marketplaces" / "ben" / "skills"

    @property
    def agent_skills(self) -> Path:
        return self.home / ".agents" / "skills"

    def skill(self, name: str) -> Path:
        (self.skills / name).mkdir(parents=True)
        return self.skills / name

    def fail(self, *words: str) -> None:
        (self.stubs / "failing").write_text(" ".join(words))

    def run(self, *args: str) -> str:
        """The script's output; it never fails for a step that did."""
        done = subprocess.run(
            [str(SCRIPT), *args],
            capture_output=True,
            text=True,
            env=self.env,
            check=True,
        )
        return done.stdout

    def calls(self) -> list[str]:
        path = self.stubs / "calls"
        return path.read_text().splitlines() if path.exists() else []


@pytest.fixture
def machine(tmp_path: Path) -> Machine:
    home, stubs, dotfiles = tmp_path / "home", tmp_path / "stubs", tmp_path / "dot"
    for directory in (home, stubs, dotfiles / "claude"):
        directory.mkdir(parents=True)
    (dotfiles / "claude" / "settings.json").write_text(json.dumps(SETTINGS))
    (stubs / "installed.json").write_text(json.dumps(INSTALLED))
    (stubs / "claude").write_text(CLAUDE)
    (stubs / "claude").chmod(0o755)
    (stubs / "uv").symlink_to(str(UV))
    # The stubs and the system's tools only, so the real claude is never run;
    # uv keeps its real cache and Pythons, so the script starts at once.
    env = {
        **os.environ,
        "HOME": str(home),
        "DOTFILES_DIR": str(dotfiles),
        "PATH": f"{stubs}{os.pathsep}/usr/bin{os.pathsep}/bin",
        "UV_CACHE_DIR": uv_says("cache", "dir"),
        "UV_PYTHON_INSTALL_DIR": uv_says("python", "dir"),
    }
    return Machine(home, stubs, env)


def test_adds_each_marketplace_and_installs_the_enabled_plugins(
    machine: Machine,
) -> None:
    machine.run()
    assert machine.calls() == [
        "plugin marketplace add ben/personal",
        "plugin marketplace add a/b@v1",
        "plugin marketplace add https://x/y.git#v2",
        "plugin install --scope user ben@ben",
        "plugin install --scope user tool@pinned",
    ]


def test_update_pulls_marketplaces_and_updates_all_but_the_builtin_plugins(
    machine: Machine,
) -> None:
    machine.run("--update-claude")
    assert sorted(machine.calls()[5:]) == [
        "plugin list --json",
        "plugin marketplace update",
        "plugin update --scope project off@ben",
        "plugin update --scope user ben@ben",
    ]


def test_a_failed_step_warns_with_its_last_line_and_the_rest_go_on(
    machine: Machine,
) -> None:
    machine.skill("vault")
    machine.fail("ben/personal", "off@ben")
    out = machine.run("--update-claude")
    assert (
        "[warn] couldn't add Claude marketplace ben/personal: ben/personal is broken"
        in out
    )
    assert "[warn] couldn't update Claude plugin off@ben: off@ben is broken" in out
    assert out.count("[warn]") == 2
    assert "plugin update --scope user ben@ben" in machine.calls()
    assert (machine.agent_skills / "vault").is_symlink()


def test_warns_when_the_plugins_cannot_be_listed(machine: Machine) -> None:
    machine.fail("list")
    assert "couldn't list installed Claude plugins" in machine.run("--update-claude")


def test_without_claude_the_skills_are_still_linked(machine: Machine) -> None:
    (machine.stubs / "claude").unlink()
    machine.skill("vault")
    out = machine.run()
    assert "claude not installed" in out
    assert (machine.agent_skills / "vault").resolve() == machine.skills / "vault"


def test_links_each_skill_and_leaves_what_it_did_not_make(machine: Machine) -> None:
    for name in ("vault", "mail", "desk", "theirs", ".git"):
        machine.skill(name)
    (machine.skills / "README.md").write_text("not a skill")
    agent = machine.agent_skills
    agent.mkdir(parents=True)
    elsewhere = machine.home / "elsewhere"
    elsewhere.mkdir()
    (agent / "mail").mkdir()  # installed by hand
    (agent / "theirs").symlink_to(elsewhere)  # someone else's link
    (agent / "desk").symlink_to(machine.skills / "vault")  # ours, and wrong
    (agent / "gone").symlink_to(machine.skills / "gone")  # ours, and stale
    (agent / "dangling").symlink_to(machine.home / "nowhere")  # stale, not ours

    out = machine.run()

    assert (agent / "vault").resolve() == machine.skills / "vault"
    assert (agent / "desk").resolve() == machine.skills / "desk"
    assert (agent / "mail").is_dir() and not (agent / "mail").is_symlink()
    assert (agent / "theirs").resolve() == elsewhere
    assert not (agent / "gone").is_symlink()
    assert (agent / "dangling").is_symlink()
    assert sorted(p.name for p in agent.iterdir()) == [
        "dangling",
        "desk",
        "mail",
        "theirs",
        "vault",
    ]
    assert f"{agent / 'mail'} already exists and is not a symlink" in out
    assert f"{agent / 'theirs'} links outside the ben marketplace" in out
    assert out.count("[warn]") == 2


def test_running_twice_changes_nothing(machine: Machine) -> None:
    machine.skill("vault")
    machine.run()
    machine.run()
    assert [p.name for p in machine.agent_skills.iterdir()] == ["vault"]


def test_points_agy_at_the_shared_skills(machine: Machine) -> None:
    machine.skill("vault")
    machine.run()
    agy = machine.home / ".gemini" / "config" / "skills"
    assert agy.is_symlink()
    assert (agy / "vault").resolve() == machine.skills / "vault"
    machine.run()
    assert agy.resolve() == machine.agent_skills


def test_leaves_a_real_agy_skills_directory_alone(machine: Machine) -> None:
    agy = machine.home / ".gemini" / "config" / "skills"
    agy.mkdir(parents=True)
    out = machine.run()
    assert agy.is_dir() and not agy.is_symlink()
    assert "is a real directory" in out


def test_warns_when_the_marketplace_has_not_been_cloned(machine: Machine) -> None:
    out = machine.run()
    assert "ben marketplace skills missing" in out
    assert not machine.agent_skills.exists()


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, "-q", "-n", "auto"]))
