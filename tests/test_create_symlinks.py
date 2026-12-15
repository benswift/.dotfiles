#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""create_symlinks.sh pruning the links of entries that have left the manifest.

Each test runs the real script from a scratch checkout whose manifest is set
through the private overlay's hook, into a temporary home."""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
from pathlib import Path

import pytest

REPO = Path(__file__).parent.parent


class Checkout:
    def __init__(self, tmp_path: Path) -> None:
        self.root = tmp_path / "dotfiles"
        self.home = tmp_path / "home"
        self.home.mkdir()
        shutil.copytree(REPO / "lib", self.root / "lib")
        shutil.copy(REPO / "create_symlinks.sh", self.root)
        (self.root / "private").mkdir()

    def link(self, *entries: str, dry_run: bool = False) -> str:
        """Run the script with `entries` ("source:target") as the whole manifest."""
        for entry in entries:
            source = self.root / entry.partition(":")[0]
            source.parent.mkdir(parents=True, exist_ok=True)
            source.touch()
        quoted = " ".join(f'"{entry}"' for entry in entries)
        (self.root / "private" / "manifest.sh").write_text(
            f"SYMLINK_MANIFEST=({quoted})\n"
            "SYMLINK_MANIFEST_WITH_BACKUP=()\nJSON_MERGE_MANIFEST=()\n"
        )
        env = {**os.environ, "HOME": str(self.home), "DOTFILES_DIR": str(self.root)}
        env.pop("XDG_STATE_HOME", None)
        run = [str(self.root / "create_symlinks.sh"), *(["--dry-run"] * dry_run)]
        return subprocess.run(
            run, env=env, capture_output=True, text=True, check=True
        ).stdout


@pytest.fixture
def checkout(tmp_path: Path) -> Checkout:
    return Checkout(tmp_path)


def test_a_retired_entry_loses_its_link_and_emptied_directory(
    checkout: Checkout,
) -> None:
    checkout.link("zshrc:~/.zshrc", "tool/conf:~/.config/tool/conf")
    assert (checkout.home / ".config/tool/conf").is_symlink()

    checkout.link("zshrc:~/.zshrc")

    assert not (checkout.home / ".config/tool").exists()
    assert (checkout.home / ".zshrc").is_symlink()


def test_only_the_scripts_own_links_are_pruned(checkout: Checkout) -> None:
    checkout.link("zshrc:~/.zshrc", "gitconfig:~/.gitconfig")
    by_hand = checkout.home / ".by-hand"
    by_hand.symlink_to(checkout.root / "zshrc")
    replaced = checkout.home / ".gitconfig"
    replaced.unlink()
    replaced.write_text("a real file now")

    checkout.link("zshrc:~/.zshrc")

    assert by_hand.is_symlink()
    assert replaced.read_text() == "a real file now"


def test_a_dry_run_removes_nothing(checkout: Checkout) -> None:
    checkout.link("zshrc:~/.zshrc", "gitconfig:~/.gitconfig")

    out = checkout.link("zshrc:~/.zshrc", dry_run=True)

    assert "Would remove stale link" in out
    assert (checkout.home / ".gitconfig").is_symlink()
    checkout.link("zshrc:~/.zshrc")
    assert not (checkout.home / ".gitconfig").exists()


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, "-n", "auto", "-q"]))
