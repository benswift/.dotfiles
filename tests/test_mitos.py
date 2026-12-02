#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""Integration-test the mise-installed mitos against this repo's editor config.

Run after bumping mitos in mise/config.toml or running bin/mitos-grammars.
Mitos renames settings between releases without keeping the old names, so the
likeliest break is mitos/config.toml going stale; after that, a custom grammar
that was never built or a query directory that stopped being searched.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tomllib
from pathlib import Path

import pytest

ROOT = Path(__file__).parent.parent
LANGUAGES_TOML = ROOT / "mitos" / "languages.toml"
CONFIG_TOML = ROOT / "mitos" / "config.toml"
MISE_CONFIG = ROOT / "mise" / "config.toml"

DYLIB = "dylib" if sys.platform == "darwin" else "so"
ANSI = re.compile(r"\x1b\[[0-9;?]*[a-zA-Z]")


def toml(path: Path) -> dict:
    with path.open("rb") as handle:
        return tomllib.load(handle)


LANGUAGE_NAMES = [entry["name"] for entry in toml(LANGUAGES_TOML).get("language", [])]
GRAMMAR_NAMES = [entry["name"] for entry in toml(LANGUAGES_TOML).get("grammar", [])]


def health(*args: str) -> str:
    """`ms --health` output with the colour escapes stripped."""
    result = subprocess.run(
        ["ms", "--health", *args], capture_output=True, text=True, check=False
    )
    assert result.returncode == 0, f"ms --health {' '.join(args)}:\n{result.stderr}"
    return ANSI.sub("", result.stdout + result.stderr)


def runtime_dirs() -> list[Path]:
    for line in health().splitlines():
        if line.startswith("Runtime directories:"):
            return [Path(part) for part in line.split(":", 1)[1].strip().split(";")]
    raise AssertionError("ms --health reports no runtime directories")


def test_ms_is_the_pinned_release() -> None:
    assert shutil.which("ms"), "ms is not on PATH --- run mise install"
    pinned = toml(MISE_CONFIG)["tools"]["github:mitos-editor/mitos"]
    version = subprocess.run(
        ["ms", "--version"], capture_output=True, text=True, check=True
    ).stdout
    assert version.split()[1] == pinned, f"ms is {version.strip()!r}, pin is {pinned}"


def test_config_loads_cleanly() -> None:
    report = health()
    assert "malformed" not in report, f"mitos rejected mitos/config.toml:\n{report}"
    assert f"Config file: {Path.home() / '.config' / 'mitos' / 'config.toml'}" in (
        report
    ), f"mitos is not reading ~/.config/mitos --- run create_symlinks.sh:\n{report}"


def test_query_overrides_are_searched_first() -> None:
    config_runtime = Path.home() / ".config" / "mitos" / "runtime"
    assert runtime_dirs()[0] == config_runtime, (
        f"{config_runtime} must come first, or this repo's query overrides lose"
        f" to the release's. Order is {runtime_dirs()}."
    )


def test_configured_theme_exists() -> None:
    theme = toml(CONFIG_TOML).get("theme")
    assert theme, "mitos/config.toml names no theme"
    assert any((d / "themes" / f"{theme}.toml").is_file() for d in runtime_dirs()), (
        f"theme {theme!r} is gone from this mitos release"
    )


@pytest.mark.parametrize("name", GRAMMAR_NAMES)
def test_custom_grammar_is_built(name: str) -> None:
    found = [
        d for d in runtime_dirs() if (d / "grammars" / f"{name}.{DYLIB}").is_file()
    ]
    assert found, f"no {name}.{DYLIB} in any runtime directory --- run mitos-grammars"


@pytest.mark.parametrize("name", LANGUAGE_NAMES)
def test_language_parses_and_highlights(name: str) -> None:
    report = health(name)
    assert "Tree-sitter parser: ✓" in report, f"no parser for {name}:\n{report}"
    assert "Highlight queries: ✓" in report, f"no highlights for {name}:\n{report}"


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, *(sys.argv[1:] or ["-q", "-n", "auto"])]))
