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

import os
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


LANGUAGES = toml(LANGUAGES_TOML).get("language", [])
LANGUAGE_NAMES = [entry["name"] for entry in LANGUAGES]
GRAMMAR_NAMES = [entry["name"] for entry in toml(LANGUAGES_TOML).get("grammar", [])]
DICTIONARIES = toml(CONFIG_TOML)["editor"]["spelling"]["languages"]
# Where typos joins the servers that the release has for a language
JOINED = {
    entry["name"]: servers
    for entry in LANGUAGES
    if "typos" in (servers := entry.get("language-servers", []))
    # These have servers of Ben's own choice
    and entry["name"] not in {"python", "elixir", "heex", "cinch", "extempore"}
}
# The queries for a grammar that this repo builds
QUERIES = [
    path
    for path in sorted((ROOT / "mitos" / "runtime" / "queries").glob("*/*.scm"))
    if path.parent.name in GRAMMAR_NAMES
]

# A forward, as mail-compose opens it in the editor. `{form}` is its format.
FORWARD = """\
From: Ben <ben@example.com>
To: Ann <ann@example.com>, bob@example.com
Subject: Fwd: Rooms
Format: {form}

Hi Ann,

- this is the *list*

---------- Forwarded message ----------
From: Bob <bob@example.com>

- not *this* one

--\x20
Bob

--\x20
Ben
"""


def health(*args: str, config: Path | None = None) -> str:
    """`ms --health` output with the colour escapes stripped."""
    env = os.environ | ({"MITOS_CONFIG_DIR": str(config)} if config else {})
    result = subprocess.run(
        ["ms", "--health", *args], capture_output=True, text=True, check=False, env=env
    )
    assert result.returncode == 0, f"ms --health {' '.join(args)}:\n{result.stderr}"
    return ANSI.sub("", result.stdout + result.stderr)


def reported(report: str, what: str) -> list[str]:
    """What the report says of each item called `what`, less its ✓ or ·."""
    return re.findall(rf"^  \S {re.escape(what)}  +(.*)$", report, re.MULTILINE)


def runtime_dirs() -> list[Path]:
    found = [Path(path) for path in reported(health(), "search path")]
    assert found, "ms --health reports no runtime directories"
    return found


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
    config = Path.home() / ".config" / "mitos" / "config.toml"
    assert reported(report, "config") == [str(config)], (
        f"mitos is not reading ~/.config/mitos --- run 'dotfiles link':\n{report}"
    )


def test_query_overrides_are_searched_first() -> None:
    config_runtime = Path.home() / ".config" / "mitos" / "runtime"
    assert runtime_dirs()[0] == config_runtime, (
        f"{config_runtime} must come first, or this repo's query overrides lose"
        f" to the release's. Order is {runtime_dirs()}."
    )


def test_configured_theme_exists() -> None:
    theme = toml(CONFIG_TOML).get("theme")
    assert theme, "mitos/config.toml names no theme"
    # its own themes, then the release's; and one may inherit from another
    places = [CONFIG_TOML.parent, *runtime_dirs()]
    while theme:
        found = [d / "themes" / f"{theme}.toml" for d in places]
        files = [path for path in found if path.is_file()]
        assert files, f"theme {theme!r} is gone from this mitos release"
        theme = toml(files[0]).get("inherits")


@pytest.mark.parametrize("name", GRAMMAR_NAMES)
def test_custom_grammar_is_built(name: str) -> None:
    found = [
        d for d in runtime_dirs() if (d / "grammars" / f"{name}.{DYLIB}").is_file()
    ]
    assert found, f"no {name}.{DYLIB} in any runtime directory --- run mitos-grammars"


def captures(query: Path, source: Path) -> list[tuple[str, int, int]]:
    """What a query captures in a file, with the first line of each and the one
    after its last."""
    name = query.parent.name
    library = next(
        file
        for d in runtime_dirs()
        if (file := d / "grammars" / f"{name}.{DYLIB}").is_file()
    )
    command = ["tree-sitter", "query", "--captures", "--lib-path", str(library)]
    result = subprocess.run(
        [*command, "--lang-name", name, str(query), str(source)],
        capture_output=True,
        text=True,
        check=False,
    )
    assert result.returncode == 0, f"{query} doesn't fit its grammar:\n{result.stderr}"
    found = re.findall(
        r"capture: +\d+ - (\S+), start: \((\d+), \d+\), end: \((\d+), \d+\)",
        result.stdout,
    )
    return [(name, int(start), int(end)) for name, start, end in found]


@pytest.mark.parametrize(
    "query", QUERIES, ids=lambda path: f"{path.parent.name}/{path.stem}"
)
def test_query_fits_its_grammar(query: Path, tmp_path: Path) -> None:
    """`ms --health` finds a query without checking it against the grammar."""
    source = tmp_path / "empty"
    source.touch()
    captures(query, source)


@pytest.mark.parametrize(
    ("form", "query", "capture"),
    [
        ("markdown", "injections", "injection.content"),
        ("plain", "spellcheck", "spell"),
    ],
)
def test_mail_keeps_to_what_its_author_wrote(
    form: str, query: str, capture: str, tmp_path: Path
) -> None:
    """Above the forwarded message, which folds down to the author's signature."""
    source = tmp_path / "forward.eml"
    source.write_text(FORWARD.format(form=form))
    lines = FORWARD.splitlines()
    first, below = (
        lines.index("Hi Ann,"),
        lines.index("-" * 10 + " Forwarded message " + "-" * 10),
    )
    queries = ROOT / "mitos" / "runtime" / "queries" / "mail"
    own = [c for c in captures(queries / f"{query}.scm", source) if c[0] == capture]
    assert (capture, first, below) in own
    assert all(end <= below for _, _, end in own)
    assert captures(queries / "folds.scm", source) == [("fold", below, len(lines) - 2)]


@pytest.mark.parametrize("name", DICTIONARIES)
def test_dictionary_exists(name: str) -> None:
    places = [d / "dictionaries" / name for d in runtime_dirs()]
    found = [
        d
        for d in places
        if all((d / f"{name}.{ext}").is_file() for ext in ("aff", "dic"))
    ]
    assert found, f"no {name}.aff and {name}.dic in any runtime directory"


@pytest.mark.parametrize("name", JOINED)
def test_typos_joins_the_servers_of_the_release(name: str, tmp_path: Path) -> None:
    """The list in languages.toml replaces the release's, which may change."""
    release = health(name, config=tmp_path).partition("LSP capabilities")[0]
    servers = re.findall(r"^  [✓✘] (\S+)", release, re.MULTILINE)
    ours = [
        server
        for entry in JOINED[name]
        for server in (entry["alternatives"] if isinstance(entry, dict) else [entry])
    ]
    assert ours == [*servers, "typos"]


def test_typos_is_installed() -> None:
    assert shutil.which("typos-lsp"), "typos-lsp is not on PATH --- run mise install"


@pytest.mark.parametrize("name", LANGUAGE_NAMES)
def test_language_parses_and_highlights(name: str) -> None:
    report = health(name)
    assert "✓ parser " in report, f"no parser for {name}:\n{report}"
    assert "✓ Highlight " in report, f"no highlights for {name}:\n{report}"


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, *(sys.argv[1:] or ["-q", "-n", "auto"])]))
