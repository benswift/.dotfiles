#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""Every `uv run --script` tool in bin/ is linted and locked.

ruff.toml has to list each one by name, and each needs a committed lock;
a tool missing from either is silently unlinted or unpinned.
"""

import sys
import tomllib
from pathlib import Path

import pytest

REPO = Path(__file__).resolve().parent.parent


def uv_scripts() -> list[str]:
    return sorted(
        f"bin/{p.name}"
        for p in (REPO / "bin").iterdir()
        if p.is_file()
        and not p.name.endswith(".lock")
        and p.read_bytes().startswith(b"#!/usr/bin/env -S uv run")
    )


def test_found_some() -> None:
    assert len(uv_scripts()) > 5


def test_every_uv_script_is_linted() -> None:
    config = tomllib.loads((REPO / "ruff.toml").read_text())
    missing = set(uv_scripts()) - set(config["extend-include"])
    assert not missing, f"add to extend-include in ruff.toml: {sorted(missing)}"


def test_every_uv_script_is_locked() -> None:
    missing = [s for s in uv_scripts() if not (REPO / f"{s}.lock").is_file()]
    assert not missing, f"run `uv lock --script` for: {missing}"


def test_every_uv_script_waits_out_new_releases() -> None:
    """A release must be a week old before a lock takes it, so a compromised
    one has time to be pulled."""
    hasty = [
        s
        for s in uv_scripts()
        if '# exclude-newer = "7 days"' not in (REPO / s).read_text()
    ]
    assert not hasty, f"add [tool.uv] exclude-newer to the metadata of: {hasty}"


def test_every_lock_has_a_uv_script() -> None:
    orphans = [
        f"bin/{p.name}"
        for p in (REPO / "bin").glob("*.lock")
        if f"bin/{p.name.removesuffix('.lock')}" not in uv_scripts()
    ]
    assert not orphans, f"no uv script for: {sorted(orphans)}"


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, "-n", "auto", "-q"]))
