#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist", "vault-mirror"]
#
# [tool.uv.sources]
# vault-mirror = { path = "../lib/vault-mirror", editable = true }
# ///
"""lib/vault-mirror: what the mirrors' own suites leave unchecked.

Each bin/*-sync suite runs its mirror end to end, which covers fetching from a
cache and writing a tree. These are the rules no fixture there happens to
reach.
"""

import sys
from pathlib import Path
from urllib.parse import quote

import pytest
from vault_mirror import record_text, slugify, unique, unwrap_safelink, write_tree


def test_a_digit_string_is_quoted_for_yaml_1_2_readers() -> None:
    text = record_text({"identifier": "000159", "title": "Travel"}, "Body.\n")

    assert text == "---\nidentifier: '000159'\ntitle: Travel\n---\n\nBody.\n"


def test_frontmatter_keeps_its_order_and_long_values_on_one_line() -> None:
    text = record_text({"title": "word " * 60, "kind": "policy"}, "")

    assert [line.split(":")[0] for line in text.splitlines()[1:3]] == ["title", "kind"]


def test_a_slug_is_cut_at_a_word_boundary() -> None:
    title = "Procedure: Research & Development " + "very " * 20 + "long"

    assert slugify("Travel & Expenses (Staff)") == "travel-and-expenses-staff"
    assert slugify(title, 40) == "procedure-research-and-development-very"
    assert len(slugify(title)) > 40


def test_a_safelink_is_unwrapped_however_often_it_was_wrapped() -> None:
    wrap = "https://aus01.safelinks.protection.outlook.com/?url={}&data=x"
    inner = "https://policies.example.edu/doc?id=1"
    once = wrap.format(quote(inner, safe=""))
    twice = wrap.format(quote(once, safe=""))

    assert unwrap_safelink(inner) == inner
    assert unwrap_safelink(once) == inner
    assert unwrap_safelink(twice) == inner


def test_unique_keeps_first_seen_order_and_drops_empties() -> None:
    assert unique(["b", "", "a", "b"]) == ["b", "a"]


def test_a_tree_ends_up_holding_exactly_the_files_given(tmp_path: Path) -> None:
    (tmp_path / "policies/old").mkdir(parents=True)
    (tmp_path / "policies/old/gone.md").write_text("stale")
    (tmp_path / "policies/kept.md").write_text("same")
    (tmp_path / "notes").mkdir()
    (tmp_path / "notes/mine.md").write_text("not the mirror's")
    before = (tmp_path / "policies/kept.md").stat().st_mtime_ns

    counts = write_tree(
        tmp_path,
        {"policies/kept.md": b"same", "policies/new.md": b"new"},
        ["policies", "forms"],
    )

    assert counts == (1, 1)
    assert sorted(p.name for p in (tmp_path / "policies").iterdir()) == [
        "kept.md",
        "new.md",
    ]
    assert (tmp_path / "policies/kept.md").stat().st_mtime_ns == before
    assert (tmp_path / "notes/mine.md").exists()


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, "-n", "auto", "-q"]))
