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

import httpx2
import pytest
from vault_mirror import (
    Fetcher,
    find_title,
    join_lines,
    read_frontmatter,
    record_text,
    slugify,
    unique,
    unwrap_safelink,
    write_tree,
)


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


def test_a_title_finds_its_record_or_the_successor_under_a_later_year() -> None:
    titles = {"privacy act 1988": "a", "rules 2020": "b", "rules 2023": "c"}
    one_later = {"fees rules 2024": "d"}

    assert find_title(titles, "The Privacy Act 1988 (Cth)") == "a"
    assert find_title(titles, "Rules 2023") == "c"
    assert find_title(titles, "Rules 2019") is None  # two later records
    assert find_title(one_later, "Fees Rules 2021") == "d"
    assert find_title(one_later, "Other Rules 2021") is None


def test_frontmatter_is_read_back_as_written(tmp_path: Path) -> None:
    record = tmp_path / "a.md"
    record.write_text(
        record_text({"identifier": "000159", "title": "Travel"}, "Body\n")
    )
    plain = tmp_path / "b.md"
    plain.write_text("No frontmatter here\n")

    assert read_frontmatter(record) == {"identifier": "000159", "title": "Travel"}
    assert read_frontmatter(plain) == {}


def test_lines_lose_trailing_space_and_runs_of_blank_lines() -> None:
    assert join_lines(["\n", "a  ", "", "", "", "b", ""]) == "a\n\nb"


# Fetching ----------------------------------------------------------------------


def fetcher(
    handler: httpx2.MockTransport, cache: Path | None = None
) -> tuple[Fetcher, list[float]]:
    pauses: list[float] = []
    fetch = Fetcher(
        "test",
        cache,
        0,
        backoff=(1, 2),
        sleep=pauses.append,
        transport=handler,
    )
    return fetch, pauses


def serve(
    *responses: httpx2.Response | Exception,
) -> tuple[httpx2.MockTransport, list[str]]:
    queue = list(responses)
    seen: list[str] = []

    def handle(request: httpx2.Request) -> httpx2.Response:
        seen.append(str(request.url))
        reply = queue.pop(0)
        if isinstance(reply, Exception):
            raise reply
        return reply

    return httpx2.MockTransport(handle), seen


def test_a_503_is_repeated_after_a_pause_until_it_succeeds() -> None:
    transport, seen = serve(
        httpx2.Response(503), httpx2.Response(429), httpx2.Response(200, content=b"ok")
    )
    fetch, pauses = fetcher(transport)

    assert fetch.get("https://example.edu/a", "a") == b"ok"
    assert len(seen) == 3
    assert [p for p in pauses if p] == [1, 2]


def test_a_dropped_connection_is_repeated() -> None:
    transport, _ = serve(
        httpx2.ReadTimeout("slow"), httpx2.Response(200, content=b"ok")
    )
    fetch, _ = fetcher(transport)

    assert fetch.get("https://example.edu/a", "a") == b"ok"


def test_a_persistent_503_raises_after_the_last_repeat() -> None:
    transport, seen = serve(*[httpx2.Response(503)] * 3)
    fetch, _ = fetcher(transport)

    with pytest.raises(httpx2.HTTPStatusError):
        fetch.get("https://example.edu/a", "a")
    assert len(seen) == 3


def test_a_persistent_timeout_raises() -> None:
    transport, _ = serve(*[httpx2.ReadTimeout("slow")] * 3)
    fetch, _ = fetcher(transport)

    with pytest.raises(httpx2.ReadTimeout):
        fetch.get("https://example.edu/a", "a")


def test_a_404_is_not_repeated_and_raises_unless_the_caller_accepts_it() -> None:
    transport, seen = serve(httpx2.Response(404), httpx2.Response(404))
    fetch, _ = fetcher(transport)

    assert fetch.find("https://example.edu/a", "a") is None
    with pytest.raises(httpx2.HTTPStatusError):
        fetch.get("https://example.edu/b", "b")
    assert len(seen) == 2


def test_responses_are_read_from_the_cache_the_second_time(tmp_path: Path) -> None:
    transport, seen = serve(
        httpx2.Response(200, content=b"body", headers={"Last-Modified": "x"}),
        httpx2.Response(404),
    )
    fetch, _ = fetcher(transport, tmp_path)

    first = fetch.fetch("https://example.edu/a", "d/a", headers=("last-modified",))
    again = fetch.fetch("https://example.edu/a", "d/a", headers=("last-modified",))
    assert fetch.find("https://example.edu/gone", "d/gone") is None
    assert fetch.find("https://example.edu/gone", "d/gone") is None

    assert first == again
    assert again.body == b"body"
    assert again.headers == {"last-modified": "x"}
    assert len(seen) == 2


def test_a_cached_body_without_its_headers_is_fetched_again(tmp_path: Path) -> None:
    (tmp_path / "a").write_bytes(b"half written")
    transport, seen = serve(
        httpx2.Response(200, content=b"whole", headers={"Content-Type": "text/x"})
    )
    fetch, _ = fetcher(transport, tmp_path)

    found = fetch.fetch("https://example.edu/a", "a", headers=("content-type",))

    assert found.body == b"whole"
    assert found.headers == {"content-type": "text/x"}
    assert len(seen) == 1
    assert fetch.fetch("https://example.edu/a", "a", ("content-type",)) == found
    assert len(seen) == 1


def test_a_cached_body_is_enough_where_no_headers_are_wanted(tmp_path: Path) -> None:
    (tmp_path / "a").write_bytes(b"kept")
    transport, seen = serve()
    fetch, _ = fetcher(transport, tmp_path)

    assert fetch.get("https://example.edu/a", "a") == b"kept"
    assert seen == []


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, "-n", "auto", "-q"]))
