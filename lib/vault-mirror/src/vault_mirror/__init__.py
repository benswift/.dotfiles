"""What the vault mirrors share.

A mirror (a bin/*-sync script) rebuilds some folders of a wiz vault from a
source Ben doesn't control: it fetches the source, converts each document to a
markdown record, and makes its folders hold exactly the records it built. This
is the part every mirror does the same way. What differs by source (what to
fetch, how to convert it, the record's fields) stays in its script.

Each script names this package as an editable path source in its metadata, so
an edit here reaches every mirror at its next run.
"""

import re
import shutil
import time
import unicodedata
from collections.abc import Iterable
from pathlib import Path
from urllib.parse import parse_qs, unquote, urlparse

import httpx
import yaml

# Text --------------------------------------------------------------------------


def clean(text: str) -> str:
    """Text on one line, with single spaces. A non-breaking space is
    whitespace here too."""
    return re.sub(r"\s+", " ", text).strip()


def slugify(title: str, limit: int | None = None) -> str:
    """A filename for a title: lowercase ASCII words joined by hyphens, cut at
    a word boundary to at most `limit` characters."""
    text = unicodedata.normalize("NFKD", title.replace("&", " and "))
    text = text.encode("ascii", "ignore").decode().lower()
    slug = re.sub(r"[^a-z0-9]+", "-", text).strip("-")
    if limit and len(slug) > limit:
        slug = slug[:limit].rsplit("-", 1)[0]
    return slug


def norm_title(title: str) -> str:
    """A cited title, ignoring case, punctuation, "(Cth)", a leading "The" and
    the "Australian National University (...)" around a statute's name."""
    text = title.lower().replace("&", " and ").replace("’", "'")
    text = re.sub(r"\(cth\)", "", text)
    text = re.sub(r"^\s*the\s+", "", text)
    text = re.sub(r"^australian national university \(([^)]*)\)", r"\1", text)
    return " ".join(re.sub(r"[^a-z0-9]+", " ", text).split())


def unique(items: Iterable[str]) -> list[str]:
    """The items in their first-seen order, without repeats or empty ones."""
    return list(dict.fromkeys(i for i in items if i))


def roman(n: int) -> str:
    """n as a lowercase roman numeral, as a list's markers count (n < 40)."""
    out = ""
    for value, numeral in [(10, "x"), (9, "ix"), (5, "v"), (4, "iv"), (1, "i")]:
        while n >= value:
            out += numeral
            n -= value
    return out


def unwrap_safelink(href: str) -> str:
    """The address inside an Outlook "safe link", however often it was wrapped."""
    while urlparse(href).netloc.endswith("safelinks.protection.outlook.com"):
        target = parse_qs(urlparse(href).query).get("url")
        if not target:
            break
        href = unquote(target[0])
    return href


def wiki_links(markdown: str) -> str:
    """Turn `[text](wiz:path)`, `<wiz:path>` and HTML links into wiki links.

    A link in a pipe-table row loses its alias, whose `|` would split the cell.
    """

    def link(path: str, text: str, in_table: bool) -> str:
        text = clean(text.replace("\\", "").replace("|", "/").replace("]", ")"))
        if not text or in_table or re.match(r"https?://", text):
            return f"[[{path}]]"
        return f"[[{path}|{text}]]"

    def line_links(line: str) -> str:
        in_table = line.lstrip().startswith("|")
        line = re.sub(
            r"\[((?:[^\[\]]|\[[^\]]*\])*)\]\(wiz:([^)\s]+)\)",
            lambda m: link(m.group(2), m.group(1), in_table),
            line,
        )
        line = re.sub(
            r'<a href="wiz:([^"]+)">(.*?)</a>',
            lambda m: link(
                m.group(1), re.sub(r"<[^>]+>", "", m.group(2)), in_table=False
            ),
            line,
        )
        return re.sub(
            r"<wiz:([^>\s]+)>", lambda m: link(m.group(1), "", in_table), line
        )

    return "\n".join(line_links(line) for line in markdown.split("\n"))


# Records -----------------------------------------------------------------------


class Dumper(yaml.SafeDumper):
    """Quotes digit strings such as 000159, which YAML 1.2 reads as numbers."""


def represent_str(dumper: yaml.SafeDumper, value: str) -> yaml.ScalarNode:
    style = "'" if value.isdigit() else None
    return dumper.represent_scalar("tag:yaml.org,2002:str", value, style=style)


Dumper.add_representer(str, represent_str)


def record_text(frontmatter: dict[str, object], body: str) -> str:
    """A vault record: the frontmatter in the order given, then the body."""
    fm = yaml.dump(
        frontmatter,
        Dumper=Dumper,
        sort_keys=False,
        allow_unicode=True,
        width=10**6,
    )
    return f"---\n{fm}---\n\n{body}"


def write_tree(
    vault: Path, files: dict[str, bytes], roots: Iterable[str]
) -> tuple[int, int]:
    """Make the folders `roots` hold exactly `files`, which are keyed by their
    path from the vault's root; returns (written, removed). A file already
    holding its content is left alone, so a run that changes nothing touches
    nothing."""
    written = removed = 0
    for rel, data in files.items():
        target = vault / rel
        if target.exists() and target.read_bytes() == data:
            continue
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(data)
        written += 1
    for root in roots:
        base = vault / root
        if not base.exists():
            continue
        for existing in sorted(base.rglob("*"), reverse=True):
            rel = existing.relative_to(vault).as_posix()
            if existing.is_file() and rel not in files:
                existing.unlink()
                removed += 1
            elif existing.is_dir() and not any(existing.iterdir()):
                existing.rmdir()
        if not any(base.iterdir()):
            base.rmdir()
    return written, removed


# Fetching ----------------------------------------------------------------------


def require(*tools: str) -> None:
    """Stop before any fetching if a converter the mirror runs is missing."""
    for tool in tools:
        if not shutil.which(tool):
            raise SystemExit(f"{tool} is not on the PATH")


class Fetcher:
    """GETs as `agent`, `delay` seconds apart. With a cache folder, a response
    is kept under its key and read from there next time, which is how a test
    or a development run stands in for the source."""

    def __init__(
        self, agent: str, cache: Path | None, delay: float, timeout: float = 120
    ) -> None:
        self.cache = cache
        self.delay = delay
        self.client = httpx.Client(
            headers={"User-Agent": agent},
            follow_redirects=True,
            timeout=timeout,
            transport=httpx.HTTPTransport(retries=3),
        )

    def get(self, url: str, key: str) -> bytes:
        cached = self.cache / key if self.cache else None
        if cached and cached.exists():
            return cached.read_bytes()
        time.sleep(self.delay)
        response = self.client.get(url)
        response.raise_for_status()
        if cached:
            cached.parent.mkdir(parents=True, exist_ok=True)
            cached.write_bytes(response.content)
        return response.content
