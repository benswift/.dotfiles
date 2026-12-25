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
import subprocess
import time
import unicodedata
from collections.abc import Callable, Iterable, Mapping, Sequence
from dataclasses import dataclass, field
from pathlib import Path
from urllib.parse import parse_qs, unquote, urlparse

import httpx2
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


YEARED = re.compile(r"(.*\D) (\d{4})")


def find_title(titles: Mapping[str, str], cited: str) -> str | None:
    """The value held for a cited title, where `titles` maps norm_title to it.

    A title that matches nothing except under an earlier year cites the
    predecessor of the one record of that name, so it finds that record.
    """
    name = norm_title(cited)
    if name in titles:
        return titles[name]
    if match := YEARED.fullmatch(name):
        later = [
            value
            for title, value in titles.items()
            if (other := YEARED.fullmatch(title))
            and other.group(1) == match.group(1)
            and other.group(2) > match.group(2)
        ]
        if len(later) == 1:
            return later[0]
    return None


def join_lines(lines: Iterable[str]) -> str:
    """The lines with trailing space removed, each run of blank lines cut to
    one and the ends trimmed. No newline ends the result."""
    text = "\n".join(line.rstrip() for line in lines)
    return re.sub(r"\n{3,}", "\n\n", text).strip()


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


def read_frontmatter(path: Path) -> dict[str, object]:
    """A record's frontmatter; empty if it has none."""
    text = path.read_text(encoding="utf-8")
    if not text.startswith("---\n"):
        return {}
    data = yaml.safe_load(text.split("---\n", 2)[1])
    return data if isinstance(data, dict) else {}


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


# Converting --------------------------------------------------------------------


def pandoc(data: bytes, source: str, to: str = "gfm") -> str:
    """`data`, in pandoc's `source` format, as `to` text without line wrapping."""
    return subprocess.run(
        ["pandoc", "-f", source, "-t", to, "--wrap=none"],
        input=data,
        check=True,
        capture_output=True,
    ).stdout.decode()


def pandoc_gfm(html: str, to: str = "gfm") -> str:
    """HTML as GitHub-flavoured Markdown (or another `to` variant of it)."""
    return pandoc(html.encode(), "html", to)


def pdf_lines(data: bytes) -> list[str]:
    """A PDF's text in `pdftotext -layout` form, one string per line, with each
    page break a line break."""
    text = subprocess.run(
        ["pdftotext", "-layout", "-", "-"], input=data, check=True, capture_output=True
    ).stdout.decode("utf-8", errors="replace")
    return text.replace("\f", "\n").splitlines()


# Fetching ----------------------------------------------------------------------

BACKOFF = (2.0, 5.0, 15.0)  # seconds to wait before each repeat of a request


def require(*tools: str) -> None:
    """Stop before any fetching if a converter the mirror runs is missing."""
    for tool in tools:
        if not shutil.which(tool):
            raise SystemExit(f"{tool} is not on the PATH")


@dataclass(frozen=True)
class Fetched:
    body: bytes
    headers: dict[str, str] = field(default_factory=dict)  # lower-case names


def not_found(response: httpx2.Response) -> bool:
    return response.status_code == 404


def write_atomically(path: Path, data: bytes) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    partial = path.with_name(path.name + ".partial")
    partial.write_bytes(data)
    partial.replace(path)


class Cache:
    """Responses kept in a folder under their keys, for a test or a development
    run to stand in for the source. With no folder, nothing is kept.

    An entry is the body at `key`, and beside it either `key.404` (the source
    has nothing there) or, when headers are kept, `key.headers` (one `name:
    value` line each). The sidecar is written after the body, so an entry that
    lacks a header the caller needs is read as missing and made again.
    """

    def __init__(self, root: Path | None) -> None:
        self.root = root

    def through(
        self,
        key: str,
        produce: Callable[[], Fetched | None],
        headers: Sequence[str] = (),
    ) -> Fetched | None:
        """The entry under `key`, or what `produce` gives (None for nothing
        there), kept for next time. `headers` are the names the caller reads."""
        if self.root is None:
            return produce()
        body = self.root / key
        absent = body.with_name(body.name + ".404")
        sidecar = body.with_name(body.name + ".headers")
        if absent.exists():
            return None
        if body.exists():
            kept = {}
            if sidecar.exists():
                kept = dict(
                    line.split(": ", 1)
                    for line in sidecar.read_text().splitlines()
                    if ": " in line
                )
            if all(name in kept for name in headers):
                return Fetched(body.read_bytes(), kept)
        found = produce()
        if found is None:
            body.parent.mkdir(parents=True, exist_ok=True)
            absent.touch()
            return None
        write_atomically(body, found.body)
        if headers:
            lines = "".join(f"{k}: {v}\n" for k, v in found.headers.items())
            write_atomically(sidecar, lines.encode())
        return found


class Fetcher:
    """GETs as `agent`, `delay` seconds apart, through a Cache.

    A request that fails in transit (a connection error or timeout) or draws a
    429 or a 5xx status is repeated after each pause in `backoff`; the last
    failure is raised.
    """

    def __init__(
        self,
        agent: str,
        cache: Path | None,
        delay: float,
        timeout: float = 120,
        *,
        backoff: Sequence[float] = BACKOFF,
        sleep: Callable[[float], None] = time.sleep,
        transport: httpx2.BaseTransport | None = None,
    ) -> None:
        self.cache = Cache(cache)
        self.delay = delay
        self.backoff = backoff
        self.sleep = sleep
        self.client = httpx2.Client(
            headers={"User-Agent": agent},
            follow_redirects=True,
            timeout=timeout,
            transport=transport,
        )

    def request(self, url: str) -> httpx2.Response:
        for pause in self.backoff:
            try:
                response = self.client.get(url)
            except httpx2.TransportError:
                pass
            else:
                if response.status_code != 429 and response.status_code < 500:
                    return response
            self.sleep(pause)
        return self.client.get(url)

    def find(
        self,
        url: str,
        key: str,
        headers: Sequence[str] = (),
        absent: Callable[[httpx2.Response], bool] = not_found,
    ) -> Fetched | None:
        """The response for `url` with the response `headers` named, or None
        where `absent` says the source has nothing (by default, a 404). Any
        other error status raises."""
        return self._load(url, key, headers, absent)

    def fetch(self, url: str, key: str, headers: Sequence[str] = ()) -> Fetched:
        """As `find`, with no response taken as absent."""
        found = self._load(url, key, headers, None)
        if found is None:
            raise RuntimeError(f"{url}: not found")
        return found

    def get(self, url: str, key: str) -> bytes:
        return self.fetch(url, key).body

    def _load(
        self,
        url: str,
        key: str,
        headers: Sequence[str],
        absent: Callable[[httpx2.Response], bool] | None,
    ) -> Fetched | None:
        def produce() -> Fetched | None:
            self.sleep(self.delay)
            response = self.request(url)
            if absent and absent(response):
                return None
            response.raise_for_status()
            return Fetched(
                response.content, {h: response.headers.get(h, "") for h in headers}
            )

        return self.cache.through(key, produce, headers)
