#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# ///
"""Build mitos's `software` dictionary, the words that programmers use, from
cspell's lists for languages and tools.

It has plain words of three letters or more, as a shorter one is too likely to be
a typing mistake. They're in lower case, which covers a word with capitals too.
typos, set to Australian English, respells the American words and corrects the
lists' own mistakes, and SPELLINGS does the American ones that typos leaves.

To update the dictionary, put a newer commit in COMMIT and run this.
"""

from __future__ import annotations

import json
import re
import subprocess
import tempfile
from pathlib import Path

OUT = Path(__file__).parent.parent / "mitos" / "runtime" / "dictionaries" / "software"

SOURCE = "https://github.com/streetsidesoftware/cspell-dicts"
COMMIT = "04b42068da706e029e7bb20539ccceace7d5216a"
LISTS = [
    "css",
    "data-science",
    "docker",
    "elixir",
    "fullstack",
    "git",
    "html",
    "k8s",
    "latex",
    "node",
    "npm",
    "python",
    "rust",
    "shell",
    "software-terms",
    "svelte",
    "typescript",
]

PLAIN = re.compile(r"[A-Za-z][a-z]{2,}|[A-Z]{3,}")
TYPOS = ["mise", "x", "typos@1.53.0", "--", "typos", "--isolated", "--locale", "en-au"]
SPELLINGS = [
    (r"(?<!s)iz(?=(e[drs]?|ers|ing|ations?|able)$)", "is"),
    ("analyz", "analys"),
    ("behavior", "behaviour"),
    ("center", "centre"),
    ("color", "colour"),
    ("gray", "grey"),
]

AFFIXES = f"""\
# Built by scripts/software-dictionary.py from
# {SOURCE}
# at {COMMIT}
SET UTF-8
TRY esianrtolcdugmphbyfvkwzxjq'
ICONV 1
ICONV ’ '
"""


def fetch(checkout: Path) -> None:
    """Only the lists' folders, which hold their licences too."""
    folders = [f"dictionaries/{name}/dict" for name in LISTS]
    for command in (
        ["init", "--quiet"],
        ["sparse-checkout", "set", *folders],
        ["fetch", "--quiet", "--depth=1", "--filter=blob:none", SOURCE, COMMIT],
        ["checkout", "--quiet", COMMIT],
    ):
        subprocess.run(["git", "-C", str(checkout), *command], check=True)


def plain_words(text: str) -> set[str]:
    lines = {line.split("#")[0].strip() for line in text.splitlines()}
    return {word.lower() for word in lines if PLAIN.fullmatch(word)}


def respell(words: set[str], scratch: Path) -> set[str]:
    """The words as typos corrects them, less any that it has no one answer for."""
    spelt = sorted(words)
    scratch.write_text("\n".join(spelt))
    # It exits with 2 when it finds something
    result = subprocess.run(
        [*TYPOS, "--format", "json", str(scratch)],
        capture_output=True,
        text=True,
        check=False,
    )
    found = [json.loads(line) for line in result.stdout.splitlines()]
    assert found, f"typos found nothing to correct:\n{result.stderr}"
    for typo in found:
        answers = typo["corrections"]
        spelt[typo["line_num"] - 1] = answers[0] if len(answers) == 1 else ""
    for american, australian in SPELLINGS:
        spelt = [re.sub(american, australian, word) for word in spelt]
    return {word for word in spelt if word}


def licence(texts: list[str]) -> str:
    """The MIT licence that every list has, with the copyright lines of them all."""
    copyright_line = re.compile(r"^Copyright.*\n", re.MULTILINE)
    holders = sorted({line for text in texts for line in copyright_line.findall(text)})
    terms = {copyright_line.sub("", text) for text in texts}
    assert len(terms) == 1, "a list has other terms than the rest"
    return terms.pop().replace("\n\n\n", f"\n\n{''.join(holders)}\n", 1)


def main() -> None:
    with tempfile.TemporaryDirectory() as scratch:
        checkout = Path(scratch) / "lists"
        checkout.mkdir()
        fetch(checkout)
        folders = [checkout / "dictionaries" / name for name in LISTS]
        lists = [file for folder in folders for file in folder.glob("dict/*.txt")]
        words = {word for file in lists for word in plain_words(file.read_text())}
        words = respell(words, Path(scratch) / "words.txt")
        terms = licence([(folder / "LICENSE").read_text() for folder in folders])
    OUT.mkdir(exist_ok=True)
    (OUT / "LICENSE").write_text(terms)
    (OUT / "software.aff").write_text(AFFIXES)
    entries = [str(len(words)), *sorted(words)]
    (OUT / "software.dic").write_text("\n".join(entries) + "\n")
    print(f"{len(words)} words from {len(lists)} lists")


if __name__ == "__main__":
    main()
