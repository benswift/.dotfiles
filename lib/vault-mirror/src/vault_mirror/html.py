"""The HTML tidying the mirrors that read Word-made pages do the same way."""

from collections.abc import Container

from bs4 import BeautifulSoup

from vault_mirror import clean


def unwrap_word_noise(soup: BeautifulSoup) -> None:
    """Drop the inline wrappers Word's export puts around text, keeping what
    they hold."""
    for tag in soup.find_all(["span", "font", "div", "u", "mark"]):
        tag.unwrap()


def keep_attributes(soup: BeautifulSoup, keep: Container[str]) -> None:
    """Remove every attribute not named in `keep`."""
    for tag in soup.find_all(True):
        tag.attrs = {k: v for k, v in tag.attrs.items() if k in keep}


def drop_empty_paragraphs(soup: BeautifulSoup) -> None:
    for p in soup.find_all("p"):
        if not clean(p.get_text()) and not p.find(True):
            p.decompose()
