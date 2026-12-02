#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""Drive bin/wiz-lsp over stdio against the real wiz, on a vault built here.

Like test_vault_lint_sweep_wiz.py, this skips where wiz isn't installed: CI
can't build the engine.
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
from collections.abc import Iterator
from pathlib import Path
from typing import Any

import pytest

ROOT = Path(__file__).parent.parent
TYPES = ROOT / "tests" / "fixtures" / "todo" / "anu" / "_types"
WIZ = os.environ.get("WIZ") or shutil.which("wiz")

pytestmark = pytest.mark.skipif(WIZ is None, reason="needs wiz on PATH")

PERSON_TYPE = """---
name: person
folder: people
match:
  - people/*.md
filename: kebab
schema:
  type: object
  properties:
    title: { type: string, minLength: 1 }
    email: { type: string }
  additionalProperties: false
---

A person.
"""

BROKEN = (
    "---\ntitle: Café plans\nstatus: maybe\nbogus: 1\n---\n\n"
    "Ask [[people/ann-lee]] and [[people/nobody]].\n"
)


class Client:
    def __init__(self, env: dict[str, str]) -> None:
        self.proc = subprocess.Popen(
            [str(ROOT / "bin" / "wiz-lsp")],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            env=env,
        )
        self.next_id = 0
        self.notifications: list[dict[str, Any]] = []

    def send(self, msg: dict[str, Any]) -> None:
        body = json.dumps({"jsonrpc": "2.0", **msg}).encode()
        assert self.proc.stdin
        self.proc.stdin.write(f"Content-Length: {len(body)}\r\n\r\n".encode() + body)
        self.proc.stdin.flush()

    def read(self) -> dict[str, Any]:
        assert self.proc.stdout
        length = 0
        while line := self.proc.stdout.readline().strip():
            name, _, value = line.decode().partition(":")
            if name.lower() == "content-length":
                length = int(value)
        return json.loads(self.proc.stdout.read(length))

    def request(self, method: str, params: dict[str, Any]) -> Any:
        self.next_id += 1
        self.send({"id": self.next_id, "method": method, "params": params})
        while "id" not in (msg := self.read()) or msg["id"] != self.next_id:
            self.notifications.append(msg)
        assert "error" not in msg, msg
        return msg["result"]

    def notify(self, method: str, params: dict[str, Any]) -> None:
        self.send({"method": method, "params": params})

    def diagnostics(self, uri: str) -> list[dict[str, Any]]:
        while True:
            for n in self.notifications:
                if (
                    n.get("method") == "textDocument/publishDiagnostics"
                    and n["params"]["uri"] == uri
                ):
                    self.notifications.remove(n)
                    return n["params"]["diagnostics"]
            self.notifications.append(self.read())

    def open(self, path: Path) -> str:
        uri = path.as_uri()
        self.notify(
            "textDocument/didOpen",
            {
                "textDocument": {
                    "uri": uri,
                    "languageId": "wiz-record",
                    "version": 1,
                    "text": path.read_text(),
                }
            },
        )
        return uri

    def at(self, method: str, uri: str, line: int, character: int) -> Any:
        return self.request(
            method,
            {
                "textDocument": {"uri": uri},
                "position": {"line": line, "character": character},
            },
        )


@pytest.fixture
def vault(tmp_path: Path) -> Path:
    vault = tmp_path / "anu"
    shutil.copytree(TYPES, vault / "_types")
    (vault / "_types" / "person.md").write_text(PERSON_TYPE)
    (vault / "mdbase.yaml").write_text("format: 1\nname: anu\ndefault_role: anyone\n")
    (vault / "people").mkdir()
    (vault / "people" / "ann-lee.md").write_text("---\ntitle: Ann Lee\n---\n")
    (vault / "tasks").mkdir()
    (vault / "tasks" / "2026-01-02-plan.md").write_text(BROKEN)
    gitconfig = tmp_path / "gitconfig"
    gitconfig.write_text("[init]\n\tdefaultBranch = main\n")
    env = {**os.environ, "GIT_CONFIG_GLOBAL": str(gitconfig)}
    subprocess.run(["git", "init", "-q", str(vault)], check=True, env=env)
    return vault


@pytest.fixture
def client(vault: Path, tmp_path: Path) -> Iterator[Client]:
    (tmp_path / "vaults.toml").write_text(f'[vaults]\nanu = "{vault}"\n')
    env = {
        **os.environ,
        "PATH": f"{Path(str(WIZ)).parent}{os.pathsep}{os.environ['PATH']}",
        "WIZ_REGISTRY": str(tmp_path / "vaults.toml"),
        "GIT_CONFIG_GLOBAL": str(tmp_path / "gitconfig"),
    }
    c = Client(env)
    c.request(
        "initialize",
        {
            "processId": None,
            "rootUri": None,
            "capabilities": {"general": {"positionEncodings": ["utf-16"]}},
        },
    )
    c.notify("initialized", {})
    yield c
    c.request("shutdown", {})
    c.notify("exit", {})
    c.proc.wait(timeout=10)


def test_places_each_problem_on_what_it_names(client: Client, vault: Path) -> None:
    uri = client.open(vault / "tasks" / "2026-01-02-plan.md")
    found = {
        (d["range"]["start"]["line"], d["range"]["start"]["character"])
        for d in client.diagnostics(uri)
    }
    # status, bogus, the broken link in the body
    assert {(2, 0), (3, 0), (6, 27)} <= found


def test_completes_an_enum_value(client: Client, vault: Path) -> None:
    uri = client.open(vault / "tasks" / "2026-01-02-plan.md")
    result = client.at("textDocument/completion", uri, 2, len("status: ma"))
    labels = {i["label"] for i in result["items"]}
    assert labels == {"open", "blocked", "done"}
    edit = result["items"][0]["textEdit"]["range"]
    assert (edit["start"]["character"], edit["end"]["character"]) == (8, 10)


def test_completes_missing_fields(client: Client, vault: Path) -> None:
    uri = client.open(vault / "tasks" / "2026-01-02-plan.md")
    result = client.at("textDocument/completion", uri, 3, 0)
    labels = {i["label"] for i in result["items"]}
    assert {"due_date", "tags", "unit"} <= labels
    assert "title" not in labels


def test_completes_a_link_by_title(client: Client, vault: Path) -> None:
    path = vault / "tasks" / "2026-01-03-new.md"
    path.write_text("---\ntitle: New\nstatus: open\n---\n\nSee [[ann\n")
    uri = client.open(path)
    result = client.at("textDocument/completion", uri, 5, len("See [[ann"))
    [item] = result["items"]
    assert item["textEdit"]["newText"] == "people/ann-lee]]"


def test_goes_to_and_describes_a_link(client: Client, vault: Path) -> None:
    uri = client.open(vault / "tasks" / "2026-01-02-plan.md")
    loc = client.at("textDocument/definition", uri, 6, 8)
    assert loc["uri"] == (vault / "people" / "ann-lee.md").as_uri()
    hover = client.at("textDocument/hover", uri, 6, 8)
    assert "Ann Lee" in hover["contents"]["value"]


def test_describes_a_field(client: Client, vault: Path) -> None:
    uri = client.open(vault / "tasks" / "2026-01-02-plan.md")
    hover = client.at("textDocument/hover", uri, 2, 1)
    assert "open|blocked|done" in hover["contents"]["value"]


def test_ignores_a_file_outside_any_vault(client: Client, tmp_path: Path) -> None:
    path = tmp_path / "loose.md"
    path.write_text("---\ntitle: x\n---\n")
    uri = client.open(path)
    assert client.at("textDocument/completion", uri, 1, 0) is None


if __name__ == "__main__":
    raise SystemExit(pytest.main([__file__, "-q", "-n", "auto"]))
