#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""Run vault-lint-sweep against the real wiz, on a vault built here.

The vault holds one of each thing the sweep looks for, beside one of each it
must leave alone. Like test_oncall_wiz.py, this stays local: CI can't build
the engine.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
from collections.abc import Callable
from pathlib import Path

import pytest

ROOT = Path(__file__).parent.parent
TYPES = ROOT / "tests" / "fixtures" / "anu" / "_types"
WIZ = os.environ.get("WIZ") or shutil.which("wiz")

pytestmark = pytest.mark.skipif(WIZ is None, reason="needs wiz on PATH")

NOTE_TYPE = """---
name: note
folder: notes
match:
  - notes/*.md
filename: dated
schema:
  type: object
  properties:
    title: { type: string, minLength: 1 }
    about: { type: array, items: { $ref: common.json#/$defs/link } }
  additionalProperties: false
---

A note.
"""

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

COPY = (
    "The budget covers salaries, travel, equipment and the milestones for the "
    "grant, with the panel's questions on the second year and a contingency for "
    "the field trip to Darwin.\n"
)

OLD = {
    "people/ann-lee.md": "---\ntitle: Ann Lee\n---\n\nColleague.\n",
    "notes/2020-01-01-demo.md": "---\ntitle: Demo plans\n---\n\nThe demo is planned for 2020-02-01.\n",
    "notes/2020-01-02-typos.md": "---\ntitle: Typos\n---\n\nThe move is planned for 31 Feb 2026 or 2026-13-01.\n",
}
NEW = {
    "notes/2026-01-02-meeting.md": "---\ntitle: Meeting\n---\n\nMet Ann Lee about the plan.\n",
    "notes/2026-01-03-linked.md": "---\ntitle: Linked\n---\n\nMet [[people/ann-lee|Ann Lee]] again.\n",
    "notes/2026-01-04-grant.md": "---\ntitle: Grant budget\n---\n\n" + COPY,
    "notes/2026-01-05-grant-copy.md": "---\ntitle: The grant's budget\n---\n\n" + COPY,
    "tasks/2026-01-06-disk-failed.md": "---\ntitle: disk 1 failed\nstatus: open\ntags: [bot]\n---\n",
    "tasks/2026-01-07-disk-failed.md": "---\ntitle: disk 2 failed\nstatus: open\ntags: [bot]\n---\n",
    "tasks/2026-01-08-tracker-check.md": "---\ntitle: 'tracker: check agency 1'\nstatus: open\n---\n\n"
    + COPY,
    "tasks/2026-01-09-tracker-check.md": "---\ntitle: 'tracker: check agency 2'\nstatus: open\n---\n\n"
    + COPY,
}


def run(env: dict[str, str], *args: str) -> str:
    proc = subprocess.run(args, capture_output=True, text=True, env=env, check=False)
    assert proc.returncode == 0, proc.stderr
    return proc.stdout


Sweep = Callable[..., str]


@pytest.fixture
def run_sweep(tmp_path: Path) -> Sweep:
    gitconfig = tmp_path / "gitconfig"
    gitconfig.write_text(
        "[user]\n\tname = Test\n\temail = test@example.com\n"
        "[init]\n\tdefaultBranch = main\n[commit]\n\tgpgsign = false\n"
    )
    env = {
        **os.environ,
        "PATH": f"{Path(str(WIZ)).parent}{os.pathsep}{os.environ['PATH']}",
        "GIT_CONFIG_GLOBAL": str(gitconfig),
        "GIT_CONFIG_NOSYSTEM": "1",
        "WIZ_REGISTRY": str(tmp_path / "vaults.toml"),
        "XDG_STATE_HOME": str(tmp_path / "state"),
    }
    vault = tmp_path / "anu"
    shutil.copytree(TYPES, vault / "_types")
    (vault / "_types" / "note.md").write_text(NOTE_TYPE)
    (vault / "_types" / "person.md").write_text(PERSON_TYPE)
    (vault / "mdbase.yaml").write_text("format: 1\nname: anu\ndefault_role: anyone\n")
    run(env, "git", "init", "-q", str(vault))
    for files, when in [(OLD, "2020-01-01T00:00:00"), (NEW, None)]:
        for name, text in files.items():
            (vault / name).parent.mkdir(exist_ok=True)
            (vault / name).write_text(text)
        dated = {"GIT_AUTHOR_DATE": when, "GIT_COMMITTER_DATE": when} if when else {}
        run({**env, **dated}, "git", "-C", str(vault), "add", ".")
        run({**env, **dated}, "git", "-C", str(vault), "commit", "-q", "-m", "x")
    (tmp_path / "vaults.toml").write_text(f'[vaults]\nanu = "{vault}"\n')
    bin_ = str(ROOT / "bin" / "vault-lint-sweep")

    def sweep(*args: str) -> str:
        if args and args[0] == "--leave":
            return run(env, bin_, *args)
        return run(env, bin_, "--vault", "anu", "--slices", "1", *args)

    return sweep


@pytest.fixture
def sweep(run_sweep: Sweep) -> str:
    return run_sweep()


def section(out: str, title: str) -> str:
    return out.split(f"## {title}")[1].split("\n## ")[0]


def test_lists_a_name_in_prose_only_where_unlinked(sweep: str) -> None:
    names = section(sweep, "Unlinked names")
    assert "anu:notes/2026-01-02-meeting.md` names Ann Lee" in names
    assert "2026-01-03-linked" not in names


def test_lists_near_copies(sweep: str) -> None:
    copies = section(sweep, "Near-copies")
    assert (
        "anu:notes/2026-01-04-grant.md` and `anu:notes/2026-01-05-grant-copy.md"
        in copies
    )


def test_leaves_out_one_jobs_tasks_as_near_copies(sweep: str) -> None:
    assert "tracker-check" not in section(sweep, "Near-copies")


def test_a_candidate_left_stays_out_until_its_record_changes(
    run_sweep: Sweep, tmp_path: Path
) -> None:
    def meeting_id(out: str) -> str | None:
        line = next(
            (x for x in section(out, "Unlinked names").splitlines() if "meeting" in x),
            None,
        )
        return (
            (m.group(1) if (m := re.search(r"\[(\w+)\]`$", line)) else None)
            if line
            else None
        )

    first = meeting_id(run_sweep("--part", "tidy"))
    assert first
    run_sweep("--leave", first)
    assert meeting_id(run_sweep("--part", "tidy")) is None
    note = tmp_path / "anu" / "notes" / "2026-01-02-meeting.md"
    note.write_text(note.read_text() + "\nAnn Lee again.\n")
    assert meeting_id(run_sweep("--part", "tidy")) == first


def test_lists_bot_tasks_filed_again(sweep: str) -> None:
    assert "2 tasks titled like" in section(sweep, "Repeated bot tasks")


def test_lists_a_claim_whose_date_has_passed(sweep: str) -> None:
    stale = section(sweep, "Stale claims")
    assert "anu:notes/2020-01-01-demo.md`: The demo is planned for 2020-02-01." in stale
    assert "meeting" not in stale


def test_each_part_prints_only_its_own_sections(run_sweep: Sweep) -> None:
    tidy, review = run_sweep("--part", "tidy"), run_sweep("--part", "review")
    assert "## Unlinked names" in tidy and "## Fill rates" not in tidy
    assert "## Fill rates" in review and "## Unlinked names" not in review


if __name__ == "__main__":
    raise SystemExit(pytest.main([__file__, "-q", "-n", "auto"]))


def test_skips_a_date_that_does_not_exist(sweep: str) -> None:
    stale = section(sweep, "Stale claims")
    assert "2020-01-01-demo.md" in stale
    assert "2020-01-02-typos.md" not in stale


def test_reads_links_out_written_as_a_block_list(
    run_sweep: Sweep, tmp_path: Path
) -> None:
    env = {**os.environ, "GIT_CONFIG_GLOBAL": str(tmp_path / "gitconfig")}
    other = tmp_path / "ben"
    shutil.copytree(tmp_path / "anu" / "_types", other / "_types")
    (other / "mdbase.yaml").write_text("format: 1\nname: ben\ndefault_role: anyone\n")
    (other / "people").mkdir()
    (other / "people" / "bea-cho.md").write_text(
        "---\ntitle: Bea Cho\n---\n\nFriend.\n"
    )
    run(env, "git", "init", "-q", str(other))
    run(env, "git", "-C", str(other), "add", ".")
    run(env, "git", "-C", str(other), "commit", "-q", "-m", "x")
    with (tmp_path / "vaults.toml").open("a") as f:
        f.write(f'ben = "{other}"\n')
    anu = tmp_path / "anu"
    (anu / "notes" / "2026-01-10-bea.md").write_text(
        "---\ntitle: Bea\n---\n\nMet Bea Cho today.\n"
    )
    (anu / "mdbase.yaml").write_text(
        "format: 1\nname: anu\ndefault_role: anyone\nlinks_out:\n  - ben\n"
    )
    run(env, "git", "-C", str(anu), "add", ".")
    run(env, "git", "-C", str(anu), "commit", "-q", "-m", "y")
    out = run_sweep("--vault", "ben", "--part", "tidy")
    assert "anu:notes/2026-01-10-bea.md` names Bea Cho" in section(
        out, "Unlinked names"
    )
