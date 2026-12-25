#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""ci-sweep's rules for live apps: what it audits, when it may fix one (which
restarts it), and what it pages about. Nothing here reaches a forge or an agent.
"""

from __future__ import annotations

import importlib.machinery
import importlib.util
import io
import json
import subprocess
import sys
from datetime import UTC, datetime, timedelta
from pathlib import Path
from typing import Any

import pytest

SCRIPT = Path(__file__).parent.parent / "bin" / "ci-sweep"
_loader = importlib.machinery.SourceFileLoader("ci_sweep", str(SCRIPT))
_spec = importlib.util.spec_from_loader("ci_sweep", _loader, origin=str(SCRIPT))
assert _spec is not None and _spec.loader is not None
mod = importlib.util.module_from_spec(_spec)
sys.modules["ci_sweep"] = mod
_spec.loader.exec_module(mod)

LIVE = mod.LIVE_APPS[0]
NOW = datetime.now(UTC)


def repo(path: str = LIVE) -> Any:
    return mod.Repo("github.com", path, path, "main", f"git@github.com:{path}", True)


def failure(name: str) -> Any:
    return mod.Failure(name, "https://example.invalid/run", "a" * 40, False, NOW)


def test_live_apps_are_swept_once_however_long_since_a_push(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    def view(path: str) -> dict[str, Any]:
        return {
            "nameWithOwner": path,
            "pushedAt": (NOW - timedelta(days=400)).isoformat(),
            "defaultBranchRef": {"name": "main"},
            "sshUrl": f"git@github.com:{path}",
            "isFork": False,
            "isArchived": False,
        }

    def run(cmd: list[str], **_: Any) -> str:
        if cmd[2] == "view":
            return json.dumps(view(cmd[3]))
        owned = [path for path in mod.LIVE_APPS if path.startswith(f"{cmd[3]}/")]
        return json.dumps([view(path) for path in [*owned, f"{cmd[3]}/idle"]])

    monkeypatch.setattr(mod, "run", run)
    swept = [r.path for r in mod.github_repos(NOW - timedelta(days=90))]
    assert sorted(swept) == sorted(mod.LIVE_APPS)


@pytest.mark.parametrize(
    ("code", "stderr", "found"),
    [
        (0, "", False),
        (1, "Found packages with security advisories\n", True),
        (1, "Found retired packages\n", True),
        (1, "\x1b[31mFound packages with security advisories\x1b[0m\n", True),
    ],
)
def test_an_audit_reports_what_it_found(code: int, stderr: str, found: bool) -> None:
    result = subprocess.CompletedProcess(["mix"], code, "Advisories:\n", stderr)
    assert mod.audit_found(result) is found


def test_an_audit_that_cannot_run_is_not_a_finding() -> None:
    offline = "** (Mix) Failed to update the registry key lists of repository hexpm"
    with pytest.raises(subprocess.CalledProcessError):
        mod.audit_found(subprocess.CompletedProcess(["mix"], 1, "", offline))


def test_a_lockfile_changed_this_week_is_not_audited(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    changed = (NOW - timedelta(days=6)).isoformat()
    commit = {"commit": {"committer": {"date": changed}}}
    monkeypatch.setattr(mod, "gh_api", lambda *_, **__: [commit])
    monkeypatch.setattr(mod, "run", lambda *_, **__: pytest.fail("cloned anyway"))
    assert mod.audit(repo()) == []


class Sweep:
    """One run of ci-sweep over a single repo, with what it did recorded."""

    def __init__(self, monkeypatch: pytest.MonkeyPatch) -> None:
        self.attempts: list[str] = []
        self.pages: list[tuple[str, str]] = []
        self.tasks: dict[str, str] = {}
        self.outcome = (True, "VERDICT: fixed")
        self.swept = repo()
        self.ci: list[Any] = []
        self.audit: list[Any] = []

        def attempt(swept: Any, *_: Any) -> tuple[bool, str]:
            self.attempts.append(swept.path)
            return self.outcome

        def run(cmd: list[str], **kwargs: Any) -> str:
            assert cmd[:2] == ["oncall", "file"]
            self.pages.append((cmd[-1], kwargs["input"]))
            return ""

        monkeypatch.setattr(mod, "github_repos", lambda _: [self.swept])
        monkeypatch.setattr(mod, "gitlab_repos", lambda *_: [])
        monkeypatch.setattr(mod, "open_tasks", lambda: self.tasks)
        monkeypatch.setattr(mod, "failures_for", lambda _: self.ci)
        monkeypatch.setattr(mod, "audit", lambda _: self.audit)
        monkeypatch.setattr(mod, "attempt", attempt)
        monkeypatch.setattr(mod, "run", run)
        monkeypatch.setattr(mod, "RESTART_BEFORE", 24)
        monkeypatch.setattr(sys, "argv", ["ci-sweep"])

    def __call__(self, monkeypatch: pytest.MonkeyPatch) -> int:
        monkeypatch.setattr(sys, "stdin", io.StringIO("instructions"))
        return mod.main()


@pytest.fixture
def sweep(monkeypatch: pytest.MonkeyPatch) -> Sweep:
    return Sweep(monkeypatch)


def test_a_vulnerable_live_app_is_fixed_without_a_page(
    sweep: Sweep, monkeypatch: pytest.MonkeyPatch
) -> None:
    sweep.audit = [failure(mod.AUDIT)]
    assert sweep(monkeypatch) == 0
    assert sweep.attempts == [LIVE]
    assert sweep.pages == []


def test_a_live_app_is_not_restarted_during_the_day(
    sweep: Sweep, monkeypatch: pytest.MonkeyPatch
) -> None:
    monkeypatch.setattr(mod, "RESTART_BEFORE", 0)
    sweep.audit = [failure(mod.AUDIT)]
    sweep(monkeypatch)
    assert (sweep.attempts, sweep.pages) == ([], [])

    sweep.swept = repo("benswift/some-site")
    sweep.ci = [failure("CI")]
    sweep(monkeypatch)
    assert sweep.attempts == ["benswift/some-site"]


def test_only_a_live_app_is_audited(
    sweep: Sweep, monkeypatch: pytest.MonkeyPatch
) -> None:
    sweep.swept = repo("benswift/some-site")
    sweep.audit = [failure(mod.AUDIT)]
    sweep(monkeypatch)
    assert (sweep.attempts, sweep.pages) == ([], [])


@pytest.mark.parametrize(
    ("name", "title"),
    [("CI", f"CI red: {LIVE}"), (mod.AUDIT, f"Vulnerable packages: {LIVE}")],
)
def test_a_fix_that_fails_pages_once(
    sweep: Sweep, monkeypatch: pytest.MonkeyPatch, name: str, title: str
) -> None:
    sweep.audit = [failure(name)]
    sweep.outcome = (False, "no release fixes it\nVERDICT: page")
    sweep(monkeypatch)
    [(paged, body)] = sweep.pages
    assert paged == title
    assert "no release fixes it" in body

    sweep.tasks = {repo().key: "tasks/open.md"}
    sweep(monkeypatch)
    assert len(sweep.attempts) == len(sweep.pages) == 1


def test_an_audit_that_cannot_run_fails_the_sweep(
    sweep: Sweep, monkeypatch: pytest.MonkeyPatch
) -> None:
    def audit(_: Any) -> list[Any]:
        raise subprocess.CalledProcessError(1, ["mix"], "", "offline")

    monkeypatch.setattr(mod, "audit", audit)
    assert sweep(monkeypatch) == 1
    assert (sweep.attempts, sweep.pages) == ([], [])


def job(name: str, conclusion: str | None) -> dict[str, Any]:
    return {
        "name": name,
        "status": "completed" if conclusion else "in_progress",
        "conclusion": conclusion,
        "html_url": f"https://example.invalid/{conclusion}",
    }


@pytest.mark.parametrize(
    ("conclusion", "problem"),
    [
        ("success", None),
        ("failure", "https://example.invalid/failure"),
        ("skipped", "https://example.invalid/skipped"),
    ],
)
def test_the_sweep_waits_for_a_live_app_to_deploy(
    monkeypatch: pytest.MonkeyPatch, conclusion: str, problem: str | None
) -> None:
    quick = job("verify", "success")  # listed, and finished, before the others
    polls = iter(
        [
            [],
            [quick],
            None,  # the connection dropped
            [quick, job("Test", "success"), job("Deploy", None)],
            [quick, job("Test", "success"), job("Deploy", conclusion)],
        ]
    )

    def gh_api(*_: Any, **__: Any) -> Any:
        if (jobs := next(polls)) is None:
            raise subprocess.CalledProcessError(1, ["gh"], "", "connection reset")
        return {"check_runs": jobs}

    monkeypatch.setattr(mod, "gh_api", gh_api)
    monkeypatch.setattr(mod.time, "sleep", lambda _: None)
    assert mod.deploy_problem(repo(), "a" * 40) == problem
    assert next(polls, "all read") == "all read"


def test_a_deploy_that_never_finishes_is_a_problem(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    monkeypatch.setattr(mod, "DEPLOY_TIMEOUT", 0)
    assert mod.deploy_problem(repo(), "a" * 40) is not None


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, *sys.argv[1:]]))
