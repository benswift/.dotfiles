#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""Run bin/oncall, and unit-oncall's, launchd-run's and wiz-due's use of it,
against the real wiz.

A failure files one task per key, and adds to it once a day while it lasts; a
success deletes the open tasks through wiz remove. The anu vault is
tests/fixtures/anu (the real vault's task type, kept in step with it), whose
two backup.service tasks stand in for a job that failed twice before oncall
kept one task per key. Pages go to a stub mise in the test's HOME. This stays
local: CI can't build the engine.
"""

from __future__ import annotations

import os
import shutil
import subprocess
from pathlib import Path

import pytest

ROOT = Path(__file__).parent.parent
FIXTURE = ROOT / "tests" / "fixtures" / "anu"
WIZ = os.environ.get("WIZ") or shutil.which("wiz")
# uv itself, since mise's shim for it resolves nothing in a test's HOME.
UV = os.environ.get("UV") or shutil.which("uv")
UNIT = "backup.service"

pytestmark = pytest.mark.skipif(
    WIZ is None or shutil.which("jq") is None, reason="needs wiz and jq on PATH"
)


def run(env: dict[str, str], *args: str) -> str:
    return subprocess.run(
        args, capture_output=True, text=True, env=env, check=True
    ).stdout.rstrip("\n")


@pytest.fixture
def anu(tmp_path: Path) -> tuple[Path, dict[str, str]]:
    """The fixture anu vault with a bare remote, and an environment that
    registers it and keeps every state file in tmp_path."""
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
        # oncall is a uv script: in the test's HOME it uses the real cache
        # and Pythons, so it starts without a download.
        "UV_CACHE_DIR": run(dict(os.environ), str(UV), "cache", "dir"),
        "UV_PYTHON_INSTALL_DIR": run(dict(os.environ), str(UV), "python", "dir"),
    }
    vault, remote = tmp_path / "anu", tmp_path / "anu.git"
    shutil.copytree(FIXTURE, vault)
    run(env, "git", "init", "-q", "--bare", str(remote))
    run(env, "git", "init", "-q", str(vault))
    run(env, "git", "-C", str(vault), "add", ".")
    run(env, "git", "-C", str(vault), "commit", "-q", "-m", "fixture")
    run(env, "git", "-C", str(vault), "remote", "add", "origin", str(remote))
    run(env, "git", "-C", str(vault), "push", "-q", "-u", "origin", "main")
    (tmp_path / "vaults.toml").write_text(f'[vaults]\nanu = "{vault}"\n')
    return vault, env


@pytest.fixture
def home(tmp_path: Path) -> Path:
    """A HOME whose ~/.dotfiles is this repo and whose ~/.local/bin holds wiz,
    uv and a mise that records each page instead of sending it: oncall, and
    launchd-run, put all three ahead of the PATH they are given."""
    home = tmp_path / "home"
    bin_dir = home / ".local" / "bin"
    bin_dir.mkdir(parents=True)
    (bin_dir / "wiz").symlink_to(str(WIZ))
    (bin_dir / "uv").symlink_to(str(UV))
    (home / ".dotfiles").symlink_to(ROOT)
    mise = bin_dir / "mise"
    mise.write_text(
        "#!/bin/sh\ncat >/dev/null\n"
        f'[ ! -e "{tmp_path}/pushover-down" ] || exit 1\n'
        f'echo "$@" >>"{tmp_path}/pages"\n'
    )
    mise.chmod(0o755)
    return home


def pages(tmp_path: Path) -> list[str]:
    path = tmp_path / "pages"
    return path.read_text().splitlines() if path.exists() else []


def oncall_log(env: dict[str, str]) -> str:
    return (Path(env["XDG_STATE_HOME"]) / "oncall" / "oncall.log").read_text()


def stamp(env: dict[str, str], key: str) -> Path:
    """Where oncall records when this host last reported the key."""
    return Path(env["XDG_STATE_HOME"]) / "oncall" / f"{key}.filed"


def reported(env: dict[str, str], key: str, at: int = 0) -> None:
    """Have this host on record as reporting the key, at an epoch second
    (by default long enough ago to report again)."""
    stamp(env, key).parent.mkdir(parents=True, exist_ok=True)
    stamp(env, key).write_text(f"{at} filed\n{key}\n")


def bot_tasks(vault: Path) -> list[Path]:
    return sorted((vault / "tasks").glob("*-backup-failed.md"))


def link_to_a_bot_task(vault: Path, env: dict[str, str]) -> None:
    (vault / "tasks" / "2026-01-09-look-into-backups.md").write_text(
        "---\ntitle: Look into backups\nstatus: open\n---\n\n"
        f"See [[tasks/{bot_tasks(vault)[0].stem}]].\n"
    )
    run(env, "git", "-C", str(vault), "add", ".")
    run(env, "git", "-C", str(vault), "commit", "-q", "-m", "link")


def unit_oncall_clear(env: dict[str, str]) -> str:
    """Clear the unit as a success would, returning oncall's log."""
    run(env, str(ROOT / "bin" / "unit-oncall"), "clear", UNIT)
    return oncall_log(env)


def test_unit_oncall_deletes_and_shares_a_recovered_units_tasks(
    anu: tuple[Path, dict[str, str]],
) -> None:
    vault, env = anu
    assert len(bot_tasks(vault)) == 2
    log = unit_oncall_clear(env)
    assert bot_tasks(vault) == []
    assert "recovered; deleted tasks/" in log
    git = ("git", "-C", str(vault))
    assert run(env, *git, "status", "--porcelain") == ""
    assert run(env, *git, "log", "-1", "--format=%s") == f"oncall: {UNIT} recovered"
    assert run(env, *git, "rev-parse", "HEAD") == run(
        env, *git, "rev-parse", "origin/main"
    )


def test_unit_oncall_keeps_tasks_something_links_to(
    anu: tuple[Path, dict[str, str]],
) -> None:
    vault, env = anu
    link_to_a_bot_task(vault, env)
    log = unit_oncall_clear(env)
    assert len(bot_tasks(vault)) == 2
    assert "recovered, but FAILED to delete tasks/" in log
    assert run(env, "git", "-C", str(vault), "log", "-1", "--format=%s") == "link"


def launchd_run_recover(home: Path, env: dict[str, str]) -> str:
    """Run a succeeding job, as launchd would, returning oncall's log."""
    run(
        {**env, "HOME": str(home)},
        str(ROOT / "bin" / "launchd-run"),
        UNIT,
        "--",
        "true",
    )
    return oncall_log(env)


def test_launchd_run_deletes_a_recovered_jobs_tasks(
    anu: tuple[Path, dict[str, str]], home: Path
) -> None:
    vault, env = anu
    log = launchd_run_recover(home, env)
    assert bot_tasks(vault) == []
    assert "recovered; deleted tasks/" in log
    # anu defers its commits, which wiz due's next sync makes.
    status = run(env, "git", "-C", str(vault), "status", "--porcelain")
    assert sorted(status.splitlines()) == [
        " D tasks/2026-01-04-backup-failed.md",
        " D tasks/2026-01-05-backup-failed.md",
    ]


def test_launchd_run_keeps_tasks_something_links_to(
    anu: tuple[Path, dict[str, str]], home: Path
) -> None:
    vault, env = anu
    link_to_a_bot_task(vault, env)
    log = launchd_run_recover(home, env)
    assert len(bot_tasks(vault)) == 2
    assert "FAILED to delete tasks/" in log


def oncall_file(env: dict[str, str], home: Path, body: str, *args: str) -> str:
    return subprocess.run(
        [str(ROOT / "bin" / "oncall"), "file", *args],
        input=body,
        capture_output=True,
        text=True,
        env={**env, "HOME": str(home)},
        check=True,
    ).stdout.strip()


def test_oncall_writes_once_a_day_onto_one_task(
    anu: tuple[Path, dict[str, str]], home: Path, tmp_path: Path
) -> None:
    vault, env = anu
    title = "sweep.service failed on weddle"
    args = ("-t", "oncall", "sweep.service", title)
    first = oncall_file(env, home, "First failure.", *args)
    assert oncall_file(env, home, "Minutes later.", *args) == ""
    assert len(pages(tmp_path)) == 1
    reported(env, "sweep.service")
    assert oncall_file(env, home, "A day on.", *args) == first
    assert oncall_file(env, home, "Soon after.", *args) == ""
    text = (vault / first).read_text()
    assert "tags: [bot, oncall]" in text or "- oncall" in text
    assert text.rstrip().endswith("First failure.\n\nA day on.")
    assert len(pages(tmp_path)) == 2
    git = ("git", "-C", str(vault))
    assert run(env, *git, "status", "--porcelain") == ""
    assert run(env, *git, "rev-parse", "HEAD") == run(
        env, *git, "rev-parse", "origin/main"
    )


def test_oncall_pages_again_until_a_page_goes(
    anu: tuple[Path, dict[str, str]], home: Path, tmp_path: Path
) -> None:
    """A page lost to an outage is sent at the key's next call, onto the task
    already filed, and once it has gone the day's quiet holds."""
    vault, env = anu
    args = ("-t", "oncall", "sweep.service", "sweep.service failed on weddle")
    (tmp_path / "pushover-down").touch()
    task = oncall_file(env, home, "First failure.", *args)
    assert oncall_file(env, home, "Still offline.", *args) == ""
    assert pages(tmp_path) == []
    (tmp_path / "pushover-down").unlink()
    assert oncall_file(env, home, "Back online.", *args) == ""
    assert oncall_file(env, home, "Minutes later.", *args) == ""
    assert len(pages(tmp_path)) == 1
    assert (vault / task).read_text().rstrip().endswith("First failure.")


def test_oncall_pages_again_when_it_could_neither_file_nor_page(
    anu: tuple[Path, dict[str, str]], home: Path, tmp_path: Path
) -> None:
    _vault, env = anu
    (tmp_path / "vaults.toml").write_text("[vaults]\n")
    oncall = [str(ROOT / "bin" / "oncall"), "file", "-n", "wiz-due", "wiz-due failed"]
    (tmp_path / "pushover-down").touch()
    for down in (True, False, False):
        if not down:
            (tmp_path / "pushover-down").unlink(missing_ok=True)
        subprocess.run(
            oncall,
            input="Failed.",
            text=True,
            env={**env, "HOME": str(home)},
            check=False,
        )
    assert len(pages(tmp_path)) == 1


def test_oncall_waits_for_the_nth_call_in_a_row(
    anu: tuple[Path, dict[str, str]], home: Path, tmp_path: Path
) -> None:
    vault, env = anu
    args = ("-n", "-c", "3", "mail.service", "mail failed")
    for _ in range(2):
        assert oncall_file(env, home, "A blip.", *args) == ""
    run(
        {**env, "HOME": str(home)},
        str(ROOT / "bin" / "oncall"),
        "clear",
        "mail.service",
    )
    for _ in range(2):
        assert oncall_file(env, home, "Another.", *args) == ""
    assert pages(tmp_path) == []
    task = oncall_file(env, home, "The third.", *args)
    assert (vault / task).read_text().rstrip().endswith("The third.")
    assert len(pages(tmp_path)) == 1


def test_oncall_keep_clears_the_keys_no_longer_reported(
    anu: tuple[Path, dict[str, str]], home: Path
) -> None:
    vault, env = anu
    oncall = str(ROOT / "bin" / "oncall")
    env = {**env, "HOME": str(home)}
    tasks = {
        key: oncall_file(env, home, "Broken.", "-n", "-q", key, f"{key} is broken")
        for key in ("health:a", "health:b", "ci:a")
    }
    oncall_file(env, home, "Once.", "-n", "-c", "2", "health:c", "health:c is broken")
    run(env, oncall, "keep", "-n", "health:", "health:b")
    assert not (vault / tasks["health:a"]).exists()
    assert (vault / tasks["health:b"]).exists()
    assert (vault / tasks["ci:a"]).exists()
    # health:c's count went too, so its next report is the first again.
    assert oncall_file(env, home, "Again.", "-n", "-c", "2", "health:c", "x") == ""


def test_oncall_quiet_files_without_paging(
    anu: tuple[Path, dict[str, str]], home: Path, tmp_path: Path
) -> None:
    vault, env = anu
    task = oncall_file(
        env, home, "A finding.", "-q", "-n", "comp4020-fly-sweep", "fly-sweep findings"
    )
    assert (vault / task).exists()
    assert pages(tmp_path) == []


def test_oncall_pages_when_it_cannot_file_the_task(
    anu: tuple[Path, dict[str, str]], home: Path, tmp_path: Path
) -> None:
    """A host without the anu vault (watson) still gets word to Ben, even for
    a quiet key, and once per re-arm."""
    vault, env = anu
    (tmp_path / "vaults.toml").write_text("[vaults]\n")
    for body in ("First failure.", "Second failure."):
        result = subprocess.run(
            [
                str(ROOT / "bin" / "oncall"),
                "file",
                "-q",
                "-n",
                "wiz-due",
                "wiz-due failed",
            ],
            input=body,
            capture_output=True,
            text=True,
            env={**env, "HOME": str(home)},
            check=False,
        )
        assert result.returncode == 1
    assert len(pages(tmp_path)) == 1
    assert "(no task filed)" in pages(tmp_path)[0]
    assert "FAILED to file a task" in oncall_log(env)
    # With no vault there is nothing to clear, and nothing to log about it.
    before = oncall_log(env)
    oncall = str(ROOT / "bin" / "oncall")
    run({**env, "HOME": str(home)}, oncall, "clear", "-n", "push-to-weddle")
    run({**env, "HOME": str(home)}, oncall, "keep", "-n", "wiz:")
    assert oncall_log(env) == before
    # Once the vault is back the next report files, without a second page.
    (tmp_path / "vaults.toml").write_text(f'[vaults]\nanu = "{vault}"\n')
    task = oncall_file(env, home, "Third failure.", "-n", "wiz-due", "wiz-due failed")
    assert (vault / task).exists()
    assert len(pages(tmp_path)) == 1


def test_oncall_pages_again_when_a_recovered_key_fails_without_the_vault(
    anu: tuple[Path, dict[str, str]], home: Path, tmp_path: Path
) -> None:
    """On a host without the anu vault (watson), keep forgets a key that has
    recovered, so its next failure pages the same day."""
    _, env = anu
    (tmp_path / "vaults.toml").write_text("[vaults]\n")
    env = {**env, "HOME": str(home)}
    oncall, key = str(ROOT / "bin" / "oncall"), "wiz:watson:lx:mail"

    def fail() -> int:
        subprocess.run(
            [oncall, "file", "-n", key, "lx:mail failed"],
            input="Broken.",
            capture_output=True,
            text=True,
            env=env,
            check=False,
        )
        return len(pages(tmp_path))

    assert fail() == 1
    run(env, oncall, "keep", "-n", "wiz:watson:", key)
    assert fail() == 1
    run(env, oncall, "keep", "-n", "wiz:watson:")
    assert fail() == 2


def test_oncall_always_pages_each_finding_onto_one_task(
    anu: tuple[Path, dict[str, str]], home: Path, tmp_path: Path
) -> None:
    _, env = anu
    args = ("-a", "-n", "comp4020-fly-sweep", "fly-sweep findings")
    first = oncall_file(env, home, "One app.", *args)
    assert oncall_file(env, home, "Another app.", *args) == first
    assert len(pages(tmp_path)) == 2


def test_unit_oncall_adds_to_the_open_task_a_day_on(
    anu: tuple[Path, dict[str, str]], home: Path, tmp_path: Path
) -> None:
    """A unit still failing a day after its first failure re-pages onto its
    open task rather than filing a second; failures in between write nothing."""
    vault, env = anu
    env = {**env, "HOME": str(home)}
    unit = "daily.service"
    fail = (str(ROOT / "bin" / "unit-oncall"), "fail", unit)
    run(env, *fail)
    run(env, *fail)
    reported(env, unit)
    run(env, *fail)
    tasks = sorted((vault / "tasks").glob("*-daily-service-failed*.md"))
    assert len(tasks) == 1
    assert tasks[0].read_text().count("Filed automatically by unit-oncall") == 2
    assert len(pages(tmp_path)) == 2


def test_unit_oncall_quiet_first_waits_for_the_second_failure_in_a_row(
    anu: tuple[Path, dict[str, str]], home: Path, tmp_path: Path
) -> None:
    vault, env = anu
    env = {**env, "HOME": str(home), "QUIET_FIRST": "1"}
    unit = "mail.service"
    fail = (str(ROOT / "bin" / "unit-oncall"), "fail", unit)
    tasks = lambda: sorted((vault / "tasks").glob("*-mail-service-failed*.md"))
    run(env, *fail)
    run(env, str(ROOT / "bin" / "unit-oncall"), "clear", unit)
    run(env, *fail)
    assert pages(tmp_path) == [] and tasks() == []
    run(env, *fail)
    run(env, *fail)
    assert len(pages(tmp_path)) == 1
    assert len(tasks()) == 1


def test_launchd_run_reports_the_third_failure_in_a_row(
    anu: tuple[Path, dict[str, str]], home: Path, tmp_path: Path
) -> None:
    vault, env = anu
    env = {**env, "HOME": str(home)}
    job = "push-to-weddle"
    tasks = lambda: sorted((vault / "tasks").glob("*-push-to-weddle-failed*.md"))
    for expected in (0, 0, 1, 1):
        result = subprocess.run(
            [str(ROOT / "bin" / "launchd-run"), job, "--", "false"],
            capture_output=True,
            text=True,
            env=env,
            check=False,
        )
        assert result.returncode == 1
        assert len(tasks()) == expected
    assert len(pages(tmp_path)) == 1
    run(env, str(ROOT / "bin" / "launchd-run"), job, "--", "true")
    assert tasks() == []


NOTES_CONFIG = """format: 1
name: notes
sync:
  commit: deferred
default_role: anyone
workflows:
  open: workflows
  admin: workflows/commands
"""
# Due at once, as it has never run, then not again for a year. It fails until
# the file beside the vault exists.
FLAKY = """---
title: Flaky
trigger: {schedule: "0 0 1 1 *"}
command: sh -c 'test -e ../mended || { echo going wrong; exit 3; }'
---
"""


@pytest.fixture
def notes(
    anu: tuple[Path, dict[str, str]], home: Path, tmp_path: Path
) -> tuple[Path, dict[str, str]]:
    """A second registered vault with a failing scheduled workflow, and the
    environment the scheduler gives wiz-due."""
    _, env = anu
    env = {
        **env,
        "HOME": str(home),
        "PATH": f"{ROOT / 'bin'}{os.pathsep}{env['PATH']}",
        "WIZ_STATE": str(tmp_path / "wiz-state"),
    }
    vault, remote = tmp_path / "notes", tmp_path / "notes.git"
    (vault / "workflows" / "commands").mkdir(parents=True)
    shutil.copytree(FIXTURE / "_types", vault / "_types")
    (vault / "mdbase.yaml").write_text(NOTES_CONFIG)
    (vault / "workflows" / "commands" / "flaky.md").write_text(FLAKY)
    run(env, "git", "init", "-q", "--bare", str(remote))
    run(env, "git", "init", "-q", str(vault))
    run(env, "git", "-C", str(vault), "add", ".")
    run(env, "git", "-C", str(vault), "commit", "-q", "-m", "fixture")
    run(env, "git", "-C", str(vault), "remote", "add", "origin", str(remote))
    run(env, "git", "-C", str(vault), "push", "-q", "-u", "origin", "main")
    with (tmp_path / "vaults.toml").open("a") as registry:
        registry.write(f'notes = "{vault}"\n')
    return vault, env


def keyed(env: dict[str, str], key: str) -> list[str]:
    """The open tasks with the key."""
    return run(
        env, "wiz", "query", "anu", f'unit == "{key}" && status == "open"'
    ).splitlines()


def test_wiz_due_keeps_a_task_for_a_failed_workflow_until_a_run_succeeds(
    notes: tuple[Path, dict[str, str]], tmp_path: Path
) -> None:
    _, env = notes
    wiz_due = str(ROOT / "bin" / "wiz-due")
    key = f"wiz:{run(env, 'hostname', '-s')}:notes:flaky"
    said = run(env, wiz_due)
    assert "FAILED " + key in said
    # The failure's log lines are fenced, so Markdown keeps them apart.
    assert said.count("\n~~~") == 2
    # The next poll has nothing to run, and the workflow is still broken.
    run(env, wiz_due)
    [task] = keyed(env, key)
    assert "flaky failed on" in task
    assert len(pages(tmp_path)) == 1
    (tmp_path / "mended").touch()
    run(env, "wiz", "run", "notes", "flaky")
    run(env, wiz_due)
    assert keyed(env, key) == []


def test_wiz_due_reports_a_vault_that_wont_sync_on_the_second_poll(
    notes: tuple[Path, dict[str, str]], tmp_path: Path
) -> None:
    vault, env = notes
    wiz_due = str(ROOT / "bin" / "wiz-due")
    (tmp_path / "mended").touch()
    key = f"wiz:{run(env, 'hostname', '-s')}:notes"
    remote = run(env, "git", "-C", str(vault), "remote", "get-url", "origin")
    git = ("git", "-C", str(vault), "remote", "set-url", "origin")
    run(env, *git, str(tmp_path / "gone.git"))
    run(env, wiz_due)
    assert keyed(env, key) == []
    run(env, wiz_due)
    assert len(keyed(env, key)) == 1
    run(env, *git, remote)
    run(env, wiz_due)
    assert keyed(env, key) == []


def test_wiz_due_fails_when_wiz_says_nothing_readable(
    notes: tuple[Path, dict[str, str]], tmp_path: Path
) -> None:
    _, env = notes
    (tmp_path / "vaults.toml").write_text("not toml")
    result = subprocess.run(
        [str(ROOT / "bin" / "wiz-due")],
        capture_output=True,
        text=True,
        env=env,
        check=False,
    )
    assert result.returncode == 1
    assert "couldn't read what wiz due and wiz sync said" in result.stderr


if __name__ == "__main__":
    raise SystemExit(pytest.main([__file__, "-q", "-n", "auto"]))
