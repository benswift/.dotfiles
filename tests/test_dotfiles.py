#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""bin/dotfiles: what a manifest gives a machine, and the steps that get it there.

Most tests build a scratch checkout and home and call the tool's own functions.
The job tests put stand-ins for systemctl and launchctl on PATH, which keep the
enabled units and loaded jobs in files and log every call that changes
something.
"""

from __future__ import annotations

import datetime as dt
import importlib.machinery
import importlib.util
import json
import os
import plistlib
import subprocess
import sys
import time
from pathlib import Path
from typing import Any

import pytest

REPO = Path(__file__).parent.parent
SCRIPT = REPO / "bin" / "dotfiles"
_loader = importlib.machinery.SourceFileLoader("dotfiles", str(SCRIPT))
_spec = importlib.util.spec_from_loader("dotfiles", _loader, origin=str(SCRIPT))
assert _spec is not None and _spec.loader is not None
mod = importlib.util.module_from_spec(_spec)
sys.modules["dotfiles"] = mod
_spec.loader.exec_module(mod)

FAKES = {
    "systemctl": """
        shift # --user
        verb="$1"
        shift
        case "$verb" in
        show)
            case "$*" in *LoadState*)
                for unit; do :; done
                [ -f "$HOME/.config/systemd/user/$unit" ] && echo loaded || echo not-found
                exit 0
                ;;
            esac
            for arg; do
                case "$arg" in -p | Id | UnitFileState | NeedDaemonReload | *\\**) continue ;; esac
                state=linked stale=no
                grep -qx "$arg" "$FAKE_STATE/enabled" 2>/dev/null && state=enabled
                grep -qx "$arg" "$FAKE_STATE/stale" 2>/dev/null && stale=yes
                printf 'Id=%s\\nUnitFileState=%s\\nNeedDaemonReload=%s\\n\\n' "$arg" "$state" "$stale"
            done
            ;;
        enable)
            shift # --now
            echo "enable $*" >>"$FAKE_STATE/log"
            printf '%s\\n' "$@" >>"$FAKE_STATE/enabled"
            ;;
        daemon-reload)
            echo daemon-reload >>"$FAKE_STATE/log"
            : >"$FAKE_STATE/stale"
            ;;
        esac
    """,
    "launchctl": """
        verb="$1"
        shift
        case "$verb" in
        print)
            grep -qx "${1##*/}" "$FAKE_STATE/loaded" 2>/dev/null || exit 113
            # As launchd shows a job with a run in progress.
            [ -f "$FAKE_STATE/pid.${1##*/}" ] &&
                printf '\tstate = running\n\tpid = %s\n' "$(cat "$FAKE_STATE/pid.${1##*/}")"
            exit 0
            ;;
        bootout)
            echo "bootout ${1##*/}" >>"$FAKE_STATE/log"
            grep -qx "${1##*/}" "$FAKE_STATE/loaded" 2>/dev/null || exit 3
            grep -vx "${1##*/}" "$FAKE_STATE/loaded" >"$FAKE_STATE/loaded.new"
            mv "$FAKE_STATE/loaded.new" "$FAKE_STATE/loaded"
            ;;
        bootstrap)
            label=$(basename "$2" .plist)
            echo "bootstrap $label" >>"$FAKE_STATE/log"
            grep -qx "$label" "$FAKE_STATE/loaded" 2>/dev/null && exit 5
            echo "$label" >>"$FAKE_STATE/loaded"
            ;;
        esac
    """,
}


class Box:
    """A scratch checkout, home and command stand-ins for one machine."""

    def __init__(self, tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> None:
        self.checkout = tmp_path / "dotfiles"
        self.home = tmp_path / "home"
        self.fake_state = tmp_path / "fake-state"
        fakes = tmp_path / "fakes"
        for directory in (self.checkout, self.home, self.fake_state, fakes):
            directory.mkdir()
        for name, body in FAKES.items():
            fake = fakes / name
            fake.write_text(f"#!/bin/sh\n{body}\n")
            fake.chmod(0o755)
        monkeypatch.setenv("PATH", f"{fakes}:{os.environ['PATH']}")
        monkeypatch.setenv("FAKE_STATE", str(self.fake_state))
        self.system = "linux"

    @property
    def machine(self) -> Any:
        state = self.home / ".local/state/dotfiles"
        return mod.Machine("box", self.system, self.home, self.checkout, state)

    def file(self, relative: str, content: str = "") -> Path:
        path = self.checkout / relative
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content)
        return path

    def manifest(self, toml: str, *, overlay: bool = False) -> None:
        self.file("private/manifest.toml" if overlay else "manifest.toml", toml)

    def links(self, *entries: str) -> None:
        """A manifest of plain "source:target" links, with the sources created."""
        lines = ["[links]"]
        for entry in entries:
            source, _, target = entry.partition(":")
            self.file(source)
            lines.append(f'"{target}" = "{source}"')
        self.manifest("\n".join(lines))

    @property
    def desired(self) -> Any:
        return mod.resolve(mod.manifests(self.machine), self.machine)

    def link(self) -> bool:
        return mod.link(self.machine, self.desired)

    def jobs(self) -> bool:
        return mod.jobs(self.machine, self.desired)

    def calls(self) -> list[str]:
        log = self.fake_state / "log"
        lines = log.read_text().splitlines() if log.exists() else []
        log.unlink(missing_ok=True)
        return lines

    def set(self, name: str, *entries: str) -> None:
        (self.fake_state / name).write_text("".join(f"{entry}\n" for entry in entries))


@pytest.fixture
def box(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> Box:
    return Box(tmp_path, monkeypatch)


# --- The manifest ---------------------------------------------------------


def test_a_machine_gets_its_top_level_os_and_host_tables(box: Box) -> None:
    for name in ("all", "linux", "mac", "mine", "theirs"):
        box.file(name)
    box.manifest("""
        [links]
        "~/.all" = "all"
        [linux.links]
        "~/.linux" = "linux"
        [macos.links]
        "~/.mac" = "mac"
        [host.box]
        jobs = ["mine.timer"]
        [host.box.links]
        "~/.mine" = "mine"
        [host.other]
        jobs = ["theirs.timer"]
        [host.other.links]
        "~/.theirs" = "theirs"
    """)

    desired = box.desired

    assert {link.target.name for link in desired.links} == {".all", ".linux", ".mine"}
    assert desired.units == ("mine.timer",)


def test_a_tree_links_each_file_under_it(box: Box) -> None:
    box.file("units/a.timer")
    box.file("units/b.service.d/oncall.conf")
    box.manifest('[trees]\n"~/.config/units" = "units"')

    targets = {link.target: link.source for link in box.desired.links}

    assert targets == {
        box.home / ".config/units/a.timer": box.checkout / "units/a.timer",
        box.home / ".config/units/b.service.d/oncall.conf": box.checkout
        / "units/b.service.d/oncall.conf",
    }


def test_the_overlay_adds_to_the_manifest_from_its_own_directory(box: Box) -> None:
    box.links("zshrc:~/.zshrc")
    box.file("private/mail/msmtprc")
    box.manifest('[links]\n"~/.msmtprc" = "mail/msmtprc"', overlay=True)

    sources = {link.target.name: link.source for link in box.desired.links}

    assert sources[".msmtprc"] == box.checkout / "private/mail/msmtprc"
    assert sources[".zshrc"] == box.checkout / "zshrc"


@pytest.mark.parametrize(
    ("toml", "complaint"),
    [
        ('[links]\n"~/.a" = "absent"', "source absent does not exist"),
        ('[links]\n"/etc/a" = "here"', "should start with ~/"),
        ('[links]\n"~/.a" = "here"\n[linux.links]\n"~/.a" = "here"', "listed twice"),
        ('[links]\n"~/.a" = { source = "here", backup = true }', "should be a source"),
        ('[link]\n"~/.a" = "here"', "unknown key 'link'"),
        ('[host.box]\nunits = ["a.timer"]', "unknown key 'units'"),
        ('jobs = ["launchd/a.plist"]', "source launchd/a.plist does not exist"),
        ('[macos]\njobs = "a.timer"', "jobs is not a list"),
    ],
)
def test_a_manifest_mistake_is_named(box: Box, toml: str, complaint: str) -> None:
    box.file("here")
    box.manifest(toml)

    with pytest.raises(mod.ManifestError, match=complaint):
        _ = box.desired


def test_a_job_for_the_wrong_os_is_refused(box: Box) -> None:
    box.file("launchd/com.benswift.job.plist")
    box.manifest('[host.box]\njobs = ["launchd/com.benswift.job.plist"]')

    with pytest.raises(mod.ManifestError, match="on Linux"):
        _ = box.desired


@pytest.mark.parametrize(
    ("host", "system"),
    [("weddle", "linux"), ("daysy", "macos"), ("watson", "macos"), ("new", "linux")],
)
def test_the_repo_manifests_resolve_for_every_host(
    tmp_path: Path, host: str, system: str
) -> None:
    machine = mod.Machine(host, system, tmp_path, REPO, tmp_path / "state")

    desired = mod.resolve(mod.manifests(machine), machine)

    assert desired.links
    assert desired.units if system == "linux" else desired.plists
    for merge in desired.merges:
        enforced, seed = mod.layers(merge)
        assert not (enforced.keys() & seed.keys()) - {"$schema"}, merge.enforced


# --- Links ----------------------------------------------------------------


def test_link_makes_missing_links_and_repoints_wrong_ones(box: Box) -> None:
    box.links("zshrc:~/.zshrc", "editor:~/.config/editor")
    (box.checkout / "editor").unlink()
    (box.checkout / "editor").mkdir()
    elsewhere = box.home / "elsewhere"
    elsewhere.mkdir()
    (box.home / ".config").mkdir()
    (box.home / ".config/editor").symlink_to(elsewhere)

    assert box.link()

    assert (box.home / ".zshrc").readlink() == box.checkout / "zshrc"
    assert (box.home / ".config/editor").readlink() == box.checkout / "editor"
    assert list(elsewhere.iterdir()) == []
    assert mod.plan_links(box.desired, box.machine) == []


def test_a_file_in_the_way_is_left_and_reported(
    box: Box, capsys: pytest.CaptureFixture[str]
) -> None:
    box.links("zshrc:~/.zshrc")
    (box.home / ".zshrc").write_text("mine")

    assert not box.link()

    assert (box.home / ".zshrc").read_text() == "mine"
    assert "~/.zshrc exists and is not a link" in capsys.readouterr().out


def test_a_replace_link_takes_over_a_file_and_keeps_a_changed_one(box: Box) -> None:
    box.file("hooks.json", "tracked")
    box.file("same.json", "tracked")
    box.manifest("""
        [links]
        "~/hooks.json" = { source = "hooks.json", replace = true }
        "~/same.json" = { source = "same.json", replace = true }
    """)
    (box.home / "hooks.json").write_text("rewritten by its tool")
    (box.home / "same.json").write_text("tracked")

    assert box.link()

    assert (box.home / "hooks.json").is_symlink()
    assert (box.home / "same.json").is_symlink()
    backups = [path.read_text() for path in box.home.glob("*.backup.*")]
    assert backups == ["rewritten by its tool"]


def test_a_retired_entry_loses_its_link_and_emptied_directory(box: Box) -> None:
    box.links("zshrc:~/.zshrc", "tool/conf:~/.config/tool/conf")
    box.link()

    box.links("zshrc:~/.zshrc")
    box.link()

    assert not (box.home / ".config/tool").exists()
    assert (box.home / ".zshrc").is_symlink()


def test_only_the_tools_own_links_are_pruned(box: Box) -> None:
    box.links("zshrc:~/.zshrc", "gitconfig:~/.gitconfig")
    box.link()
    by_hand = box.home / ".by-hand"
    by_hand.symlink_to(box.checkout / "zshrc")
    replaced = box.home / ".gitconfig"
    replaced.unlink()
    replaced.write_text("a real file now")

    box.links("zshrc:~/.zshrc")
    box.link()

    assert by_hand.is_symlink()
    assert replaced.read_text() == "a real file now"


def test_a_dry_run_changes_nothing(
    box: Box, capsys: pytest.CaptureFixture[str]
) -> None:
    box.links("zshrc:~/.zshrc", "gitconfig:~/.gitconfig")
    box.link()
    box.links("zshrc:~/.zshrc", "new:~/.new")

    mod.link(box.machine, box.desired, dry_run=True)

    assert "would remove stale link ~/.gitconfig" in capsys.readouterr().out
    assert (box.home / ".gitconfig").is_symlink()
    assert not (box.home / ".new").exists()
    box.link()
    assert not (box.home / ".gitconfig").exists()


# --- Merged settings ------------------------------------------------------


def test_enforced_key_replaces_the_live_value_wholesale() -> None:
    live = {"hooks": {"Stop": ["old"], "SessionEnd": ["retired"]}}
    result = mod.merge_settings(live, {"hooks": {"Stop": ["new"]}}, {})
    assert result == {"hooks": {"Stop": ["new"]}}


def test_enforced_null_deletes_the_key() -> None:
    assert mod.merge_settings({"gone": 1, "kept": 2}, {"gone": None}, {}) == {"kept": 2}


def test_seed_fills_only_absent_keys() -> None:
    seed = {"model": "sonnet", "tui": "fullscreen"}
    result = mod.merge_settings({"model": "opus"}, {}, seed)
    assert result == {"model": "opus", "tui": "fullscreen"}


def test_machine_keys_survive() -> None:
    live = {"trustedWorkspaces": ["/x"], "a": 0}
    result = mod.merge_settings(live, {"a": 1}, {"b": 2})
    assert result == {"trustedWorkspaces": ["/x"], "a": 1, "b": 2}


def test_schema_is_never_written() -> None:
    result = mod.merge_settings({}, {"$schema": "e", "a": 1}, {"$schema": "s"})
    assert result == {"a": 1}


def test_link_merges_the_layers_into_a_live_settings_file(box: Box) -> None:
    box.file("tool/settings.json", json.dumps({"hooks": "ours", "retired": None}))
    box.file("tool/settings.seed.json", json.dumps({"model": "default"}))
    box.manifest('[merges]\n"~/.tool/settings.json" = "tool/settings.json"')
    live = box.home / ".tool/settings.json"
    live.parent.mkdir()
    live.write_text(
        json.dumps({"hooks": "stale", "retired": 1, "model": "mine", "local": True})
    )

    assert box.link()

    assert json.loads(live.read_text()) == {
        "hooks": "ours",
        "model": "mine",
        "local": True,
    }
    assert oct(live.stat().st_mode & 0o777) == "0o600"
    assert mod.plan_merges(box.desired, box.machine) == []


def test_a_settings_file_that_was_once_a_link_becomes_a_file(box: Box) -> None:
    enforced = box.file("tool/settings.json", json.dumps({"hooks": "ours"}))
    box.manifest('[merges]\n"~/.tool/settings.json" = "tool/settings.json"')
    live = box.home / ".tool/settings.json"
    live.parent.mkdir()
    live.symlink_to(enforced)

    assert box.link()

    assert not live.is_symlink()
    assert json.loads(live.read_text()) == {"hooks": "ours"}
    assert json.loads(enforced.read_text()) == {"hooks": "ours"}


# --- Jobs -----------------------------------------------------------------


def units(box: Box, jobs: list[str], *files: str) -> None:
    for name in files:
        box.file(f"units/{name}")
    box.manifest(
        f'jobs = {json.dumps(jobs)}\n[trees]\n"~/.config/systemd/user" = "units"'
    )


def test_linux_enables_only_what_is_not_enabled(box: Box) -> None:
    units(box, ["old.timer", "new.timer"], "old.timer", "new.timer")
    box.set("enabled", "old.timer")

    assert box.jobs()

    assert box.calls() == ["enable new.timer"]
    assert box.jobs()
    assert box.calls() == []


def test_linux_reloads_a_unit_whose_file_changed(box: Box) -> None:
    units(box, ["a.timer"], "a.timer", "a.service", "x.service.d/oncall.conf")
    box.set("enabled", "a.timer")
    box.set("stale", "a.service", "x.service")

    steps = mod.plan_jobs(box.desired, box.machine)

    assert [step.summary for step in steps] == [
        "reload systemd's definition of a.service, x.service"
    ]
    assert box.jobs()
    assert box.calls() == ["daemon-reload"]


def test_linux_reports_a_unit_enabled_where_it_is_not_listed(
    box: Box, capsys: pytest.CaptureFixture[str]
) -> None:
    units(box, ["mine.timer"], "mine.timer", "other.timer", "tmpl@.service")
    box.set("enabled", "mine.timer", "other.timer", "tmpl@.service")

    assert not box.jobs()

    assert "other.timer is enabled, but is not one of this host's jobs" in (
        capsys.readouterr().out
    )
    assert box.calls() == []


def test_jobs_that_cannot_be_checked_are_one_outstanding_step(
    box: Box, monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]
) -> None:
    units(box, ["a.timer"], "a.timer")
    monkeypatch.setenv("PATH", str(box.home))

    assert not box.jobs()

    assert "this host's jobs can't be checked" in capsys.readouterr().out


def agents(box: Box, label: str, body: str = "v1") -> Path:
    box.system = "macos"
    box.file(f"launchd/{label}.plist", body)
    box.manifest(f'jobs = ["launchd/{label}.plist"]')
    return box.home / "Library/LaunchAgents" / f"{label}.plist"


def test_mac_installs_a_job_once_and_reloads_it_when_its_plist_changes(
    box: Box,
) -> None:
    installed = agents(box, "com.benswift.job")

    assert box.jobs()

    assert installed.read_text() == "v1"
    assert box.calls() == ["bootout com.benswift.job", "bootstrap com.benswift.job"]
    assert box.jobs()
    assert box.calls() == []

    agents(box, "com.benswift.job", "v2")
    assert box.jobs()

    assert installed.read_text() == "v2"
    assert box.calls() == ["bootout com.benswift.job", "bootstrap com.benswift.job"]


def test_mac_job_that_reloads_itself_hands_the_reload_to_a_job_of_its_own(
    box: Box,
) -> None:
    installed = agents(box, "com.benswift.job")
    assert box.jobs()
    box.calls()
    agents(box, "com.benswift.job", "v2")
    box.set("pid.com.benswift.job", str(os.getppid()))

    assert box.jobs()

    assert installed.read_text() == "v2"
    assert box.calls() == [
        "bootout com.benswift.job.reload",
        "bootstrap com.benswift.job.reload",
    ]
    helper = plistlib.loads(
        (box.machine.state / "com.benswift.job.reload.plist").read_bytes()
    )
    assert helper["RunAtLoad"]

    # What launchd then runs, without its wait for this run to finish.
    shell, flag, script = helper["ProgramArguments"]
    subprocess.run([shell, flag, script.removeprefix("sleep 30; ")], check=False)

    assert box.calls() == [
        "bootout com.benswift.job",
        "bootstrap com.benswift.job",
        "bootout com.benswift.job.reload",
    ]
    assert not mod.plan_jobs(box.desired, box.machine)
    assert not (box.machine.state / "com.benswift.job.reload.plist").exists()


def test_mac_loads_a_job_whose_plist_is_in_place_but_not_loaded(box: Box) -> None:
    installed = agents(box, "com.benswift.job")
    installed.parent.mkdir(parents=True)
    installed.write_text("v1")

    assert box.jobs()

    assert (box.fake_state / "loaded").read_text() == "com.benswift.job\n"


def test_mac_reports_a_job_installed_where_it_is_not_listed(
    box: Box, capsys: pytest.CaptureFixture[str]
) -> None:
    installed = agents(box, "com.benswift.job")
    box.jobs()
    (installed.parent / "com.benswift.retired.plist").write_text("old")

    assert not box.jobs()

    out = capsys.readouterr().out
    assert (
        "com.benswift.retired is installed, but is not one of this host's jobs" in out
    )


# --- Doctor ---------------------------------------------------------------


def test_doctor_fails_while_a_step_is_outstanding(box: Box) -> None:
    box.links("zshrc:~/.zshrc")

    before = list(mod.check_links(box.machine, box.desired))
    box.link()
    after = list(mod.check_links(box.machine, box.desired))

    assert [(result.level, result.text) for result in before] == [
        ("fail", "link ~/.zshrc -> zshrc --- run 'dotfiles link'")
    ]
    assert [result.level for result in after] == ["pass"]


SCHEDULED = """<?xml version="1.0" encoding="UTF-8"?>
<plist version="1.0"><dict>
<key>ProgramArguments</key><array><string>launchd-run</string><string>job</string></array>
<key>StartInterval</key><integer>3600</integer>
</dict></plist>
"""


def test_doctor_fails_a_mac_job_that_stopped_succeeding(box: Box) -> None:
    """launchd-run touches a stamp at each success; one long out of date means
    the job is failing or launchd no longer starts it."""
    agents(box, "com.benswift.job", SCHEDULED)
    box.jobs()
    stamp = box.home / ".local/state/launchd-run/job.ok"

    def levels() -> list[str]:
        results = mod.check_jobs(box.machine, box.desired)
        return [result.level for result in results if "succe" in result.text]

    assert levels() == ["warn"]
    stamp.parent.mkdir(parents=True)
    stamp.touch()
    assert levels() == []
    a_day_ago = time.time() - 86400
    os.utime(stamp, (a_day_ago, a_day_ago))
    assert levels() == ["fail"]


def test_a_check_that_breaks_is_one_more_failure(box: Box) -> None:
    def broken(_machine: Any, _desired: Any) -> Any:
        yield mod.ok("got this far")
        raise FileNotFoundError("no such tool")

    box.manifest("")
    results = list(mod.guarded(broken, box.machine, box.desired))

    assert [result.level for result in results] == ["pass", "fail"]
    assert "no such tool" in results[1].text


def test_the_overlays_doctor_reports_one_result_a_line(box: Box) -> None:
    (box.checkout / "private/.git").mkdir(parents=True)
    doctor = box.file(
        "private/doctor",
        "#!/bin/sh\nprintf 'pass\\tmail ok\\nwarn\\tbackup old\\nfail\\tno sasl\\noops\\n'\n",
    )
    doctor.chmod(0o755)
    box.manifest("")

    results = list(mod.check_overlay(box.machine, box.desired))

    assert [result.level for result in results] == [
        "pass",
        "pass",
        "warn",
        "fail",
        "fail",
    ]
    assert "printed something else: oops" in results[4].text


# --- The command ----------------------------------------------------------


def test_a_job_is_paused_until_its_date_and_can_be_resumed(
    box: Box, monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]
) -> None:
    monkeypatch.setenv("HOME", str(box.home))
    units = box.home / ".config/systemd/user"
    units.mkdir(parents=True)
    (units / "gigs.timer").touch()
    until = dt.date.today() + dt.timedelta(days=7)
    mod.pause(box.machine, until, ["gigs"])
    drop_in = units / "gigs.service.d/paused.conf"
    assert f"-ge {until:%Y%m%d}" in drop_in.read_text()
    assert mod.pauses(box.machine) == {"gigs": until}
    # A pause that is over is no longer listed.
    drop_in.write_text(mod.pause_drop_in(dt.date.today()))
    assert mod.pauses(box.machine) == {}
    mod.resume(box.machine, ["gigs"])
    assert not drop_in.parent.exists()


def test_nothing_is_paused_when_a_job_or_date_is_wrong(
    box: Box, monkeypatch: pytest.MonkeyPatch
) -> None:
    monkeypatch.setenv("HOME", str(box.home))
    units = box.home / ".config/systemd/user"
    units.mkdir(parents=True)
    (units / "gigs.timer").touch()
    today = dt.date.today()
    with pytest.raises(SystemExit, match="no typo.timer"):
        mod.pause(box.machine, today + dt.timedelta(days=7), ["gigs", "typo"])
    with pytest.raises(SystemExit, match="isn't in the future"):
        mod.pause(box.machine, today, ["gigs"])
    assert mod.pauses(box.machine) == {}


def test_the_command_links_the_repo_into_an_empty_home(tmp_path: Path) -> None:
    env = {**os.environ, "HOME": str(tmp_path)}
    env.pop("XDG_STATE_HOME", None)
    command = [sys.executable, str(SCRIPT), "link"]

    first = subprocess.run(command, env=env, capture_output=True, text=True, check=True)
    second = subprocess.run(
        command, env=env, capture_output=True, text=True, check=True
    )

    assert (tmp_path / ".zshrc").readlink() == REPO / "zshrc"
    assert "link ~/.zshrc -> zshrc" in first.stdout
    assert "merged settings files in place" in second.stdout


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, "-n", "auto", "-q"]))
