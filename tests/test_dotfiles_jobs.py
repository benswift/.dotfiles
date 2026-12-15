#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""`dotfiles jobs` and doctor's job check, on both platforms.

Each test runs the real bin/dotfiles from a scratch checkout whose HOST_JOBS
is set through the private overlay's hook, with stand-ins on PATH for uname,
systemctl and launchctl that keep the enabled units and loaded jobs in files
and log every call that changes something."""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
from pathlib import Path

import pytest

REPO = Path(__file__).parent.parent

FAKES = {
    "uname": 'echo "$FAKE_OS"',
    "id": "echo 501",
    "systemctl": """
        shift # --user
        verb="$1"
        shift
        case "$verb" in
        is-enabled)
            for unit; do :; done
            if grep -qx "$unit" "$FAKE_STATE/enabled" 2>/dev/null; then
                echo enabled
            else
                echo linked
                exit 1
            fi
            ;;
        enable)
            shift # --now
            echo "enable $*" >>"$FAKE_STATE/log"
            printf '%s\\n' "$@" >>"$FAKE_STATE/enabled"
            ;;
        *) echo "$verb $*" >>"$FAKE_STATE/log" ;;
        esac
    """,
    "launchctl": """
        verb="$1"
        shift
        case "$verb" in
        print) grep -qx "${1##*/}" "$FAKE_STATE/loaded" 2>/dev/null ;;
        bootout)
            echo "bootout $*" >>"$FAKE_STATE/log"
            grep -qx "${1##*/}" "$FAKE_STATE/loaded" 2>/dev/null || exit 3
            grep -vx "${1##*/}" "$FAKE_STATE/loaded" >"$FAKE_STATE/loaded.new"
            mv "$FAKE_STATE/loaded.new" "$FAKE_STATE/loaded"
            ;;
        bootstrap)
            echo "bootstrap $*" >>"$FAKE_STATE/log"
            label=$(basename "$2" .plist)
            grep -qx "$label" "$FAKE_STATE/loaded" 2>/dev/null && exit 5
            echo "$label" >>"$FAKE_STATE/loaded"
            ;;
        esac
    """,
}


class Host:
    def __init__(self, tmp_path: Path, os_name: str) -> None:
        self.root = tmp_path / "dotfiles"
        self.home = tmp_path / "home"
        self.state = tmp_path / "state"
        self.agents = self.home / "Library" / "LaunchAgents"
        fakes = tmp_path / "fakes"
        for directory in (self.home, self.state, fakes, self.root / "private"):
            directory.mkdir(parents=True)
        shutil.copytree(REPO / "lib", self.root / "lib")
        (self.root / "bin").mkdir()
        shutil.copy(REPO / "bin" / "dotfiles", self.root / "bin")
        for name, body in FAKES.items():
            fake = fakes / name
            fake.write_text(f"#!/bin/sh\n{body}\n")
            fake.chmod(0o755)
        self.env = {
            **os.environ,
            "PATH": f"{fakes}:{os.environ['PATH']}",
            "HOME": str(self.home),
            "DOTFILES_DIR": str(self.root),
            "FAKE_OS": os_name,
            "FAKE_STATE": str(self.state),
        }

    def manifest(self, jobs: list[str], links: list[str] | None = None) -> None:
        quoted = " ".join(f'"{link}"' for link in links or [])
        (self.root / "private" / "manifest.sh").write_text(
            f"HOST_JOBS=({' '.join(jobs)})\nSYMLINK_MANIFEST=({quoted})\n"
        )

    def plist(self, label: str, body: str = "v1") -> str:
        path = self.root / "launchd" / f"{label}.plist"
        path.parent.mkdir(exist_ok=True)
        path.write_text(body)
        return f"launchd/{label}.plist"

    def jobs(self) -> None:
        run = [str(self.root / "bin" / "dotfiles"), "jobs"]
        subprocess.run(run, env=self.env, capture_output=True, check=True)

    def check(self) -> str:
        script = f'source "{self.root}/bin/dotfiles"; check_jobs; echo "failed: $fail"'
        return subprocess.run(
            ["bash", "-c", script],
            env=self.env,
            capture_output=True,
            text=True,
            check=True,
        ).stdout

    def calls(self) -> list[str]:
        log = self.state / "log"
        lines = log.read_text().splitlines() if log.exists() else []
        log.unlink(missing_ok=True)
        return lines


@pytest.fixture
def linux(tmp_path: Path) -> Host:
    return Host(tmp_path, "Linux")


@pytest.fixture
def mac(tmp_path: Path) -> Host:
    return Host(tmp_path, "Darwin")


def test_linux_reloads_units_and_enables_only_what_is_not_enabled(linux: Host) -> None:
    linux.manifest(["old.timer", "new.timer"])
    (linux.state / "enabled").write_text("old.timer\n")

    linux.jobs()

    assert linux.calls() == ["daemon-reload ", "enable new.timer"]
    linux.jobs()
    assert linux.calls() == ["daemon-reload "]


def test_linux_doctor_reports_a_missing_job_and_an_unlisted_one(linux: Host) -> None:
    units = ["mine.timer", "mine.service", "other.timer", "tmpl@.service"]
    links = [f"systemd/user/{unit}:~/.config/systemd/user/{unit}" for unit in units]
    links.append(
        "systemd/user/x.service.d/oncall.conf:~/.config/systemd/user/x.service.d/oncall.conf"
    )
    linux.manifest(["mine.timer", "absent.timer"], links)
    (linux.state / "enabled").write_text(
        "mine.timer\nother.timer\ntmpl@.service\noncall.conf\n"
    )

    report = linux.check()

    assert "mine.timer enabled\n" in report
    assert "absent.timer not enabled" in report
    assert "other.timer enabled, but not one of this host's jobs" in report
    assert "failed: 2" in report


def test_mac_installs_a_job_once_and_reloads_it_when_its_plist_changes(
    mac: Host,
) -> None:
    mac.manifest([mac.plist("com.benswift.job")])
    installed = mac.agents / "com.benswift.job.plist"

    mac.jobs()

    assert installed.read_text() == "v1"
    assert mac.calls() == [
        "bootout gui/501/com.benswift.job",
        f"bootstrap gui/501 {installed}",
    ]
    mac.jobs()
    assert mac.calls() == []

    mac.plist("com.benswift.job", "v2")
    mac.jobs()

    assert installed.read_text() == "v2"
    assert mac.calls() == [
        "bootout gui/501/com.benswift.job",
        f"bootstrap gui/501 {installed}",
    ]


def test_mac_loads_a_job_whose_plist_is_in_place_but_not_loaded(mac: Host) -> None:
    mac.manifest([mac.plist("com.benswift.job")])
    mac.agents.mkdir(parents=True)
    (mac.agents / "com.benswift.job.plist").write_text("v1")

    mac.jobs()

    assert (mac.state / "loaded").read_text() == "com.benswift.job\n"


def test_mac_doctor_reports_a_missing_job_and_an_unlisted_one(mac: Host) -> None:
    mac.manifest([mac.plist("com.benswift.job")])
    mac.agents.mkdir(parents=True)
    (mac.agents / "com.benswift.retired.plist").write_text("old")

    report = mac.check()

    assert "com.benswift.job not installed" in report
    assert "com.benswift.retired installed, but not one of this host's jobs" in report
    assert "failed: 2" in report


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, "-n", "auto", "-q"]))
