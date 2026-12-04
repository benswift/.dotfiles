#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
from __future__ import annotations

import importlib.machinery
import importlib.util
import os
import shutil
import subprocess
import sys
from datetime import UTC, datetime, timedelta
from pathlib import Path

import pytest

SCRIPT = Path(__file__).parent.parent / "bin" / "pkb-health"
_loader = importlib.machinery.SourceFileLoader("pkb_health", str(SCRIPT))
_spec = importlib.util.spec_from_loader("pkb_health", _loader, origin=str(SCRIPT))
assert _spec is not None and _spec.loader is not None
health = importlib.util.module_from_spec(_spec)
sys.modules["pkb_health"] = health
_spec.loader.exec_module(health)

NOW = datetime(2026, 9, 7, 7, 0).astimezone()
FOUR_HOURLY = health.Schedule(gap=timedelta(hours=4), limit=timedelta(hours=5))

ANALYZE_OUTPUT = """\
Normalized form: *-*-* 00/4:00:00
    Next elapse: Fri 2026-12-04 12:00:00 AEDT
       (in UTC): Fri 2026-12-04 01:00:00 UTC
       From now: 22min left
   Iteration #2: Fri 2026-12-04 16:00:00 AEDT
       (in UTC): Fri 2026-12-04 05:00:00 UTC
       From now: 4h 22min left
"""


def status(**overrides: object) -> health.UnitStatus:
    base: dict[str, object] = {
        "timer_active": True,
        "result": "success",
        "active_state": "inactive",
        "last_start": NOW - timedelta(hours=2, minutes=10),
        "last_exit": NOW - timedelta(hours=2),
        "last_trigger": NOW - timedelta(hours=2, minutes=10),
    }
    base.update(overrides)
    return health.UnitStatus(**base)  # type: ignore[arg-type]


def keys(problems: list[health.Problem]) -> set[str]:
    return {p.key for p in problems}


def test_healthy_unit_has_no_problems() -> None:
    assert health.evaluate_unit("job", FOUR_HOURLY, status(), NOW) == []


def test_four_hourly_job_checked_hourly_is_never_stale() -> None:
    for hour in range(1, 5):
        late = status(last_exit=NOW - timedelta(hours=hour, minutes=10))
        assert health.evaluate_unit("job", FOUR_HOURLY, late, NOW) == []


def test_stale_unit_is_reported() -> None:
    old = status(last_exit=NOW - timedelta(hours=6))
    [problem] = health.evaluate_unit("job", FOUR_HOURLY, old, NOW)
    assert problem.key == "job:stale"
    assert "6h ago" in problem.message and "limit 5h" in problem.message


def test_inactive_timer_and_failed_result() -> None:
    problems = health.evaluate_unit(
        "job",
        FOUR_HOURLY,
        status(timer_active=False, result="exit-code", active_state="failed"),
        NOW,
    )
    assert keys(problems) == {"job:timer", "job:failed"}


def test_run_within_its_limit_is_not_stale() -> None:
    running = status(
        active_state="activating",
        last_start=NOW - timedelta(hours=1),
        last_exit=NOW - timedelta(days=3),
    )
    assert health.evaluate_unit("job", FOUR_HOURLY, running, NOW) == []


def test_run_past_its_limit_is_stuck() -> None:
    hung = status(active_state="activating", last_start=NOW - timedelta(hours=7))
    [problem] = health.evaluate_unit("job", FOUR_HOURLY, hung, NOW)
    assert problem.key == "job:stuck" and "7h" in problem.message


def test_never_run() -> None:
    problems = health.evaluate_unit(
        "job", FOUR_HOURLY, status(last_exit=None, last_trigger=None), NOW
    )
    assert keys(problems) == {"job:never"}


def test_missing_timer_reports_only_the_timer() -> None:
    gone = status(timer_active=False, last_exit=None, last_trigger=None)
    assert keys(health.evaluate_unit("job", None, gone, NOW)) == {"job:timer"}


def test_active_timer_without_calendar_is_reported() -> None:
    assert keys(health.evaluate_unit("job", None, status(), NOW)) == {"job:schedule"}


def test_schedule_limit_follows_the_timer() -> None:
    start = datetime(2026, 12, 4, tzinfo=UTC)
    four_hourly = [start + timedelta(hours=4 * i) for i in range(6)]
    assert health.schedule_for(four_hourly, timedelta(minutes=2)) == health.Schedule(
        gap=timedelta(hours=4), limit=timedelta(hours=5, minutes=2)
    )
    five_minutely = [start + timedelta(minutes=5 * i) for i in range(6)]
    schedule = health.schedule_for(five_minutely, timedelta(0))
    assert schedule is not None and schedule.limit == timedelta(minutes=35)


def test_schedule_uses_the_widest_gap() -> None:
    start = datetime(2026, 12, 4, 5, tzinfo=UTC)
    twice_daily = [start, start + timedelta(hours=12), start + timedelta(hours=24)]
    weekdays = [*twice_daily, start + timedelta(days=3)]
    schedule = health.schedule_for(weekdays, timedelta(0))
    assert schedule is not None and schedule.gap == timedelta(days=2)


def test_one_elapse_has_no_schedule() -> None:
    assert health.schedule_for([NOW], timedelta(0)) is None


def test_parse_elapses_reads_utc() -> None:
    expected = [
        datetime(2026, 12, 4, 1, tzinfo=UTC),
        datetime(2026, 12, 4, 5, tzinfo=UTC),
    ]
    assert health.parse_elapses(ANALYZE_OUTPUT) == expected
    already_utc = (
        "    Next elapse: Fri 2026-12-04 01:00:00 UTC\n"
        "       From now: 22min left\n"
        "   Iteration #2: Fri 2026-12-04 05:00:00 UTC\n"
    )
    assert health.parse_elapses(already_utc) == expected


@pytest.mark.skipif(
    shutil.which("systemd-analyze") is None, reason="needs systemd-analyze"
)
def test_real_systemd_analyze_output() -> None:
    out = subprocess.run(
        ["systemd-analyze", "calendar", "--iterations=5", "*-*-* 00/4:00:00"],
        capture_output=True,
        text=True,
        check=True,
    ).stdout
    schedule = health.schedule_for(health.parse_elapses(out), timedelta(0))
    assert schedule is not None and schedule.gap == timedelta(hours=4)


def test_calendar_specs_and_timespans() -> None:
    calendar = (
        "{ OnCalendar=*-*-* 05,17:00:00 ; next_elapse=Fri 2026-12-04 17:00:00 AEDT }"
        " { OnCalendar=Sat *-*-* 09:00:00 ; next_elapse=Sat 2026-12-05 09:00:00 AEDT }"
    )
    assert health.calendar_specs(calendar) == [
        "*-*-* 05,17:00:00",
        "Sat *-*-* 09:00:00",
    ]
    assert health.parse_timespan("1h 30min") == timedelta(minutes=90)
    assert health.parse_timespan("0") == timedelta(0)
    with pytest.raises(ValueError, match="unknown timespan unit"):
        health.parse_timespan("3 fortnights")


def test_parse_systemd_time() -> None:
    when = health.parse_systemd_time("Mon 2026-09-07 07:08:24 AEST")
    assert when is not None and (when.hour, when.minute) == (7, 8)
    assert health.parse_systemd_time("") is None


def test_ssh_expect_regex_and_empty() -> None:
    check = health.SshCheck(name="proxy", command="curl", expect="^[0-9]{3}$")
    assert health.evaluate_ssh("h", check, 0, "200\n") is None
    assert health.evaluate_ssh("h", check, 0, "curl: (7) refused") is not None
    empty = health.SshCheck(
        name="failed", command="systemctl", expect_empty=True, ignore=("logrotate",)
    )
    assert (
        health.evaluate_ssh("h", empty, 0, "logrotate.service loaded failed\n") is None
    )
    problem = health.evaluate_ssh(
        "h", empty, 0, "logrotate.service failed\nfoo.service failed\n"
    )
    assert problem is not None and "foo.service" in problem.message


def test_config_round_trip(tmp_path: Path) -> None:
    cfg = tmp_path / "h.toml"
    cfg.write_text(
        '[[unit]]\nname = "a"\n'
        '[[ssh]]\nhost = "x"\n[[ssh.check]]\nname = "p"\ncommand = "true"\nexpect = "."\n'
    )
    config = health.load_config(cfg)
    assert config.units == ("a",)
    assert config.hosts["x"][0].name == "p"


@pytest.fixture
def oncall_log(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> Path:
    """A stub oncall on PATH that logs its arguments; FAIL_ONCALL makes it fail."""
    bin_dir = tmp_path / "bin"
    bin_dir.mkdir()
    log = tmp_path / "oncall.log"
    stub = bin_dir / "oncall"
    stub.write_text(
        '#!/bin/sh\ncat >/dev/null\n[ -n "$FAIL_ONCALL" ] && exit 1\n'
        f'echo "$1 $(eval echo \\${{$#}})" >>{log}\n'
    )
    stub.chmod(0o755)
    monkeypatch.setenv("PATH", f"{bin_dir}{os.pathsep}{os.environ['PATH']}")
    return log


def calls(log: Path) -> list[str]:
    return log.read_text().splitlines() if log.exists() else []


STALE = health.Problem("a:stale", "a: stale")


def test_problem_files_on_its_second_run_then_rearms_daily(oncall_log: Path) -> None:
    state, ok = health.report([STALE], health.State(), NOW)
    assert ok and calls(oncall_log) == []
    for hour in (1, 2, 24):
        state, ok = health.report([STALE], state, NOW + timedelta(hours=hour))
    assert ok and calls(oncall_log) == ["file a: stale"]
    state, ok = health.report([STALE], state, NOW + timedelta(hours=25))
    assert calls(oncall_log) == ["file a: stale", "file a: stale"]


def test_one_run_blip_never_files(oncall_log: Path) -> None:
    state, _ = health.report([STALE], health.State(), NOW)
    state, _ = health.report([], state, NOW + timedelta(hours=1))
    health.report([STALE], state, NOW + timedelta(hours=2))
    assert calls(oncall_log) == []


def test_recovered_problem_clears_its_task(oncall_log: Path) -> None:
    state, _ = health.report([STALE], health.State(), NOW)
    state, _ = health.report([STALE], state, NOW + timedelta(hours=1))
    state, ok = health.report([], state, NOW + timedelta(hours=2))
    assert ok and calls(oncall_log) == ["file a: stale", "clear health:a:stale"]
    assert state.filed == {}


def test_failed_file_is_retried_next_run(
    oncall_log: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    state, _ = health.report([STALE], health.State(), NOW)
    monkeypatch.setenv("FAIL_ONCALL", "1")
    state, ok = health.report([STALE], state, NOW + timedelta(hours=1))
    assert not ok and state.filed == {}
    monkeypatch.delenv("FAIL_ONCALL")
    state, ok = health.report([STALE], state, NOW + timedelta(hours=2))
    assert ok and calls(oncall_log) == ["file a: stale"]


def test_state_round_trip(tmp_path: Path) -> None:
    state = health.State(seen=frozenset({"a:stale"}), filed={"a:stale": NOW})
    path = tmp_path / "state.json"
    health.save_state(path, state)
    assert health.load_state(path) == state
    assert health.load_state(tmp_path / "missing.json") == health.State()


def test_ssh_timeout_is_a_problem_not_a_crash(monkeypatch: pytest.MonkeyPatch) -> None:
    def hang(*a: object, **k: object) -> None:
        raise subprocess.TimeoutExpired(cmd="ssh", timeout=60)

    monkeypatch.setattr(health.subprocess, "run", hang)
    [problem] = health.check_host("strproxy", ())
    assert problem.key == "strproxy:ssh" and "124" in problem.message


def test_render_all_ok_is_one_line() -> None:
    assert "\n" not in health.render([], 5, 3)


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, "-v", "-n", "auto"]))
