#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///

from __future__ import annotations

import json
import os
import subprocess
from pathlib import Path

import pytest

SCRIPT = Path(__file__).parents[1] / "bin" / "xtm-jam"

# Each stand-in writes down how it was called. rex's blocks are numbered in the
# order they are made.
FAKE = """#!/usr/bin/env python3
import json, os, sys
from pathlib import Path
log = Path(os.environ["CALLS"])
name, args = Path(sys.argv[0]).name, sys.argv[1:]
with log.open("a") as out:
    out.write(json.dumps([name, *args]) + "\\n")
if name == "rex":
    made = [line for line in log.read_text().splitlines() if '"--"' in line]
    block = "b%d" % len(made)
    if args[0] == "ls":
        print(json.dumps({"sessions": [{"session_id": "s1"}, {"session_id": "empty"}]}))
    elif args[:2] == ["session", "inspect"]:
        windows = json.loads(os.environ["WINDOWS"]) if args[2] == "s1" else None
        print(json.dumps({"windows": windows}))
    elif args[:2] == ["block", "call"]:
        print(json.dumps({"last_exit": {"code": 0}}))
    elif args[0] == "capture":
        print("Saved set.mov")
    elif args[0] == "new":
        print(json.dumps({"session_id": "s1", "initial_windows": [{"block_ids": [block]}]}))
    elif "--" in args:
        print(json.dumps({"block_ids": [block]}))
if args == ["status"]:
    sys.exit(int(os.environ["STATUS"]))
"""


class Setup:
    """A home directory with the tools the script calls, all stand-ins."""

    def __init__(self, home: Path) -> None:
        self.home = home
        self.calls_file = home / "calls"
        checkout = home / "projects/extemporelang/extempore"
        for tool in (
            home / "fake/rex",
            home / ".local/bin/ms",
            home / ".local/bin/claude",
            checkout / "build/extempore",
            checkout / "extras/telemetry/display.py",
        ):
            tool.parent.mkdir(parents=True, exist_ok=True)
            tool.write_text(FAKE)
            tool.chmod(0o755)

    def run(
        self,
        *args: str,
        block: str | None = None,
        running: bool = False,
        windows: dict[str, list[str]] | None = None,
    ) -> subprocess.CompletedProcess[str]:
        env = os.environ | {
            "HOME": str(self.home),
            "PATH": f"{self.home / 'fake'}:{os.environ['PATH']}",
            "CALLS": str(self.calls_file),
            "STATUS": "0" if running else "1",
            "WINDOWS": json.dumps(
                [
                    {
                        "window_id": window,
                        "layers": [
                            {
                                "blocks": [
                                    {"block_id": f"b-{n}", "label": n} for n in names
                                ]
                            }
                        ],
                    }
                    for window, names in (windows or {}).items()
                ]
            ),
        }
        env.pop("REX_BLOCK", None)
        if block:
            env["REX_BLOCK"] = block
        return subprocess.run(
            [SCRIPT, *args],
            check=False,
            capture_output=True,
            cwd=self.home,
            env=env,
            text=True,
        )

    def calls(self, tool: str) -> list[list[str]]:
        lines = self.calls_file.read_text().splitlines()
        return [call[1:] for line in lines if (call := json.loads(line))[0] == tool]

    def made(self) -> list[list[str]]:
        """The calls which made a pane."""
        return [call for call in self.calls("rex") if "--" in call]


@pytest.fixture
def setup(tmp_path: Path) -> Setup:
    return Setup(tmp_path)


def option(call: list[str], name: str) -> str:
    return call[call.index(name) + 1]


def runs(call: list[str]) -> list[str]:
    """What a pane runs: which of the script's panes, its file and its theme."""
    command = call[call.index("--") + 1 :]
    assert command[0] == str(SCRIPT)
    return command[1:]


def test_lays_out_a_tab_beside_this_one(setup: Setup) -> None:
    result = setup.run(block="here")
    assert result.returncode == 0, result.stderr
    file = setup.home / "scratch.xtm"
    assert file.read_text() == ";; scratch.xtm\n\n"
    editor, display, claude, extempore = setup.made()
    assert editor[:5] == ["window", "new", "-s", "here", "scratch"]
    assert runs(editor) == ["pane", "editor", str(file), "terminal"]
    assert (option(display, "-b"), display[-3]) == ("b1", "display")
    assert "--split=right" in display
    # under the display, not beside the editor
    assert (option(claude, "-b"), claude[-3]) == ("b2", "claude")
    assert "--split=below" in claude
    assert extempore[:2] == ["window", "new"]
    assert runs(extempore)[1] == "extempore"
    # the editor keeps the keyboard
    assert "--focus=false" not in editor
    for call in (display, claude, extempore):
        assert "--focus=false" in call


def test_outside_rex_it_makes_a_session(setup: Setup) -> None:
    result = setup.run("sets/my gig.xtm")
    assert result.returncode == 0, result.stderr
    first, *rest = setup.made()
    assert first[:2] == ["new", "my gig"]
    assert runs(first)[2] == str(setup.home / "sets/my gig.xtm")
    assert {option(call, "-s") for call in rest if "-s" in call} == {"s1"}


def test_a_file_which_exists_is_left_alone(setup: Setup) -> None:
    (setup.home / "set.xtm").write_text("(d1 silence)\n")
    assert setup.run("set.xtm", block="here").returncode == 0
    assert (setup.home / "set.xtm").read_text() == "(d1 silence)\n"


def test_an_extempore_which_is_running_is_used(setup: Setup) -> None:
    assert setup.run(block="here", running=True).returncode == 0
    assert len(setup.made()) == 3
    assert setup.calls("extempore")[-1] == ["send", "(sys:telemetry-start)"]


def test_recording_has_a_tab(setup: Setup) -> None:
    assert setup.run("-r", block="here").returncode == 0
    assert setup.made()[-1][-1] == "record"


def test_stop_closes_a_jam_and_nothing_else(setup: Setup) -> None:
    result = setup.run(
        "stop",
        windows={
            "mine": ["shell"],
            "main": ["jam:editor", "jam:display", "jam:claude"],
            "sound": ["jam:extempore"],
            "film": ["jam:recording"],
        },
    )
    assert result.returncode == 0, result.stderr
    assert result.stdout == "Saved set.mov\n"
    calls = setup.calls("rex")
    closed = [call[-1] for call in calls if call[:2] == ["window", "close"]]
    assert closed == ["film", "sound", "main"]
    # the recording is ended before its tab is closed
    ended = next(i for i, call in enumerate(calls) if call[0] == "send")
    assert option(calls[ended], "-b") == "b-jam:recording"
    assert ended < next(i for i, call in enumerate(calls) if "close" in call)


def test_stop_with_no_jam(setup: Setup) -> None:
    result = setup.run("stop", windows={"mine": ["shell"]})
    assert result.returncode == 1
    assert "no jam is open" in result.stderr


def test_the_panes(setup: Setup) -> None:
    plain = setup.run("pane", "display", "/x/set.xtm", "terminal")
    assert plain.stdout == ""  # the terminal's own colours
    assert setup.calls("display.py") == [[]]
    themed = setup.run("pane", "display", "/x/set.xtm", "ember")
    assert themed.stdout.startswith("\x1b]4;0;#140d09;1;#")
    assert themed.stdout.count(";#") == 18  # sixteen, and text and background
    assert setup.calls("display.py")[-1] == ["--colours", "963714,f6821f,fbad41,ffe2b8"]
    setup.run("pane", "editor", "/x/set.xtm", "ember")
    assert setup.calls("ms") == [["/x/set.xtm"]]
    setup.run("pane", "claude", "/x/set.xtm", "ember")
    (claude,) = setup.calls("claude")
    assert option(claude, "--add-dir").endswith("/extempore")
    assert claude[-2] == "--"
    assert claude[-1].startswith("/extempore-jam The set is set.xtm")


def test_every_theme_is_whole(setup: Setup) -> None:
    themes = setup.run("themes").stdout.split()
    assert "terminal" in themes
    for theme in set(themes) - {"terminal"}:
        painted = setup.run("pane", "editor", "/x/set.xtm", theme).stdout
        assert painted.count("#") == 18, theme
        assert ";#;" not in painted, theme
        assert "#\x07" not in painted, theme


def test_an_unknown_theme_opens_nothing(setup: Setup) -> None:
    result = setup.run("-t", "nope", block="here")
    assert result.returncode == 1
    assert "no theme called nope" in result.stderr
    assert not setup.calls_file.exists()
    assert not (setup.home / "scratch.xtm").exists()


if __name__ == "__main__":
    raise SystemExit(pytest.main([__file__, "-q"]))
