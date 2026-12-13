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
        print(json.dumps({"foreground": {"pid": 4242}}))
    elif args[0] == "capture":
        print(os.environ["CAPTURE"])
    elif args[0] == "new":
        print(json.dumps({"session_id": "s1", "initial_windows": [{"block_ids": [block]}]}))
    elif "--" in args:
        print(json.dumps({"block_ids": [block]}))
if name == "uname":
    print(os.environ["UNAME"])
if name == "screencapture":
    Path(args[-1]).write_text("a film")
if name == "ps":
    print("ms", os.environ["SET"])
if args == ["status"]:
    sys.exit(int(os.environ["STATUS"]))
if args[:1] == ["buffer"]:
    if "BUFFER" not in os.environ:
        sys.exit(2)
    sys.stdout.write(os.environ["BUFFER"])
"""


class Setup:
    """A home directory with the tools the script calls, all stand-ins."""

    def __init__(self, home: Path) -> None:
        self.home = home
        self.calls_file = home / "calls"
        self.set = home / "set.xtm"
        for tool in (
            home / "fake/rex",
            home / "fake/extempore",
            home / "fake/ps",
            home / "fake/uname",
            home / "fake/screencapture",
            home / ".local/bin/ms",
            home / ".local/bin/claude",
            home / "projects/extemporelang/extempore/extras/telemetry/display.py",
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
        buffer: str | None = None,
        capture: str = "Saved set.mov",
        uname: str = "Darwin",
    ) -> subprocess.CompletedProcess[str]:
        """Run the script. `running` is whether an extempore answers, `windows`
        the labels of the panes in each of rex's windows, `buffer` what the
        editor has of the set, and `capture` what the recording's pane shows."""
        env = os.environ | {
            "HOME": str(self.home),
            "PATH": f"{self.home / 'fake'}:{os.environ['PATH']}",
            "CALLS": str(self.calls_file),
            "STATUS": "0" if running else "1",
            "SET": str(self.set),
            "CAPTURE": capture,
            "UNAME": uname,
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
        if buffer is not None:
            env["BUFFER"] = buffer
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

    def closed(self) -> list[str]:
        """The windows which were closed, in order."""
        return [c[-1] for c in self.calls("rex") if c[:2] == ["window", "close"]]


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


STARTER = """(sys:load "libs/studio/studio.xtm")
(studio:start)

(bpm 120)
(track 'drums 'kit808)

"""


def test_lays_out_a_tab_beside_this_one(setup: Setup) -> None:
    result = setup.run(block="here")
    assert result.returncode == 0, result.stderr
    file = setup.home / "scratch.xtm"
    assert file.read_text() == ";; scratch.xtm\n\n" + STARTER
    editor, display, claude, extempore = setup.made()
    assert editor[:5] == ["window", "new", "-s", "here", "scratch"]
    assert runs(editor) == ["pane", "editor", str(file), "terminal"]
    assert (option(display, "-b"), display[-3]) == ("b1", "display")
    assert "--split=right" in display
    # under the display, not beside the editor
    assert (option(claude, "-b"), claude[-3]) == ("b2", "claude")
    assert "--split=below" in claude
    assert extempore[:2] == ["window", "new"]
    # the new set is evaluated as extempore starts
    assert runs(extempore)[1:] == ["extempore", str(file), "terminal", str(file)]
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
    # and isn't evaluated, which would start the music
    assert runs(setup.made()[-1])[-1] == "terminal"


def test_a_file_of_comments_keeps_them(setup: Setup) -> None:
    (setup.home / "set.xtm").write_text(";; in D minor\n\n")
    assert setup.run("set.xtm", block="here").returncode == 0
    assert (setup.home / "set.xtm").read_text() == ";; in D minor\n\n" + STARTER


def test_a_new_set_has_the_sample_packs_which_are_there(setup: Setup) -> None:
    packs = "projects/extemporelang/extempore-sample-packs"
    (setup.home / packs / "open/instruments").mkdir(parents=True)
    assert setup.run(block="here").returncode == 0
    text = (setup.home / "scratch.xtm").read_text()
    assert f'(studio-pack "~/{packs}/open")\n(studio:start)' in text
    assert "private" not in text


def test_an_extempore_which_is_running_is_used(setup: Setup) -> None:
    assert setup.run(block="here", running=True).returncode == 0
    assert len(setup.made()) == 3
    new = str(setup.home / "scratch.xtm")
    assert setup.calls("extempore")[-2:] == [
        ["send", "(sys:telemetry-start)"],
        ["send", "--file", new],
    ]
    # a set which was there already is left for its performers to start
    assert setup.run(block="here", running=True).returncode == 0
    assert setup.calls("extempore")[-1] == ["send", "(sys:telemetry-start)"]


def test_recording_has_a_tab(setup: Setup) -> None:
    assert setup.run("-r", "sets/gig.xtm", block="here").returncode == 0
    recording = setup.made()[-1]
    assert recording[-1] == "record"
    # where it was run from, wherever the set is
    assert option(recording, "-c") == str(setup.home)


def test_a_recording_goes_in_the_current_directory(setup: Setup) -> None:
    result = setup.run("record")
    assert result.returncode == 0, result.stderr
    (film,) = setup.home.glob("*.mov")
    assert f"Saved {film}" in result.stdout
    assert film.name.startswith("xtm-jam-20")
    assert setup.run("record", "films/gig.mov").returncode == 0
    assert (setup.home / "films/gig.mov").exists()


JAM = {
    "mine": ["shell"],
    "main": ["jam:claude", "jam:display", "jam:editor"],
    "sound": ["jam:extempore"],
    "film": ["jam:recording"],
}


def test_stop_closes_a_jam_and_nothing_else(setup: Setup) -> None:
    setup.set.write_text("(d1 silence)\n")
    result = setup.run("stop", windows=JAM, buffer="(d1 silence)\n")
    assert result.returncode == 0, result.stderr
    assert result.stdout == "Saved set.mov\n"
    # the sound outlasts the recording, and Claude's tab everything else
    assert setup.closed() == ["film", "sound", "main"]
    calls = setup.calls("rex")
    # the recording is ended, and has finished, before any tab is closed
    ended, waited = (
        next(i for i, call in enumerate(calls) if call[0] == name)
        for name in ("send", "wait")
    )
    assert option(calls[ended], "-b") == "b-jam:recording"
    assert calls[waited][-1] == "b-jam:recording"
    assert ended < waited < next(i for i, call in enumerate(calls) if "close" in call)


def test_stop_saves_what_the_editor_has(setup: Setup) -> None:
    setup.set.write_text("(d1 silence)\n")
    result = setup.run("stop", windows=JAM, buffer="(d1 silence)\n(d2 kick)\n")
    assert result.returncode == 0, result.stderr
    assert setup.set.read_text() == "(d1 silence)\n(d2 kick)\n"
    assert f"Saved {setup.set}" in result.stdout
    assert setup.calls("extempore")[0] == ["buffer", str(setup.set)]
    assert setup.closed() == ["film", "sound", "main"]


def test_stop_keeps_an_editor_it_cannot_save(setup: Setup) -> None:
    setup.set.write_text("(d1 silence)\n")
    result = setup.run("stop", windows=JAM)
    assert result.returncode == 1
    assert "Couldn't read the editor's buffer" in result.stdout
    assert setup.set.read_text() == "(d1 silence)\n"
    assert setup.closed() == ["film", "sound"]


def test_stop_keeps_a_recording_which_was_not_saved(setup: Setup) -> None:
    result = setup.run(
        "stop", windows=JAM, buffer="", capture="xtm-jam: couldn't record"
    )
    assert result.returncode == 1
    assert "The recording wasn't saved" in result.stdout
    assert setup.closed() == ["sound", "main"]


def test_stop_leaves_an_extempore_it_did_not_start(setup: Setup) -> None:
    result = setup.run("stop", windows={"main": JAM["main"]}, buffer="", running=True)
    assert result.returncode == 0, result.stderr
    assert "Left the extempore which was already running" in result.stdout
    assert setup.closed() == ["main"]


def test_stop_with_no_jam(setup: Setup) -> None:
    result = setup.run("stop", windows={"mine": ["shell"]})
    assert result.returncode == 1
    assert "no jam is open" in result.stderr


def test_extempore_takes_what_follows_the_dashes(setup: Setup) -> None:
    setup.set.write_text("(d1 silence)\n")
    result = setup.run("set.xtm", "--", "--device", "Scarlett", block="here")
    assert result.returncode == 0, result.stderr
    assert runs(setup.made()[-1])[-3:] == ["terminal", "--device", "Scarlett"]
    setup.run("pane", "extempore", "/x/set.xtm", "terminal", "--device", "Scarlett")
    assert setup.calls("extempore")[-1] == ["--telemetry", "--device", "Scarlett"]
    # one which is running already has its own
    result = setup.run("--", "--device", "Scarlett", block="here", running=True)
    assert "without: --device Scarlett" in result.stdout


def test_recording_needs_macos(setup: Setup) -> None:
    result = setup.run("-r", block="here", uname="Linux")
    assert result.returncode == 1
    assert "recording needs macOS" in result.stderr
    assert setup.calls("rex") == []
    assert not (setup.home / "scratch.xtm").exists()


def test_an_unknown_pane(setup: Setup) -> None:
    result = setup.run("pane", "nope", "/x/set.xtm", "terminal")
    assert result.returncode == 1
    assert "no pane called nope" in result.stderr
    assert not setup.calls_file.exists()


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


def test_no_pane_is_dimmed_until_the_jam_stops(setup: Setup) -> None:
    def opacity() -> list[str]:
        return [c[-1] for c in setup.calls("rex") if "inactive_panes" in c[1]]

    assert setup.run(block="here").returncode == 0
    assert opacity() == ["value=100"] * 2
    # even if its tabs were closed by hand
    setup.run("stop", windows={"mine": ["shell"]})
    assert opacity()[2:] == ["reset=true"] * 2


def test_claudes_model(setup: Setup) -> None:
    assert setup.run("-m", "fable", "set.xtm", block="here").returncode == 0
    command = runs(setup.made()[2])
    assert command[-2:] == ["terminal", "fable"]
    setup.run(*command)
    assert option(setup.calls("claude")[-1], "--model") == "fable"
    # without it, claude's own choice
    assert setup.run("set.xtm", block="here").returncode == 0
    command = runs(setup.made()[-2])
    assert command[-1] == "terminal"
    setup.run(*command)
    assert "--model" not in setup.calls("claude")[-1]


def test_an_unknown_theme_opens_nothing(setup: Setup) -> None:
    result = setup.run("-t", "nope", block="here")
    assert result.returncode == 1
    assert "no theme called nope" in result.stderr
    assert not setup.calls_file.exists()
    assert not (setup.home / "scratch.xtm").exists()


if __name__ == "__main__":
    raise SystemExit(pytest.main([__file__, "-q"]))
