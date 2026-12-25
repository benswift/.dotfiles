#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""bin/fmt-buffer formats a buffer the same way for the editor and the hook.

mitos/languages.toml and bin/claude-format both go through fmt-buffer, so the
cases here are the three ways that could stop being true: an editor formatter
that bypasses it, a formatter whose output is not a fixed point, and a hook
that writes something other than what fmt-buffer printed. A formatter that
isn't installed (CI has none of them) skips its cases.
"""

from __future__ import annotations

import json
import shutil
import subprocess
import sys
import tomllib
from pathlib import Path

import pytest

ROOT = Path(__file__).parent.parent
FMT_BUFFER = ROOT / "bin" / "fmt-buffer"
HOOK = ROOT / "bin" / "claude-format"

with (ROOT / "mitos" / "languages.toml").open("rb") as handle:
    LANGUAGES = tomllib.load(handle)["language"]

# File name, the formatter that must be installed, the language fmt-buffer
# should find, and a buffer its formatter changes.
SAMPLES = [
    ("note.md", "oxfmt", "markdown", "# Heading\n\nsome  prose\n"),
    ("PULLREQ_EDITMSG", "oxfmt", "markdown", "# Heading\n\nsome  prose\n"),
    ("page.mdx", "oxfmt", "mdx", "# Heading\n\n{/* _class: hero */}\n\nsome  prose\n"),
    ("conf.toml", "oxfmt", "toml", 'a  =  1\n[table]\nb = "two"\n'),
    ("doc.typ", "typstyle", "typst", "= Heading\n\nSome   prose.\n"),
    ("mod.ts", "oxfmt", "typescript", "const x   =  1;\n"),
    ("view.jsx", "oxfmt", "jsx", "const x   = () => <div />;\n"),
    ("mod.py", "ruff", "python", "x  =  1\n"),
    ("tool", "ruff", "python", "#!/usr/bin/env -S uv run --script\nx  =  1\n"),
    ("run.sh", "shfmt", "bash", "if true; then\n  echo hi\nfi\n"),
    ("script", "shfmt", "bash", "#!/usr/bin/env bash\nif true; then\n  echo hi\nfi\n"),
    (
        "paper.tex",
        "tex-fmt",
        "latex",
        "\\documentclass{article}\n\\begin{document}\n  Hi\n\\end{document}\n",
    ),
]


def fmt_buffer(*args: str | Path, text: str = "") -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [FMT_BUFFER, *args], input=text, capture_output=True, text=True, check=False
    )


def hook(path: Path) -> subprocess.CompletedProcess[str]:
    payload = json.dumps({"tool_input": {"file_path": str(path)}})
    return subprocess.run(
        [HOOK], input=payload, capture_output=True, text=True, check=False
    )


def need(tool: str) -> None:
    if not shutil.which(tool):
        pytest.skip(f"{tool} is not installed")


def test_every_editor_formatter_is_fmt_buffer() -> None:
    known = fmt_buffer("--languages").stdout.split()
    assert known, "fmt-buffer --languages listed nothing"
    for entry in LANGUAGES:
        if "formatter" not in entry:
            continue
        formatter = entry["formatter"]
        assert formatter["command"] == "fmt-buffer", entry["name"]
        flag, language, path = formatter["args"]
        assert (flag, path) == ("--as", "%{file_path_absolute}"), entry["name"]
        assert language in known, f"{entry['name']}: fmt-buffer has no {language!r}"


@pytest.mark.parametrize(("name", "tool", "language", "sample"), SAMPLES)
def test_language_comes_from_the_path_or_the_shebang(
    tmp_path: Path, name: str, tool: str, language: str, sample: str
) -> None:
    found = fmt_buffer("--language", tmp_path / name, text=sample)
    assert found.stdout.strip() == language


@pytest.mark.parametrize(("name", "tool", "language", "sample"), SAMPLES)
def test_formatting_is_a_fixed_point(
    tmp_path: Path, name: str, tool: str, language: str, sample: str
) -> None:
    need(tool)
    once = fmt_buffer(tmp_path / name, text=sample)
    assert once.returncode == 0, once.stderr
    assert once.stdout.strip(), "formatter printed nothing"
    assert once.stdout != sample, "the sample was already formatted"
    twice = fmt_buffer(tmp_path / name, text=once.stdout)
    assert twice.stdout == once.stdout


@pytest.mark.parametrize(("name", "tool", "language", "sample"), SAMPLES)
def test_hook_writes_what_the_editor_would(
    tmp_path: Path, name: str, tool: str, language: str, sample: str
) -> None:
    need(tool)
    path = tmp_path / name
    path.write_text(sample)
    editor = fmt_buffer("--as", language, path, text=sample).stdout
    assert hook(path).returncode == 0
    assert path.read_text() == editor


@pytest.mark.parametrize("name", ["run.sh", "script"])
def test_shell_style_is_the_repos_editorconfig(tmp_path: Path, name: str) -> None:
    """The .editorconfig the manifest links into the home directory is what
    indents a shell script, with or without an extension."""
    need("shfmt")
    sample = "#!/usr/bin/env bash\nif true; then\n  echo hi\nfi\n"
    shutil.copy(ROOT / ".editorconfig", tmp_path)
    styled = fmt_buffer(tmp_path / name, text=sample)
    assert styled.stdout == sample.replace("  echo", "    echo")
    manifest = tomllib.loads((ROOT / "manifest.toml").read_text())
    assert manifest["links"]["~/.editorconfig"] == ".editorconfig"


def test_unknown_file_passes_through(tmp_path: Path) -> None:
    path = tmp_path / "notes.txt"
    path.write_text("some  text\n")
    assert fmt_buffer(path, text="some  text\n").stdout == "some  text\n"
    assert hook(path).returncode == 0
    assert path.read_text() == "some  text\n"


def test_backlog_task_is_left_to_its_cli(tmp_path: Path) -> None:
    path = tmp_path / "backlog" / "tasks" / "task-1.md"
    path.parent.mkdir(parents=True)
    path.write_text("# Task\n\nsome  prose\n")
    assert hook(path).returncode == 0
    assert path.read_text() == "# Task\n\nsome  prose\n"


def test_failed_formatter_is_reported_and_leaves_the_file(tmp_path: Path) -> None:
    need("ruff")
    path = tmp_path / "broken.py"
    path.write_text("x = (1,\n")
    result = hook(path)
    assert result.returncode == 2
    assert "python formatter failed" in result.stderr
    assert "broken.py" in result.stderr
    assert path.read_text() == "x = (1,\n"


@pytest.mark.parametrize("log", ["", 'IO.puts("==> plugin")'])
def test_a_dependency_compiled_on_the_way_stays_out_of_the_buffer(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, log: str
) -> None:
    need("mix")
    monkeypatch.setenv("MISE_TRUSTED_CONFIG_PATHS", str(tmp_path))
    project = 'def project, do: [app: :{}, version: "0.1.0", deps: {}]'
    files = {
        "mise.toml": '[tools]\nelixir = "latest"\nerlang = "latest"\n',
        "mix.exs": "defmodule App.MixProject do\n  use Mix.Project\n  "
        + project.format("app", '[{:plugin, path: "plugin"}]')
        + "\nend\n",
        "plugin/mix.exs": "defmodule Plugin.MixProject do\n  use Mix.Project\n  "
        + project.format("plugin", "[]")
        + "\nend\n",
        "plugin/lib/plugin.ex": f"""defmodule Plugin do
  @behaviour Mix.Tasks.Format
  {log}
  def features(_), do: [extensions: [".plugin"]]
  def format(contents, _), do: contents
end
""",
        ".formatter.exs": "[plugins: [Plugin]]\n",
        "lib/app.ex": "defmodule   App do\nend\n",
    }
    for name, text in files.items():
        (tmp_path / name).parent.mkdir(parents=True, exist_ok=True)
        (tmp_path / name).write_text(text)
    path = tmp_path / "lib" / "app.ex"
    result = fmt_buffer(path, text=path.read_text())
    assert result.stdout == "defmodule App do\nend\n", result.stderr


def test_project_can_turn_a_language_off(tmp_path: Path) -> None:
    need("oxfmt")
    project = tmp_path / "paper"
    (project / ".mitos").mkdir(parents=True)
    (project / ".mitos" / "languages.toml").write_text(
        '[[language]]\nname = "markdown"\nauto-format = false\n'
    )
    off = project / "sections" / "intro.md"
    off.parent.mkdir()
    off.write_text("some  prose\n")
    on = project / "conf.toml"
    on.write_text("a  =  1\n")
    assert hook(off).returncode == 0
    assert hook(on).returncode == 0
    assert off.read_text() == "some  prose\n"
    assert on.read_text() == "a = 1\n"


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, *(sys.argv[1:] or ["-q", "-n", "auto"])]))
