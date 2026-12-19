#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist"]
# ///
"""Ensure the dependency scanner covers universal locks without installing them."""

import runpy
import sys
from pathlib import Path

import pytest

requirements = runpy.run_path(
    str(Path(__file__).resolve().parents[1] / "scripts/audit-locks.py")
)["requirements"]


def test_dependency_free_lock(tmp_path: Path) -> None:
    lock = tmp_path / "empty.lock"
    lock.write_text('version = 1\nrequires-python = ">=3.12"\n')
    assert requirements(lock) == ""


def test_all_platform_artifacts_are_audited(tmp_path: Path) -> None:
    lock = tmp_path / "uv.lock"
    lock.write_text("""version = 1
[[package]]
name = "local-project"
version = "0.1"
source = { editable = "." }
[[package]]
name = "example"
version = "1.2.3"
source = { registry = "https://pypi.org/simple" }
resolution-markers = ["sys_platform == 'win32'"]
sdist = { hash = "sha256:aaa" }
wheels = [{ hash = "sha256:bbb" }, { hash = "sha256:aaa" }]
""")
    assert requirements(lock) == "example==1.2.3 --hash=sha256:aaa --hash=sha256:bbb\n"


@pytest.mark.parametrize(
    "content",
    [
        "version = 2",
        """version = 1
[[package]]
name = "example"
version = "1.0"
source = { git = "https://example.invalid/repo" }
""",
        """version = 1
[[package]]
name = "example"
version = "1.0"
source = { registry = "https://pypi.org/simple" }
""",
    ],
)
def test_unverifiable_locks_fail_closed(tmp_path: Path, content: str) -> None:
    lock = tmp_path / "uv.lock"
    lock.write_text(content)
    with pytest.raises(ValueError):
        requirements(lock)


def test_other_tools_locks_are_not_audited_as_uv_locks(tmp_path: Path) -> None:
    """gh actions-lock and mise write *.lock files of their own; parsing one
    as a uv lock fails the whole audit."""
    import subprocess

    uv_locks = runpy.run_path(
        str(Path(__file__).resolve().parents[1] / "scripts/audit-locks.py")
    )["uv_locks"]
    workflows = tmp_path / ".github" / "workflows"
    workflows.mkdir(parents=True)
    (workflows / "actions.lock").write_text("version: 'v0.0.3'\n")
    (tmp_path / "uv.lock").write_text("version = 1\n")
    (tmp_path / "mise.lock").write_text("lockfile_version = 5\n")
    subprocess.run(["git", "init", "-q"], cwd=tmp_path, check=True)
    subprocess.run(
        ["git", "add", ".github/workflows/actions.lock", "uv.lock", "mise.lock"],
        cwd=tmp_path,
        check=True,
    )

    assert uv_locks(tmp_path) == ["uv.lock"]


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, "-n", "auto", "-q"]))
