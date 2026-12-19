#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = ["pytest", "pytest-xdist", "pyyaml"]
# ///
"""Check generated kiosk security settings without flashing or network access."""

from __future__ import annotations

import ast
import base64
import importlib.util
import json
import os
import re
import socket
import struct
import subprocess
import sys
import threading
import time
import urllib.request
from pathlib import Path

import pytest
import yaml

SCRIPT = Path(__file__).resolve().parents[1] / "bin" / "kiosk"

# pi-kiosk refuses to run off Linux (it flashes raw devices), even in --test.
pytestmark = pytest.mark.skipif(
    not sys.platform.startswith("linux"), reason="pi-kiosk is Linux only"
)


@pytest.fixture
def public_key(tmp_path: Path) -> Path:
    key = tmp_path / "id_ed25519"
    subprocess.run(
        ["ssh-keygen", "-q", "-t", "ed25519", "-N", "", "-f", str(key)],
        check=True,
    )
    return key.with_suffix(".pub")


def generate(
    tmp_path: Path, *args: str, target: str = "pi"
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [
            "bash",
            str(SCRIPT),
            "--test",
            "--target",
            target,
            "--url",
            "https://example.com/",
            *args,
        ],
        env={**os.environ, "TMPDIR": str(tmp_path)},
        capture_output=True,
        text=True,
        check=False,
    )


def output_dir(result: subprocess.CompletedProcess[str]) -> Path:
    assert result.returncode == 0, result.stderr
    match = re.search(r"config generated in (\S+)", result.stdout)
    assert match is not None
    return Path(match[1])


def config(result: subprocess.CompletedProcess[str]) -> dict:
    return yaml.safe_load((output_dir(result) / "user-data").read_text())


def test_requires_known_target(tmp_path: Path, public_key: Path) -> None:
    result = generate(tmp_path, "--ssh-key", str(public_key), target="")
    assert result.returncode != 0
    assert "--target is required" in result.stderr
    result = generate(tmp_path, "--ssh-key", str(public_key), target="x86")
    assert result.returncode != 0
    assert "unknown --target" in result.stderr


def test_requires_public_key(tmp_path: Path) -> None:
    result = generate(tmp_path)
    assert result.returncode != 0
    assert "--ssh-key" in result.stderr


def test_rejects_private_key(tmp_path: Path, public_key: Path) -> None:
    result = generate(tmp_path, "--ssh-key", str(public_key.with_suffix("")))
    assert result.returncode != 0
    assert "not a private key" in result.stderr


@pytest.mark.parametrize("target", ["pi", "wyse"])
@pytest.mark.parametrize("password", [None, "test-console-password"])
def test_ssh_stays_key_only(
    tmp_path: Path, public_key: Path, password: str | None, target: str
) -> None:
    args = ["--ssh-key", str(public_key)]
    if password is not None:
        args.extend(["--password", password])
    data = config(generate(tmp_path, *args, target=target))
    assert data["ssh_pwauth"] is False
    user = data["users"][0]
    assert user["lock_passwd"] is (password is None)
    assert user["ssh_authorized_keys"][0].strip() == public_key.read_text().strip()
    if password is None:
        assert user["passwd"] == "!"
    else:
        assert user["passwd"].startswith("$6$")
        assert password not in user["passwd"]


def enterprise_args(public_key: Path) -> list[str]:
    return [
        "--ssh-key",
        str(public_key),
        "--wifi-ssid",
        "AUDIT-NONREAL",
        "--wifi-enterprise-user",
        "audit@example.invalid",
        "--wifi-enterprise-pass",
        "synthetic-password",
    ]


def test_enterprise_requires_trust_settings(tmp_path: Path, public_key: Path) -> None:
    result = generate(tmp_path, *enterprise_args(public_key))
    assert result.returncode != 0
    assert "--wifi-ca-cert and --wifi-domain-suffix" in result.stderr


def test_enterprise_embeds_ca_and_checks_server(
    tmp_path: Path, public_key: Path
) -> None:
    cert = tmp_path / "ca.pem"
    subprocess.run(
        [
            "openssl",
            "req",
            "-x509",
            "-newkey",
            "rsa:2048",
            "-noenc",
            "-keyout",
            str(tmp_path / "ca.key"),
            "-out",
            str(cert),
            "-days",
            "1",
            "-subj",
            "/CN=Test CA",
        ],
        check=True,
        capture_output=True,
    )
    args = [*enterprise_args(public_key), "--wifi-ca-cert", str(cert)]
    result = generate(tmp_path, *args, "--wifi-domain-suffix", "radius.example.edu")
    data = config(result)
    files = {entry["path"]: entry for entry in data["write_files"]}
    ca = files["/etc/ssl/certs/kiosk-wifi-ca.pem"]
    assert base64.b64decode(ca["content"]) == cert.read_bytes()
    profile = files["/etc/NetworkManager/system-connections/kiosk-wifi.nmconnection"]
    assert "ca-cert=/etc/ssl/certs/kiosk-wifi-ca.pem" in profile["content"]
    assert "domain-suffix-match=radius.example.edu" in profile["content"]
    result = generate(
        tmp_path, *args, "--wifi-domain-suffix", "radius.example.edu\ninjected=yes"
    )
    assert result.returncode != 0
    cert.write_text("not a certificate")
    result = generate(tmp_path, *args, "--wifi-domain-suffix", "radius.example.edu")
    assert result.returncode != 0
    assert "valid PEM CA certificate" in result.stderr


@pytest.mark.parametrize(
    "url",
    [
        'https://example.com/"; print("INJECTED"); #',
        "https://example.com/'; touch /tmp/INJECTED; #",
        "https://example.com/$(id)?a=1&b=@USERNAME@",
        "https://example.com/\nruncmd: [injected]",
    ],
)
def test_url_stays_data(tmp_path: Path, public_key: Path, url: str) -> None:
    data = config(generate(tmp_path, "--ssh-key", str(public_key), "--url", url))
    files = {entry["path"]: entry["content"] for entry in data["write_files"]}
    assert files["/etc/kiosk-url.txt"] == url + "\n"
    assets = SCRIPT.parent.parent / "lib/kiosk"
    assert (
        files["/usr/local/bin/kiosk-browser"] == (assets / "kiosk-browser").read_text()
    )
    watchdog = files["/usr/local/bin/kiosk-watchdog"]
    assert watchdog == (assets / "kiosk-watchdog.py").read_text()
    ast.parse(watchdog)
    netwatch = files["/usr/local/bin/kiosk-netwatch"]
    assert netwatch == (assets / "kiosk-netwatch").read_text()
    assert "/etc/systemd/system/kiosk-netwatch.timer" in files
    assert all(url not in str(command) for command in data["runcmd"])


def test_wifi_and_tailscale_values_stay_data(tmp_path: Path, public_key: Path) -> None:
    ssid = 'WiFi: "quoted" # test'
    password = 'pass\\word\n"quoted" $(id) @URL@'
    key = 'synthetic; echo "INJECTED"'
    result = generate(
        tmp_path,
        "--ssh-key",
        str(public_key),
        "--wifi-ssid",
        ssid,
        "--wifi-password",
        password,
        "--tailscale-authkey",
        key,
    )
    data = config(result)
    match = re.search(r"config generated in (\S+)", result.stdout)
    assert match is not None
    network = yaml.safe_load((Path(match[1]) / "network-config").read_text())
    assert network["wifis"]["wlan0"]["access-points"] == {ssid: {"password": password}}
    files = {entry["path"]: entry["content"] for entry in data["write_files"]}
    assert files["/etc/kiosk-tailscale-authkey"] == key
    assert key not in files["/usr/local/bin/kiosk-tailscale"]
    assert ["/usr/local/bin/kiosk-tailscale"] in data["runcmd"]


def load_watchdog():
    path = SCRIPT.parent.parent / "lib/kiosk/kiosk-watchdog.py"
    spec = importlib.util.spec_from_file_location("kiosk_watchdog", path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def read_exactly(conn: socket.socket, n: int) -> bytes:
    data = b""
    while len(data) < n:
        chunk = conn.recv(n - len(data))
        assert chunk, "client closed the socket early"
        data += chunk
    return data


def server_frame(payload: bytes) -> bytes:
    """An unmasked server-to-client text frame."""
    if len(payload) < 126:
        return bytes([0x81, len(payload)]) + payload
    return bytes([0x81, 126]) + struct.pack(">H", len(payload)) + payload


class StubDevTools:
    """One-connection websocket server that answers Runtime.evaluate."""

    def __init__(self, status: str, value: int) -> None:
        self.status = status
        self.value = value
        self.request = b""
        self.command: dict | None = None
        self.masked = False
        self.listener = socket.create_server(("127.0.0.1", 0))
        self.port = self.listener.getsockname()[1]
        self.thread = threading.Thread(target=self.serve, daemon=True)
        self.thread.start()

    def serve(self) -> None:
        conn, _ = self.listener.accept()
        with conn:
            while b"\r\n\r\n" not in self.request:
                self.request += conn.recv(4096)
            conn.sendall(f"HTTP/1.1 {self.status}\r\n\r\n".encode())
            if not self.status.startswith("101"):
                return
            header = read_exactly(conn, 2)
            self.masked = bool(header[1] & 0x80)
            length = header[1] & 0x7F
            if length == 126:
                length = struct.unpack(">H", read_exactly(conn, 2))[0]
            mask = read_exactly(conn, 4)
            payload = bytes(
                b ^ mask[i % 4] for i, b in enumerate(read_exactly(conn, length))
            )
            self.command = json.loads(payload)
            # An unrelated event first, long enough to need the 16-bit length.
            event = {"method": "Page.frameNavigated", "pad": "x" * 300}
            conn.sendall(server_frame(json.dumps(event).encode()))
            reply = {"id": 1, "result": {"result": {"value": self.value}}}
            conn.sendall(server_frame(json.dumps(reply).encode()))

    def close(self) -> None:
        self.thread.join(timeout=5)
        self.listener.close()


@pytest.mark.parametrize(("value", "expected"), [(2, True), (3, False)])
def test_watchdog_websocket_client_evaluates_in_page(
    value: int, expected: bool
) -> None:
    server = StubDevTools("101 Switching Protocols", value)
    try:
        answers = load_watchdog().renderer_answers(
            f"ws://127.0.0.1:{server.port}/devtools/page/abc"
        )
    finally:
        server.close()
    assert answers is expected
    assert b"GET /devtools/page/abc HTTP/1.1" in server.request
    assert b"Upgrade: websocket" in server.request
    assert server.masked
    assert server.command is not None
    assert server.command["method"] == "Runtime.evaluate"
    assert server.command["params"]["expression"] == "1 + 1"


def test_watchdog_websocket_client_rejects_a_refused_upgrade() -> None:
    server = StubDevTools("403 Forbidden", 2)
    try:
        answers = load_watchdog().renderer_answers(
            f"ws://127.0.0.1:{server.port}/devtools/page/abc"
        )
    finally:
        server.close()
    assert answers is False


@pytest.mark.parametrize("target", ["pi", "wyse"])
@pytest.mark.parametrize("option", ["--hostname", "--username", "--wifi-country"])
def test_rejects_invalid_system_names(
    tmp_path: Path, public_key: Path, option: str, target: str
) -> None:
    result = generate(
        tmp_path,
        "--ssh-key",
        str(public_key),
        option,
        "bad\ninjected",
        target=target,
    )
    assert result.returncode != 0
    assert "invalid" in result.stderr


@pytest.mark.parametrize("target", ["pi", "wyse"])
def test_output_mode_is_pinned_only_when_asked(
    tmp_path: Path, public_key: Path, target: str
) -> None:
    key = ["--ssh-key", str(public_key)]
    data = config(generate(tmp_path, *key, target=target))
    assert "/etc/kiosk-output-mode.txt" not in {e["path"] for e in data["write_files"]}
    data = config(
        generate(tmp_path, *key, "--output-mode", "3840x2160@30Hz", target=target)
    )
    files = {entry["path"]: entry["content"] for entry in data["write_files"]}
    assert files["/etc/kiosk-output-mode.txt"] == "3840x2160@30Hz\n"
    result = generate(tmp_path, *key, "--output-mode", "4k; reboot", target=target)
    assert result.returncode != 0
    assert "--output-mode" in result.stderr


def test_target_options_do_not_cross(tmp_path: Path, public_key: Path) -> None:
    key = ["--ssh-key", str(public_key)]
    result = generate(tmp_path, *key, "--interface", "eno1", target="pi")
    assert result.returncode != 0
    assert "--interface is for --target wyse" in result.stderr
    result = generate(tmp_path, *key, "--device", "/dev/sdz", target="wyse")
    assert result.returncode != 0
    assert "--device is for --target pi" in result.stderr


def test_wyse_installs_and_seeds_the_same_session(
    tmp_path: Path, public_key: Path
) -> None:
    out = output_dir(
        generate(
            tmp_path,
            "--ssh-key",
            str(public_key),
            "--hostname",
            "lobby-1",
            target="wyse",
        )
    )
    data = yaml.safe_load((out / "user-data").read_text())
    pi = config(generate(tmp_path, "--ssh-key", str(public_key), target="pi"))
    session = {
        entry["path"]: entry["content"]
        for entry in data["write_files"]
        if "/labwc/" in entry["path"] or "/systemd/user/" in entry["path"]
    }
    assert session == {
        entry["path"]: entry["content"]
        for entry in pi["write_files"]
        if "/labwc/" in entry["path"] or "/systemd/user/" in entry["path"]
    }
    assert not any("raspi-config" in command for command in data["runcmd"])
    assert {"gpio", "i2c", "spi"}.isdisjoint(data["users"][0]["groups"])
    assert data["phone_home"]["url"] == "http://192.168.242.1:8242/phone-home"
    files = {entry["path"]: entry["content"] for entry in data["write_files"]}
    assert 'user = "kiosk"' in files["/etc/greetd/config.toml"]
    assert yaml.safe_load((out / "meta-data").read_text())["local-hostname"] == (
        "lobby-1"
    )

    preseed = (out / "preseed.cfg").read_text()
    grub = (out / "grub.cfg").read_text()
    for text in (preseed, grub):
        body = "\n".join(line for line in text.splitlines() if not line.startswith("#"))
        assert "@" not in body
    assert "d-i netcfg/get_hostname string lobby-1" in preseed
    assert "http://192.168.242.1:8242/late.sh" in preseed
    assert "chromium" in preseed and "cloud-init" in preseed
    assert "url=http://192.168.242.1:8242/preseed.cfg hostname=lobby-1 " in grub


def test_wyse_psk_wifi_is_an_unpinned_keyfile(tmp_path: Path, public_key: Path) -> None:
    ssid = 'Home "Net"'
    password = "pass word\\ $(id)"
    result = generate(
        tmp_path,
        "--ssh-key",
        str(public_key),
        "--wifi-ssid",
        ssid,
        "--wifi-password",
        password,
        target="wyse",
    )
    data = config(result)
    assert not (output_dir(result) / "network-config").exists()
    files = {entry["path"]: entry for entry in data["write_files"]}
    profile = files["/etc/NetworkManager/system-connections/kiosk-wifi.nmconnection"]
    assert profile["permissions"] == "0600"
    assert "interface-name" not in profile["content"]
    assert "psk=pass\\sword\\\\\\s$(id)\n" in profile["content"]


def root_disk() -> str | None:
    source = subprocess.run(
        ["findmnt", "-n", "-o", "SOURCE", "/"],
        capture_output=True,
        text=True,
        check=False,
    ).stdout.strip()
    ancestors = subprocess.run(
        ["lsblk", "-n", "-s", "-p", "-o", "NAME,TYPE", source],
        capture_output=True,
        text=True,
        check=False,
    ).stdout.split("\n")
    disks = [
        line.split()[0].lstrip("└─├│ ")
        for line in ancestors
        if line.split()[-1:] == ["disk"]
    ]
    return disks[0] if disks else None


def test_explicit_device_refuses_this_machines_disk(
    tmp_path: Path, public_key: Path
) -> None:
    disk = root_disk()
    if disk is None:
        pytest.skip("/ isn't on a block device here")
    result = subprocess.run(
        [
            "bash",
            str(SCRIPT),
            "--target",
            "pi",
            "--url",
            "https://example.com/",
            "--ssh-key",
            str(public_key),
            "--device",
            disk,
        ],
        env={**os.environ, "TMPDIR": str(tmp_path)},
        stdin=subprocess.DEVNULL,
        capture_output=True,
        text=True,
        check=False,
    )
    assert result.returncode != 0
    assert "refusing to erase it" in result.stderr
    assert "ERASE" not in result.stdout


def test_serve_boots_the_disk_before_the_installer_reboots(tmp_path: Path) -> None:
    serve = SCRIPT.parents[1] / "lib" / "kiosk" / "serve.py"
    grub, installed, events = (
        tmp_path / "grub.cfg",
        tmp_path / "installed.cfg",
        tmp_path / "events",
    )
    grub.write_text("install\n")
    installed.write_text("boot the disk\n")
    with socket.socket() as s:
        s.bind(("127.0.0.1", 0))
        port = s.getsockname()[1]
    server = subprocess.Popen(
        [
            sys.executable,
            "-I",
            str(serve),
            "127.0.0.1",
            str(port),
            str(tmp_path),
            str(events),
            str(grub),
            str(installed),
        ]
    )
    try:
        deadline = time.monotonic() + 10
        while True:
            try:
                with urllib.request.urlopen(f"http://127.0.0.1:{port}/installed") as r:
                    assert r.status == 204
                break
            except OSError:
                if time.monotonic() > deadline:
                    raise
                time.sleep(0.1)
        assert grub.read_text() == "boot the disk\n"
        assert events.read_text() == "installed 127.0.0.1\n"
    finally:
        server.terminate()
        server.wait()


if __name__ == "__main__":
    sys.exit(pytest.main([__file__, "-v", "-n", "auto"]))
