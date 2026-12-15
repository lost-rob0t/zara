from __future__ import annotations

import json
import os
import socket
import sys
import time
from pathlib import Path

import pytest

from zara.config import DEFAULT_CONFIG_TOML, ZaraConfig
from zara.remote.boxes import (
    Box,
    BoxError,
    BoxStore,
    BoxValidationError,
    BoxTunnelError,
    active_tunnel,
    connect_box,
    disconnect_box,
    main,
)


STUB_SSH_SOURCE = """\
import json
import os
import socket
import sys
import time

mode = os.environ.get("ZARA_TEST_SSH_MODE", "listen")
log_path = os.environ.get("ZARA_TEST_SSH_LOG")
if log_path:
    with open(log_path, "a", encoding="utf-8") as handle:
        handle.write(json.dumps([os.path.basename(sys.argv[0])] + sys.argv[1:]) + "\\n")
if mode == "exit":
    sys.stderr.write("stub ssh: simulated failure\\n")
    sys.exit(7)
local_port = None
argv = sys.argv[1:]
for index, token in enumerate(argv):
    if token == "-L" and index + 1 < len(argv):
        local_port = int(argv[index + 1].split(":")[1])
if mode == "hang":
    time.sleep(600)
server = socket.socket()
server.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
server.bind(("127.0.0.1", local_port))
server.listen(8)
while True:
    try:
        connection, _ = server.accept()
    except OSError:
        break
    connection.close()
"""


def make_config(tmp_path: Path) -> ZaraConfig:
    config_path = tmp_path / "config" / "config.toml"
    config_path.parent.mkdir(parents=True)
    config_path.write_text(DEFAULT_CONFIG_TOML, encoding="utf-8")
    return ZaraConfig(str(config_path))


def install_stub_ssh(tmp_path: Path, monkeypatch, mode: str = "listen") -> Path:
    bin_dir = tmp_path / "bin"
    bin_dir.mkdir(exist_ok=True)
    script = bin_dir / "ssh"
    script.write_text(f"#!{sys.executable}\n" + STUB_SSH_SOURCE, encoding="utf-8")
    script.chmod(0o755)
    log_path = tmp_path / "ssh-argv.log"
    monkeypatch.setenv("ZARA_TEST_SSH_LOG", str(log_path))
    monkeypatch.setenv("ZARA_TEST_SSH_MODE", mode)
    monkeypatch.setenv("PATH", f"{bin_dir}{os.pathsep}{os.environ.get('PATH', '')}")
    return log_path


def read_stub_argv(log_path: Path) -> list:
    lines = Path(log_path).read_text(encoding="utf-8").splitlines()
    return [json.loads(line) for line in lines]


def free_port() -> int:
    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        return int(sock.getsockname()[1])


def box_store(config: ZaraConfig) -> BoxStore:
    return BoxStore.for_config(config)


def test_box_store_add_list_get_remove_round_trip(tmp_path):
    store = BoxStore(tmp_path)
    store.add(
        Box(
            name="core",
            host="core.example",
            user="ops",
            ssh_port=2222,
            remote_port=6060,
            jump="jump.example",
        )
    )
    store.add(Box(name="home", host="home.example"))

    assert [box.name for box in store.list()] == ["core", "home"]
    core = store.get("core")
    assert core.host == "core.example"
    assert core.user == "ops"
    assert core.ssh_port == 2222
    assert core.remote_port == 6060
    assert core.jump == "jump.example"
    home = store.get("home")
    assert home.user is None
    assert home.ssh_port == 22
    assert home.remote_port == 17865
    assert home.local_port is None
    assert home.jump is None

    store.remove("core")
    with pytest.raises(BoxError, match="no box named"):
        store.get("core")
    assert [box.name for box in store.list()] == ["home"]


def test_box_store_rejects_duplicate_names(tmp_path):
    store = BoxStore(tmp_path)
    store.add(Box(name="core", host="core.example"))

    with pytest.raises(BoxValidationError, match="already exists"):
        store.add(Box(name="core", host="other.example"))

    assert [box.host for box in store.list()] == ["core.example"]


def test_box_store_persists_across_instances(tmp_path):
    BoxStore(tmp_path).add(Box(name="core", host="core.example", user="ops"))

    reloaded = BoxStore(tmp_path)
    assert reloaded.get("core").host == "core.example"

    reloaded.remove("core")
    assert BoxStore(tmp_path).list() == []


@pytest.mark.parametrize(
    "field, value",
    [
        ("name", ""),
        ("name", "   "),
        ("name", "bad name!"),
        ("name", "x" * 65),
        ("host", ""),
        ("host", "two hosts"),
        ("host", "h" * 256),
        ("ssh_port", 0),
        ("ssh_port", 65536),
        ("ssh_port", True),
        ("ssh_port", "22"),
        ("remote_port", 0),
        ("remote_port", -1),
        ("remote_port", True),
        ("remote_port", "17865"),
        ("local_port", 0),
        ("local_port", 70000),
        ("local_port", "8080"),
        ("user", ""),
        ("user", "two users"),
        ("jump", ""),
        ("jump", "jump host"),
    ],
)
def test_box_field_validation_rejects_bad_values(field, value):
    kwargs = {"name": "core", "host": "core.example"}
    kwargs[field] = value

    with pytest.raises(BoxValidationError):
        Box(**kwargs)


def test_connect_box_spawns_expected_argv_and_returns_endpoint(tmp_path, monkeypatch):
    config = make_config(tmp_path)
    store = box_store(config)
    store.add(
        Box(
            name="core",
            host="core.example",
            user="ops",
            ssh_port=2222,
            remote_port=6060,
            jump="jump.example:22",
            local_port=free_port(),
        )
    )
    log_path = install_stub_ssh(tmp_path, monkeypatch)

    box, endpoint = connect_box(store, "core")

    expected_local = box.local_port
    assert endpoint == f"tcp://127.0.0.1:{expected_local}"
    assert active_tunnel("core") is not None
    assert read_stub_argv(log_path) == [
        [
            "ssh",
            "-N",
            "-T",
            "-o",
            "ExitOnForwardFailure=yes",
            "-o",
            "ServerAliveInterval=15",
            "-o",
            "ServerAliveCountMax=3",
            "-L",
            f"127.0.0.1:{expected_local}:127.0.0.1:6060",
            "-p",
            "2222",
            "-J",
            "jump.example:22",
            "ops@core.example",
        ]
    ]
    assert config.get("daemon", "endpoint") == ""

    assert disconnect_box("core") is True
    assert active_tunnel("core") is None


def test_connect_box_omits_default_ssh_port_user_and_jump(tmp_path, monkeypatch):
    store = BoxStore(tmp_path)
    store.add(Box(name="core", host="core.example", local_port=free_port()))
    log_path = install_stub_ssh(tmp_path, monkeypatch)

    _box, endpoint = connect_box(store, "core")

    assert endpoint.startswith("tcp://127.0.0.1:")
    argv = read_stub_argv(log_path)[0]
    assert argv[0] == "ssh"
    assert "-p" not in argv
    assert "-J" not in argv
    assert argv[-1] == "core.example"
    disconnect_box("core")


def test_connect_box_auto_picks_free_local_port(tmp_path, monkeypatch):
    store = BoxStore(tmp_path)
    store.add(Box(name="core", host="core.example"))
    install_stub_ssh(tmp_path, monkeypatch)

    _box, endpoint = connect_box(store, "core")

    assert endpoint.startswith("tcp://127.0.0.1:")
    assert endpoint != "tcp://127.0.0.1:0"
    disconnect_box("core")


def test_connect_box_unknown_name_raises(tmp_path):
    with pytest.raises(BoxError, match="no box named"):
        connect_box(BoxStore(tmp_path), "ghost")


def test_connect_box_ssh_early_exit_raises_typed_error_and_leaks_no_process(
    tmp_path, monkeypatch
):
    store = BoxStore(tmp_path)
    store.add(Box(name="core", host="core.example"))
    install_stub_ssh(tmp_path, monkeypatch, mode="exit")

    with pytest.raises(BoxTunnelError, match="exited"):
        connect_box(store, "core")

    assert active_tunnel("core") is None


def test_connect_box_probe_timeout_cleans_up(tmp_path, monkeypatch):
    store = BoxStore(tmp_path)
    store.add(Box(name="core", host="core.example"))
    install_stub_ssh(tmp_path, monkeypatch, mode="hang")

    with pytest.raises(BoxTunnelError, match="did not accept"):
        connect_box(store, "core", probe_timeout=1.0)

    assert active_tunnel("core") is None


def test_connect_box_replaces_running_tunnel_for_same_box(tmp_path, monkeypatch):
    store = BoxStore(tmp_path)
    store.add(Box(name="core", host="core.example", local_port=free_port()))
    install_stub_ssh(tmp_path, monkeypatch)

    _first_box, first_endpoint = connect_box(store, "core")
    first_tunnel = active_tunnel("core")
    assert first_tunnel is not None

    _second_box, second_endpoint = connect_box(store, "core")

    assert first_endpoint == second_endpoint
    assert active_tunnel("core") is not first_tunnel
    assert first_tunnel.is_running() is False
    disconnect_box("core")


def test_disconnect_box_stops_the_tunnel_process(tmp_path, monkeypatch):
    store = BoxStore(tmp_path)
    store.add(Box(name="core", host="core.example", local_port=free_port()))
    install_stub_ssh(tmp_path, monkeypatch)

    connect_box(store, "core")
    tunnel = active_tunnel("core")
    assert tunnel is not None
    assert tunnel.is_running() is True

    assert disconnect_box("core") is True

    assert tunnel.is_running() is False
    assert disconnect_box("core") is False


def test_box_cli_add_list_remove_round_trip(tmp_path, capsys):
    config = make_config(tmp_path)

    assert (
        main(
            [
                "add",
                "core",
                "--host",
                "core.example",
                "--user",
                "ops",
                "--ssh-port",
                "2222",
                "--remote-port",
                "6060",
                "--jump",
                "jump.example",
            ],
            config=config,
        )
        == 0
    )
    assert main(["list"], config=config) == 0
    out = capsys.readouterr().out
    assert "core" in out
    assert "ops@core.example" in out

    assert main(["remove", "core"], config=config) == 0
    capsys.readouterr()
    assert main(["list"], config=config) == 0
    assert "core" not in capsys.readouterr().out


def test_box_cli_add_rejects_duplicate_names(tmp_path, capsys):
    config = make_config(tmp_path)
    assert main(["add", "core", "--host", "core.example"], config=config) == 0
    capsys.readouterr()

    assert main(["add", "core", "--host", "other.example"], config=config) == 2

    _out, err = capsys.readouterr()
    assert "already exists" in err


def test_box_cli_add_rejects_invalid_ports(tmp_path, capsys):
    config = make_config(tmp_path)

    assert (
        main(["add", "core", "--host", "core.example", "--ssh-port", "70000"], config=config)
        == 2
    )

    _out, err = capsys.readouterr()
    assert "Error" in err
    assert BoxStore.for_config(config).list() == []


def test_box_cli_connect_persists_daemon_endpoint_and_disconnect_stops(tmp_path, monkeypatch, capsys):
    config = make_config(tmp_path)
    store = BoxStore.for_config(config)
    store.add(Box(name="core", host="core.example", local_port=free_port()))
    install_stub_ssh(tmp_path, monkeypatch)

    assert main(["connect", "core"], config=config) == 0
    out = capsys.readouterr().out
    tunnel = active_tunnel("core")
    assert tunnel is not None
    endpoint = f"tcp://127.0.0.1:{tunnel.local_port}"
    assert endpoint in out

    fresh = ZaraConfig(str(config.config_file))
    assert fresh.get("daemon", "endpoint") == endpoint

    from zara.daemon_client import resolve_daemon_endpoint

    assert resolve_daemon_endpoint(fresh) == endpoint

    assert main(["disconnect", "core"], config=config) == 0
    capsys.readouterr()
    assert active_tunnel("core") is None


def test_box_cli_connect_unknown_box_fails_explicitly(tmp_path, capsys):
    config = make_config(tmp_path)

    assert main(["connect", "ghost"], config=config) == 2

    _out, err = capsys.readouterr()
    assert "no box named" in err


def test_box_cli_remove_unknown_box_fails_explicitly(tmp_path, capsys):
    config = make_config(tmp_path)

    assert main(["remove", "ghost"], config=config) == 2

    _out, err = capsys.readouterr()
    assert "no box named" in err
