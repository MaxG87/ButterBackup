import json
import sys
from contextlib import contextmanager
from pathlib import Path
from types import SimpleNamespace

import pytest

from butter_backup import cli
from butter_backup import config_parser as cp

from . import assert_is_error_result


@pytest.fixture
def script(tmp_path: Path) -> Path:
    path = tmp_path / "hook script"
    path.write_text(
        f"#!{sys.executable}\n"
        "import json, os, sys\n"
        "with open(os.environ['HOOK_LOG'], 'a') as log:\n"
        "    log.write(json.dumps({'args': sys.argv[1:], 'env': dict(os.environ)}) + '\\n')\n"
        "sys.exit(int(os.environ.get('FAIL_' + sys.argv[1].upper(), '0')))\n"
    )
    path.chmod(0o755)
    return path


@pytest.fixture
def device() -> cp.ResticConfig:
    return cp.ResticConfig.model_validate(
        {
            "Backend": "restic",
            "UUID": "12345678-1234-5678-1234-567812345678",
            "Name": "disk",
            "BackupRepositoryFolder": "repo",
            "DevicePassCmd": "device secret command",
            "RepositoryPassCmd": "repository secret command",
            "FilesAndFolders": [],
        }
    )


@pytest.fixture
def backup_setup(tmp_path, monkeypatch):
    log = tmp_path / "events"
    monkeypatch.setenv("HOOK_LOG", str(log))
    monkeypatch.setattr(cli.sh, "refresh_sudo", lambda _: None)
    monkeypatch.setattr(cli, "_skip_device", lambda *args, **kwargs: False)

    def record(event):
        with log.open("a") as out:
            out.write(json.dumps({"event": event}) + "\n")

    @contextmanager
    def decrypted(*args, **kwargs):
        record("decrypt")
        try:
            yield Path("/dev/decrypted")
        finally:
            record("close")

    @contextmanager
    def mounted(*args, **kwargs):
        record("mount")
        try:
            yield tmp_path
        finally:
            record("unmount")

    monkeypatch.setattr(cli.sdm, "decrypted_device", decrypted)
    monkeypatch.setattr(cli.sdm, "mounted_device", mounted)
    monkeypatch.setattr(
        cli.bb.BackupBackend,
        "from_config",
        lambda cfg: SimpleNamespace(do_backup=lambda *args: record("backup") or True),
    )
    return log


def invoke_backup(runner, tmp_path, config):
    config_path = tmp_path / "config.json"
    config_path.write_text(config.model_dump_json())
    return runner.invoke(cli.app, ["backup", "--config", str(config_path)])


def read_events(log):
    return [json.loads(line) for line in log.read_text().splitlines()]


def test_hooks_wrap_backup_and_receive_configuration(  # noqa: PLR0913, PLR0917
    runner, tmp_path, monkeypatch, backup_setup, device, script
):
    monkeypatch.setenv("BUTTER_BACKUP_COMPRESSION", "stale")
    device = device.model_copy(
        update={
            "PreScript": [script, "pre", "an argument with spaces"],
            "PostScript": [script, "post"],
        }
    )
    config = cp.Configuration(
        DeviceConfigurations=[device],
        SudoPassCmd="sudo command",
        OpenDirectory=tmp_path,
    )
    result = invoke_backup(runner, tmp_path, config)
    assert result.exit_code == 0, result.output
    events = read_events(backup_setup)
    assert [event.get("event", event.get("args", [None])[0]) for event in events] == [
        "pre",
        "decrypt",
        "mount",
        "backup",
        "unmount",
        "close",
        "post",
    ]
    assert events[0]["args"] == ["pre", "an argument with spaces"]
    for event in (events[0], events[-1]):
        env = event["env"]
        assert env["BUTTER_BACKUP_SUDO_PASS_CMD"] == "sudo command"
        assert env["BUTTER_BACKUP_OPEN_DIRECTORY"] == str(tmp_path)
        assert env["BUTTER_BACKUP_DEVICE_PASS_CMD"] == "device secret command"
        assert env["BUTTER_BACKUP_REPOSITORY_PASS_CMD"] == "repository secret command"
        assert env["BUTTER_BACKUP_UUID"] == str(device.UUID)
        assert json.loads(env["BUTTER_BACKUP_FILES_AND_FOLDERS"]) == []
        assert json.loads(env["BUTTER_BACKUP_PRE_SCRIPT"]) == [
            str(script),
            "pre",
            "an argument with spaces",
        ]
        assert "BUTTER_BACKUP_DEVICE_CONFIGURATIONS" not in env
        assert "BUTTER_BACKUP_COMPRESSION" not in env


@pytest.mark.parametrize("failure", ["pre", "post"])
def test_hook_failure_reports_error_and_still_runs_post(  # noqa: PLR0913, PLR0917
    failure, runner, tmp_path, monkeypatch, backup_setup, device, script
):
    monkeypatch.setenv(f"FAIL_{failure.upper()}", "7")
    device = device.model_copy(
        update={"PreScript": [script, "pre"], "PostScript": [script, "post"]}
    )
    result = invoke_backup(
        runner, tmp_path, cp.Configuration(DeviceConfigurations=[device])
    )
    assert result.exit_code == 1
    assert f"{failure.capitalize()}Script" in result.stderr
    assert "7" in result.stderr
    events = read_events(backup_setup)
    assert events[-1]["args"] == ["post"]
    assert any(event.get("event") == "backup" for event in events) == (
        failure == "post"
    )


def test_post_runs_on_backup_exception(  # noqa: PLR0913, PLR0917
    runner, tmp_path, monkeypatch, backup_setup, device, script
):
    def fail(*args):
        raise RuntimeError("backup failed")

    monkeypatch.setattr(
        cli.bb.BackupBackend, "from_config", lambda cfg: SimpleNamespace(do_backup=fail)
    )
    device = device.model_copy(update={"PostScript": [script, "post"]})
    result = invoke_backup(
        runner, tmp_path, cp.Configuration(DeviceConfigurations=[device])
    )
    assert isinstance(result.exception, RuntimeError)
    assert read_events(backup_setup)[-1]["args"] == ["post"]


def test_skipped_device_does_not_run_hooks(  # noqa: PLR0913, PLR0917
    runner, tmp_path, monkeypatch, backup_setup, device, script
):
    monkeypatch.setattr(cli, "_skip_device", lambda *args, **kwargs: True)
    device = device.model_copy(
        update={"PreScript": [script, "pre"], "PostScript": [script, "post"]}
    )
    result = invoke_backup(
        runner, tmp_path, cp.Configuration(DeviceConfigurations=[device])
    )
    assert result.exit_code == 0
    assert not backup_setup.exists()


def test_missing_hook_at_execution_is_reported(  # noqa: PLR0913, PLR0917
    runner, tmp_path, monkeypatch, backup_setup, device, script
):
    device = device.model_copy(update={"PreScript": script})
    original = cli._read_configuration

    def read_then_remove(path):
        config = original(path)
        script.unlink()
        return config

    monkeypatch.setattr(cli, "_read_configuration", read_then_remove)
    result = invoke_backup(
        runner, tmp_path, cp.Configuration(DeviceConfigurations=[device])
    )
    assert result.exit_code == 1
    assert "PreScript" in result.stderr
    assert not backup_setup.exists()


def test_single_path_hook_and_no_hooks(runner, tmp_path, backup_setup, device):
    script = tmp_path / "simple"
    script.write_text(
        '#!/bin/sh\nprintf \'%s\\n\' \'{"event":"hook"}\' >> "$HOOK_LOG"\n'
    )
    script.chmod(0o755)
    with_hook = device.model_copy(update={"PreScript": script})
    config = cp.Configuration(DeviceConfigurations=[with_hook])
    assert invoke_backup(runner, tmp_path, config).exit_code == 0
    assert read_events(backup_setup)[0]["event"] == "hook"
    backup_setup.unlink()
    assert (
        invoke_backup(
            runner, tmp_path, cp.Configuration(DeviceConfigurations=[device])
        ).exit_code
        == 0
    )
    assert read_events(backup_setup)[0]["event"] == "decrypt"


def test_hooks_are_scoped_to_each_device(
    runner, tmp_path, backup_setup, device, script
):
    first = device.model_copy(update={"PreScript": [script, "pre"]})
    second = device.model_copy(
        update={"Name": "second", "PostScript": [script, "post"]}
    )
    result = invoke_backup(
        runner, tmp_path, cp.Configuration(DeviceConfigurations=[first, second])
    )
    assert result.exit_code == 0
    hooks = [event for event in read_events(backup_setup) if "env" in event]
    assert [hook["env"]["BUTTER_BACKUP_NAME"] for hook in hooks] == ["disk", "second"]
    assert "BUTTER_BACKUP_PRE_SCRIPT" not in hooks[1]["env"]


@pytest.mark.parametrize("command", ["backup", "open", "close"])
def test_invalid_script_is_reported_without_config_secrets(
    command, runner, tmp_path, device
):
    config = device.model_dump(mode="json")
    config["PreScript"] = str(tmp_path / "missing")
    path = tmp_path / "config.json"
    path.write_text(json.dumps({"DeviceConfigurations": [config]}))
    result = runner.invoke(cli.app, [command, "--config", str(path)])
    assert_is_error_result(result, expected_exit_code=2)
    assert "PreScript" in result.stderr
    assert str(tmp_path / "missing") in result.stderr
    assert "device secret command" not in result.stderr
    assert "repository secret command" not in result.stderr


def test_btrfs_script_gets_backend_specific_options(
    runner, tmp_path, backup_setup, script
):
    source = tmp_path / "source"
    source.mkdir()
    device = cp.BtrFSRsyncConfig.model_validate(
        {
            "Backend": "btrfs-rsync",
            "UUID": "12345678-1234-5678-1234-567812345678",
            "BackupRepositoryFolder": "repo",
            "DevicePassCmd": "device-password",
            "Files": [],
            "FilesDest": "files",
            "Folders": {str(source): "destination"},
            "PreScript": [str(script), "pre"],
        }
    )
    result = invoke_backup(
        runner, tmp_path, cp.Configuration(DeviceConfigurations=[device])
    )
    assert result.exit_code == 0
    env = read_events(backup_setup)[0]["env"]
    assert env["BUTTER_BACKUP_BACKEND"] == "btrfs-rsync"
    assert env["BUTTER_BACKUP_FILES_DEST"] == "files"
    assert json.loads(env["BUTTER_BACKUP_FOLDERS"]) == {str(source): "destination"}
    assert "BUTTER_BACKUP_REPOSITORY_PASS_CMD" not in env


def test_failed_pre_script_continues_to_next_device(  # noqa: PLR0913, PLR0917
    runner, tmp_path, monkeypatch, backup_setup, device, script
):
    monkeypatch.setenv("FAIL_PRE", "1")
    first = device.model_copy(
        update={"PreScript": [script, "pre"], "PostScript": [script, "post"]}
    )
    second = device.model_copy(
        update={"Name": "second", "PostScript": [script, "post"]}
    )
    result = invoke_backup(
        runner, tmp_path, cp.Configuration(DeviceConfigurations=[first, second])
    )
    assert result.exit_code == 1
    events = read_events(backup_setup)
    assert [
        event["env"]["BUTTER_BACKUP_NAME"] for event in events if "env" in event
    ] == ["disk", "disk", "second"]
    assert sum(event.get("event") == "backup" for event in events) == 1
