import json
from pathlib import Path

import pytest
from pydantic import ValidationError

from butter_backup import config_parser as cp


@pytest.fixture
def device_config() -> dict:
    return {
        "Backend": "restic",
        "UUID": "12345678-1234-5678-1234-567812345678",
        "BackupRepositoryFolder": "repo",
        "DevicePassCmd": "device-password",
        "RepositoryPassCmd": "repository-password",
        "FilesAndFolders": [],
    }


@pytest.mark.parametrize("field", ["PreScript", "PostScript"])
@pytest.mark.parametrize("with_args", [False, True])
def test_script_paths_parse_and_roundtrip(
    field: str, with_args: bool, device_config: dict, tmp_path: Path
) -> None:
    script = tmp_path / "script"
    script.write_text("#!/bin/sh\n")
    script.chmod(0o755)
    device_config[field] = (
        [str(script), "arg with spaces", "--option"] if with_args else str(script)
    )
    config = cp.parse_configuration(
        json.dumps({"DeviceConfigurations": [device_config]})
    )
    expected = [script, "arg with spaces", "--option"] if with_args else script
    assert getattr(config.DeviceConfigurations[0], field) == expected
    assert cp.parse_configuration(config.model_dump_json()) == config


@pytest.mark.parametrize("field", ["PreScript", "PostScript"])
@pytest.mark.parametrize("kind", ["missing", "directory", "not-executable", "empty"])
def test_invalid_scripts_are_rejected(
    field: str, kind: str, device_config: dict, tmp_path: Path
) -> None:
    script = tmp_path / "script"
    if kind == "directory":
        script.mkdir()
    elif kind == "not-executable":
        script.write_text("#!/bin/sh\n")
        script.chmod(0o644)
    device_config[field] = [] if kind == "empty" else str(script)
    with pytest.raises(ValidationError, match=field) as error:
        cp.parse_configuration(json.dumps({"DeviceConfigurations": [device_config]}))
    assert "Skript" in str(error.value)


def test_script_path_expands_user(
    device_config: dict, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    script = tmp_path / "script"
    script.write_text("#!/bin/sh\n")
    script.chmod(0o755)
    monkeypatch.setenv("HOME", str(tmp_path))
    device_config["PreScript"] = ["~/script", "~not-expanded"]
    config = cp.ResticConfig.model_validate(device_config)
    assert config.PreScript == [script, "~not-expanded"]
