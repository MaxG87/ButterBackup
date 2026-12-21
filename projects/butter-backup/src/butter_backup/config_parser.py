import abc
import json
import os
import sys
import tomllib
import typing as t
import uuid
from collections import Counter
from pathlib import Path
from tempfile import TemporaryDirectory
from typing import Any, ClassVar

import json5
import yaml
from pydantic import (
    BaseModel,
    ConfigDict,
    DirectoryPath,
    Field,
    FilePath,
    field_validator,
    model_validator,
)
from storage_device_managers import ValidCompressions

FoldersT = dict[DirectoryPath, str]


def path_aware_btrfs_json_decoding(folders: FoldersT) -> str:
    as_dict = {str(key): val for key, val in folders.items()}
    return json.dumps(as_dict)


def path_aware_restic_json_decoding(
    files_and_folders: set[FilePath | DirectoryPath],
) -> str:
    as_dict = {str(cur) for cur in files_and_folders}
    return json.dumps(as_dict)


class BaseConfig(BaseModel, abc.ABC):
    BackupRepositoryFolder: str
    DevicePassCmd: str
    ExcludePatternsFile: FilePath | None = None
    UUID: uuid.UUID
    Name: t.Annotated[str, Field(min_length=1)]
    PreScript: Path | list[str | Path] | None = None
    PostScript: Path | list[str | Path] | None = None

    @field_validator("PreScript", "PostScript")
    @classmethod
    def validate_script(
        cls, script: Path | list[str | Path] | None
    ) -> Path | list[str | Path] | None:
        if script is None:
            return None
        if isinstance(script, list) and not script:
            raise ValueError("Das Skript muss einen ausführbaren Dateipfad enthalten.")
        path = Path(script[0] if isinstance(script, list) else script).expanduser()
        if not path.is_file():
            raise ValueError(f"Skript {path} existiert nicht oder ist keine Datei.")
        if not os.access(path, os.X_OK):
            raise ValueError(f"Skript {path} ist nicht ausführbar.")
        if isinstance(script, list):
            return [path, *script[1:]]
        return path

    @model_validator(mode="before")
    @classmethod
    def set_default_name(cls, data: Any) -> Any:
        if not isinstance(data, dict):
            return data

        maybe_name = data.get("Name")
        if maybe_name is not None:
            return data

        try:
            uuid_val = data["UUID"]
            return data | {"Name": str(uuid_val)}
        except KeyError:
            raise ValueError(
                "Obligatorisches UUID-Feld fehlt in der Konfiguration!"
            ) from None

    @field_validator("Name")
    @classmethod
    def name_must_be_valid_path_component(cls, name: str) -> str:
        if Path(name).is_absolute():
            # Appending an absolute path to another path would ignore the other path, so
            # the combined path would point to the first absolute path and not to a
            # subdirectory of the other path.
            raise ValueError(
                f"Name {name!r} ist ungültig, da er ein absoluter Pfad ist."
            )
        with TemporaryDirectory() as tmpdir:
            test_dir = Path(tmpdir) / name
            try:
                test_dir.mkdir()
            except Exception:
                # Known exceptions include FileNotFoundError, PermissionError, and
                # ValueError. To avoid bad surprises with unsuspected exception types,
                # Pokémon-style exception handling is used.
                raise ValueError(
                    f"Name {name!r} ist ungültig, da er nicht als Verzeichnisname verwendet werden kann."
                ) from None
        return name

    @field_validator("ExcludePatternsFile", mode="before")
    def expand_tilde_in_exclude_patterns_file_name(
        cls, maybe_exclude_patterns: str | None
    ) -> str | None:
        if maybe_exclude_patterns is None:
            return None
        return str(Path(maybe_exclude_patterns).expanduser())

    def device(self) -> Path:
        return Path(f"/dev/disk/by-uuid/{self.UUID}")

    def map_name(self) -> Path:
        return Path(f"/dev/mapper/{self.UUID}")

    @abc.abstractmethod
    def compression(self) -> ValidCompressions | None: ...


class BtrFSRsyncConfig(BaseConfig):
    model_config = ConfigDict(extra="forbid", frozen=True)
    Backend: t.Literal["btrfs-rsync"] = "btrfs-rsync"
    Files: set[FilePath]
    FilesDest: str
    Folders: FoldersT
    Compression: ValidCompressions | None = None
    SubvolTimestampFmt: ClassVar[str] = "%F_%H:%M:%S"

    @field_validator("Files")
    def source_file_names_must_be_unique(cls, files: set[FilePath]) -> set[FilePath]:
        file_names = Counter(f.name for f in files)
        cls.raise_with_message_upon_duplicate(file_names, ("Dateinamen", "Dateinamen"))
        return files

    @field_validator("Folders")
    def folder_destinations_must_be_unique(cls, folders: FoldersT) -> FoldersT:
        destinations = Counter(folders.values())
        cls.raise_with_message_upon_duplicate(
            destinations, ("Zielverzeichnissen", "Ziele")
        )
        return folders

    @field_validator("Files", mode="before")
    def expand_tilde_in_file_sources(cls, files: t.Iterable[str]) -> list[str]:
        new = [str(Path(cur).expanduser()) for cur in files]
        return new

    @field_validator("Folders", mode="before")
    def expand_tilde_in_folder_sources(cls, folders: dict[str, str]) -> dict[str, str]:
        new = {str(Path(src).expanduser()): dest for src, dest in folders.items()}
        return new

    @model_validator(mode="after")
    def files_dest_is_no_folder_dest(self) -> t.Self:
        files_dest = self.FilesDest
        destinations = self.Folders.values()
        if files_dest in destinations:
            raise ValueError(
                f"Zielverzeichnis {files_dest} ist gleichzeitig Ziel für Ordner und Einzeldateien."
            )
        return self

    @staticmethod
    def raise_with_message_upon_duplicate(
        counts: Counter[Path] | Counter[str], token: tuple[str, str]
    ) -> None:
        if all(val == 1 for val in counts.values()):
            return
        errmsg_begin = (
            f"Duplikate in {token[0]} entdeckt. Folgende {token[1]} kommen doppelt vor:"
        )
        errmsg_body = " ".join(
            str(elem) for (elem, count) in counts.items() if count > 1
        )
        raise ValueError(f"{errmsg_begin} {errmsg_body}")

    def compression(self) -> ValidCompressions | None:
        return self.Compression


class ResticConfig(BaseConfig):
    model_config = ConfigDict(extra="forbid", frozen=True)
    Backend: t.Literal["restic"] = "restic"
    FilesAndFolders: set[FilePath | DirectoryPath]
    RepositoryPassCmd: str

    @field_validator("FilesAndFolders", mode="before")
    def expand_tilde_in_sources(cls, files_and_folders: t.Iterable[str]) -> set[str]:
        new = {str(Path(src).expanduser()) for src in files_and_folders}
        return new

    def compression(self) -> None:
        return None


DeviceConfiguration = t.Annotated[
    BtrFSRsyncConfig | ResticConfig, Field(discriminator="Backend")
]


class Configuration(BaseModel):
    model_config = ConfigDict(frozen=True)
    DeviceConfigurations: list[DeviceConfiguration]
    OpenDirectory: Path | None = None
    SudoPassCmd: str | None = None

    @field_validator("OpenDirectory", mode="before")
    @classmethod
    def expand_tilde_in_open_directory(cls, v: str | None) -> str | None:
        if v is None:
            return None
        return str(Path(v).expanduser())

    @model_validator(mode="after")
    def check_unique_names(self) -> t.Self:
        name_counts = Counter(cfg.Name for cfg in self.DeviceConfigurations)
        duplicates = [name for name, count in name_counts.items() if count > 1]
        if duplicates:
            raise ValueError(
                f"Duplikate in Gerätenamen entdeckt. Folgende Namen kommen doppelt vor: {' '.join(duplicates)}"
            )
        return self


_TOML_DEVICE_CONFIGURATIONS_KEY = "device-configurations"


def _parse_as_json(content: str) -> Any:
    return json.loads(content)


def _parse_as_json5(content: str) -> Any:
    return json5.loads(content)


def _parse_as_toml(content: str) -> Any:
    data = tomllib.loads(content)
    bb = data["butter-backup"]
    result: dict[str, Any] = {
        k: v for k, v in bb.items() if k != _TOML_DEVICE_CONFIGURATIONS_KEY
    }
    result["DeviceConfigurations"] = bb[_TOML_DEVICE_CONFIGURATIONS_KEY]
    return result


def _parse_as_yaml(content: str) -> Any:
    return yaml.safe_load(content)


_PARSERS: list[tuple[Any, type[Exception] | tuple[type[Exception], ...]]] = [
    (_parse_as_json, json.JSONDecodeError),
    (_parse_as_json5, ValueError),
    (_parse_as_toml, (tomllib.TOMLDecodeError, KeyError)),
    (_parse_as_yaml, yaml.YAMLError),
]

_PARSER_BY_EXTENSION: dict[
    str, tuple[t.Callable[[str], Any], type[Exception] | tuple[type[Exception], ...]]
] = {
    ".json": (_parse_as_json5, ValueError),
    ".json5": (_parse_as_json5, ValueError),
    ".toml": (_parse_as_toml, (tomllib.TOMLDecodeError, KeyError)),
    ".yaml": (_parse_as_yaml, yaml.YAMLError),
}


def parse_configuration(content: str) -> Configuration:
    for parse_fn, exc_type in _PARSERS:
        try:
            raw = parse_fn(content)
        except exc_type:
            continue
        config = Configuration.model_validate(raw)
        if len(config.DeviceConfigurations) == 0:
            sys.exit("Leere Konfigurationsdateien sind nicht erlaubt.\n")
        return config

    sys.exit("Konfigurationsdatei konnte nicht gelesen werden.\n")


def parse_configuration_by_extension(content: str, extension: str) -> Configuration:
    try:
        parse_fn, exc_type = _PARSER_BY_EXTENSION[extension]
    except KeyError:
        sys.exit("Konfigurationsdatei konnte nicht gelesen werden.\n")
    try:
        raw = parse_fn(content)
    except exc_type:
        sys.exit("Konfigurationsdatei konnte nicht gelesen werden.\n")
    config = Configuration.model_validate(raw)
    if len(config.DeviceConfigurations) == 0:
        sys.exit("Leere Konfigurationsdateien sind nicht erlaubt.\n")
    return config
