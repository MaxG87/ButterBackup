#!/usr/bin/env python3
import enum
import json
import os
import subprocess
import sys
import typing as t
from collections.abc import Callable
from pathlib import Path
from tempfile import mkdtemp
from typing import Any

import rich
import shell_interface as sh
import storage_device_managers as sdm
import typer
from loguru import logger
from pydantic import ValidationError
from pydantic.alias_generators import to_snake

from . import __version__
from . import backup_backends as bb
from . import config_parser as cp
from .device_managers import (
    prepare_device_for_butterbackend,
    prepare_device_for_resticbackend,
)

app = typer.Typer()
DEFAULT_CONFIG_DIR = Path("~/.config/").expanduser()
DEFAULT_CONFIG_BASENAME = "butter-backup"
DEFAULT_CONFIG_SUFFIX_ORDER = [".json5", ".json", ".toml", ".yaml"]
SUPPORTED_CONFIG_SUFFIXES = frozenset(DEFAULT_CONFIG_SUFFIX_ORDER)


class ValidBackends(enum.Enum):
    restic = "restic"
    btrfs_rsync = "btrfs-rsync"


class ValidFileSystems(enum.Enum):
    btrfs = "btrfs"
    ext4 = "ext4"


def _print_error(message: str) -> None:
    rich.print(f"[bold red]Fehler![/bold red] {message}", file=sys.stderr)


def get_default_config_paths() -> list[Path]:
    config_dir = Path(os.getenv("XDG_CONFIG_HOME", DEFAULT_CONFIG_DIR))
    return [
        config_dir / DEFAULT_CONFIG_BASENAME / f"config{suffix}"
        for suffix in DEFAULT_CONFIG_SUFFIX_ORDER
    ]


def _parse_config_file(path: Path) -> cp.Configuration:
    try:
        return cp.parse_configuration_by_extension(path.read_text(), path.suffix)
    except ValidationError as error:
        for detail in error.errors(include_input=False, include_url=False):
            location = ".".join(str(part) for part in detail["loc"])
            _print_error(f"Ungültige Konfiguration ({location}): {detail['msg']}")
        raise typer.Exit(2) from None


def _read_configuration(config: Path | None) -> cp.Configuration:
    if config is not None:
        if config.suffix not in SUPPORTED_CONFIG_SUFFIXES:
            raise typer.BadParameter(
                "Konfigurationsdatei muss auf .json, .json5, .toml oder .yaml enden.",
                param_hint="'--config'",
            )
        return _parse_config_file(config)

    for maybe_config in get_default_config_paths():
        if maybe_config.exists():
            return _parse_config_file(maybe_config)

    tried = ", ".join(str(path) for path in get_default_config_paths())
    _print_error(
        f"Keine Konfigurationsdatei gefunden. Es wurden folgende Pfade geprüft: {tried}"
    )
    raise typer.Exit(2)


def setup_logging(verbosity: int) -> None:
    # If no `-v/--verbose` is given (verbosity == 0 in this case), errors and
    # warnings shall appear. The first flag shall let successes appear, so that
    # the user can trace the progress of the program.
    logger.remove()
    available_levels = [
        # "CRITICAL",
        # "ERROR",
        "WARNING",
        "SUCCESS",
        "INFO",
        "DEBUG",
        "TRACE",
    ]
    level = min(verbosity, len(available_levels) - 1)
    logger.add(sys.stderr, level=available_levels[level])


def _get_default_file_system(backend: ValidBackends) -> ValidFileSystems:
    match backend:
        case ValidBackends.btrfs_rsync:
            return ValidFileSystems.btrfs
        case ValidBackends.restic:
            return ValidFileSystems.ext4
        case _:
            t.assert_never(backend)


def _skip_device(
    config: cp.DeviceConfiguration,
    *,
    log_missing: Callable[[cp.DeviceConfiguration], None] | None = None,
    log_opened: Callable[[cp.DeviceConfiguration], None] | None = None,
) -> bool:
    """
    Helper function to determine whether a device should be skipped.

    A device should be skipped if:
      - it is not present in the system
      - it is already opened by cryptsetup

    The first condition is obvious. The second condition is important to prevent subtle
    race conditions when a user already works on the device. In this case she e.g. might
    remove it before a started backup is finished.
    """
    if not config.device().exists():
        if log_missing is not None:
            log_missing(config)
        return True
    if config.map_name().exists():
        if log_opened is not None:
            log_opened(config)
        return True
    return False


CONFIG_OPTION = typer.Option(exists=True, dir_okay=False)
VERBOSITY_OPTION = typer.Option("--verbose", "-v", count=True)


def _open_device(
    cfg: cp.DeviceConfiguration, base_dir: Path, sudo_pass_cmd: str | None
) -> bool:
    mount_dir = base_dir / cfg.Name
    topmost_created_ancestor = None
    try:
        sh.refresh_sudo(sudo_pass_cmd)
        topmost_created_ancestor = sh.ensure_directory(mount_dir)
        decrypted = sdm.open_encrypted_device(cfg.device(), cfg.DevicePassCmd)
        sdm.mount_device(decrypted, mount_dir=mount_dir, compression=cfg.compression())
    except sh.PassCmdError as e:
        _print_error(_pass_cmd_errmsg("open", e))
        if topmost_created_ancestor is not None:
            sh.rmdir_up_to(start=topmost_created_ancestor, stop=base_dir)
        return True
    except Exception:
        # In case of **any** error, the mount dir should be removed to prevent littering
        # the file system with empty directories. Hence the pokemon style exception
        # handling.
        logger.warning(
            f"Speichermedium {cfg.Name} konnte nicht geöffnet werden. Es wird übersprungen."
        )
        if topmost_created_ancestor is not None:
            sh.rmdir_up_to(start=topmost_created_ancestor, stop=base_dir)
        return False
    else:
        typer.echo(f"Speichermedium {cfg.Name} wurde in {mount_dir} geöffnet.")
        return False


def _pass_cmd_errmsg(subcommand: str, err: sh.PassCmdError) -> str:
    if err.stderr is None:
        return f"Passwort-Kommando in '{subcommand}' ist fehlgeschlagen. Es ist keine Fehlermeldung verfügbar."
    stderr = err.stderr.decode("utf-8", errors="replace").strip()
    return f"Passwort-Kommando in '{subcommand}' ist fehlgeschlagen. Die Fehlermeldung ist: {stderr}"


def _unmount_errmsg(cfg: cp.DeviceConfiguration, e: sdm.UnmountError) -> str:
    if e.stderr is None:
        return f"Speichermedium {cfg.Name} konnte nicht ausgehängt werden. Es ist keine Fehlermeldung verfügbar."
    stderr = e.stderr.decode("utf-8", errors="replace").strip()
    return f"Aushängen des Speichermediums {cfg.Name} ist fehlgeschlagen. Die Fehlermeldung ist: {stderr}"


def _script_environment(
    config: cp.Configuration, device: cp.DeviceConfiguration
) -> dict[str, str]:
    env = {
        key: value
        for key, value in os.environ.items()
        if not key.startswith("BUTTER_BACKUP_")
    }
    options = config.model_dump(
        mode="json", exclude={"DeviceConfigurations"}, exclude_none=True
    )
    options.update(device.model_dump(mode="json", exclude_none=True))
    for key, value in options.items():
        env_key = f"BUTTER_BACKUP_{to_snake(key).upper()}"
        env[env_key] = value if isinstance(value, str) else json.dumps(value)
    return env


def _run_script(
    script: Path | list[str | Path] | None,
    name: str,
    config: cp.Configuration,
    device: cp.DeviceConfiguration,
) -> bool:
    if script is None:
        return True
    args = script if isinstance(script, list) else [script]
    command = [str(Path(args[0]).resolve()), *(str(arg) for arg in args[1:])]
    try:
        result = subprocess.run(
            command, env=_script_environment(config, device), check=False
        )
    except OSError as e:
        _print_error(f"{name} für {device.Name} konnte nicht gestartet werden: {e}")
        return False
    if result.returncode != 0:
        _print_error(
            f"{name} für {device.Name} ist fehlgeschlagen (Exit-Code {result.returncode})."
        )
        return False
    return True


def _close_single_device(
    cfg: cp.DeviceConfiguration,
    mounted_devices: t.Mapping[str, t.Mapping[Path, sdm.MountOptions]],
    sudo_pass_cmd: str | None,
) -> bool:
    map_name = cfg.map_name()
    map_name_as_str = str(map_name)
    if not (cfg.device().exists() and map_name_as_str in mounted_devices):
        return False
    mount_dirs = mounted_devices[map_name_as_str]
    num_mount_dirs = len(mount_dirs)
    if num_mount_dirs != 1:
        logger.error(
            "Got {num_mount_dirs} mount points for device {device}. Expected"
            " exactly 1! Skipping device.",
            num_mount_dirs=num_mount_dirs,
            device=cfg.Name,
        )
        return False
    try:
        sh.refresh_sudo(sudo_pass_cmd)
        sdm.unmount_device(map_name)
    except sdm.UnmountError as e:
        _print_error(_unmount_errmsg(cfg, e))
        return True
    except sh.PassCmdError as e:
        _print_error(_pass_cmd_errmsg("close", e))
        return True
    sdm.close_decrypted_device(map_name)
    return False


@app.command("open")
def cli_open(
    config: t.Annotated[Path | None, CONFIG_OPTION] = None,
    verbose: t.Annotated[int, VERBOSITY_OPTION] = 0,
) -> None:
    """
    Öffne alle in der Konfiguration gelisteten Speichermedien

    Das Kommando `open` öffnet alle Speichermedien, deren UUID in der
    Konfiguration erwähnt wird.  Für jedes geöffnete Speichermedium wird die
    UUID und der Mount-Zielordner angegeben.

    Dies Kommando ist besonders nützlich um Sicherheitskopien
    wiederherzustellen. Dafür wird das Speichermedium, auf dem sich die
    Sicherheitskopien befinden, mittels `butter-backup open` geöffnet. Dann
    kann mit den Daten interagiert werden, z.B. durch Öffnen im Dateibrowser
    oder durch Verwendung von `restic`. Nach erfolgreicher Wiederherstellung
    kann das Speichermedium mit `butter-backup close` wieder entfernt werden.

    Das Zielverzeichnis für die Speichermedien kann in der Konfiguration über
    das Feld `OpenDirectory` festgelegt werden. Wenn nicht angegeben, wird ein
    temporäres Verzeichnis erstellt.
    """
    setup_logging(verbose)
    parsed_config = _read_configuration(config)
    open_dir = parsed_config.OpenDirectory
    base_dir = open_dir if open_dir is not None else Path(mkdtemp())
    had_pass_cmd_error = False
    for cfg in parsed_config.DeviceConfigurations:
        if _skip_device(
            cfg,
            log_opened=lambda cfg: logger.warning(
                f"Speichermedium {cfg.Name} ist bereits geöffnet. Es wird übersprungen."
            ),
        ):
            continue
        had_pass_cmd_error |= _open_device(cfg, base_dir, parsed_config.SudoPassCmd)
    raise typer.Exit(had_pass_cmd_error)


@app.command()
def close(
    config: t.Annotated[Path | None, CONFIG_OPTION] = None,
    verbose: t.Annotated[int, VERBOSITY_OPTION] = 0,
) -> None:
    """
    Schließe alle geöffneten Speichermedien

    Das Kommando `close` schließt alle gemounteten Speichermedien, deren UUIDs
    in der Konfiguration erwähnt werden. Es ist das Gegenstück des Kommandos
    `open`. Weitere Erklärungen finden sich dort.
    """
    setup_logging(verbose)
    parsed_config = _read_configuration(config)
    mounted_devices = sdm.get_mounted_devices()
    had_unmount_error = False
    for cfg in parsed_config.DeviceConfigurations:
        had_unmount_error |= _close_single_device(
            cfg, mounted_devices, parsed_config.SudoPassCmd
        )
    raise typer.Exit(had_unmount_error)


@app.command()
def backup(
    config: t.Annotated[Path | None, CONFIG_OPTION] = None,
    verbose: t.Annotated[int, VERBOSITY_OPTION] = 0,
) -> None:
    """
    Führe Sicherheitskopien durch

    Für jedes angeschlossene Speichermedium wird eine Sicherheitskopie gemäß
    der Konfiguration durchgeführt. Das Speichermedium wird hierfür
    entschlüsselt und gemountet. Nachdem die Sicherungskopie durchgeführt
    wurde, wird es wieder vollständig geschlossen.

    Die Sicherheitskopien werden sequentiell durchgeführt. Dadurch wird
    sichergestellt, dass auch auf HDDs brauchbare Lesegeschwindigkeiten erzielt
    werden können.

    Direkt nach Beendigung der Durchführung der Sicherheitskopien, d.h. nachdem
    `butter-backup backup` zurückgekehrt ist oder nachdem die Durchführung der
    Sicherheitskopien des nächsten Speichermediums begonnen wurde, kann das
    entsprechende Speichermedium physisch entfernt werden. Eine Wartezeit oder
    weitere manuelle Schritte sind nicht nötig.
    """
    setup_logging(verbose)
    try:
        parsed_config = _read_configuration(config)
        had_unmount_error = False
        for cfg in parsed_config.DeviceConfigurations:
            if _skip_device(
                cfg,
                log_missing=lambda cfg: logger.info(
                    f"Speichermedium {cfg.Name} existiert nicht. Es wird kein Backup angelegt."
                ),
                log_opened=lambda cfg: logger.warning(
                    f"Speichermedium {cfg.Name} ist bereits geöffnet. Es wird übersprungen."
                ),
            ):
                continue
            try:
                if not _run_script(cfg.PreScript, "PreScript", parsed_config, cfg):
                    had_unmount_error = True
                    continue
                backend = bb.BackupBackend.from_config(cfg)
                sh.refresh_sudo(parsed_config.SudoPassCmd)
                open_dir = parsed_config.OpenDirectory
                dest = open_dir / cfg.Name if open_dir is not None else None
                try:
                    with (
                        sdm.decrypted_device(
                            cfg.device(), cfg.DevicePassCmd
                        ) as decrypted,
                        sdm.mounted_device(
                            decrypted, dest, compression=cfg.compression()
                        ) as mount_dir,
                    ):
                        had_unmount_error |= not backend.do_backup(
                            mount_dir, parsed_config.SudoPassCmd
                        )
                        # A backup could take so long that the sudo session expires. In this
                        # case the user would have to enter the password again to unmount and
                        # close the device. To prevent this, the sudo session is refreshed.
                        sh.refresh_sudo(parsed_config.SudoPassCmd)
                except sdm.UnmountError as e:
                    _print_error(_unmount_errmsg(cfg, e))
                    had_unmount_error = True
            finally:
                had_unmount_error |= not _run_script(
                    cfg.PostScript, "PostScript", parsed_config, cfg
                )
    except sh.PassCmdError as e:
        _print_error(_pass_cmd_errmsg("backup", e))
        raise typer.Exit(1) from None
    raise typer.Exit(had_unmount_error)


@app.command()
def format_device(
    backend: t.Annotated[ValidBackends, typer.Argument()],
    device: t.Annotated[
        Path, typer.Argument(exists=True, dir_okay=False, readable=False)
    ],
    file_system: t.Annotated[
        ValidFileSystems | None,
        typer.Option(
            "--file-system",
            help="Dateisystem für das Restic-Backend. Andere Werte als `btrfs` nur für das"
            "Restic-Backend gültig. Unterstützte Dateisysteme: btrfs, ext4.",
        ),
    ] = None,
    config_to: t.Annotated[
        Path | None,
        typer.Option(
            help="Datei, in welche die generierte Konfiguration geschrieben werden"
            " soll. Die angegebene Datei darf nicht existieren. Wenn nicht"
            " angegeben, wird die Konfiguration auf STDOUT ausgegeben.",
        ),
    ] = None,
    verbose: t.Annotated[int, VERBOSITY_OPTION] = 0,
) -> None:
    """
    Richtet Speichermedium für butter-backup ein

    Das angegebene Speichermedium wird vollständig zur Erstellung von
    Sicherheitskopien mit `butter-backup` vorbereitet. Es wird eine
    Konfiguration ausgegeben, die nur noch um die zu sichernden Ordner bzw.
    Dateien ergänzt werden muss.

    Die in der ausgegebenen Konfiguration enthaltenen Passwörter werden mittels
    kryptographisch sicheren Methoden erstellt.

    Es wird dringend angeraten, die Passwörter nicht in der Konfiguration zu
    belassen, sondern in einen Passwortmanager zu tun. Der Autor verwendet
    `butter-backup` zusammen mit dem Passwortmanager `pass` und 1Passwords
    Kommandozeilenprogramm.
    """
    setup_logging(verbose)
    file_system = file_system or _get_default_file_system(backend)

    if file_system != ValidFileSystems.btrfs and backend != ValidBackends.restic:
        raise typer.BadParameter(
            "Andere Dateisysteme als BtrFS sind nur für das Restic-Backend gültig.",
            param_hint="'--file-system'",
        )
    config_writer: Callable[[str], Any]
    if config_to is None:
        config_writer = rich.print_json
    else:
        if config_to.exists():
            _print_error("Zieldatei für ButterBackup-Konfiguration existiert schon!")
            raise typer.Exit(1)
        config_writer = config_to.write_text
    config: cp.DeviceConfiguration
    match backend:
        case ValidBackends.btrfs_rsync:
            config = prepare_device_for_butterbackend(device)
        case ValidBackends.restic:
            config = prepare_device_for_resticbackend(device, file_system.value)
        case _:
            t.assert_never(backend)
    json_serialisable = json.loads(config.model_dump_json(exclude_none=True))
    wrapper = {"DeviceConfigurations": [json_serialisable]}
    config_writer(json.dumps(wrapper, indent=4, sort_keys=True))


@app.command()
def version() -> None:
    """Gibt butter-backups aktuelle Version an"""
    rich.print(__version__)


def cli() -> None:
    app()


if __name__ == "__main__":
    cli()
