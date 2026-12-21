<img src="../logo.png" alt="ButterBackup-Logo" height="150px" align="right">

# ButterBackup - Backups so geschmeidig wie Butter!

**Inkrementelle Vollbackups dank BtrFS**

## Installation

ButterBackup kann direkt von PyPI installiert werden:

```bash
pipx install butter-backup
```

Es ist aber auch möglich, das Projekt aus dem lokalen Quellcode zu installieren:

```bash
uv build
pipx install dist/butter-backup-<version>.whl
```

## Benutzung

[![asciicast](https://asciinema.org/a/HTFzRxEWw8ltCoP6NDNo6tITP.svg)](https://asciinema.org/a/HTFzRxEWw8ltCoP6NDNo6tITP)

## Verfügbare Module zum Anlegen von Sicherungskopien

Momentan stehen zwei Module zum Anlegen von Sicherungskopien zur Verfügung.
Weitere Module sind momentan nicht geplant, aber prinzipiell möglich. Anfragen
dazu sind sehr willkommen!

### BtrFSRsync

Dieses Modul eignet sich besonders für Nutzer, die ihre Sicherungskopien
einfach im Dateimanager durchsuchen möchten. Es kombiniert die Vorteile von
BtrFS-Snapshots mit der Effizienz von `rsync`. Jeder Sicherungsvorgang legt ein
neues BtrFS-Subvolume an, indem ein Snapshot des jüngsten Subvolumes erstellt
wird. Dann wird mit `rsync` eine inkrementelle Kopie der Quelldateien in das
neue Subvolume angelegt. Dies hat den Vorteil, dass die Sicherungskopie sehr
schnell angelegt werden kann, da nur die geänderten Dateien kopiert werden
müssen. Gleichzeitig sind die Sicherungskopien sehr platzsparend, da nur die
geänderten Blöcke zusätzlich Speicherplatz benötigen.

Am Ende verhält sich jede Sicherungskopie wie eine Vollsicherung, da jedes
Subvolume alle Dateien enthält. Gleichzeitig wird aber nur der Speicherplatz
von inkrementellen Sicherungen benötigt.

Die Sicherungskopien können sehr einfach durchsucht werden, da jedes Subvolume
als normales Verzeichnis erscheint. Nach `butter-backup open` sind alle
Sicherungskopien direkt im Dateimanager verfügbar.

**Achtung:** Durch die konkrete Art der Verwendung von `rsync` werden Dateien,
die denselben Namen, dieselbe Größe und denselben Zeitstempel haben, nicht
kopiert. Sollte also z.B. ein Prozess auf einem Dateisystem ohne
Änderungszeitstempel wiederholt Dateien überschreiben, ohne deren Größe zu
ändern, so werden diese Dateien in der Sicherungskopie nicht aktualisiert.

### Restic

Dieses Modul verwendet `restic`, um Sicherungskopien anzulegen. Das Programm
`restic` ist ein sehr ausgereiftes Programm zum Anlegen von verschlüsselten
Sicherungskopien mit fortgeschrittener Deduplizierung. Mehr Informationen zu
`restic` und seinen Fähigkeiten finden sich auf [der offiziellen
Webseite](https://restic.net/). Für technisch versierte Nutzer wird dieses
Modul empfohlen.

Hier steht nach `butter-backup open` nur ein einzelnes Verzeichnis zur
Verfügung, in dem alle Sicherungskopien von `restic` enthalten sind. Der
Zugriff auf einzelne Sicherungskopien erfolgt über die `restic`-Kommandozeile.

## Konfigurationsdateien

ButterBackup erlaubt und erfordert für jedes Gerät, z.B. eine externe
Festplatte, eine eigene Konfiguration. Diese Konfigurationen werden in einer
einzigen Datei abgelegt, die von ButterBackup eingelesen wird.

Wenn kein `--config`-Argument übergeben wird, prüft ButterBackup diese
Standardpfade in dieser Reihenfolge:

1. `~/.config/butter-backup/config.json5`
2. `~/.config/butter-backup/config.json`
3. `~/.config/butter-backup/config.toml`
4. `~/.config/butter-backup/config.yaml`

Es ist außerdem möglich, den Pfad zur Konfigurationsdatei jedem Kommando mit
dem Flag `--config` anzugeben.

Jede Gerätekonfigurationen in der Konfigurationsdatei enthält alle
Informationen, die nötig sind, um Sicherungskopien für dieses Zielgerät
anzulegen. Das schließt die konkret zu sichernden Dateien und Verzeichnisse
ein.

Beispiele für Konfigurationsdateien befinden sich im Verzeichnis `examples/`.
Es existiert eine Datei pro unterstütztem Format mit je einem Beispiel für beide
Module.

### Erlaubte Dateiformate

ButterBackup akzeptiert Konfigurationsdateien in den folgenden Formaten:

- **JSON5** – JSON-Erweiterung mit Kommentaren und abschließenden Kommas (`*.json5`)
- **JSON** – Wird als JSON5 geparst (`*.json`)
- **TOML** - Standard-TOML (`*.toml`)
- **YAML** – Standard-YAML (`*.yaml`)

Da `*.json`-Dateien als JSON5 geparst werden, können auch in diesen Dateien
Kommentare und abschließende Kommas verwendet werden.

Beispielkonfigurationen für alle vier Formate befinden sich im Verzeichnis
`examples/`.

### Aufbau und Einschränkungen

Eine Konfigurationsdatei enthält eine **nicht-leere Liste** von
Gerätekonfigurationen. Jede Konfiguration beschreibt genau ein
Sicherungsgerät und gehört zu einem der beiden verfügbaren Module
(BtrFSRsync oder Restic).

Folgende Einschränkungen gelten für die gesamte Liste:

- Die Liste darf **nicht leer** sein.
- Das Feld `Name` muss innerhalb der Liste **eindeutig** sein.
- Das Feld `Backend` legt den Typ der Gerätekonfiguration fest und muss
  entweder `btrfs-rsync` oder `restic` sein.

#### Gemeinsame Felder

Alle Gerätekonfigurationen teilen die folgenden Felder:

| Feld                     | Pflichtfeld | Beschreibung                                                                                                          |
| ------------------------ | ----------- | --------------------------------------------------------------------------------------------------------------------- |
| `Backend`                | ja          | Typ der Gerätekonfiguration; erlaubt sind `btrfs-rsync` und `restic`                                                  |
| `UUID`                   | ja          | UUID des Sicherungsgeräts (bestimmbar mit `sudo blkid -s UUID /dev/<device>`)                                         |
| `DevicePassCmd`          | ja          | Shell-Befehl, der das Passwort zur Geräteverschlüsselung ausgibt                                                      |
| `BackupRepositoryFolder` | ja          | Name des Verzeichnisses auf dem Gerät, in das gesichert wird                                                          |
| `Name`                   | nein        | Anzeigename der Konfiguration; muss ein gültiger Pfadbestandteil sein; wird auf `UUID` gesetzt, falls nicht angegeben |
| `ExcludePatternsFile`    | nein        | Pfad zu einer Datei mit Ausschlussmustern (`rsync`-Format)                                                            |
| `PreScript`              | nein        | Ausführbare Datei vor der Sicherung dieses Geräts                                                                     |
| `PostScript`             | nein        | Ausführbare Datei nach der Sicherung dieses Geräts                                                                    |

#### Backup-Skripte

Jedes Skript kann als Pfad oder als Liste aus Pfad und Argumenten angegeben
werden, z.B. `PreScript: ["/pfad/zum/skript", "pre"]` in YAML. Relative Pfade
beziehen sich auf das aktuelle Arbeitsverzeichnis, nicht auf die
Konfigurationsdatei; `~` wird expandiert. Beim Einlesen der Konfiguration muss
das Skript eine ausführbare Datei sein. Argumente werden direkt, ohne Shell,
übergeben.

Skripte laufen nur für von `backup` ausgewählte Geräte, nicht bei `open` oder
`close`. Das Pre-Skript läuft vor dem Öffnen des Sicherungsgeräts, das
Post-Skript nach dem Versuch, dieses zu schließen, auch wenn Backup oder
Pre-Skript fehlschlagen.
Ein fehlgeschlagenes Pre-Skript verhindert das Backup dieses Geräts. Kann ein
Skript nicht gestartet werden oder endet es mit einem Fehlercode, endet der
Befehl mit einem Fehlerstatus. Bei erzwungenem Prozessabbruch ist die
Bereinigung nicht garantiert.

Das Skript erbt die Umgebung, wobei vorhandene `BUTTER_BACKUP_`-Variablen durch
die anwendbaren globalen und aktuellen Geräteoptionen ohne `null` ersetzt
werden. Die Namen sind in Großbuchstaben mit Unterstrichen, z.B.
`BUTTER_BACKUP_SUDO_PASS_CMD` und `BUTTER_BACKUP_DEVICE_PASS_CMD`. Strings und
Pfade werden als Text, Listen, Mengen und Zuordnungen als JSON übergeben (die
Reihenfolge von Mengen ist nicht festgelegt). Andere Gerätekonfigurationen
werden nicht übergeben. Die Werte können sensible Passwortbefehle enthalten;
daher nur vertrauenswürdige Skripte verwenden und auf deren Ausgabe achten.

Quellpfade werden beim Einlesen der Konfiguration vor dem Pre-Skript geprüft.
Pfade auf einem durch das Pre-Skript eingehängten Laufwerk müssen daher zu
diesem Zeitpunkt bereits existieren.

#### BtrFSRsync-spezifische Felder

| Feld          | Pflichtfeld | Beschreibung                                                               |
| ------------- | ----------- | -------------------------------------------------------------------------- |
| `Compression` | nein        | Gewünschte BtrFS-Kompression, z.B. `zstd:3` (Standard: keine)              |
| `Folders`     | ja          | Zuordnung von Quellverzeichnissen zu Zielverzeichnisnamen auf dem Gerät    |
| `Files`       | ja          | Menge von Quelldateien, die einzeln gesichert werden sollen                |
| `FilesDest`   | ja          | Zielverzeichnisname auf dem Gerät, in den die Einzeldateien kopiert werden |

Für das BtrFSRsync-Modul gelten zusätzlich folgende Einschränkungen:

- Die Dateinamen aller Einträge in `Files` müssen **eindeutig** sein.
- Die Zielverzeichnisnamen in `Folders` müssen **eindeutig** sein.
- `FilesDest` darf **nicht** mit einem Zielverzeichnisnamen aus `Folders`
  übereinstimmen.

#### Restic-spezifische Felder

| Feld                | Pflichtfeld | Beschreibung                                                     |
| ------------------- | ----------- | ---------------------------------------------------------------- |
| `FilesAndFolders`   | ja          | Menge von Quelldateien und -verzeichnissen, die gesichert werden |
| `RepositoryPassCmd` | ja          | Shell-Befehl, der das Passwort des Restic-Repositorys ausgibt    |

## Gefährdungsszenario

ButterBackup wurde entworfen, um gegen eine Reihe spezieller
Gefährdungsszenarien zu schützen. Die konkreten Bedrohungen und die
entsprechenden Gegenmaßnahmen gibt die folgende Tabelle an. Auf die
Übersichtstabelle folgt eine etwas ausführlichere Diskussion der Maßnahmen.

| Bedrohung                                          | Gegenmaßnahme                        |
| -------------------------------------------------- | ------------------------------------ |
| Dateien verschlüsselnde Schadsoftware              | physikalisch getrennte Aufbewahrung  |
| fehlerhafte Sicherungskopien durch Fehlbenutzung   | sehr einfache Benutzung              |
| Verlust des Datenträgers                           | Vollverschlüsselung des Datenträgers |
| Zerstörung des Datenträgers durch Spannungsspitzen | physikalisch getrennte Aufbewahrung  |
| zu seltene Sicherungskopien                        | sehr einfache Benutzung              |

Diese Bedrohungen werden dadurch reduziert, dass eine sehr einfache Benutzung
die physikalisch getrennte Aufbewahrung des die Sicherungskopien enthaltenen
Datenträgers ermöglicht.

Eine einfach umzusetzende und verlässliche Maßnahme, um den Datenträger
vor Zerstörung durch Spannungsspitzen zu schützen, ist, ihn vom Computer
physikalisch getrennt aufzubewahren. Gleichzeitig schützt diese Maßnahme
auch sehr gut vor der Zerstörung der Sicherungskopien durch Schadsoftware, da
sich die Sicherungskopien außerhalb des Zugriffs der Schadsoftware befinden.

Durch die physikalisch getrennte Aufbewahrung ergibt sich aber eine Bedrohung
durch Bequemlichkeit. Ein Prozess, für dessen Durchführung manuelle
Schritte nötig sind, ist fehleranfällig und läuft Gefahr, im Zweifel
nicht ausgeführt zu werden. Das Anlegen von Sicherungskopien stellt hier
keine Ausnahme dar.

ButterBackup begegnet dieser Gefahr dadurch, dass es das Anlegen einer
Sicherungskopie auf zwei manuelle Schritte reduziert. Es genügt, die
Festplatte mit dem Computer zu verbinden und das Programm zu starten. Alle
weiteren Schritte, z.B. Entschlüsselung, Kopie der Daten und Unmounten,
werden von ButterBackup übernommen.

Insgesamt ermöglicht ButterBackup, Sicherungskopien so sicher wie möglich
aufzubewahren ohne dabei zu verkomplizieren, neue Sicherungskopien anzulegen.

## Ausführung der Tests

ButterBackup hat eine umfangreiche Testsuite, die viele relevanten Aspekte des
Programms abdeckt. Diese wird ergänzt durch die ähnlich umfangreichen
Testsuites der Abhängigkeiten `storage-device-managers` und `shell-interface`.
Diese beiden Abhängigkeiten sind aus ButterBackup hervorgegangen, womit deren
Testsuite weitere für ButterBackup wichtige Aspekte gründlich abdeckt.

Für die schnelle Ausführung während der Entwicklung bietet es sich an, die
Testsuite direkt auszuführen. Dies ist wird im Abschnitt "schnell" erläutert.
Spätestens vor einem Release sollten aber auch die distributionsübergreifenden
Tests ausgeführt werden, da diese garantieren, dass ButterBackup auch unter
Arch und allen unterstützten Pythonversionen funktioniert.

**⚠️ Achtung:** Die Testsuite benötigt und fordert sudo-Rechte an, da sie
Loop-Geräte erstellen, verschlüsseln, formatieren und mounten muss. Die Tests
sind jedoch so konzipiert, dass sie sicher sind und das System nicht dauerhaft
oder relevant verändern. Sollten diesbezüglich Bedenken bestehen, kann auch nur
die Docker-basiert Testsuite ausgeführt werden.

### Schnell

#### Direkt

```bash
uv run ruff check .
uv run mypy .
uv run pytest
```

#### Mittels Makefile

```bash
make check-format check-linters run-undockered-tests
```

### Plattformübergreifende Tests

Es existiert eine umfassende Testsuite, die auch gewisse
Plattformabhängigkeiten erkennen kann. Die Docker-Tests existieren überhaupt
nur, weil es Probleme mit Arch gab.

Die Testsuite kann mittels `make` ausgeführt werden. Es ist auch eine
Parallelisierung mittels `make -j N` möglich, wobei N die Anzahl der Prozesse
angibt. Es hat sich jedoch herausgestellt, dass dies etwas instabil ist. Daher
wird empfohlen, die Tests bei Problemen zunächst sequenzielle auszuführen.

Diese Tests werden ergänzt durch eine Testmatrix auf Github. Diese Testmatrix
deckt Ubuntu mit allen unterstützten Pythonversionen ab. Dies erlaubt ggf., die
sehr lang laufende Docker-Testsuite seltener auszuführen.
