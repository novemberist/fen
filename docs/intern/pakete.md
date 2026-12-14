# Pakete und Installation

Einzelheiten für die Arbeit an Packer, Starter und Installation (`tools/package*`, `build.sh install`, `--version`;
Wegweiser: `CLAUDE.md`). Vor der Arbeit an diesem Gebiet ganz lesen. Für Nutzer: `docs/projekte-ausliefern.md`; der
Export im Editor: `docs/editor.md`.

## Packer

- `tools/package.sh <Projekt> [Ziel] [--program Pfad]` ruft nur `tools/package_project.py`. Pfade der Argumente gelten
  im Arbeitsverzeichnis des Aufrufs, gearbeitet wird in der Engine-Wurzel (`os.chdir`). Projekt ist jeder Ordner mit
  `project.game`, auch außerhalb des Repos; sein Ordnername ist Paket- und Programmname (`[a-zA-Z0-9_-]+`, nicht in
  `RESERVED_NAMES`).
- Ziel: Argument vor `export-path` (relativ zum Projekt) vor `<Projekt>/dist/<Name>`. `export-target`,
  `export-form`, `export-fennel` erlauben nur `native`, `folder`, `off` (`export_options`); andere Werte scheitern in
  Schritt 1. `src/core/project.f90` kennt die Schlüssel, deutet sie nicht.
- Ohne `--program` baut `dist_program` im Profil `dist` (generisch); so exportiert der Editor. In einer Installation
  (`installed`: `build/version` da, `build.sh` nicht) baut nichts: Vorgabe ist deren `fen`, Skripte und Shader aus
  ihrem `build/`; geschrieben wird nur neben dem Ziel. Fennel kommt dort aus `vendor/` (`LUA_PATH` in
  `compile_project`). Mit `--program` nimmt
  der Packer das Programm und die vorhandenen `build/scripts`, `build/shaders`; so arbeiten die Gruppe `package` und
  das Drehbuch `test_editor_export`. Der Editor-Export (`scripts/editor_export*.fnl`) steht in `docs/editor.md`.
- Schritt 1 (Prüfen) vor jedem Bau: Name, kein Symlink als Projektwurzel, Verweise aus dem Projekt
  (`outside_links`: nur Ziele im Projekt oder unter `assets/` der Engine, jedes Glied eines Pfads zählt), Ziel
  (`validate_target`: kein Verweis; leerer Ordner gilt als fehlend; abgewiesen werden Ordner ohne Marke, Pakete mit
  anderer Zeile `Projekt:` und Pakete mit einem Ordner ohne `W_OK`), keine Überlappung mit Quellen, Szenenordnern,
  `build/scripts`, `build/shaders` oder `build/tmp` selbst (ein Ordner unter `build/tmp` und `<Projekt>/dist` sind
  erlaubt), keine Dateien außerhalb des Manifests im alten Paket (`foreign_files`), Lizenzdateien vorhanden, verwaiste
  Bühnen im Zielordner abräumen, Platz dort (`check_space`, Schätzung), Schreibrecht (`make_parents`, legt Fehlendes an
  und nimmt es beim Scheitern fort).
- Schritte 2 bis 6 in einer Bühne `<Zielordner>/.package-project.*/package` mit Datei `owner` (PID, Startzeit,
  PID-Namensraum): neben dem Ziel, damit `renameat2` auf jeder Platte geht; Bauausgaben eines Laufs (`scratch`)
  ebenfalls dort. `remove_orphan_stages(Zielordner)` löscht nur Bühnen, deren Besitzer sicher tot ist. Veröffentlichen über
  `renameat2` (NOREPLACE neu, EXCHANGE beim Ersetzen); das alte Paket landet in der Bühne und geht mit ihr.
- Abbruch (SIGINT, SIGTERM) vor dem Veröffentlichen: Kindgruppen bekommen SIGTERM und `CHILD_GRACE`, dann SIGKILL
  (Leiter über `waitid(WNOWAIT)` beobachtet, damit die Gruppennummer bis dahin gilt); das alte Paket bleibt bytegleich.
  Das Veröffentlichen selbst blockiert Signale.
- `package_items` ist die einzige Kopierliste: Programm, `build/scripts/*.lua` ohne `script_allowed` (Prüfskripte,
  Spielwiesen, Messungen, `*_probe`, `EXCLUDED_SCRIPTS`), alle `.spv`, `assets/` der Engine ohne `EXCLUDED_ASSETS`
  (`editor`), `project.game`, `assets/` und `scene_directories` des Projekts (`scenes`, `prefabs`, Ordner aus
  `scenes =`, `materials`), `*.md`, `LICENSE*` und `COPYING*` der Projektwurzel, `licenses()` (`LICENSE.md` und jede `*LICENSE*` unter
  `assets/`). Wer etwas Neues ins Paket bringt, erweitert diese Liste, keinen zweiten Weg.
- `compile_project` übersetzt die Projektquellen wie `build.sh` die der Engine (erlaubte Globale, Makropfade, Probe mit
  `luajit -bl`) nach `build/project/<Name>/`, dazu `scripts/_project_behaviors.lua` (Dateiliste für
  `release-files` in `scripts/behavior_files.fnl`). Die Suche (`project_sources`, `EXCLUDED_PROJECT_DIRS`) ist dieselbe
  wie `SKIP` in `behavior_files.fnl`; beide gemeinsam ändern. `project_script_allowed`: `test*`, `bench_*`, `play_*`
  direkt in `scripts/` nur, wenn die Datei das gleichnamige Verhalten anlegt.
- Schritt 6: `check_play_dependencies` (kein `require` einer Spielwiese der Engine), Warnungen zu Elternmaterialien
  (`material_parents`), Knotengruppen und deren Bildern (`material_groups`, nimmt aufgerufene Gruppen mit); je Art
  höchstens zehn bzw. fünf Zeilen und eine Zusammenfassung. Danach `MANIFEST.txt` und Rechte 755/644.
- `check_sizes` mit `SIZE_LIMITS` (dezimale Bytes, rund 20 bis 30 % über dem Paket von `examples/crystal_hunt`):
  Fehler ab der Grenze, Warnung ab 90 %. Nur die Gruppe ruft es; das Programm zählt dort nicht (Debug-Bau).

## Ausgabe (Zeilenvertrag mit dem Editor)

`Schritt <n>/6 <Name>` (Prüfen, Bauen, Skripte, Shader, Assets, Paket prüfen), am Ende je Teil `Teil <Name> <Bytes>`
und `Paket: <Ziel> (<x,y> MB), Start mit <Ziel>/start.sh`; Fehler eine Zeile `FEHLER: …` auf stderr, Status 1.
Bauausgaben gehen in eine Datei; bei einem Fehler kommen Ortszeilen (`pfad:zeile:spalte:`, höchstens 20) einzeln, dann
die letzten fünf Zeilen in der Fehlerzeile. Der Editor-Export deutet diese Zeilen: Wortlaut nur gemeinsam mit ihm
ändern; `test_line_contract` hält ihn fest.

## Marke und Starter

- `MARKER = 'Fen Package 1'` ist die erste Zeile von `MANIFEST.txt`, danach `Projekt: <Name>` und SHA-256 jeder Datei.
  Dieselbe Marke steht in `scripts/editor_project_files.fnl` (`PACKAGE-MARKER`: der Editor erkennt Pakete); beide
  gemeinsam ändern. Ersetzt wird nur ein Ordner mit Marke.
- `tools/package_start.sh.in` wird `start.sh` (`@NAME@` ersetzt). Er setzt `FEN_ROOT` auf das Paket und **immer**
  `FEN_WRITE_DIR=${XDG_DATA_HOME:-$HOME/.local/share}/fen/userdata/<Name>` (umask 077, relatives `XDG_DATA_HOME`:
  Status 2), dann `exec <Paket>/<Name> --release --game <Paket>/project/<Name>`. Ohne `FEN_WRITE_DIR` hielte
  `choose_write_root` ein beschreibbares Paket mit `build/` für einen Checkout und schriebe hinein.
- Mit Schreibwurzel liegen Spielstände unter `<W>/saves/` (`save_directory`), Fotos aus Skripten unter
  `<W>/screenshots/` (`capture_directory`); ohne sie `build/saves/<Projekt>/` bzw. `build/screenshots/` (mit
  `--release` `screenshots/`) im Arbeitsverzeichnis. Paket und Installation brauchen keine weitere Umgebungsvariable.

## Installation

- `./build.sh install [--prefix p] [--program datei]` (`install_engine` in `build.sh`): Vorgabe Profil `dist`
  (`-march=x86-64-v2`, mit `--c-flag` auch für den C-Anteil des SDL-Bindings), Ziel `~/.local/opt/fen`. Ohne
  `--program` baut es selbst; mit `--program` übernimmt es ein gebautes Programm und `build/scripts`, `build/shaders`,
  `build/editor/script_function_table.lua` des Checkouts (Profil nur aus einem gesetzten `$PROFILE`, sonst „unbekannt“). Hält `build/.lock` beim
  Kopieren.
- Aufbau: `p/versions/<Zeit>-<Commit>[-dirty]/` mit `fen`, `build/{scripts,shaders,editor,version}`, `scripts/`
  (Fennel-Quellen ohne Prüfskripte, für den Entwicklungsmodus), `assets/`, `examples/` ohne Prüfskripte und `build/`,
  `docs/` ohne `intern`, `README.md`, `LICENSE.md`, `vendor/fennel.lua` (aus `vendor/` oder dem System) mit
  `vendor/fennel-LICENSE.txt` (SPDX-Kopf der Datei und MIT-Text; ohne `SPDX-License-Identifier: MIT` bricht es ab),
  der Packer (`tools/package.sh`, `package_project.py`, `package_start.sh.in`, `fennel_compile.lua`,
  `fennel_globals.lua`); Beispiele ohne `dist/`, danach
  `chmod -R a-w`. Bühne `versions/.<Name>.<PID>`, `mv -T`; `current` wird über einen Verweis atomar getauscht, dann der
  Starter `bin/fen` (setzt `FEN_ROOT` auf das aufgelöste `current`). Die vorige Version bleibt, ältere werden gelöscht.
- Gelöscht wird unter `versions/` nur Eigenes: `own_version` (Name `<JJJJMMTT>-<HHMMSS>-<Commit>[-dirty][-PID]`,
  Ordner mit `build/version`) und `own_stage` (`.<Fassung>.<PID>`). Liegt dort anderes, bricht `install` vor dem
  Bauen ab und löscht nichts. `-dirty`: geänderte verfolgte Dateien oder nicht verfolgte unter dem, was kopiert wird.
- `build/version` hält `Commit <sha>, Profil <profil>`. `fen --version` (`print_version` in `app/main.f90`) liest es
  über `FEN_ROOT`, weil es vor `enter_roots` läuft; ohne Datei oder Variable nur `fen 0.1.0`.
- `fen <projekt>`: ein Argument ohne `-` davor gilt wie `--game`, solange kein Projekt genannt ist (`read_arguments`);
  ein zweites ist eine unbekannte Option. `fen <projekt> --editor` öffnet es im Editor wie `--editor <projekt>`
  (`positional_project`).
- Eine Installation ist für `choose_write_root` schreibgeschützt (kein `W_OK` auf `build/`): Projekt außerhalb schreibt
  nach `<projekt>/build`, sonst `~/.local/share/fen/userdata/<Name>`; Fennel-Cache unter `~/.cache/fen/fennel-cache`.
  Mit `FEN_UNATTENDED` nur nach ausdrücklich gesetztem `XDG_DATA_HOME`.

## Gruppen und Gegenproben

Beide Gruppen haben `# Area: tools`, bauen nicht und nehmen `$FEN_MAIN` (Debug-Programm des Prüflaufs); Wegwerfordner
unter `build/check/<gruppe>`, `XDG_DATA_HOME` (bei `install` auch `XDG_CACHE_HOME`) dorthin, Schreibschutz per `trap`
wieder aufheben.

- `package` (`tools/check/package.sh`): Selbsttest `tools/test_package_project.py` (ohne Engine, erfundene Projekte:
  Packen und Ersetzen, Namen, Prüfskripte als Verhalten, fremdes Ziel, Symlinks und Überlappung, Verweise aus dem
  Projekt, Starter mit Attrappe als Programm, gescheitertes Veröffentlichen, Spielwiese, Größenwächter, Ortszeilen,
  Zeilenvertrag, SIGTERM in Schritt 4, Zielarten: leer, anderes Projekt, schreibgeschützt; Bühne neben dem Ziel,
  Packer in einer Installation). Wegwerfordner mit Leerzeichen im Pfad. Dann `examples/crystal_hunt`: Manifest gegen die Dateien, `check_sizes`,
  Start aus `/` mit 120 Bildern, Bild gleich dem aus dem Projekt, nichts im Paket entstanden. Ein Projekt außerhalb
  des Repos schreibt Foto und Spielstand, beschreibbar und schreibgeschützt nur in den Benutzerordner;
  `examples/courier_city` startet gepackt 60 Bilder.
- Gegenproben in `package`: Paket ohne Modell meldet Ersatz und zeigt ein anderes Bild; ohne `scenes/` die Meldung
  „Szenendatei … lässt sich nicht öffnen“; Programm ohne Starter aus `/` scheitert mit „build/scripts fehlt“; Packen
  über fremden Ordner abgewiesen, Ordner unverändert; ohne `FEN_WRITE_DIR` entsteht im beschreibbaren Paket etwas
  (die Probe „nichts im Paket“ greift also).
- `install` (`tools/check/install.sh`): Installation mit `--program "$FEN_MAIN"` nach `build/check/install/inst`,
  schreibgeschützt; `--version` mit Commit und Profil (ohne `PROFILE`: „unbekannt“); Beispiel als Kopie und Editor über `bin/fen` aus fremdem
  Verzeichnis, Bild gleich dem aus dem Checkout; kein Schreiben unter `versions/`; Fennel-Cache unter
  `XDG_CACHE_HOME`; zweite Installation tauscht `current` und behält die vorige, die dritte löscht die älteste;
  Lizenz von Fennel; `fen <projekt> --editor` gleich `--editor <projekt>`; Paket aus dem Packer der Installation
  (ohne Bau, mit ihrem `fen`) startet ohne Ersatz.
- Gegenproben in `install`: `--version` im Checkout ohne Commit; Programm ohne Starter scheitert; Bild eines anderen
  Schritts weicht ab; fremdes `versions/my-notes` verhindert die Installation und bleibt.

## Regeln

- Keine neue `FEN_*`-Variable und keine Prüfoption im Packer oder Starter (`docs/intern/budgets.md`); Prüffälle
  arbeiten mit Wegwerfordnern und Attrappen.
- Die Gruppen bauen nicht und bleiben unter 60 s; neue Fälle eher in den Selbsttest als in eine Gruppe.
- Paketform ist der Ordner mit Starter; Archive, generische Pakete für fremde Distributionen und Verteilung über
  Paketquellen gehören nicht in den Packer, solange es keinen Auftrag dafür gibt.
