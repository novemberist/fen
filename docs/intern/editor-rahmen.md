# Editor: Rahmen, Projekt und Befehle

Einzelheiten für die Arbeit am Editor (Wegweiser: `CLAUDE.md`). Vor der Arbeit an diesem Gebiet ganz lesen. Spielen,
Konsole und Einstellungsfenster: `editor-spielen.md`. Handbuch für Nutzer: `docs/editor.md`.

## Start

- `fen --editor [verzeichnis]` (`./run.sh -- --editor [verzeichnis]`), wie `godot --editor --path`. Ohne Verzeichnis
  erscheint die Startseite (Projektwahl: zuletzt geöffnet, Beispiele `examples/crystal_hunt` und
  `examples/courier_city`, „Neues Projekt …“, Pfadfeld). Das Verzeichnis ist das Projekt mit `project.game`.
- `app/main.f90` setzt für `--editor` ohne Projektdatei des Editors: Titel „Fen Editor“, 1280 × 720,
  Neuzeichnen nur bei Bedarf, eigene Fensterleiste, `dev-keys = ctrl+shift`, Hintergrundrate, Skript
  `scripts/editor.fnl` (mit `--script` ein anderes, etwa ein Drehbuch, das den Editor lädt).
- Die Einstellungen des Editors (Datei `editor`), „Zuletzt geöffnet“ und die Fensterlagen liegen unter
  `<W>/saves/editor/` (`W` = `FEN_WRITE_DIR`, sonst `build/saves/engine/`). Geschrieben wird immer über eine
  Nebendatei (`atomic_write`): Eine volle Platte lässt die alte Datei stehen.
- Assets des Editors (Rahmen `editor.ui`, Vorschau-Umgebungen, Vorschaumodelle, Raster) unter `assets/editor/`,
  Symbole unter `assets/icons/`, Texte in `assets/lang/{de,en}.lang` (Schlüssel `app.*`, `ed.*`).

## Aufbau

- `editor.fnl` ist der Rahmen: `init`, `update`, Rückruftabelle. Die Teile `editor_app_*` (state, start, shell,
  wiring, commands, documents, project, exports, …) sind nur wegen der Grenze von 200 lokalen Namen getrennt.
- `editor_frame` hält Maße (aus dem Thema, `ui_metrics`), Teilerlagen und die Einstellungsdatei; `editor_bar` die
  Kopfleiste (Menüs links, Spielgruppe mittig, Fensterknöpfe); `editor_dock` gelöste Reiter (Fenster im Programm,
  kein Fenster des Systems); `editor_side` den linken Bereich (Szenenbaum oder „Laufend“); `editor_empty` die
  Leerzustände; `editor_distraction_free` den ablenkungsfreien Modus.
- Projekt: `editor_project` (Baum, „Zuletzt geöffnet“, Beispiele), `editor_project_ui` (Projektbrowser, Startseite),
  `editor_project_files` (Umbenennen mit Verweisen, Papierkorb nach Freedesktop, nie endgültig löschen),
  `editor_project_new` und `editor_new` (Anlegen von Dateien, Vorlagen, Projekten), `editor_save_as`,
  `editor_quick_open`, `editor_recent`.
- „Neues Projekt …“ fragt wie Godot nur Ordner und Namen (`ordner/name`, `~/` ist das Benutzerverzeichnis; Vorschlag
  ist der Ordner neben dem offenen Projekt) und legt direkt an: `project.game`, `scenes/main.scene` samt Umgebung,
  `scripts/<name>.fnl` (stellt die Startszene auf), leere Ordner `materials` und `assets`
  (`editor_project_new.project-files`). Ohne offenes Projekt öffnet der Editor es sofort; sonst nennt er den Pfad.
- Dokumente: `editor_session` führt die Reiter und die editorweite Liste für Rückgängig (Datei-, Szenen- und
  Einstellungsaktionen); Textänderungen stehen allein in der Geschichte ihres Dokuments (`documents`). Strg+Z im
  Texteditor nimmt nur dessen Text zurück. `editor_documents` ist die Reiterleiste, `model_document` das Dokument
  der `.model`-Dateien.
- Engine-Teile, die nur der Editor ruft, liegen ebenfalls flach in `scripts/` (Klasse engine): `channel_client`,
  `running_tree`, `ui_repl_model`, `command_icons`, `documents_preview`.

## Befehle

- Ein Register (`editor_commands`): `commands.register {:id :label :group :callback …}`; Menüs, Kontextmenüs,
  Befehlspalette (Strg+Umschalt+P) und Kürzel lesen dieselben Einträge. Wo ein Befehl im Menü steht, sagt nur
  `editor_menus`; Kürzel stehen in `editor_keys` (vom Nutzer änderbar, Seite „Kürzel“), Symbole in `command_icons`.
- Kennungen (Befehle wie `file.save`, Rückrufe, Bereiche, Einstellungsschlüssel, Elementnamen) sind englisch;
  Drehbücher und der Befehlskanal nennen sie.
- Befehlskanal: Die Kurzform `commands [filter]` listet die Befehle der laufenden Anwendung, `run <id>` führt einen
  aus (`channel_control.fnl`, Weg über `dev_bootstrap.lua`). Die Kurzform `tree` liefert den Szenenbaum.
- Beenden: Datei → Beenden (Strg+Q) und der Schließknopf des Fensters fragen bei ungespeicherten Dokumenten
  („Verwerfen | Abbrechen | Alle speichern“, `editor_quit`). Dafür schaltet der Editor mit
  `engine.set-window-close-asks true` das Beenden der Engine beim Schließwunsch ab und holt den Wunsch je Schritt
  mit `engine.window-close-requested?` (Fortran: `frame_set_close_asks` in `window_frame.f90`, Fall
  `SDL_EVENT_WINDOW_CLOSE_REQUESTED` in `platform.f90`). Ein Signal (SIGTERM) beendet weiter sofort.

## Export

- Datei → Exportieren … (`file.export`): `editor_export_ui` (Fenster Angaben, Fortschritt, Ende; Auftrag über
  `engine.job-start` und den einen Auftragsplatz `editor_job_slot`), `editor_export` ohne Engine (Zeilen des Packers
  deuten, Stand eines Laufs, Ziel und Argumente, Hinweise). Eingehängt in `editor_app_commands` (Anmelden,
  Ausführen), `editor_files` (`install`, `step`), `editor_quit` (`hold-quit?`), `editor_menus`.
- Packer `tools/package.sh` relativ zur Engine-Wurzel (FEN_ROOT ist das Arbeitsverzeichnis); ohne ihn oder ohne
  Entwicklungsmodus wird der Befehl nicht angemeldet. Ohne `build.sh` (Installation) geht das laufende Programm als
  `--program` mit, im Checkout baut der Packer im Profil `dist`. Ausgabe nach `<W>tmp/export/<Name>.log`.
- Die Hinweise (`HINTS`) hängen am Wortlaut der Fehler in `tools/package_project.py`; das Drehbuch prüft ihn.
- Nach einem Erfolg kommt ein geänderter Ordner als `export-path` über die Sitzung in `project.game` (Rückgängig);
  ein gescheiterter Versuch schreibt nichts.

## Bewusst nicht im Editor

Pinsel- und Kachelbearbeitung, Atlas, Oberflächen- und Dialogdesigner, Fenster des Systems je Reiter, die im Editor
eingebettete Spielansicht und „Als Bild speichern“ für Materialien (Abschnitt 4 des Neustart-Entwurfs). Nicht-Ziele
bekommen weder Code noch Vorkehrungen; Sprachschlüssel und Symbole dazu sind nicht mitgekommen.

## Offene Punkte

- Ein Themenwechsel im Lauf setzt die Maße des Rahmens nicht neu (sie gelten ab dem Laden).
- Hilfe → Skript-Funktionen braucht die Datentabelle aus `tools/list_script_functions.py --table`; `build.sh`
  erzeugt sie noch nicht.

## Prüfen

- Drehbücher laden den Editor über die Hilfe `scripts/test_editor_kit.fnl`: `(local k (kit.new "editor_x"))`,
  `k.plan` mit `k.wait-for`, `k.input "<kurzform>"` (jede Kurzform des Kanals), `k.command id`, `k.check`,
  `k.find`, `k.ask`, `k.frame`, `k.file-has?`. Warten endet nach 180 Schritten und 10 s echter Zeit, je nachdem, was
  später kommt. Die Hilfe druckt „<name>: alle <n> Prüfungen bestanden“ oder die Fehler und beendet.
- Gruppen kopieren das Beispiel nach `build/check/<gruppe>/project` und setzen `FEN_WRITE_DIR` auf ein eigenes
  Verzeichnis: So berührt kein Lauf die Einstellungen des Nutzers oder das Beispiel selbst.
- `editor_export` (`scripts/test_editor_export.fnl`): Export einer Kopie von `crystal_hunt` mit dem echten Packer
  (`--program` = Programm des Prüflaufs) bis zum Paket, das danach startet; Fehler mit fremdem Zielordner; Abbruch
  und Beenden während eines Exports mit einem Ersatzpacker, dessen Kind nur das Signal an die Gruppe beendet.
  Gegenproben (jede lässt die Gruppe scheitern): Menüeintrag, Schritt-Einhängung, Zeilenmuster, Merken des Ordners,
  `job-stop`, Wortlaut im Packer, Kind des Ersatzpackers außerhalb der Gruppe (`setsid`).
- `editor_frame`: Projektwahl ohne Projekt, dort „Neues Projekt …“ (das neue Projekt öffnet mit seiner Startszene und
  startet danach als Spiel ohne Skriptfehler) und Hilfe → Handbuch (`help.manual`, Reiter `docs/editor.md`); mit `examples/crystal_hunt` Baum, Menüs, Befehle, Duplizieren,
  Speichern (Datei hat eine Entity mehr), Rückgängig und Speichern (wieder gleich); Bild gegen
  `test/reference/editor_frame.png`. Gegenprobe: ein schreibgeschützter Szenenordner lässt sie scheitern.
