# Editor: Spielen, Konsole und Einstellungen

Einzelheiten für die Arbeit am Editor (Wegweiser: `CLAUDE.md`). Vor der Arbeit an diesem Gebiet ganz lesen. Rahmen,
Projekt und Befehle: `editor-rahmen.md`.

## Spielen

- „Spielen“ (`scene.play`, Strg+Eingabe; `scene.play-scene` für die offene Szene) speichert zuerst die ungespeicherten Dokumente über die
  Sitzung (bei fremder Änderung mit Konfliktdialog) und startet dann das Projekt als eigenen Prozess mit eigenem
  Fenster, wie Godot, Unity und Unreal: `--game <projekt> [--start-scene <szene>] --listen <W>control/play-<pid>`
  (`editor_play`, Engine-Seite `engine_process.fnl`). Der Kanal liegt unter der Schreibwurzel W des Editors; ein
  Projekt außerhalb des Engine-Verzeichnisses hätte als Kind eine eigene. Der Editor selbst bleibt unverändert;
  höchstens ein Kind je Editor.
- Die Statuszeile zeigt den Zustand („spielt“, „angehalten“, „beendet mit n“, „abgestürzt (Signal …)“). Pause und
  Einzelschritt schicken über `channel_client` die Kurzformen `pause`, `resume`, `step 1` an den Kanal des Kindes;
  eine Anfrage zur Zeit, Fristen in `limits` (Wanduhr). Neu starten stoppt, wartet auf das Ende (sonst SIGKILL) und
  startet mit derselben Szene.
- Stoppen und das Ende des Editors beenden das Kind; es bleiben keine Waisen (die Gruppe `editor_play` prüft das).

## Ignoriertes SIGCHLD

`app/main.f90` setzt SIGCHLD zu Beginn auf die Vorgabe zurück, sonst sammelte der Kern jedes Kind selbst ein und SDL
meldete nie ein Ende. Ignoriert jemand SIGCHLD später doch, fragt `process_child_ended` (`waitid` mit `WNOWAIT`) vor
SDL; ist das Kind fort, ohne dass ein Code bleibt, gilt -256 (`EXIT-UNKNOWN`, „beendet, Code unbekannt“).

## Ausgabe des Spiels

- Das Kind startet mit einem Rohr für Standard- und Fehlerausgabe (`engine.process-start … {:output true}`);
  `editor_play_output` liest je Schritt ohne Warten, teilt in Zeilen und bestimmt die Art: Fehler (beginnt mit
  „Skriptfehler“, „Fehler“, „Error“, „stack traceback“ …), Warnung („Warnung“, „Warning“), sonst Meldung. Folgezeilen
  eines Fehlers (eingerückt, Rückverfolgung) gehören zu ihm.
- Verweis: vor dem ersten `.fnl:Zahl` (oder `.lua`) einer Fehler- oder Warnzeile der Pfad, den
  `editor_code.resolve-source` kennt; ein Klick öffnet die Stelle im Skripteditor.
- Grenzen, damit ein Spiel mit `print` je Schritt den Editor nicht ausbremst: Zeilenlänge, Fehler und Meldungen je
  Sekunde (ein Ring hält die neuesten zurück), die Konsole selbst hält 4.096 Zeilen. Beim Ende liest `drain` den Rest.

## Konsole

- Unterer Bereich, Reiter „Konsole“ (Ansicht → Konsole, `view.repl`): Meldungen des Editors und des Spiels, darunter
  eine Eingabezeile für Fennel. Verlauf und Entwurf: `ui_repl_model`.
- Ziel „Editor“ wertet im Editor aus (`engine.eval`, nur wenn `engine.eval-available?`; Brücke
  `engine_eval_fennel` in `dev_bootstrap.lua`); Ziel „Spiel“ schickt den Ausdruck über den Befehlskanal an das Kind.
- „Laufend“ im linken Bereich zeigt die Entities des laufenden Spiels (`editor_running_tree`, Engine-Seite
  `running_tree`): Der Editor fragt im Takt nach einer Fassung; nur bei einer neuen kommen die geänderten Zeilen.
  Werte stehen nur bei der gewählten Entity.

## Einstellungen

- Ein Fenster (Bearbeiten → Einstellungen, `editor_settings_ui`) mit den Reitern Projekt, Editor und Kürzel, wie
  Godots Projekteinstellungen: Der Reiter Projekt bearbeitet `project.game` (`editor_project_settings`; leere Felder
  zeigen gedämpft die Vorgabe der Engine aus `engine.project-default`), „Quelltext“ öffnet die Datei als Reiter.
  Änderungen am Projekt sind Schritte für Rückgängig; Strg+S speichert sie.
- Der Reiter Editor wirkt sofort und schreibt die Datei `editor` (Thema, Grauton, Akzent, Schrift, Symbolgröße,
  Darkening, Kamera, Einrasten, Sprache, Aufteilung). In Prüfläufen (`FEN_UNATTENDED`) gilt immer Deutsch.
- Der Reiter Kürzel ändert die Belegung je Befehl; was der Engine gehört (F3 bis F6, mit Strg+Umschalt F1, F2, F7 bis
  F11), ist nicht belegbar.

## Prüfen

- Gruppe `editor_play` (`scripts/test_editor_play.fnl`): Spielen, Kind lebt, Stoppen beendet es ohne Absturz;
  Konsole wertet `(+ 40 2)` zu 42 aus; die Einstellungsdatei nennt die Konsole; das Einstellungsfenster öffnet und
  schließt mit Escape. Danach sucht die Gruppe nach verbliebenen Kindern des Laufs.
- Läufe mit Kind von Hand nur im Käfig (`systemd-run --user --scope -p MemoryMax=3G … timeout 60`) und ohne Fenster
  und Ton (`SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1`).
