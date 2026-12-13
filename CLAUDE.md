# Fen

3D-Engine: Fortran 2018, SDL3 GPU (Vulkan), Fennel/LuaJIT. Nur Linux. Öffentliches Repo.

- `LEITLINIEN.md`: Fokus, Umfang, Nicht-Ziele. Vor Entwürfen und neuen Fähigkeiten dagegen prüfen; Nicht-Ziele
  bekommen weder Code noch Vorkehrungen. Entwürfe nennen, wie Godot, Unity und Unreal die Aufgabe lösen.
- Fen entsteht durch Umzug aus einem älteren, privaten Repo (dem Archiv), Schicht für Schicht. Plan, Herkunft je
  Datei, Protokolle und die Übersicht über offene Arbeit liegen im privaten Repo `fen-intern` (neben diesem). Vor der
  Arbeit dort `OPEN_WORK.md` lesen.
- Dokumentation und Kommentare deutsch; Bezeichner, Funktions- und Dateinamen englisch. Doku-Dateien dürfen deutsch
  heißen.

## Öffentlich: was hier nicht hineingehört

- Keine Namen privater Projekte (Ports, Anwendungen), keine Originaldaten fremder Spiele, keine Gesprächsbezüge
  (Verweise auf Gespräche mit dem Nutzer, deren Datum oder Wunschnummern) in Code, Kommentaren, Doku und
  Commit-Nachrichten.
  Wächter: `tools/check_names.py` (Liste der Namen privat in `fen-intern`), Hook `commit-msg`.
- Begründungen und Verläufe gehören nach `fen-intern`, nicht in Kommentare.

## Umzug aus dem Archiv

Regeln für jede übernommene Datei: `docs/intern/umzug.md`. Kurz: übernehmen, nicht neu schreiben; nur Zweige
weggelassener Fähigkeiten herausschneiden und bereinigen; Herkunft in `fen-intern` eintragen; Prüfungen kommen nicht
automatisch mit (je Fähigkeit höchstens ein Modultest und ein Drehbuch).

## Befehle (aus dem Projektverzeichnis)

- `./build.sh` baut (Vorgabe Profil debug; `PROFILE=release|dist|sanitize|temps`). Ein zweiter Aufruf wartet an
  `build/.lock`.
- `./run.sh [Name] [-- Argumente]` baut und startet; ohne Name das Hauptprogramm `fen`. Beispiele: `./run.sh examples/<name> [Argumente]`.
- `tools/check.sh` ist der Prüflauf vor jedem Commit: Bau debug und release, alle Gruppen, Budgets und Wächter.
  `tools/check.sh docs`, wenn nur Dokumentation geändert ist; `quick` oder einzelne Gruppen zwischendurch (belegen
  nichts). Committen nur nach Erfolg: `if tools/check.sh; then git add -A && git commit …; fi`. Der Hook
  `pre-commit` verlangt den Beleg über genau den Stand. `--no-verify` bleibt dem Nutzer vorbehalten.
- Hooks einrichten (einmal je Klon): `git config core.hooksPath tools/hooks`.

## Budgets

`tools/budgets.txt` begrenzt Prüfcode, Gruppen, Laufzeit, Referenzbilder, Assets, Doku und Werkzeuge; jede Datei ist
dort einer Klasse zugeordnet, jede Gruppe und jeder Modultest einem Gebiet. Regeln und Anheben: `docs/intern/budgets.md`.
Eine Überschreitung ist ein Fehler; nie umgehen, sondern kürzen oder mit dem Nutzer reden.

## Regeln für den Code

- `implicit none` überall; jedes Dummy-Argument mit `intent`; C-Typen nur über `iso_c_binding`. Kein eigener C-Code.
- Kennungen: Skripte bekommen für eine Entity eine Kennung aus Platz und Generation, nie den Platz; jede `api_*`-Funktion
  löst sie zuerst auf.
- Zeit: Spiellogik in festen Schritten von 1/60 s; das Bild mischt den Stand vor und nach dem letzten Schritt.
- Rechenkerne als eine `do concurrent`-Schleife über zusammenhängende Arrays; kein `where` in Code, der jeden Frame
  läuft. Das Ergebnis hängt nicht von der Zahl der Threads ab.
- Texturkoordinaten: (0, 0) links oben, v wächst nach unten. Koordinaten: rechtshändig, y oben, Blick entlang -z;
  Dreiecke von außen gegen den Uhrzeigersinn.

## Stolpersteine

- Fortran wertet `.and.` und `.or.` nicht verkürzt aus: Bedingungen, deren zweiter Teil den ersten voraussetzt,
  verschachteln.
- Fortran unterscheidet Groß- und Kleinschreibung nicht: Lokale Namen dürfen sich von Konstanten nicht nur in der
  Schreibung unterscheiden.
- Interne Prozeduren nie als Argument übergeben; `pure`-Funktionen haben keine Ausgabeargumente.
- `character(len=:), allocatable` als Funktionsergebnis ist nicht threadfest.
- gfortran meldet eine volle Platte nicht: Dateien, die eine alte ersetzen, über eine Zwischendatei schreiben.
- Zwischenstände nach `build/tmp/`, nie nach `/tmp`. Prozesse nur über die eigene PID beenden, nie über Muster.
- Nie `git stash`.

## Themendateien

`docs/intern/VERZEICHNIS.md` nennt jede Themendatei mit Stichworten. Vor der Arbeit an einem Gebiet dessen
Themendatei ganz lesen. Ein Absatz steht an genau einer Stelle; neue Absätze in die Themendatei ihres Gebiets, nicht
hierher.
