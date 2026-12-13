# Prüflauf

Einzelheiten für die Arbeit an Fen (Wegweiser: `CLAUDE.md`). Vor der Arbeit an diesem Gebiet ganz lesen.

## Stufen

- `tools/check.sh`: Bau in den Profilen debug und release (Programme und Modultests), alle Gruppen außer denen des
  Tageslaufs, dann Budgets (`tools/check_budgets.py` mit den Zeiten), Verzeichnis der Themendateien
  (`tools/check_guides.py`) und Namen (`tools/check_names.py`). Belegt einen Commit.
- `daily`: dazu die Gruppen mit `# Stufen: täglich (Grund)`. Belegt einen Commit.
- `quick`: nur debug; `tools/check.sh <gruppe …>`: nur die genannten. Belegen nichts.
- `docs`: nur Dokumentation geändert (`*.md`, `docs/`); jede andere geänderte oder neue Datei ist ein Fehler. Ohne
  Bau, nur die Wächter. Belegt einen Commit.

## Gruppen

Eine Gruppe ist `tools/check/<name>.sh` mit den Kopfzeilen `# Gruppe:` (eine Zeile), `# Area:` (Gebiet aus
`tools/budgets.txt`), bei Bedarf `# Stufen: täglich (Grund)` und `# Variants: Grund`, danach
`source tools/check/lib.sh`. Eine Gruppe baut nicht; das Hauptprogramm steht in `$FEN_MAIN`. Höchstens 60 s und drei
Drehbücher je Gruppe. Hilfen: `expect TEXT BEFEHL …`.

## Beleg und Hooks

Ein bestandener Lauf der Stufen full, daily oder docs schreibt `build/check/receipt` mit dem Baum-Hash aller
Änderungen (wie nach `git add -A`). Der Hook `pre-commit` vergleicht ihn mit dem gestagten Stand; deshalb nach dem
Lauf nichts mehr ändern und alles stagen. Der Hook `commit-msg` prüft die Nachricht auf Namen privater Projekte und
Gesprächsbezüge und verlangt für angehobene Budgets die Freigabezeile (`budgets.md`). Einrichten je Klon:
`git config core.hooksPath tools/hooks`.

## Zeiten und Verlauf

`build/check/times.tsv` (Gruppe, Stufe, Sekunden) je Lauf; `build/check/history.tsv` hängt je Gruppe und vollem Lauf
eine Zeile an (Zeit, Commit, Gruppe, bestanden oder gescheitert). Daraus nennt später `tools/check.sh stale` Gruppen,
die 60 Tage nie gescheitert sind, zum Löschen oder Zusammenführen.
