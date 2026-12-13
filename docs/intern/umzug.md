# Umzug aus dem Archiv

Einzelheiten für die Arbeit an Fen (Wegweiser: `CLAUDE.md`). Vor jeder Übernahme ganz lesen.

Fen entsteht aus einem älteren, privaten Repo (dem Archiv, Stand `archive-2026-12`). Plan, Mitnahmeliste
(`migration/selection.txt`), Abhängigkeitsgraph (`tools/module_graph.py`) und Herkunft je Datei liegen in
`fen-intern`.

## Reihenfolge

Die Schichten folgen den `use`-Zeilen, nicht den Themen; `tools/module_graph.py --report effektiv` in `fen-intern`
nennt die wirksame Schicht jeder Datei und was in den Sammelpunkten (`engine_state`, `engine_world`, `engine_frame`,
`renderer`, `models`, `platform`, Hauptprogramm) erst später dazukommt. Eine Schicht beginnt erst, wenn die vorige
baut, ihre Prüfungen besteht und die Budgets hält.

## Je Datei

1. **Übernehmen, nicht neu schreiben.** Die Datei kommt unverändert, gekürzt nur um Zweige weggelassener Fähigkeiten
   (Mitnahmeliste: `archive`, `never`). Verbesserungen sind eigene Blöcke nach dem Umzug.
2. **Bereinigen**: Namen privater Projekte, Originaldaten und Gesprächsbezüge aus Kommentaren entfernen
   (`tools/check_names.py`); Begründungen, die nur mit dem Verlauf verständlich sind, nach `fen-intern`.
3. **Umbenennen** nur mechanisch und mit Liste ganzer Namen: `ENGINE_*` wird `FEN_*`; deutsch benannte Dateien und
   Bezeichner bekommen englische Namen.
4. **Prüfschalter** (Umgebungsvariablen oder Optionen, die nur Prüfungen dienen) kommen nicht mit; die Prüfung läuft
   über Skripte oder einen Modultest.
5. **Herkunft** in `fen-intern/migration/origin.tsv`: Datei in Fen, Datei im Archiv, Archiv-Commit.
6. **Prüfungen**: je Fähigkeit höchstens ein Modultest und ein Drehbuch, auf das Nötige gekürzt; Referenzbilder neu
   erzeugen und ansehen.

## Ungenanntes ist Archiv

Was die Mitnahmeliste nicht nennt, kommt nicht mit. Taucht es im Graphen als gebraucht auf, wird es entweder eine
Zeile der Liste (mit Begründung nach den Leitlinien) oder aus der Datei, die es einbindet, herausgeschnitten.
