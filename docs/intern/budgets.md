# Budgets

Einzelheiten für die Arbeit an Fen (Wegweiser: `CLAUDE.md`). Vor der Arbeit an diesem Gebiet ganz lesen.

`tools/budgets.txt` hält jede Grenze; `tools/check_budgets.py` prüft sie in jeder Stufe des Prüflaufs. Eine
Überschreitung ist ein Fehler.

## Was gezählt wird

- **Zuordnung**: Jede eingecheckte Datei gehört über die `class`-Zeilen zu genau einer Klasse (engine, test, tool,
  doc, asset, example, meta); eine Datei ohne Zeile ist ein Fehler. Werkzeuge, die eine Gruppe aufruft, zählen als
  Prüfung, ebenso Spielwiesen (`scripts/play_*`) und Messungen (`bench_*`).
- **Verhältnis** Prüfung zu Engine in Bytes, ab 200 KB Engine-Code.
- **Gruppen**: Zahl im vollen Lauf und im Tageslauf, Wanduhr je Gruppe, Summe der Zeiten (aus
  `build/check/times.tsv`), Drehbücher je Gruppe (`scripts/test_*.fnl`, die die Gruppe nennt), Gruppen mit anderen
  Fenstergrößen oder Skalierung (`# Variants:`).
- **Modultests** einzeln, auch wenn eine Gruppe sie alle fährt.
- **Gebiete**: Jede Gruppe (`# Area:`) und jeder Modultest (`! Area:`) gehört zu einem Gebiet aus der geschlossenen
  Liste.
- **Umgebungsvariablen**: Engine-Code darf nur die `FEN_*`-Variablen lesen, die die `env`-Liste nennt. Prüfschalter
  (Fehler einspielen, Referenzwege, langsame Geräte vortäuschen) gehören nicht in die Engine; ebenso Optionen des
  Hauptprogramms, die nur Prüfungen dienen.
- Referenzbilder, Engine-Assets, Beispiele, Themendateien, `CLAUDE.md`, Python-Werkzeuge, Werkzeuge zusammen.

## Sperrklinke und Anheben

- Senken darf jeder Block. Die Sperrklinke ist an (`ratchet on`): Der Wächter senkt jedes Budget selbst auf Ist + 10 %
  + Vorrat, sobald es über 125 % des Ist-Werts + Vorrat liegt; die Änderung gehört in den Commit. Das geschieht nur im
  vollen Lauf und im Tageslauf (`--lower`), nicht in `docs`, `quick` oder einzelnen Gruppen. Zeiten (`*_seconds`)
  und Budgets mit Ist-Wert 0 senkt sie nicht.
- Vorrat: `limit <name> <grenze> reserve <r>` hält r Einheiten über dem Ist-Wert frei, Platz für freigegebene Blöcke,
  ohne dass jede neue Gruppe eine Freigabe braucht. Ohne `reserve` ist er 0. Ein Vorrat sinkt nie von selbst.
- Anheben (auch eines Vorrats, Name `<name>.reserve`), eine neue Grenze und jede Änderung an Zuordnung, Gebieten, Umgebungsvariablen oder Sperrklinke verlangen im
  Commit je Änderung die Zeile `Budget: <name> <alt> -> <neu>, fen-intern <Eintrag>` (bei der Struktur:
  `Budget: structure …`). Der Eintrag in `fen-intern` zitiert die Freigabe des Nutzers wörtlich. Der Hook `commit-msg`
  prüft das über `tools/check_budgets.py --raised`.
- Gegen einen Agenten mit den Rechten des Nutzers gibt es keinen harten Schutz. Ziel ist, dass kein Budget still
  steigt; im Monatsblick legt der Hauptagent alle Budgetänderungen dem Nutzer vor.

## Wenn ein Budget reißt

Kürzen, zusammenlegen oder löschen, nicht ausweichen: keine Riesengruppe, kein Umzug in den Tageslauf, kein
Prüfcode in Engine, Beispielen oder Werkzeugen. Reicht das nicht, nennt der Bedarf eines Blocks, was dafür geht, oder
fragt den Nutzer.
