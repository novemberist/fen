# Der Editor

Teil des Handbuchs von Fen; die Übersicht steht in der [README](../README.md).

Der Editor gehört zur Engine und startet mit `--editor`. Er stellt Szenen auf, verwaltet die Dateien eines Projekts
und öffnet Skripte, Materialien und andere Dokumente in Reitern. Er arbeitet auf denselben Oberflächenelementen wie die
Spiele und auf flachen Daten: Entitäten mit Komponenten, keine Baumhierarchie. **Text bleibt die Quelle** — was der
Editor ändert, steht danach als lesbarer Text im Projekt und lässt sich weiter von Hand oder von einem LLM bearbeiten.
Der Editor ist eine Ansicht darauf, kein eigenes Format.

Der Editor ist für den **Entwicklungsmodus** gedacht. F5, die Konsole der Engine und der Start
eines Spiels sind Entwicklungswege; mit `--release` fehlen sie.

## Rundgang

Wer den Editor zum ersten Mal öffnet, braucht nur diese Seite; die Abschnitte danach erklären jedes Teil einzeln.

**Starten:** `./run.sh -- --editor` zeigt die Startseite mit den zuletzt geöffneten Projekten und den Beispielen
(ein Klick öffnet eines), `./run.sh -- --editor examples/crystal_hunt` öffnet ein Projekt direkt
([Starten](#starten)).

**Das Fenster** ([Die Aufteilung](#die-aufteilung)):

- oben die **Kopfleiste** mit den Menüs (Datei, Bearbeiten, Szene, Ansicht, Spielen, Fenster, Hilfe) und in der
  Mitte den Knöpfen zum Spielen,
- links der **Szenenbaum** des offenen Dokuments,
- in der Mitte die **Reiter** der offenen Dateien, darunter die 3D-Ansicht mit ihrer Leiste (Werkzeuge, Kamera,
  Raster, Anzeigen),
- rechts der **Inspektor** mit den Komponenten der gewählten Entity,
- unten unter der Mitte die Reiter **Projekt** (alle Dateien), **Konsole** (Meldungen, Ausgabe des Spiels) und
  **Zeitleiste** ([Zeitleisten bearbeiten](#zeitleisten-bearbeiten)),
- ganz unten die **Statuszeile**.

**Die häufigsten Handgriffe:**

1. **Datei öffnen:** Strg+O sucht in allen Dateien des Projekts; im Projektbrowser öffnet ein Doppelklick
   ([Dokumente und Reiter](#dokumente-und-reiter)).
2. **Entity anlegen und ausstatten:** das **+** im Kopf des Szenenbaums (Strg+Umschalt+N) legt eine leere Entity an;
   **„+ Komponente“** unten im Inspektor gibt ihr Modell, Licht, Körper oder eine Spielkomponente
   ([Inspektor](#inspektor)).
3. **Bewegen:** im Bild anklicken, dann W (Verschieben), E (Drehen) oder R (Skalieren) und an den Griffen ziehen, oder
   die Zahlen im Inspektor ändern ([Griffe](#griffe)). Mittlere Maustaste kreist, Rad zoomt, rechte Taste halten und
   WASD fliegt ([Ansicht und Kamera](#ansicht-und-kamera)).
4. **Speichern und zurücknehmen:** Strg+S schreibt die Datei als lesbaren Text, Strg+Z und Strg+Y nehmen zurück und
   wiederholen.
5. **Spielen:** Strg+Eingabe startet das Projekt, Strg+Alt+Eingabe die gezeigte Szene, beide in einem eigenen
   Fenster; Strg+Umschalt+Eingabe stoppt ([Spielen](#spielen)).

Jeden Befehl findet die **Befehlspalette** (Strg+Umschalt+P) über seinen Namen; alle Kürzel stehen unter
[Kürzel](#kürzel).

## Starten

```bash
./run.sh -- --editor                          # Startseite ohne Projekt
./run.sh -- --editor examples/crystal_hunt    # ein Projekt öffnen
fen --editor [projekt]                        # dasselbe mit dem installierten Programm
fen --editor ~/Spiele/meinspiel/project.game  # die Projektdatei steht für ihren Ordner
```

`--editor` nimmt ein Verzeichnis mit einer Projektdatei `project.game` oder diese Datei selbst (wie Godot
`project.godot` und Unity, Unreal ihre Projektdatei öffnen); ein absoluter Pfad ist hier erlaubt, ein Pfadteil `..`
nicht. Ohne Projekt sucht der Editor nicht selbst nach Spielen, sondern zeigt die **Startseite**:

- ein Pfadfeld für ein Verzeichnis mit Projektdatei und die Knöpfe **Öffnen** und **Neues Projekt …**,
- die zuletzt geöffneten Projekte (höchstens acht, das jüngste zuerst); ein Klick öffnet eines davon,
- darunter die **Beispiele** der Engine (Crystal Hunt, Courier City unter `examples/`), wie die Vorlagen im
  Projektmanager von Godot; ein Klick öffnet das Beispielprojekt.

Die Liste liegt unter `build/saves/engine/editor/recent.projects` (siehe [Einstellungen](#einstellungen)); sie gehört
dem Nutzer, nicht dem Projekt. Ein Verzeichnis ohne Projektdatei wird abgelehnt und der Grund im Dialog genannt.

Mit einem Projekt liest der Editor die Projektdatei und zeigt Titel und Startszene. Ist eine `start-scene` genannt,
wird sie als Dokument geöffnet und als Szene aufgestellt; sonst zeigt der Projektbrowser die Szenendateien, und der
Nutzer öffnet eine davon. Der Editor legt **keine** Szene an, um ein Projekt zu reparieren.

Beim ersten Start nach einer neuen Engine oder einem neuen Grafiktreiber übersetzt der Treiber die Shader; solange das
dauert, zeigt das Fenster Titel und „Shader werden übersetzt (n)“, wie in Spielen auch, und Schließen bricht den Start ab.

## Die Aufteilung

Der Rahmen ist eine feste Aufteilung, beschrieben in `assets/editor/editor.ui`; die Lagen der Teiler und der
schwebenden Fenster sind Einstellungen, kein Teil des Projekts. Wie in Godot reichen Szenenbaum und Inspektor über die
volle Höhe, der untere Bereich steht nur unter der Mitte, und die Kopfleiste ist eine Zeile: links die Menüs, in der
Mitte die Spielgruppe (Projekt spielen, Diese Szene spielen, Stoppen; solange ein Spiel läuft, dazu Neu starten, Pause
und Einzelschritt vor Stoppen), rechts die Fensterknöpfe. Die freie Fläche links und rechts der Spielgruppe zieht das
Fenster, ein Doppelklick dort maximiert. Ist das Fenster schmal, rückt die Spielgruppe nach rechts neben die Menüs.
Rückgängig, Wiederholen, Speichern und die Befehlspalette stehen in den Menüs Bearbeiten, Datei und Ansicht und haben
Kürzel (Strg+Z, Strg+Y, Strg+S, Strg+Umschalt+P); Projekt und Datei nennt die Statuszeile. Mit dem Rahmen des Systems
(`--window-decoration native`) steht dieselbe Zeile ohne Fensterknöpfe.

```
┌──────────────────────────────────────────────────────────────────────────┐
│ Datei  Bearbeiten  Szene  Ansicht  …    [▶] [▶▶] [■]             _  □  ×  │  Kopfleiste
├───────────────────┬──────────────────────────────────┬───────────────────┤
│ Szene: datei   +  │ Reiter der Dokumente         [□] │ Inspektor         │
│ Filter            │                                  │ Felder der Auswahl│
│ Baum              │  3D-Ansicht oder Startseite      │                   │
│                   │                                  │                   │
│                   ├──────────────────────────────────┤                   │
│                   │ Projekt | Konsole                │                   │
│                   │ Projektbrowser oder Konsole      │ (Textvorschau)    │
├───────────────────┴──────────────────────────────────┴───────────────────┤
│ Projekt | Dokument | Auswahl | Spiel | Meldung                           │  Statuszeile
└──────────────────────────────────────────────────────────────────────────┘
```

- **Teiler ziehen** ändert die Bereiche (linke Spalte, Mitte, Inspektor, unterer Bereich und die Breite des
  Ordnerbaums im Projektbrowser); die Lage wird sofort gespeichert und beim nächsten Start wiederhergestellt.
  **Ansicht → Aufteilung zurücksetzen** (Strg+0) stellt die Vorgaben her. Die Teiler sind eine 1 dp breite Linie mit
  einer breiteren Trefferzone; Hover und Ziehen heben sie in der Akzentfarbe hervor.
- **Linker Bereich:** Er zeigt immer den Baum der offenen Szene, in voller Höhe. Der Kopf nennt „Szene“ bzw. „Szene:
  datei“ und trägt rechts das **+** für eine leere Entity. Ohne Dokument steht dort „Keine Szene“; „Szene öffnen …“
  und „Neue Szene …“ stehen dann in der Mitte (beides gesperrt ohne Projekt). Einen Umschalter Projekt/Szene gibt es
  nicht; der Projektbrowser liegt unten. Steht ein Material-, Umgebungs- oder Modellreiter vorn, bleibt der Szenenbaum
  links sichtbar (ruhend, ohne Griffe im Bild).
- **Unterer Bereich:** Unter der Mitte (nicht unter dem Inspektor) liegen die Reiter **Projekt**, **Konsole** und
  **Zeitleiste**.
  Ein Klick auf den aktiven Reiter klappt den Bereich zu, ein Klick auf den anderen wechselt; **Fenster → Unterer
  Bereich** (Strg+Umschalt+J) klappt zu und auf. **Ansicht → Konsole** (Strg+J) wählt den Reiter Konsole und öffnet
  den Bereich; steht die Konsole schon offen, klappt derselbe Befehl den Bereich zu (der Haken zeigt den Stand). Höhe,
Reiter und ob er zugeklappt ist stehen in `editor.settings` und überstehen einen Neustart.
- **Ablenkungsfreier Modus:** Der Knopf rechts in der Reiterzeile über der Ansicht, **Ansicht → Ablenkungsfreier
  Modus** oder Strg+Umschalt+M blendet Szenenbaum, Inspektor, unteren Bereich, Gliederung und Textvorschau aus; Reiter
  und Ansicht nehmen die ganze Fläche unter der Kopfleiste (die Statuszeile bleibt). Ein zweiter Druck stellt genau
  die vorige Lage her; was vorher schon ausgeblendet war, bleibt aus. Blendest du im Modus selbst einen Bereich ein,
  endet er. Der Zustand übersteht einen Neustart. (Godot nimmt Strg+Umschalt+F11; mit Strg+Umschalt gehören F1, F2
  und F7 bis F11 im Editor der Engine.)
- **Schwebende Fenster:** Ein gelöster Reiter (**Fenster → Als Fenster lösen**) lässt sich verschieben, in der Größe
  ziehen und schließen. Der Inhalt folgt dem Eckgriff schon **während** des Zugs; die Lage steht in `editor.settings`.
- **Bereiche ausblenden:** Jeder Bereich lässt sich im Menü *Ansicht* (angehakt = sichtbar) und mit einem Kürzel aus-
  und einblenden: Szene (Strg+Umschalt+L), Ansichtsbereich (Strg+Umschalt+V), Inspektor (Strg+I), Gliederung am
  Skripteditor (Strg+Umschalt+I) und Statuszeile (Strg+Umschalt+U). **Ansicht → Konsole** (Strg+J) zeigt die Konsole
  oder blendet sie aus; den ganzen unteren Bereich klappt *Fenster → Unterer Bereich* (Strg+Umschalt+J). Ein
  ausgeblendeter Bereich nimmt keinen Platz mehr ein, der Teiler
  verschwindet, die Nachbarn füllen die Fläche; beim Einblenden kehrt die vorige Größe zurück. Der Zustand steht in
  `editor.settings` und überlebt den Neustart.
- **Fokusbereiche:** Jeder Bereich und jedes Fenster nimmt den Fokus; Tab bleibt im Bereich, Strg+Tab wechselt
  zwischen den Bereichen. Dialoge und Popups fangen den Fokus und geben ihn zurück.
- **Größenänderung:** Der Rahmen liest die Oberfläche (Breite und Höhe in `dp`) und die Skalierung in jedem Schritt
  und setzt Leisten, Teiler, Bereiche und Statuszeile neu; die Flächen verteilt das Layout mit Mindestmaßen. Konsole
  und Skripteditoren setzen ihre Teile neu (Marke und Bildlauf bleiben), die Gliederung legt sich um.

### Menüs

Die Menüleiste folgt Godot, Unity und Unreal; jedes Menü ist kurz und passt auch bei 720 Bildpunkten Höhe ins
Fenster. Ist ein Menü doch höher als das Fenster, zeigt es oben und unten Pfeile zum Rollen (dazu Rad und Pfeiltasten).

| Menü | Inhalt |
|---|---|
| Datei | **Neu ▸** (Neue Szene, Neues Material, Neue Knotengruppe, Neue Umgebung, Neues Skript), Öffnen, **Zuletzt geöffnet ▸** (Geschlossenen Reiter wieder öffnen, die zuletzt geöffneten Dateien, Liste leeren), Neues Projekt, Aktualisieren, Exportieren …, Speichern, Speichern unter, Alle speichern, Schließen, Alle schließen, Beenden |
| Bearbeiten | Rückgängig, Wiederholen, Ausschneiden, Kopieren, Einfügen, Als Geschwister einfügen, Kennung kopieren, Duplizieren, Löschen, Umbenennen, In Knotengruppe umwandeln (Materialreiter), Suchen, In Dateien suchen, Gehe zu Zeile …, Zeilen kommentieren, Einstellungen |
| Szene | Neue Entity (auch als Kind), Reflexionsprobe, Eltern lösen, Auf Eltern zurücksetzen, **Reihenfolge ▸** (Nach oben schieben, Nach unten schieben), Komponente hinzufügen/entfernen, **Isolieren ▸** (Isoliert bearbeiten, Isolieren verlassen, Kontext sichtbar), **Werkzeug ▸** (Auswählen, Verschieben, Drehen, Skalieren, Lokaler Raum, Raum der Wurzel, Einrasten), Licht backen, Als Vorlage speichern, Szene öffnen, Vorlage öffnen, Umgebung öffnen |
| Ansicht | Befehlspalette, Szene, Ansichtsbereich, Inspektor, Konsole, Fennel-Eingabe, Gliederung, Textvorschau, Statuszeile, Ablenkungsfreier Modus, Aufteilung zurücksetzen |
| Spielen | Projekt spielen, Diese Szene spielen, Neu starten, Pause, Einzelschritt, Stoppen |
| Fenster | Unterer Bereich, Zeitleiste, Als Fenster lösen, Andocken |
| Hilfe | Handbuch (öffnet dieses Kapitel gerendert und nur lesbar), Skript-Funktionen, Systeminformationen kopieren, Über den Editor |

**Handbuch und Markdown.** „Hilfe → Handbuch“ zeigt dieses Kapitel wie die Dokumentation in Godot: gerendert, nur
lesbar, in einem eigenen Reiter (Überschriften, Listen, Tabellen, Code). Ein Link auf eine andere Seite des Handbuchs
öffnet sie im selben Reiter, der Pfeil links in der Leiste führt zurück; „Als Text öffnen“ zeigt den Quelltext, weiter
nur lesbar. Links neben der Seite steht ein **Inhaltsverzeichnis** aus den Überschriften; ein Klick springt dorthin,
die aktuelle Überschrift ist hervorgehoben. Bei schmaler Ansicht schaltet „Inhalt“ in der Leiste es zu. Eigene
`.md`-Dateien des Projekts öffnen wie in VS Code als Text zum Bearbeiten; der Knopf „Vorschau“ in der Leiste des
Skripteditors zeigt sie gerendert, „Als Text öffnen“ führt zurück.

Eine Seite, die zu groß zum Setzen ist (mehr als 32.000 Oberflächenelemente oder über 600 KB),
erscheint als Hinweis „Seite zu groß für die Ansicht“; „Als Text öffnen“ zeigt dann den Quelltext, gekürzt auf die
ersten 4.000 Zeilen oder 200 KB. Eine Textdatei mit mehr als 65.535 Zeilen öffnet nicht im Skripteditor, sondern
ebenso als gekürzter Quelltext, nur lesbar, mit einer Meldung in der Statuszeile. In langen Dateien schneidet der
Skripteditor breite Zeilen am Rand ab (ab rund 13.000 Zeilen nach weniger als 80 Zeichen, bei 30.000 Zeilen nach 34);
sie bleiben bearbeitbar, und die Statuszeile sagt „Zeilen nach Spalte 34 abgeschnitten“.

**Skript-Funktionen.** „Hilfe → Skript-Funktionen …“ (auch in der Befehlspalette) öffnet wie Godots „Hilfe
durchsuchen“ eine Liste der öffentlichen Skript-Funktionen der Engine, ohne Doppelte (`engine.raw.*`, die Teile
`engine_*`, `things.x` neben `engine.x`): je Zeile Name und Argumente, unter der Liste Modul und Beschreibung der
markierten (lange enden nach drei Zeilen mit „…“). Tippen sucht unscharf wie die Schnellöffnung („engspwn“ findet
`engine.spawn`, „set text“ zuerst Funktionen namens `set-text`), auch in Argumenten und Beschreibung; Pfeile (auch
gehalten) und Bild auf/ab wählen, das Rad rollt über dem ganzen Dialog, rechts steht eine Bildlaufleiste. Eingabe oder
Doppelklick fügt den Namen an der Marke des offenen Skripts ein, eine Auswahl wird ersetzt (ein Schritt, Strg+Z nimmt
ihn zurück); ist kein Skript aktiv, ist „Einfügen“ gesperrt und die Liste dient zum Nachschlagen. „Quelle zeigen“
öffnet die Datei der Funktion an ihrer Zeile. Escape schließt. F1 bleibt der Konsole der Engine. Die Liste baut
`./build.sh` mit (`build/editor/script_function_table.lua`); fehlt sie, sagt es die Statuszeile.

**Über den Editor.** „Hilfe → Über den Editor …“ nennt Version (die Engine hat noch keine Versionsnummer, deshalb der
Stand: Commit und Zweig), Grafikkarte, Treiber, Compiler, Profil (debug, release …) und Betriebssystem, dieselben
Angaben, die der Prüflauf in seinen Belegen festhält; fehlt eine, steht „unbekannt“ (ohne Git gibt es keinen
Stand). „Kopieren“ im Dialog und „Hilfe → Systeminformationen kopieren“ legen sie als Text in die Zwischenablage, für
Fehlerberichte, dazu „Abgefragt:“ mit Datum und Uhrzeit.

Navigation (Kreisen, Fliegen, Gehen, Schwerkraft), Kamera-Ansichten, Einpassen, vier Ansichten, Raster und Anzeigen
stehen wie in Godot an der **Leiste der 3D-Ansicht** und in der Befehlspalette, nicht in der Menüleiste.
Kürzeltexte zeigt der Editor überall in der Sprache der Oberfläche (Strg, Umschalt, Eingabe, Entf, Pos1, Num 1).

## Projekt

Ein Projekt ist ein Verzeichnis mit Projektdatei `project.game`, `scripts/` und `assets/`, wie ein Spiel. Der Editor
**liest** das Projekt und schreibt nur die Textdateien, die der Nutzer ausdrücklich speichert; glb, Bilder, Töne und
Modelle bleiben Blender und dem Umwandler vorbehalten.

- **Projektbrowser (Reiter Projekt):** Im unteren Bereich, zweispaltig wie der Project-Browser in Unity und der
  Content Browser in Unreal. Oben eine Kopfzeile: links die Reiter, rechts der Umschalter Kacheln/Liste, **Artfilter**
  und **Suchfeld**. Links steht der Ordnerbaum mit der Projektwurzel, deren Breite sich ziehen lässt (Vorgabe 220 dp);
  rechts über dem Inhalt der Pfad des gewählten Ordners als **Brotkrumen** (jedes Glied anklickbar), darunter Ordner
  zuerst, dann Dateien: als **Kacheln** mit großem Symbol der Art oder als **Liste** mit den Spalten Name, Art, Größe
  und Geändert wie im Explorer; ein Klick auf einen Spaltenkopf sortiert, ein zweiter kehrt die Folge um.
  **Materialien** zeigen wie in Godot ihre **Kugel**: in den Kacheln groß, in der Liste klein an der Stelle des
  Symbols. Die Kugeln des gezeigten Ordners entstehen im Hintergrund, die sichtbaren zuerst, während man nicht klickt
  oder tippt; bis dahin steht das Symbol der Art. Eine Materialinstanz zeigt, was sie vom Elternmaterial erbt; eine
  Änderung am offenen Material zeigt die Kugel nach einer halben Sekunde Ruhe. Ein Material mit Kreis oder fehlendem
  Elternmaterial trägt ein Warnsymbol, der Hinweis beim Überfahren nennt den Grund; sonst nennt er den Titel
  (`title`), wenn er vom Dateinamen abweicht. Eine Kachel lässt sich auf eine Teilzeile, ein Teil im 3D-Bild oder das
  Feld „Elternmaterial“ ziehen. Während eines Zugs stehen Symbol und Name der Datei oder des Ordners am Zeiger, bis
  zum Loslassen oder Escape. Vorgabe ist die Liste; die Wahl merkt sich der Editor. Die Wurzel führt die Projektdatei,
  die Verzeichnisse aus der `scenes`-Angabe (Vorgabe `scenes`), dazu `prefabs`, `materials`, `scripts` und `assets`.
  Die Startszene trägt eine Marke.
- **Bedienung:** Ein Klick auf einen Ordner links zeigt seinen Inhalt rechts, ein Doppelklick klappt ihn auf; ein
  Doppelklick auf einen Ordner rechts öffnet ihn (der Baum folgt), ein Doppelklick auf eine Datei öffnet sie als
  Dokument. Ein Doppelklick auf ein Modell (glb, glTF, OBJ) öffnet seinen Reiter im Bereich **Animationen**
  (unten „Animationen ansehen“); Bilder, Klänge und Videos erscheinen vorerst nur als Eintrag.
- **Suche und Artfilter:** Das Suchfeld sucht im **ganzen Projekt**; die Treffer stehen nach ihrem Ordner gruppiert,
  die Brotkrume heißt dann „Suche im ganzen Projekt“. Der Artfilter schränkt auf Modelle, Materialien, Klänge,
  Bilder, Szenen oder Skripte ein; Ordner bleiben sichtbar. Bleibt eine Art ohne Einträge, nennt der Leertext den
  Filter und den Weg zurück auf „Alle“.
- **Aktualisieren** (Strg+R) liest den Projektbrowser neu. Es gibt keinen Wächter je Bild; die Listen sind
  Ladearbeit.
- **Ein Editor, ein Projekt:** Ein anderes Projekt öffnet man in einem neu gestarteten Editor (Startseite oder
  `--editor <projekt>`).
- **Umbenennen und Löschen:** Die rechte Taste auf einem Eintrag des Projektbrowsers bietet „Öffnen“, **Neu ▸**,
  „Umbenennen“ (der Name wird direkt in der Zeile bearbeitet, Eingabe übernimmt, Escape bricht ab) und „Löschen …“.
  Beim Umbenennen ist nur der Stamm gewählt; eine Endung ergänzt der Editor, wenn der getippte Name keine hat.
  Umbenennen schreibt jeden Verweis mit um (Szenendateien, in der Projektdatei `script`,
  `convert`, `start-scene`, `scenes`; Pfade in Skripten nennt die Konsole nur); offene Dokumente folgen der Datei.
  Löschen fragt nach, warnt, wenn die Datei noch verwendet wird, und legt sie in den **Papierkorb** des Systems
  (`~/.local/share/Trash`); der Editor löscht nie endgültig. Die Projektdatei bleibt. **F2** benennt die gewählte
  Datei um (mit Fokus im Ordnerbaum den gewählten Ordner), wie in Godot, Unity und Unreal.
  Eine Materialdatei, die **über ihren Namen** gilt (`<Modell>.materials/X.material` für den Teil X des Modells,
  `materials/X.material` für jeden Teil namens X), fragt vor dem Umbenennen nach („Umbenennen“ / „Abbrechen“) und
  sagt, was danach gilt: die glb oder ein gemeinsames Material gleichen Namens; im gemeinsamen Ordner nennt sie die
  geladenen Modelle der offenen Szenen mit „möglicherweise weitere“. Dasselbe gilt für die Ordner `<Modell>.materials/`
  und `materials/` selbst und für einen neuen Namen, der erst bindet. Die Löschwarnung nennt dieselbe Zeile.
- **Pfad kopieren, Duplizieren, Im Dateimanager zeigen:** „Pfad kopieren“ legt den Pfad im Projekt
  (`scenes/yard.scene`) in die Zwischenablage, so wie Szenen und Skripte ihn schreiben. „Duplizieren“ legt eine Kopie
  im selben Ordner an (`yard_2.scene`, dann `yard_3.scene`; bei Ordnern mit allem Inhalt), wählt sie und öffnet
  nichts; Verweise der Kopie zeigen weiter dorthin, wohin die des Originals zeigen. „Im Dateimanager zeigen“ öffnet
  den Ordner im Dateimanager des Systems. Lange Namen enden in der Liste mit „…“; der volle Name steht im Hinweis.
- **Materialinstanz anlegen** (wie Unreal „Create Material Instance“, Unity „Material Variant“): an einer
  `.material` im Projektbrowser, nach „Duplizieren“. Der Namensdialog schlägt `<Name>_inst` vor (belegt:
  `<Name>_inst_2` …); die neue Datei im selben Ordner nennt nur `parent path=<Original>` und erbt alles Übrige. Sie
  wird gewählt, ihr Reiter öffnet sich nicht; Strg+Z nimmt sie wieder fort.
- **Anlegen** (wie Godot „Neue Szene“, Unity „Create“, Unreal „Add“): **Datei → Neu ▸** legt eine Szene (mit Kamera
  und eigener Umgebung daneben), ein Material (`materials/`), eine Knotengruppe (`materials/groups/`), eine Umgebung
  (`scenes/`) oder ein Skript (`scripts/`, mit einer Komponente wie bei „+ Komponente → Neues Skript …“) an; die
  rechte Taste im Projektbrowser bietet dasselbe unter **Neu ▸** im gewählten Ordner (auch auf der leeren Fläche). Der
  Editor fragt den Namen, schreibt die Datei sofort, öffnet sie und überschreibt nie eine vorhandene (dann fragt er
  erneut). Rückgängig nimmt die neue Datei wieder fort und schließt ihren Reiter, solange sie unverändert ist.
- **Knotengruppe einfügen:** Im Materialreiter stehen die Knotengruppen des Projekts unter „Knotengruppen“ im Menü
  „Hinzufügen“ (Rechtsklick, Umschalt+A), in der Suche und in der Knotenliste; eine `.nodegroup` lässt sich auch aus
  dem Projektbrowser auf eine freie Stelle der Fläche ziehen. In einer Knotengruppe fehlen die, die sie selbst rufen;
  ein Zug oder ein Pfad, der einen Kreis schlösse, wird mit Meldung abgewiesen. Einfügen ist ein Schritt, Strg+Z nimmt
  ihn zurück. Die Knotenliste folgt Änderungen in offenen Reitern; was ein anderes Programm ändert, zeigt das nächste
  Öffnen des Menüs. Auch Rückgängig, Wiederholen, Umbenennen, Duplizieren, „Speichern unter“, Verwerfen und „Neu
  laden“ im Konfliktdialog prüfen die betroffenen Gruppen. Entstünde ein neuer Kreis, zeigt die Meldung den Weg durch
  die Dateien. Löse einen der genannten Aufrufe, dann kannst du den Schritt erneut ausführen.
- **Wirkung einer Änderung:** Am Vorschaukörper „Modell“ folgen nach dem Loslassen alle Teile des Modells, die dieselbe
  Gruppe benutzen. Die Szene zeigt den Stand, sobald ihr Reiter vorn ist, auch ungespeichert, und folgt dort
  von selbst, wenn sich eine `.material` oder `.nodegroup` auf der Platte ändert oder ein Reiter sie verwirft.
- **Neues Projekt …** (Menü Datei und Knopf auf der Startseite): Name des Spiels oder `Ordner/Name`; der Editor legt
  es an (Startszene mit Kamera und Spielfigur, Umgebung, Skript) und öffnet es von der Startseite aus mit seiner
  Startszene; ist schon ein Projekt offen, meldet er nur den Pfad. Das Anlegen läuft im Hintergrund neben einem
  laufenden Spiel; scheitert es, stehen die letzten Zeilen seiner Ausgabe in der Konsole. Das steht nicht in der
  Geschichte.
- **Kein Zurück zur Startseite:** Ein geöffnetes Projekt lässt sich innerhalb des Laufs weder schließen noch
  tauschen; wer ohne oder mit einem anderen Projekt beginnen will, startet den Editor neu.

## Dokumente und Reiter

Jedes geöffnete Dokument hat einen Reiter an der Oberkante des Ansichtsbereichs. Der Reiter nennt den Dateinamen
(in der Oberflächenschrift), trägt links ein kleines Symbol nach der Art (Szene, Fennel-Skript, Textdatei,
Modell, Umgebung, Bild), zeigt bei ungespeicherten Änderungen einen Punkt und hat ein Kreuz
zum Schließen. Ein Reiter ist so breit wie sein Name (wie in Godot); sehr lange Namen enden mit „…“, der Hinweis
beim Überfahren nennt den vollen Pfad. Passen nicht alle Reiter in die Breite, erscheint rechts ein Pfeilknopf mit
einem Menü aller offenen Dokumente; der aktive Reiter wird ins Bild gerollt. Ein Rechtsklick auf einen Reiter bietet
**Schließen**, **Andere schließen**, **Rechts schließen** (die Reiter rechts davon), **Alle schließen** (die drei
schließen nur saubere Dokumente; geänderte bleiben offen), **Im Projektbrowser zeigen** (öffnet den unteren Bereich
und wählt die Datei), **Pfad kopieren** (Pfad im Projekt, etwa `scripts/spieler.fnl`) und **Als Fenster lösen**.
- **Zuletzt geöffnet:** **Datei → Zuletzt geöffnet ▸** nennt die zehn zuletzt geöffneten Dateien des Projekts
  (neueste zuerst, auch nach einem Neustart; gemerkt in `recent.files` neben `editor.settings`, nicht im Projekt);
  **Liste leeren** leert sie. Obenan steht **Geschlossenen Reiter wieder öffnen** (Strg+Umschalt+T, wie im Browser):
  mehrmals gedrückt kommen die zuletzt geschlossenen Reiter nacheinander zurück.
- **Reiter als Fenster:** Ein Zug am Reiter (über etwa acht Bildpunkte) oder „Als Fenster lösen“ öffnet das Dokument
  in einem eigenen, verschieb- und größenveränderbaren Fenster im Programm (kein Fenster des Betriebssystems); der
  Inhalt folgt beim Ziehen in jedem Schritt. Der Knopf **Andocken** im Kopf, **Schließen** oder das Fenster am Kopf
  auf das Reiterband ziehen hängt es wieder an; die Lage steht in `editor.settings` und überlebt den Neustart. Von einer
  Szene ist immer nur eine Ansicht lebendig (das eine aktive 3D-Rechteck); ein Fenster mit einer anderen Szene zeigt
  einen Hinweis.
- **Beenden:** Schließt man das Fenster, beendet der Editor nach einer Rückfrage, wenn Dokumente ungespeichert sind
  (ebenso Strg+Q).

Die **Statuszeile** nennt im Dokumentabschnitt Pfad, bei einem Skript Zeile und Spalte der Marke, Zeilenzahl und Bytes.
Steht die Marke in einem Skript auf einem Namen aus den Standardschichten (`things`, `scenes`, `worlds` …), gleich ob
die Datei ihn im Kopf holt oder ohne Kopf benutzt, folgen Schicht und erster Satz seiner Beschreibung, etwa
„3:7 · spawn · things: Erzeugt eine Entity …“. Eigene Namen (auch ein Parameter oder `local`, der einen Schichtnamen
verdeckt) zeigen nichts, ebenso Namen in Kommentaren und Zeichenketten. Nach dem Tippen erscheint die Angabe nach einer
kurzen Pause (rund 0,4 s). Nur im Entwicklungsmodus (nicht mit `--release`); nichts
erscheint in Dateien über 60 KB, in Dateien mit eigenen Makros (`macro`, `eval-compiler` …) und solange die Datei
nicht übersetzbar ist (offene Klammer).
Dateiangabe und Auswahl stehen in voller Schrift, Projektname und Meldung gedämpft; eine Meldung verschwindet nach fünf
Sekunden (die Konsole behält sie). Hat das Material vorn Fehler, steht dort sonst „✗ 1 Fehler“ (oder mehr), bis sie
behoben sind; Überfahren zeigt alle Gründe. Die Konsole nennt jeden neuen Grund einmal.

| Datei | Anzeige |
|---|---|
| `.scene` (Szene, Vorlage) | Szenenansicht im mittleren Bereich, Baum und Inspektor |
| `.fnl` (Skript) | Skripteditor mit Syntaxfarben unter dem Reiterband |
| `.material` (Material) | Materialreiter mit Vorschau, Knotenfläche und Inspektor; ohne Wahl (Klick ins Leere, Escape) zeigt der Inspektor das Material selbst: Symbol, Titel, Kurzzeile „Material · Standard · Deckend“ (mit Elternmaterial „Instanz · Standard · Deckend“) und zuerst den Abschnitt „Material“ mit Elternmaterial, Domäne, Shading-Modell und Mischart (das **Elternmaterial** wählt der Pfeil am Feld aus den Materialien des Projekts samt „Keins“, oder man zieht eine `.material` aus dem Projektbrowser darauf; ein Kreis wird abgewiesen; das Dateisymbol öffnet es; geerbte Felder erscheinen gedämpft mit dem Wert des Elternmaterials); die Vorschau ist eine eigene kleine Bühne mit dem Licht Studio, Tag oder Nacht (unabhängig von Sonne, Schatten und Nebel der Szene; das Schlüssellicht ist eine Sonne links oben, die beim Drehen der Ansicht mitgeht, ihre Höhe über der Welt bleibt; die Vorschau nimmt die Tonwertkurve der Szene, abgestimmt ist sie für die Vorgabe „neutral“, mit „filmic“ oder „agx“ sieht sie anders aus; von unten gesehen liegt die Unterseite im Schatten, wie unter einer Lampe) und zeigt sich auch im gelösten Fenster; hinter dem Körper liegt ein gedämpftes Schachbrett, durch Glas und Durchsichtiges scheint es durch. Über dem Bild zwei Gruppen kleiner Symbolknöpfe, Körper (Modell, Kugel, Würfel, Tafel) und Licht (Studio, Tag, Nacht), rechts „Kamera zurücksetzen“; der Name steht im Hinweis beim Überfahren. Links steht die Knotenliste (Kopf „Knoten“): Strg+F sucht darin, Doppelklick oder Eingabe setzt einen Knoten mitten in die Fläche, ein Zug legt ihn dort ab, wo man loslässt. Ein Kabel ins Leere öffnet die passende Suche und verbindet den neuen Knoten; ein Bild aus dem Projekt-Dock auf eine Zeile der Oberfläche legt einen Bildknoten samt Kabel an |
| `.model` (Einstellungen je Modell) | eigener Reiter mit dem Modell auf einer Bühne; Bereiche „Einstellungen“ (Felder der Datei) und „Animationen“ (ansehen, unten) |
| `.animgraph` (Animationsgraph) | Reiter mit Pfadleiste, Knotenfläche je Block in voller Höhe, Inspektor mit dem Abschnitt „Parameter“ und einer Figur im Eckfenster der Fläche, die dem Graphen live folgt (unten „Animationsgraphen bearbeiten“) |
| `.environment` (Umgebung) | Umgebungsreiter mit Vorschau, Sonnengriff und Inspektor (unten „Umgebung“) |
| `project.game` | Text im Skripteditor; als Formular unter **Bearbeiten → Einstellungen … → Projekt** |

Lässt sich eine `.scene` nicht als Szene lesen, öffnet die Sitzung sie als Text und meldet den Grund; sie bleibt so
bearbeitbar, wird aber nicht aufgestellt.

- **Öffnen:** Strg+O (oder Strg+P wie in VS Code) zeigt eine Suchliste aller Dateien des Projekts, die der Editor
  öffnet, mit Symbol der Dateiart und gedämpftem Ordner. Tippen sucht unscharf über Name und Pfad („crysthunt“ findet
  `crystal_hunt.fnl`), die besten Treffer stehen oben; Pfeiltasten wählen, Eingabe oder Klick öffnet, Escape schließt.
  „Szene öffnen …“ im leeren Szenenbereich zeigt dieselbe Liste nur mit Szenen. Modelle (`.glb`, `.obj`) stehen mit
  in der Liste und öffnen die Modellansicht wie ein Doppelklick im Projektbrowser. Ein bereits offener Pfad wird nur
  aktiviert, es gibt keine zweite Fassung derselben Datei.
- **Speichern:** Strg+S schreibt nur die geänderten Zeilen; der Rest der Datei bleibt Byte für Byte stehen, auch
  Kommentare und Feldreihenfolge. **Speichern unter** (Strg+Umschalt+S) zeigt den Ordnerbaum des Projekts und ein
  Namensfeld (Vorgabe: Ordner und Name der aktuellen Datei; ohne Endung kommt die der Datei dazu). „Neuer Ordner“
  hängt einen Ordner in den Baum, angelegt wird er erst beim Speichern. Gibt es die Datei schon, fragt der Editor
  „Datei ersetzen?“. Das Dokument hängt danach an der neuen Datei. **Alle speichern**
  (Strg+Umschalt+Alt+S, wie Godots „Alle Szenen speichern“) speichert jedes ungespeicherte Dokument.
- **Schließen:** Strg+W; bei ungespeicherten Änderungen fragt ein Dialog **Speichern / Verwerfen / Abbrechen**.
  **Datei → Alle schließen** schließt alle sauberen Dokumente und lässt schmutzige offen.
- **Fremde Änderungen:** Der Editor vergleicht alle 30 Schritte Größe und Änderungszeit der offenen Dateien. Ist ein
  sauberes Dokument auf der Platte geändert, liest er es neu und markiert den Reiter kurz; ist es schmutzig, markiert
  er es als „auf der Platte geändert“ und zeigt beim Speichern den Konflikt. Nie wird still überschrieben. Das gilt
  für eine Handänderung genauso wie für ein LLM, das im Hintergrund schreibt.
- **Konflikt:** Der Dialog zeigt beide Stände nebeneinander („Datei auf der Platte“ und „Dein Stand“) und bietet
  **Neu laden** (nimmt die Platte, verwirft den eigenen Stand), **Trotzdem schreiben** und **Abbrechen**. Der
  gespeicherte Stand (Größe, Änderungszeit) wird nach jedem Schreiben nachgeführt.
- **Rückgängig:** Zwei Geschichten, klar getrennt. **Text** eines Dokuments (Skript, Materialquelle, `project.game` im
  Texteditor) nimmt nur die Geschichte **seines Dokuments** zurück; Strg+Z, Strg+Y und Strg+Umschalt+Z wirken im
  fokussierten Texteditor nur dort. **Dateien und Szene** führt eine **editorweite** Aktionsliste in zeitlicher Folge:
  Anlegen, Umbenennen, Löschen, Szenen- und Inspektoränderungen, Einstellungen. Eine Aktion kann mehrere Dokumente
  betreffen; ein geschlossenes Dokument mit solchen Stufen bleibt im Bestand, bis die Liste sie fallen lässt. Die
  Kürzel hängen am **Zeichen der Tastaturbelegung**, nicht am Platz der US-Tastatur: Strg+Z ist auf jeder üblichen
  Belegung Rückgängig, Strg+Y und Strg+Umschalt+Z Wiederholen (auch auf QWERTZ, wo Z und Y vertauscht liegen). Die
  Liste merkt sich 200 Aktionen (die ältesten fallen weg); ein Stand, der aus der Geschichte gefallen ist, gilt nie
  als gespeichert. **Aus einem Textfeld** (Inspektor, Filter, Suche, Namen): Hat man darin getippt, nimmt Strg+Z
  zuerst das Getippte zurück, Zeichen für Zeichen; ist das Feld unverändert (oder alles Getippte schon
  zurückgenommen), geht Strg+Z (und Strg+Y) an das Dokument dahinter. Nach einer Eingabe gilt das Feld als
  unverändert. Trifft das Rückgängig genau den Wert, den das Feld zeigt, steht danach der alte Wert ganz markiert
  darin. Filter und Suchfelder behalten ihren Text. Das Umbenennen in der Zeile des Szenenbaums bleibt dabei offen und
  zeigt den Namen aus dem Dokument. Such- und Ersatzfeld des Skripteditors behalten Strg+Z immer (wie VS Code und
  Godot): Von dort aus macht nichts rückgängig, auch nicht der Text des Skripts. Nach Rückgängig und Wiederholen im
  Skripteditor folgt die Marke dem Text (stand sie an der geänderten Stelle, danach an deren Ende). In einem offenen
  Dialog (Speichern unter, Einstellungen) ändert Strg+Z nie das Dokument dahinter.

## Szenen bearbeiten

Eine geöffnete `.scene` wird als Szene aufgestellt; die Vorschau zieht Änderungen des Dokuments Entity für Entity nach
(`follow-documents`), ohne die ganze Szene neu aufzustellen. Aufgestellt ist immer **eine** Szene (ein aktives
Rechteck); beim Wechsel des Dokuments wird die vorige abgeräumt, Kamera und Auswahl je Pfad bleiben gemerkt.

### Leiste der 3D-Ansicht

Über dem Bild steht eine eigene Zeile mit den Knöpfen, die man beim Arbeiten am Bild oft schaltet; jeder ist ein
Befehl des Registers (Menüs und Palette bleiben vollständig). Das **Plus** für eine leere Entity sitzt nicht hier,
sondern im Kopf des Szenenbaums (derselbe Befehl wie Szene → Neue Entity, ohne Szene gedämpft). Die Leiste beginnt mit
**Werkzeug** (Auswählen Q, Verschieben W, Drehen E, Skalieren R; nur das gewählte trägt den Akzent, Auswählen zeigt
keinen Griff), **Raum** (Welt oder lokal, T; das Symbol zeigt den Zustand), **Einrasten** (Y) mit Pfeil für die
Schrittweiten (Verschieben in Metern, Drehen in Grad, Skalieren als Faktor; sie stehen in der Einstellungsdatei),
**Navigation** (Kreisen, Fliegen, Gehen; Schwerkraft gilt nur beim Gehen), **Kamera** (Auswahl einpassen F; Pfeil:
Ansicht 3D, Orthografisch oben/vorn/seitlich, Vier Ansichten (V), Ansichten Vorne/Hinten/Rechts/Links/Oben/Unten auf
dem Ziffernblock, Strg+Ziffernblock für die Gegenseite, alles einpassen Pos1, Tempo), **Raster** (Strg+Umschalt+R; ein
dezentes Bodenraster aus Hilfslinien, 1 m Teilung, alle 5 m kräftiger) und **Anzeigen** (Griffe, Umriss der Auswahl,
Hilfslinien der Engine, Statistik oben links im Bild). Q/W/E/R wirken nur im Kreisen und nicht in einem Textfeld
(Fliegen und Gehen lesen diese Tasten selbst); im Menü stehen die Werkzeuge unter **Szene → Werkzeug**. Ist die
Ansicht schmal, wandern die Knöpfe von rechts in einen Überlauf. Die Leiste wandert mit dem gelösten Szenenfenster und
verschwindet mit dem Bild (Skriptreiter vorne). Drahtgitter und „ohne Licht“ gibt es noch nicht.

Oben rechts im perspektivischen Bild steht ein **Achsenkreuz** wie in Godot: X rot, Y grün, Z blau, die Gegenseiten als
blasse Kreise; es dreht sich mit der Kamera, Vorderes liegt über Hinterem. Ein Klick auf einen Kopf richtet die Kamera
entlang dieser Achse aus (von rechts, links, oben, unten, vorn, hinten; dieselben Ansichten wie auf dem Ziffernblock,
um dasselbe Ziel, perspektivisch), Ziehen an einem Kopf kreist die Kamera wie die mittlere Taste. Ein Klick auf einen
Kopf wählt nichts in der Szene; zwischen den Köpfen wirkt das Bild wie überall (Auswahl, Rad, Kamera), und ein Griff,
der in die Ecke ragt, geht vor. Bei vier Ansichten steht es im 3D-Bild,
in den orthografischen Ansichten fehlt es.

### Ansicht und Kamera

- **Rechte Maustaste halten** sieht um: Maus nach rechts dreht den Blick nach rechts, nach unten nach unten. Aus
  dem Kreisen startet sie sofort den Flugmodus (wie in Godot); Loslassen führt ins Kreisen zurück.
- **Mittlere Maustaste** kreist um den Blickpunkt (die Szene folgt dem Zeiger, wie in Blender);
  **Umschalt+mittlere** verschiebt. Kreisen und Umsehen enden knapp unter dem Pol (±89,5°): Ein weiterer Zug darüber
  dreht nicht weiter, die Blickrichtung klappt nicht auf die andere Seite. Nach dem Fliegen liegt der Kreismittelpunkt
  auf der Blickachse. Das **Mausrad** zoomt zum Blickpunkt; das Tempo ändert es nur, solange die rechte Taste zum
  Fliegen oder Gehen gehalten wird.
- **Fliegen** (Umschalt+F wie der Freilauf in Godot, oder Knopf in der Leiste der 3D-Ansicht): rechte Taste halten und
  umsehen, WASD bewegen, Q/E runter/hoch, Umschalt dreifach schneller.
- **Gehen** (Strg+Umschalt+G) ist ein echter Geher wie in einem Player-Controller: ein unsichtbarer Kapselkörper fällt
  mit der Schwerkraft bis auf die Kollision der Szene (feste Körper, Kollisionsnetze, Gelände), läuft darauf, steigt
  Stufen bis 0,35 m, hält vor steileren Flächen und springt mit der **Leertaste**. Die Augen stehen 1,7 m über den
  Füßen, das Blickziel wandert mit. WASD läuft relativ zur Blickrichtung (W nach vorn), Umschalt dreifach;
  **Schwerkraft (beim Gehen)** (Knopf der Leiste oder Befehlspalette) schaltet den Fall ab, dann steigen und sinken
  Q/E (nie unter die Augenhöhe). Derselbe Befehl schaltet zurück aufs Kreisen.
- **Strg+rechte Maustaste auf der Auswahl** öffnet das Kontextmenü; der Modifier trennt es vom Umsehen, ein
  einfacher Rechtsklick fliegt auch über der Auswahl.
- Ein Größenwechsel des Fensters setzt das Rechteck der Ansicht neu; die Kamera gehört zum Dokument und wird beim
  Reiterwechsel getauscht.
- Eine Szene ohne Licht erscheint dunkel; der Editor setzt für Szenen ohne Himmel keine Sonne.

### Auswahl

Baum und Ansicht teilen **eine** Auswahl. Ein linker Klick im Bild schickt einen Strahl gegen Körper und
Modelldreiecke; eine Marke (nur Lage: kein Modell, kein Licht, keine Zone oder andere Komponente der Engine, keine
Kinder) trifft er, wenn der Klick höchstens etwa ein Dutzend Bildpunkte neben ihr liegt und kein Modell sie verdeckt.
Ein Klick ins Leere nimmt die Auswahl weg. Der Szenenbaum wählt dieselbe Entity über ihre Kennung; beide Wege heben
die Auswahl im Bild hervor (goldener Umriss, bei einer bewegten Figur der Quader ihrer jetzigen Pose); eine Marke hat
keinen Griff. Mehrfachauswahl ist nicht gebaut.

Der **Szenenbaum** zeigt die Blöcke der Datei in Dateifolge, die Tiefe über `parent`; die Kinder einer Vorlage führt
er unter ihrem Exemplar als eigene, eingerückte Zeilen mit dem Vorlagensymbol, auch geschachtelt, und wählt sie wie
das Bild. Jede Zeile `import` steht mit dem Namen ihrer glb im Baum, darunter alle Knoten der glb in deren Hierarchie
(wie ein Modell in Unity, ohne „Editable Children“ wie in Godot); ein Klick im Baum oder im Bild wählt den Knoten
selbst, auch ein angehängtes Kind. Was die Szene an einem Knoten ändert, steht als Block `entity @Knoten` in der
Datei; ein Doppelklick auf die Zeile `import` öffnet die Einstellungen des Modells. Jede Zeile trägt rechts **Auge**
(sichtbar/unsichtbar, ein rückgängig machbarer Befehl) und **Schloss** (gesperrt; Editorzustand); ein Klick darauf
schaltet nur diese Entity und ändert weder Auswahl noch Fokus. Unsichtbares und Gesperrtes zeigt sein Symbol kräftig,
sonst blass; ein unsichtbarer Name wird blasser, ein Kind, das nur durch seinen Elternteil verborgen ist, ebenso (sein
eigenes Auge bleibt). Die **Sperre** gilt nur im 3D-Fenster: Eine gesperrte Entity lässt sich dort nicht per Klick
wählen und bekommt keinen Griff; im Baum bleibt sie wählbar und bearbeitbar. Ein **Doppelklick** bearbeitet den Namen
in der Zeile. Ein Zug hängt die Quelle unter das Ziel und **behält ihre Lage in der Welt** (die Zahlen in `transform`
werden umgerechnet; geht das wegen eines ungleichmäßig skalierten und gedrehten Elternteils nicht genau, kommt eine
Meldung); ein Kreis wird abgelehnt. Die rechte Taste auf einer Zeile öffnet ein Kontextmenü: neue Entity als Kind oder
oben, ausschneiden, kopieren, einfügen, als Geschwister einfügen, duplizieren, löschen, umbenennen, Kennung kopieren,
nach oben/unten schieben, Eltern lösen, auf Eltern zurücksetzen (Ort 0, Drehung 0, Größe 1; nur für Kinder) und
Komponenten. Das **Filterfeld** über dem Baum sucht nach Name oder Komponente und zeigt Treffer samt Vorfahren und
Kindern; 1.000 Knoten kosten nur die sichtbaren Zeilen.

**Kopieren, Ausschneiden, Einfügen** (wie in Godot): **Strg+C** legt die gewählte Entity samt ihren Kindern und
Komponenten als Szenentext in die Zwischenablage des Systems, so wie die Blöcke in der `.scene` stehen (mit
Kommentaren); **Strg+X** dasselbe und löscht sie. **Strg+V** fügt den Text als letztes Kind der gewählten Entity ein,
**Als Geschwister einfügen** (Menü Bearbeiten und Kontextmenü) daneben unter denselben Eltern; ohne Auswahl landet er
oben. Das geht auch in eine andere offene Szene, und Szenentext aus einem Texteditor lässt sich ebenso einfügen. Jede
Kennung bleibt, solange sie in der Zielszene frei ist (nach dem Ausschneiden oder in einer anderen Szene), sonst
bekommt die Entity eine neue; Verweise der Kinder auf ihre Eltern folgen. Steht der Name schon in der Szene, heißt die
eingefügte Wurzel wie beim Duplizieren `Wagen2`. Jede Aktion ist ein Schritt für Strg+Z. Passt etwas aus der
Ablage nicht in die Zielszene (ein Feld, das es dort nicht gibt, ein Verweis auf eine fehlende Kennung), wird gar
nichts eingefügt und die Statuszeile nennt den Grund. Kommentare und die Folge der Felder einer Zeile kommen beim
Einfügen nicht mit. Knoten einer glb und Kinder
einer Vorlage lassen sich nicht kopieren (sie haben keinen eigenen Block). Solange ein Textfeld oder der Skripteditor
den Fokus hat, gehören Strg+C/X/V dem Text.

**Kennung kopieren** (Kontextmenü, Menü Bearbeiten) legt die Kennung der Entity in die Zwischenablage: das Wort hinter
`entity` in der Szenendatei (`tor_nord`, `7c2e91a04b3f`), bei einem Knoten der glb `@Name`, bei einem Kind einer
Vorlage der Kennungspfad `lampe-1/licht`. Unter dieser Kennung findet ein Skript die Entity, `(. level.by-id
"tor_nord")`; anders als der Name bleibt sie beim
Umbenennen gleich. Wer eine Entity aus einem Skript ansprechen will, gibt ihr in der Datei eine lesbare Kennung.

**Reihenfolge:** **Alt+↑** und **Alt+↓** (oder „Nach oben/unten schieben“ im Kontextmenü und unter Szene → Reihenfolge
▸) schieben die gewählte Entity unter ihren Geschwistern einen Platz weiter; ihr Block wandert samt Kindern und
Kommentaren in der Datei mit, denn die Reihenfolge im Baum ist die der Datei. Ziehen auf den oberen oder unteren Rand
einer Zeile derselben Ebene ordnet ebenso um (eine Linie zeigt die Stelle), Ziehen auf die Mitte einer Zeile hängt um
(siehe oben). **F2** benennt die gewählte Entity in der Zeile um (wie der Doppelklick). Die Entwicklertasten der
Engine (F1, F2, F7 bis F11) gehen im Editor deshalb mit Strg+Umschalt.

### Inspektor

Der Inspektor zeigt die Komponenten der gewählten Entity mit ihren Feldern. Die Schemaart bestimmt das Widget: Zahlen
und Winkel bekommen ein Zahlenfeld mit Grenzen und Schritt wie in Godot: Hat das Feld einen vollen Bereich (etwa
Windbewegung 0 bis 1), zeigt eine dünne Leiste am unteren Rand, wo der Wert im Bereich steht; Ziehen im Wert stellt
ihn über den Bereich. Sonst erscheinen rechts im Feld die Pfeile ▴▾ (eine Spalte, oben mehr, unten weniger), sobald
der Zeiger über dem Feld steht oder es den Fokus hat; in Ruhe gehört die ganze Breite dem Wert. Ein Klick auf ▴ oder ▾
ändert um einen Schritt, Halten wiederholt, das Rad ändert nur mit Fokus, Ziehen im Wert ändert wie bei den Vektoren
(ein Zug ist ein Schritt der Aktionsliste, Strg+Z nimmt ihn gleich danach zurück). Dieselben Zahlenfelder stehen
überall im Editor: in den Einstellungen, in den Popovern der Ansichtsleiste, im Farbwähler und bei den Parametern des
Animationsgraphen. Wahrheitswerte ein Kästchen, Aufzählungen ein Auswahlfeld, Farben eine Farbeingabe. Ein Auswahlfeld
zeigt die Werte mit Namen in der Sprache der Oberfläche (Licht „Punkt“, „Spot“, „Röhre“; Körper „Statisch“,
„Dynamisch“), die Datei und das Skript behalten das Wort (`point`); der Hinweis an der Beschriftung nennt die Wörter
der Datei. Felder, die nur für eine Art gelten, fehlen bei den anderen: Masse, Drehen, Rollen und Wind eines Körpers
stehen nur bei „Dynamisch“ (wie Godots RigidBody3D); ein Wert in der Datei bleibt dabei stehen. **Vektoren** (Ort,
Drehung, Größe) haben je ein eigenes Zahlfeld für X, Y und Z in einer Zeile. Wie in Godot und Blender zieht man im
Wert selbst (der Zeiger zeigt ↔, der Wert unter dem Zeiger bekommt einen etwas helleren Grund): Drücken und waagerecht
Ziehen ändert die Zahl, die Szene folgt sofort; Umschalt zieht feiner, Strg gröber, und der ganze Zug ist ein Schritt
der Aktionsliste. Ein Klick ohne Bewegen setzt die Schreibmarke, ein Doppelklick markiert die ganze Zahl. Ein Zug über
der farbigen Achsmarke ändert die Komponente, Eingabe übernimmt und springt zur nächsten, Tab folgt der Fokusfolge,
und jede Übernahme ist ein eigener Schritt der Aktionsliste. Texte bekommen ein Textfeld; ein Feld der Art `list`
bleibt vorerst „(Liste)“ und ist nicht als Zeile bearbeitbar, außer es ist eine Liste von Texten (Tags) oder von
Verweisen (Wegpunkte; beides siehe unten). Ein Textfeld übernimmt mit Eingabe, nicht bei jedem Tastendruck. Jede
Komponente steht als eigener **Abschnitt** mit Kopfzeile (Name in Textgröße halbfett, wie die Kategorien in Godot);
ein Klick auf den ganzen Kopf (Name, Symbol, Winkel, leerer Platz) klappt sie auf und zu, ein Zug klappt nicht. Die
Werkzeugknöpfe im Kopf (Papierkorb, Zurücksetzen, Quelltextsymbol, Einstellungen des Modells) behalten ihre Wirkung
und klappen nichts. Der Inspektor füllt mit den Zeilen die ganze Breite. Beschriftung, Einheit und Beschreibung kommen
aus dem Schema der Komponente und den Sprachdateien: `draw-distance` heißt „Sichtweite“ (englisch „Draw Distance“),
ein Feld ohne Beschriftung zeigt eine lesbare Vorgabe aus seinem Namen („Move speed“); die Einheit steht rechts vom
Feld, die Beschreibung erscheint als Hinweis beim Überfahren der Beschriftung, und weicht die Beschriftung vom Namen
in der Datei ab, nennt der Hinweis beides („Sichtweite (draw-distance)“). Die Farbeingabe öffnet einen Wähler: oben
die Fläche (Sättigung × Wert) mit der Farbtonleiste, darunter die Zeilen mit Regler und Eingabefeld, umschaltbar
zwischen HSV (H 0–360, S und V 0–100) und RGB (0–255); getippte Werte übernimmt Enter, Tab oder OK, Pfeile und Ziehen
ändern sie. Dazu Hexfeld, der Vergleich mit der Farbe vom Öffnen, die zuletzt benutzten Farben, eine Palette und die
**Pipette** (das Symbol rechts neben HSV/RGB): Sie nimmt die Farbe eines Bildpunkts im Editorfenster, Escape bricht
ab. Die Spur jedes Reglers zeigt ihren **Farbverlauf**: H den Farbkreis, S und V (bzw. R, G, B) die Farben, die der
Regler von der jetzigen Farbe aus erreicht.

- **Erbe** (Knoten einer glb, Exemplar einer Vorlage und sein Kind, Material der glb, Einstellungen des Modells):
  Jedes Feld ist **geerbt** (Beschriftung gedämpft, kein Zurücksetzen; der Wert kommt aus der glb, der Vorlage oder
  der Vorgabe der Engine) oder **überschrieben** (Beschriftung normal, Zurücksetzen in der Akzentfarbe, Hinweis „Auf
  glb zurücksetzen“ bzw. „Auf Vorlage zurücksetzen“). Eine Änderung schreibt nur die Abweichung (`entity @Knoten`,
  eine Zeile im Block des Exemplars oder `override`); ein Wert gleich dem geerbten ist keine Abweichung und fällt
  wieder heraus. Zurücksetzen nimmt das Feld, eine leer gewordene Zeile und einen leeren Block `entity @Knoten` mit,
  in einem Schritt. Eine Komponente entfernen schreibt am Knoten `remove @Knoten komp`; „+ Komponente“ holt sie
  zurück. Im Kopf der Komponente **Modell** öffnet das Werkzeug „Einstellungen des Modells“ die Datei `<Modell>.model`
  (Detailstufen, Wind, Rundung, abgeleitete Karten, Vergrößern, Import) als eigenen Reiter mit dem Modell auf einer
  Bühne; die Datei entsteht erst beim Speichern, ohne Abweichung entfernt Speichern sie.
- Ein Kind einer Vorlage zeigt „überschrieben“, wenn das Feld aus einer `override`-Zeile stammt; ein **Exemplar**
  selbst ebenso für seine eigenen Zeilen (sie überschreiben die Vorlage, die ohne sie gilt). Ein Knopf mit dem
  Symbol **Zurücksetzen** nimmt die Überschreibung beziehungsweise die Feldzeile heraus.
- **Zurücksetzen je Eigenschaft** (wie Godot): Rechts neben jedem Feld steht der Pfeil ↺, sobald der Wert von der
  **Vorgabe** der Komponente abweicht, auch gleich nach dem Öffnen einer Szene (Position einer Kiste abseits von 0);
  für Zahl, Vektor, Farbe, Auswahl, Kästchen und Pfad gleich. Der Hinweis nennt die Vorgabe („Auf Vorgabe
  zurücksetzen: 0, 0, 0“), ein Klick nimmt die Angabe aus der Datei (ein Schritt der Geschichte). Felder ohne Vorgabe
  und ohne Wahl der Engine (etwa der Pfad des Modells, eine Pflichtangabe) haben keinen Pfeil; nennt die Datei ein
  Feld, dessen Wert sonst die Engine bestimmt (etwa „Schatten“ am Licht), entfernt der Pfeil die Angabe. Überschreibt
  ein Feld ein **Erbe** (glb, Vorlage, Elternmaterial), führt der Pfeil zur Quelle zurück, steht in der
  **Akzentfarbe** und hat Vorrang: Ein geerbtes Feld zeigt keinen Pfeil, auch wenn der geerbte Wert von der Vorgabe
  abweicht. Tippen Sie die Vorgabe selbst ein, verschwindet der Pfeil, die Angabe bleibt aber in der Datei, bis Sie
  zurücksetzen. Dasselbe gilt im Inspektor von Material, Umgebung und Modell. Wo Felder keine echten Vorgaben haben
  (Animationsgraph, Abläufe), erscheint der Pfeil erst nach einer Änderung und stellt den Stand beim Öffnen bzw.
  letzten Speichern her. Der Pfeil im Kopf von „Transformation“ setzt die ganze Komponente zurück.
- Jede Komponente heißt im Kopf bei ihrem **Anzeigenamen** mit ihrem Symbol („Modell“ für `model`, „Körper“ für
  `body`); der Hinweis am Namen nennt den Namen in der Datei und die Beschreibung. Eigene Komponenten tragen den
  Anzeigenamen und das Symbol, die ihr Makro `component` mit `:label` und `:icon` angibt. Das **Quelltextsymbol** im
  Kopf öffnet die Definition im Skripteditor samt Gliederung (Fokusansicht, siehe unten). Rechts im Kopf entfernt ein
  Symbol die Komponente. **Pflichtkomponenten** (`transform`) lassen sich nicht entfernen, dort setzt das Symbol
  zurück (Ort 0, Drehung 0, Größe 1, bei einem Kind auf den Elternteil); eine Komponente, die eine andere voraussetzt
  (`model` für `body`), bleibt, bis jene fort ist.
- **Mehrere Exemplare derselben Verhaltensart** (etwa zwei `Dreher` an einer Entity, je eine Zeile in der Szene):
  Der Inspektor zeigt für jede Zeile einen eigenen Abschnitt, der Kopf nennt bei mehreren die Nummer („Dreher 1“,
  „Dreher 2“). Alle Abschnitte sind gleich bearbeitbar — Felder setzen, zurücksetzen, „⋮“ → Komponente entfernen —,
  und Rückgängig wie Wiederholen treffen dasselbe Vorkommen; die Meldung nennt die Nummer, der Filter findet sie
  („Dreher 2“), und ein Abschnitt klappt für alle Vorkommen seiner Art. An einem Exemplar einer Vorlage zeigt der
  Inspektor auch die Vorkommen, die die Vorlage mitbringt; „+ Komponente“ legt dann so viele Zeilen an, dass ein
  Vorkommen wirklich dazukommt. Eine Datenart — eine Form `component` ohne Haken, auch des Projekts — bleibt je
  Entity einmalig („hat sie schon“). Ein Vorkommen, das die Vorlage oder die glb selbst bringt, lässt sich nicht
  einzeln entfernen: Die Meldung sagt es, und die Quelle bleibt (eigene Vorkommen dahinter gehen einzeln; leere
  Zeilen, die nur einen Rang hielten, räumt das Entfernen mit ab). Tippen Sie in Vorkommen 1 wieder den Wert der
  Vorlage, bleiben beide Vorkommen erhalten.
- **„+ Komponente“** unter den Abschnitten öffnet eine durchsuchbare Liste, so hoch wie der Platz bis zum Fensterrand
  und mit Rollbalken (Rad, Ziehen am Griff, Klick in die Bahn): oben „Neues Skript …“, dann die mit `component`
  erklärten Komponenten des Projekts als eigene Gruppe (wie Unity Skripte führt), darunter die Komponenten der Engine
  mit Anzeigenamen („Modell (model)“; die Suche findet Anzeigenamen und Dateinamen). Gesperrt ist, was etwas
  voraussetzt, das fehlt („braucht model“); eine Verhaltensart des Projekts (die Datei gibt Haken wie `update` zurück)
  lässt sich auch dann wählen, wenn die Entity sie schon trägt (sie kommt als weitere Zeile hinter ihre letzte), eine
  Datenart — auch des Projekts — nur einmal („hat sie schon“). Eine Komponente mit Pflichtpfad (Modell, Szene, Decal,
  Gelände, Bewuchs) fragt zuerst die Datei. „Neues Skript …“ fragt nach dem Verhaltensnamen und dem Zielordner (neben
  der offenen Szene oder Vorlage, sonst `components/`), legt die Datei mit einer Komponente an und hängt eine Zeile
  an; nach dem Speichern (und F5 im Spiel) läuft das Verhalten. Unter der Liste steht der erste Satz der
  **Beschreibung** der markierten Komponente unter dem Zeiger bzw. der Markierung (eigene Komponenten: der Text in
  ihrer Form `component`).
- Ein **Pfadfeld** (Modell, Szene, Bild) trägt rechts einen Ordnerknopf: Er öffnet eine durchsuchbare Liste der
  Dateien dieser Art im Projekt (Modelle: glb, gltf, obj); die Wahl ist ein Schritt der Geschichte. Man kann auch eine
  **Datei aus dem Projekt-Dock aufs Feld ziehen** (wie in Godot, Unity und Unreal): Das Feld hebt sich hervor, solange
  die Datei passt (Modell auf Modell, Bild auf Bild …), und Loslassen setzt den Pfad als einen Schritt. Eine Datei der
  falschen Art oder ein Ordner setzt nichts; der Grund steht unten im Inspektor. Escape bricht den Zug ab; ein Fenster
  des Editors über dem Feld verdeckt es.
- **Tags** (Komponente `tags`) zeigt der Inspektor als **Chips**: Ein Klick auf einen Chip nimmt das Tag heraus, das
  Feld darunter fügt eins hinzu (Komma trennt mehrere). Passen die Chips nicht in eine Zeile, brechen sie auf weitere
  um; alle bleiben sichtbar und einzeln entfernbar. Der Pfeilknopf öffnet die **Vorschläge** — alle Tags, die im
  Projekt vorkommen, auch aus Szenendateien, die gerade nicht offen sind; Tags, die die Entity schon trägt, fehlen
  dort. Jede Änderung, auch das Entfernen des letzten Tags (dann fällt die Feldzeile fort), ist ein Schritt der
  Geschichte. Der **Filter des Szenenbaums** findet Entities auch über ihre Tags, etwa `gegner`.
- **Verweise auf andere Entities** (Felder der Art `entity` wie `parent`, `navigation.keep` und das Ziel eines NPC,
  dazu Listen von Verweisen wie seine Wegpunkte): Das Feld zeigt den **Namen** des Ziels mit Kennung („Target
  (target)“); gibt es das Ziel in der Szene nicht mehr, steht dort „⚠ gone (fehlt)“. Rechts im Feld öffnet **▾** eine
  durchsuchbare Liste aller Entities und Marken der Szene, mit Namen, Symbol und Einrückung wie im Szenenbaum, das
  jetzige Ziel vorgewählt, oben „Kein Ziel“; die **Pipette** daneben (gedrückt, solange sie wartet) nimmt beim
  nächsten Klick in die Szenenansicht die Entity unter dem Zeiger (eine Marke ohne Modell trifft der Klick nahe ihrer
  Lage, wie beim Wählen); Escape, ein Klick anderswohin, eine andere Auswahl oder ein anderer Reiter beenden sie. Man
  kann auch eine Zeile **aus dem Szenenbaum ins Feld ziehen**; das Feld, das sie annimmt, ist dabei hervorgehoben.
  Tippen geht weiter: die Kennung, der Name einer Entity (wenn ihn nur eine trägt) oder leer zum Herausnehmen; auf
  sich selbst zeigen kann eine Entity nicht. Eine **Liste** (Wegpunkte) zeigt jeden Eintrag als eigene Zeile mit ↑, ↓
  und ✕; **Ziehen** an einem Eintrag ordnet um (am Zeiger hängt der Eintrag, eine Linie zeigt, wohin er kommt; am
  oberen oder unteren Rand des Inspektors rollt die Liste mit; neben der Liste losgelassen oder mit Escape bleibt
  alles, und Escape im Isoliermodus bricht nur den Zug ab, nicht den Modus); das Feld darunter (mit ▾, Pipette und
  Ziehen) hängt einen oder mehrere Einträge an (Komma trennt). Löscht oder schneidet man ein Ziel aus, leert derselbe
  Schritt jeden Verweis darauf (das Feld wird leer, der Eintrag fällt aus der Liste); die Statuszeile nennt, wo
  („gelöscht: Post A; Verweis entfernt bei guard (Npc.waypoints)“), ein Strg+Z stellt alles zusammen her. Jede
  Änderung ist ein Schritt der Geschichte, die Datei behält ihr Format (`goal=target`, `waypoints=p1,p2,p3`). Benennt
  man das Ziel um, zeigt das Feld den neuen Namen: Verwiesen wird über die Kennung, die der Editor nicht ändert. Ein
  Spiel zeichnet eigene Felder ebenso aus (`:entity` oder `:list` mit `{:items "entity"}`). Vergleich: Godot (NodePath
  mit „Zuweisen …“ oder Ziehen aus dem Szenenbaum), Unity (Objekt ins Feld ziehen, Kreiswähler), Unreal (Liste mit
  Suche, Pipette); Listen ordnen alle drei durch Ziehen um.
- **Gruppen der Felder**: Eine Spielkomponente mit `:groups` im Kopf zeigt ihre Felder unter
  Zwischenüberschriften (NPC: Aufgabe, Bewegung, Kapsel); ein Klick auf eine Überschrift klappt sie zu, der Zustand
  gilt für alle Entities dieser Art. Vergleich: Godot (`@export_group`), Unreal (Kategorien), Unity (`[Header]`, nicht
  klappbar). Komponenten der Engine haben ebenfalls Gruppen: Das Licht trägt die Lichtwelle (Flackern) als anfangs
  zugeklappte Gruppe.
- **Felder je Art**: Felder, die für die gewählte Art nicht gelten, fehlen im Inspektor, wie in Unity und Godot: ein
  Punktlicht zeigt keine Winkel (nur der Strahler) und keine Länge (nur die Röhre), eine Röhre keinen Schatten, ein
  Klang ohne Raum (`spatial` aus) weder near, far noch Abfallkurve, ein Körper als `mesh` keine Form. Die
  Datei behält jede Angabe; sobald die Art passt, steht sie wieder da.
- Der **Name im Kopf des Inspektors** ist ein Feld wie in Unity: Eingabe benennt die Entity um (ein Schritt der
  Geschichte, wie Doppelklick im Szenenbaum), leer nimmt den Namen heraus. Darunter steht gedämpft „Entity · n
  Komponenten“.
- Das **Symbol im Kopf des Inspektors** zeigt, welches Symbol die Entity im Szenenbaum trägt (aus ihren Komponenten:
  Kamera, Licht, Gelände, Zone, … zuletzt das Modell; nur mit Lage eine Marke; ein Exemplar einer Vorlage das
  Vorlagensymbol; ein `:icon` einer Spielkomponente); ein Klick wählt ein anderes oder „automatisch“. Die Wahl steht
  als Komponente `editor` in der Szenendatei und wirkt nur im Editor.
- **Farbe der Artsymbole:** In der Vorgabe sind alle Symbole einfarbig. Unter **Einstellungen → Editor →
  Symbolfarben** bekommt jede Art eine eigene Farbe (Modell, Licht, Kamera, Körper, Klang, Umgebung, Szene, Marke,
  Skript); „Vorschlag“ setzt neun gut unterscheidbare Farben, „Zurücksetzen“ stellt einfarbig her. Szenenbaum, Kopf
  des Inspektors, Komponentenköpfe und „+ Komponente“ zeigen dieselbe Komponente in derselben Farbe; Komponenten des
  Projekts tragen die Farbe „Skript“. Je Thema wird sie so weit aufgehellt oder abgedunkelt, dass sie auf jeder Zeile,
  auch der gewählten, mindestens 3:1 Kontrast hat; der Akzent bleibt der Auswahl vorbehalten.
- Die **Lupe** im Kopf (oder Strg+F; Escape blendet aus) öffnet eine Filterzeile: Sie sucht in Eigenschaft, Komponente
  und gezeigtem Wert, blendet Komponenten ohne Treffer aus und legt die Treffer auf ein Band. Der Text bleibt beim
  Wechsel der Auswahl.
- Jede Änderung ist **ein** Befehl des Dokumentmodells und damit ein Schritt der editorweiten Aktionsliste; die
  Anzeige folgt im nächsten Schritt, auch nach Rückgängig.
- Wird der Inspektor schmal, kürzt er zuerst die Beschriftungen mit „…“, dann den Hinweis „überschrieben“ und das
  Feld bis zu einer Mindestbreite; der Teiler stoppt bei 220 dp. Reicht die Höhe nicht, rollt der Inhalt senkrecht
  (Kopf und Status bleiben stehen).

**Materialien je Teil:** Der Abschnitt „Materialien“ nennt je Teil des Modells die Materialdatei oder „aus der glb“.
„Bearbeiten“ oder ein Doppelklick öffnet das Material; ohne Datei das der glb, dessen Werte und Bilder geerbt
erscheinen. Jede Änderung ist eine Abweichung, Speichern schreibt nur sie nach `<Modell>.materials/<Name>.material`.
Der **Pfeil** an der Zeile öffnet die Materialwahl: „aus der glb“ (mit Bearbeiten), die Materialien des Projekts mit
Suche und Kleinbild (das Kleinbild einer Materialinstanz zeigt, was sie vom Elternmaterial erbt; ein Material mit
Kreis oder fehlendem Elternmaterial bekommt keins), **Neues Material …** (fragt den Namen, legt die Datei unter
`materials/` an und weist sie sofort zu) und **Auf glb zurücksetzen**. Die Wahl ist eine **Zuweisung als Erbe**: Die
Datei des Teils nennt ihr Material mit `parent path=…` und erbt von dort statt von der glb; Abweichungen je Teil
bleiben möglich und erscheinen mit derselben Erbe-Anzeige. Änderungen am gewählten Material wirken auf alle Teile
durch, die es erben — auch sofort in der offenen Vorschau des Teils. **„aus der glb“** nimmt nur die Elternzeile fort
und lässt die Abweichungen stehen (trägt die Datei danach nichts mehr, fällt sie fort); **„Auf glb zurücksetzen“**
nimmt die ganze Teildatei fort. Eine kaputte oder leere Teildatei ersetzt das Zuweisen. Ein Material zieht man auch
aus dem Projekt-Dock auf die Zeile oder auf das Teil im 3D-Bild; angenommen wird nur eine `.material`-Datei, alles
andere meldet die Statuszeile und ändert nichts.

### Vorschau der Komponenten

Für die gewählte Entity zeigt die Ansicht, was die Felder ihrer Komponenten bedeuten, als Hilfslinien (wie die Gizmos
in Godot und Unity); jede Änderung im Inspektor und Strg+Z wirken sofort:

| Komponente | Vorschau |
|---|---|
| Spielfigur (`PlayerFigure`) | Kapsel aus Halbmesser und Höhe mit einem kurzen Pfeil in Blickrichtung (die Vorderseite +z der Entity); ihre Füße stehen auf der Lage, mit und ohne Modell |
| NPC (`Npc`) | Kapsel mit Pfeil in Blickrichtung auf dem Boden unter der Lage, wo das Spiel ihn hinstellt (steht er in der Datei höher, zeigt eine Lotlinie dorthin); je Aufgabe Linie zum Ziel, Rundgang durch die Wegpunkte oder Umkreis am Boden |
| Gegenstand (`Item`) | Reichweite als Kugel um den Gegenstand; aufgehoben wird, sobald der Körper der Figur die Kugel berührt (die Kugel zeigt genau, was gilt) |
| Mover | Strecke mit Pfeil und Rahmen der Endlage (Strecke in den Achsen der Entity); Drehtür: Bogen der äußeren Kante um die Angel und das offene Blatt, zur anderen Seite gestrichelt, wenn sie vor dem Kommenden aufschwingt (nur mit einer Angel neben der Mitte); bei `door` die Reichweite als Kugel |
| Klang (`audio`) | `near` und `far` als Kugeln (nur räumlich) |
| Wegnetz (`navigation`) | Bereich als Quader und die begehbaren Zellen (siehe unten) |

**Aufrecht wie im Spiel.** Spielfiguren und NPCs stehen im Spiel immer aufrecht; von der Drehung der Entity gilt nur
die um die Hochachse. Der Editor zeigt sie ebenso (Modell, Kapsel und Griff), auch ohne Auswahl; solange eine Neigung
(`rotation` um x oder z) gilt, trägt das Feld `rotation` im Inspektor ein Warnzeichen, dessen Hinweis es erklärt (die
Datei behält den Wert, bis man die Figur am Griff dreht — dann gilt die gezeigte, aufrechte Drehung). Entfernt man die
Komponente, steht die Entity wieder mit ihrer ganzen Drehung da.

**Wegnetz.** Der Editor baut das Netz wie das Spiel: aus der ersten Marke mit `navigation` der Szene (eine weitere
gilt im Spiel nicht; gewählt zeigt sie nur ihren Rahmen blass und dieselbe Meldung), mit den Leitern der Szene und
`keep` und den Türen der Mover (`mode` door oder switch, waagerecht; ihre Verbindungen in der Farbe der Türen,
verschlossene gesperrt). Gebaut wird nach jeder Änderung, sobald keine Maustaste mehr gehalten ist (Ziehen am Griff
oder an einem Zahlenfeld baut erst nach dem Loslassen); große Netze brauchen dafür einen Augenblick (512 × 512 Zellen
rund eine Sekunde). Die Zellen erscheinen um die Mitte des Blicks, höchstens 80 Zellen in jede Richtung; ist das Netz
größer, umgibt ein **weißer Doppelrahmen** den gezeigten Teil: Außerhalb ist das Netz **nicht gezeigt**, nicht
unbegehbar (Unbegehbares erscheint rot oder als Lücke innerhalb des Rahmens). Den Blick verschieben, um einen anderen
Teil zu sehen. Das Wegnetz der Szene zeigt **Anzeigen → Hilfslinien → Wegnetz** auch ohne Auswahl; eine Szene ohne
`navigation` zeigt dann keines. Eine Figur mit Spielfigur oder NPC und einem Modell mit Abläufen steht im Editor in
der Stehpose des mitgelieferten Graphen, auch ohne Zeile `animation`. Eine eigene Komponente eines Spiels bekommt
dieselbe Vorschau mit einer Angabe im Kopf ihrer Form, ohne Code für den Editor (`:preview [{:shape "sphere" :radius
"reach"}]`). Eine falsche Angabe meldet der Editor einmal in der Konsole mit Datei und Zeile und lässt nur die
Vorschau weg; das Spiel prüft sie nicht.

### Griffe

| Werkzeug | Kürzel | Wirkung |
|---|---|---|
| Verschieben | W | Achsen und Ebenen am Drehpunkt; die Mitte verschiebt in der Bildebene |
| Drehen | E | Ringe um x, y und z; die Mitte dreht um die Blickachse |
| Skalieren | R | Achsen mit Quadrat; die Mitte skaliert gleichmäßig |

- Ein Zug ist **eine Gruppe** der editorweiten Aktionsliste: einmal Rückgängig nimmt den ganzen Zug zurück.
  **Escape** oder die rechte Taste bricht ab und stellt die Laufzeit wieder her.
- **Einrasten** (Y, Knopf der Leiste, **Szene → Werkzeug → Einrasten**) rastert Verschieben in Metern, Drehen in Grad
  und Skalieren in Faktoren; ein Umschalter (Vorgabe Strg) kehrt das Raster für einen Schritt um. **Lokaler Raum**
  rechnet im Rahmen der Entity statt in der Welt. Der Modus ist Editorzustand, nicht Teil der Datei.
- Beim Verschieben folgt der Drehpunkt den Zielen; die Achsen stehen während des Zugs fest und werden am Ende neu
  gesetzt. Drehen und Skalieren behalten ihren Ursprung.
- Geschrieben wird nur das Feld der Art (Ort, Drehung oder Größe) in der `transform`-Komponente; Ort und Größe werden
  auf Millionstel, Winkel auf 0,0001 Grad gerundet, damit der Text sauber bleibt.

### Befehle auf der Auswahl

| Menü | Befehl | Kürzel |
|---|---|---|
| Szene | Neue Entity | Strg+Umschalt+N |
| Szene | Neue Entity als Kind | — |
| Bearbeiten | Duplizieren | Strg+D |
| Bearbeiten | Löschen | Entf |
| Szene | Eltern lösen / Auf Eltern zurücksetzen | — |
| Szene | Komponente hinzufügen … | — |
| Szene | Komponente entfernen … | — |
| Szene | Szene öffnen (Szene der Komponente `scene` der Auswahl) | — |
| Szene | Vorlage öffnen (Vorlage eines Exemplars) | — |
| Szene | Als Vorlage speichern … | — |

**Neue Entity** bekommt eine freie Kennung aus echtem Zufall und eine `transform` am Ursprung, hinter der gewählten
Entity. **Duplizieren** kopiert die Komponenten mit eigener Kennung und dem Namen `Name2`, `Name3` (eine vorhandene
Zahl wird fortgezählt); ein Exemplar einer Vorlage bleibt ein Exemplar, Vorlage und Abweichungen kommen mit.
`@Knoten` und Kinder von Vorlagen lehnt es ab. **Komponente hinzufügen …** öffnet dieselbe durchsuchbare Liste wie
„+ Komponente“ im Inspektor (siehe [Inspektor](#inspektor)). Dieselben Befehle stehen im Kontextmenü der Ansicht und
in der Befehlspalette.

**Als Vorlage speichern** (wie „Save Branch as Scene“ in Godot; auch im Kontextmenü von Baum und Ansicht) schreibt die
Auswahl samt allem, was über `parent` an ihr hängt, nach `prefabs/<Name>.scene` und ersetzt sie in der Szene durch ein
Exemplar (`prefab`), das genauso aussieht: Lage und Eltern bleiben in der Szene, alles andere steht in der Vorlage. Ein
Schritt der Geschichte; abgelehnt, wenn die Auswahl schon ein Exemplar ist oder Verweise aus dem Teilbaum hinaus oder
von außen auf ein Kind zeigen.

### Isoliert bearbeiten

**I** (oder **Szene → Isolieren → Isoliert bearbeiten**, Kontextmenü der Ansicht) zeigt die gewählte Entity samt ihren
Kindern allein, im Raum der Entity: Kamera, Raster und Griff richten sich nach ihren Achsen, auch wenn sie in der Welt
schräg steht. Es ist dieselbe Szene, kein eigenes Dokument; jede Änderung landet sofort in der Datei und in
Rückgängig. Ein- und Aussteigen selbst ändern nichts.

- Über dem Bild steht die **Pfadleiste** „Szene › Haus › Tür“: Ein Klick auf ein Glied springt auf diese Ebene,
  „Szene“ oder **Fertig** verlassen den Modus. In einer isolierten Entity lässt sich ein Kind weiter isolieren.
- **Escape** bricht zuerst einen Zug ab, hebt dann die Auswahl auf und führt erst dann eine Ebene hinaus.
- Die isolierte Entity selbst ist **gesperrt**: kein Griff, ihre Lage im Inspektor schreibgeschützt (sie gehört zur
  äußeren Szene); ihre übrigen Komponenten bleiben bearbeitbar. Ist sie skaliert, rechnet das Raster ohne Skala, die
  Pfadleiste weist darauf hin.
- **Kontext:** Der Rest der Szene ist ausgeblendet (nimmt aber weiter an Kollisionen teil); „Kontext: sichtbar“ zeigt
  ihn, dann ist er nicht wählbar und trägt keinen Griff. Was die Datei selbst verbirgt, bleibt verborgen.
- **Neue Entities** werden Kinder der Auswahl, ohne Auswahl der isolierten Entity; Umhängen aus dem Teilbaum heraus
  ist gesperrt. Der Raum des Griffs heißt im Isoliermodus „Wurzel“ (Vorgabe; „Szene → Werkzeug → Raum der Wurzel“).
  Gehen ist gesperrt.
- Verschwindet die isolierte Entity (Löschen, Rückgängig), geht der Modus eine Ebene hinaus und meldet es in der
  Statuszeile. Der Modus übersteht F5 und Reiterwechsel, nicht den Neustart.
- Auch das **Kontextmenü des Szenenbaums** trägt „Isoliert bearbeiten“.
- Die Entity steht im Bild **immer gerade** in ihren Achsen, auch wenn sie in der Welt um z gedreht ist oder man um
  sie herumkreist (auch über die Weltsenkrechte hinweg).
- **Exemplar einer Vorlage:** Die Pfadleiste kennzeichnet es („Exemplar von lampe.scene“), und eine Änderung im
  Isoliermodus schreibt nur in die Szene (`override`); die Vorlagendatei bleibt unberührt. Am Kind eines Exemplars
  zeigt der Inspektor auch die Komponenten der Vorlage ohne eigene Zeile (etwa `model`) mit dem Wert der Vorlage und
  ohne „überschrieben“; eine Änderung daran schreibt eine `override`-Zeile in die Szene. **Vorlage öffnen** (Menü
  „Szene“, Kontextmenü von Ansicht und Baum) öffnet die Vorlage als eigenen Reiter — eine Änderung dort gilt für alle
  Exemplare und erscheint nach F6 sofort, ohne die Auswahl zu wechseln. **Szene öffnen** öffnet die Szene, die eine
  Entity über die Komponente `scene` einbindet, als Reiter.

### Ansichten: 3D, oben, vorn, seitlich, vier

**Vier Ansichten** (Taste **V**, Kameramenü der Leiste oder Befehlspalette) teilt das Bild in 3D (links oben), oben,
vorn und seitlich (orthografisch); „Ansicht 3D“, „Orthografisch oben/vorn/seitlich“ (ebenfalls im Kameramenü) zeigen
eine davon allein. Außerhalb des Isoliermodus blicken die Ansichten entlang der Weltachsen, im Isoliermodus entlang
der Achsen der isolierten Entity: Eine schräg stehende Kiste erscheint dort von oben, vorn und seitlich
achsenparallel. In einer ortho-Ansicht verschiebt die mittlere Taste den Ausschnitt, das Rad zoomt; Griffe und Auswahl
arbeiten in der Ansicht unter dem Zeiger. Der Knopf oben rechts im Bild führt zur einzelnen 3D-Ansicht zurück. Die
Wahl gilt je Szene und je isolierter Entity: Aussteigen und Reiterwechsel schalten die Zusatzansichten ab, zurück
kommen sie wieder.

## Umgebung

Eine Umgebungsdatei (`.environment`: Sonne, Himmel, Wolken, Nebel, Wetter, Belichtung, Farbe, Linse) öffnet als
eigener Reiter, wie die Environment-Ressource in Godot oder ein Volume Profile in Unity. Man öffnet sie aus dem
Projektbrowser, über „Szene → Umgebung öffnen“ oder mit dem Symbol im Kopf der Komponente „Umgebung“ im Inspektor
einer Szene.

- **Vorschau** in der Mitte: eine Bühne (grauer Boden, Kugel, Würfel) unter dem Himmel und Licht der Umgebung;
  „Szene“ zeigt stattdessen die zuletzt geöffnete Szene mit der Kamera ihres Reiters, „Bühne“ wieder die Bühne. Ziehen
  im Bild kreist die Kamera, das Rad zoomt, „Kamera zurück“ stellt sie zurück.
- **Sonne**: Die gelbe Linie mit der Kugel zeigt zur Sonne. Ziehen an der Kugel oder Strg+Ziehen irgendwo im Bild
  stellt die Richtung ein; ein Zug ist ein Schritt für Rückgängig, Escape bricht ab.
- **Inspektor** rechts: alle Felder der Umgebung mit deutschen Namen, nach Einträgen geordnet. Die Knöpfe darüber
  (Alle, Licht, Himmel, Wetter, Nebel, Belichtung, Farbe, Linse) zeigen nur eine Gruppe. Frisch geöffnet
  sind die Einträge aufgeklappt, die die Datei nennt.
- **Quelltext** zeigt die Datei unter der Vorschau; Tippen dort und Werte im Inspektor bleiben in beiden Richtungen
  gleich. Hat der Text einen Fehler, nennt die Leiste Zeile und Grund, und die Vorschau behält den letzten gültigen
  Stand, bis er behoben ist.
- **Text bleibt die Quelle:** Eine Änderung schreibt nur die Zeile ihres Eintrags (ein neuer Eintrag kommt an seinen
  Platz in der Reihenfolge der Datei); Kommentare, Leerzeilen und die übrigen Zeilen bleiben Byte für Byte.
  Rückgängig und Wiederholen gelten wie überall.
- **Szene live:** Ist eine Szene vorne, die die Umgebung nennt, zeigt sie den offenen Stand sofort, auch
  ungespeichert; wird die Umgebung ohne Speichern geschlossen, gilt wieder die Datei.

## Skripte und Fokusansicht

Alle **Textdokumente** des Projekts erscheinen unter dem Reiterband in einem **Skripteditor**: zwei Zellraster
(Zeilennummern und Quelltext), Syntaxfarben für Fennel (andere Texte ohne), Marke und Auswahl, senkrechter und
waagerechter Bildlauf, eine feste Leiste mit Speichern, Rückgängig, Wiederholen, Neuladen und Suchen. **Strg+F**
öffnet die Felder für Suchen und Ersetzen in derselben Zeile, **Strg+H** springt ins Ersatzfeld, **Escape** oder das
X schließt sie wieder.

- **Tippen** ist eine Gruppe: eine Tippfolge ist ein Rückgängig, auch wenn Rücktaste oder Entf darin vorkommen.
  Marke, Klick, Pfeile, Suchen, Speichern und Rückgängig schließen die Gruppe.
- **Maus:** Ein Klick setzt die Marke; Halten und Ziehen wählen vom Druckpunkt bis zum Zeiger aus, über mehrere
  Zeilen und bei jeder Schriftgröße und Skalierung. Ein Doppelklick markiert das Wort. Ein Klick **unter** dem Text
  setzt die Marke ans Dokumentende. Das Rad rollt drei Zeilen.
- **Rollbalken:** Ist der Text höher als das Feld, steht rechts ein Rollbalken, sind Zeilen breiter, einer darunter
  (der Griff ist stets deutlich zu sehen). Ziehen am Griff rollt, ein Klick in die Bahn blättert eine Seite; das Rad
  rollt auch über Balken und Zeilennummern, Umschalt+Rad und das waagrechte Rad rollen waagrecht. Der Text liegt nie
  unter dem Balken. Eine kurze Datei hat keinen Balken und rollt nicht in leere Zeilen.
- **Meldungen:** Unter dem Text steht der Kasten „Meldungen“ (geöffnet, gespeichert, Konflikt, Fehler) in einem
  eigenen Grauton mit Trennlinie. Eingeklappt ist er eine Kopfzeile mit Zahl und letzter Meldung; ein Klick auf den
  Kopf (oder Leertaste) klappt ihn auf, dann ist er drei Zeilen bis rund ein Viertel der Höhe groß und rollt mit
  eigenem Balken; lange Meldungen brechen an der Breite um. Ein Fehler klappt ihn von selbst auf. Der Zustand gilt für
  alle Skripteditoren, bis der Editor endet. Konsolen rollen je Raste ebenfalls drei Zeilen.
- **Tasten:** Strg+S speichert, Strg+Z nimmt zurück, Strg+Y und Strg+Umschalt+Z wiederholen, Strg+F springt ins
  Suchfeld, Strg+H ins Ersatzfeld. **Strg+L** fragt eine Zeile und springt hin (wie Godot), **Strg+/** kommentiert die
  Zeilen der Auswahl oder der Marke mit `;;` und nimmt den Kommentar beim zweiten Mal wieder heraus (wie VS Code; auf
  QWERTZ die Taste „-“ oder Num /; beides auch im Menü Bearbeiten). Pfeile, Bild auf/ab, Pos1/Ende, Entf und Rücktaste
  wirken wie in einem Textfeld; **Strg+Pos1** und **Strg+Ende** gehen an Anfang und Ende der Datei (mit Umschalt bis
  dorthin gewählt). Eingefügter Text behält Leerzeichen am Ende. Tabulatoren rücken auf die nächste gerade Spalte. Ein
  IME-Vorschlag wird im Zellraster nicht umgesetzt.
- **Suchen und Ersetzen** ist literal, mit Umlauf, „Aa“ für genaue Schreibung und „W“ für ganze Wörter; Treffer werden
  gelb hinterlegt, der gewählte türkis; im senkrechten Rollbalken markiert ein oranger Strich jede Zeile mit Treffer,
  ein roter den Anfang eines Texts, der bis zum Dateiende offen bleibt (wie in VS Code). **Ersetzen** wirkt einmal,
  **Alle** schreibt den ganzen Text in einem Befehl; beides lässt sich zurücknehmen.
- **Code-Hilfe** (Fennel, wie in Godot): Ruht der Zeiger kurz auf einem Namen, zeigt ein Hinweisfenster den Aufruf
  (`(spawn model-path)`), die Herkunft (`things · scripts/engine_entities.fnl:132`, bei eigenen Namen „diese Datei,
  Zeile 12“) und die Beschreibung; **Strg+K** zeigt es sofort für den Namen an der Marke. Beim Tippen erscheint ab
  zwei Zeichen (hinter einem Punkt sofort) eine **Vorschlagsliste** mit Namen der Datei, der Standardschichten,
  Feldern nach `engine.` oder `self.`, Sonderformen und Makros; Pfeile wählen, **Tab** oder **Enter** übernehmen (bis
  zur Marke), **Escape** schließt, **Strg+Leertaste** öffnet sie jederzeit. **Strg+Z** nach der Übernahme stellt das
  Getippte wieder her. **F12** oder **Strg+Klick** springt zur Definition: in derselben Datei an die Zeile, bei einem
  Namen einer Schicht in deren Quelle (neuer Reiter). In Kommentaren und Texten bleibt alles still. Ohne
  Fennel-Laufzeit (`--release`) und in Dateien über 60 KB zeigt der Hinweis eine Schicht nur, wenn die Datei den Namen
  nirgends selbst bindet.
- **Speichern, Konflikt und fremde Änderungen** laufen über dieselbe Sitzung wie alle Dokumente. Ändert ein anderes
  Werkzeug die Datei, erscheint der Konflikt beim Speichern, nie ein stilles Überschreiben.
- **Größenwechsel** setzt die Teile des Editors neu; Marke, Auswahl und Suchzustand bleiben. Unter 560 Breite
  versteckt der Editor die Ersetzen-Werkzeuge und den Status und kürzt das Suchfeld.
- **Strg+W** schließt das Dokument; eine offene Tippfolge wird vorher beendet.

### In Dateien suchen

**Bearbeiten → In Dateien suchen …** (Strg+Umschalt+F, auch in der Befehlspalette) sucht in allen Texten des Projekts:
Skripte, Szenen, Materialien, Abläufe (`.clips`), Graphen, die Projektdatei und Notizen, also alles, was
der Editor als Dokument öffnet. Bilder, Modelle, Klänge, Videos, Binärdateien und der Ordner `build/` bleiben fort;
offene Dokumente zählen mit ihrem ungespeicherten Stand. Wie in Godot erscheint dafür im unteren Bereich der Reiter
**Suche** (erst beim ersten Aufruf); der Fokus steht gleich im Suchfeld, gewählter Text einer Zeile im Skripteditor
steht schon darin.

- **Tippen** sucht nach einer kurzen Pause, **Eingabe** sofort; ein zweites Strg+Umschalt+F markiert den Suchtext,
  Tippen ersetzt ihn. **Aa** beachtet Groß- und Kleinschreibung, **W** findet nur ganze Wörter (wie Strg+F im
  Skripteditor). Das Feld rechts nimmt **Endungen** („fnl scene“, auch „*.fnl, .scene“ und mehrteilig „tar.gz“);
  leer heißt alle Textdateien, ein ungültiges Wort (etwa mit Schrägstrich) sucht nichts und steht im Status.
- **Grenzen von Aa und W:** Ohne Aa sind nur die Buchstaben A bis Z und Ä, Ö, Ü in Groß und klein gleich (ß, é und
  andere nicht). Ein Wort für W besteht aus Buchstaben, Ziffern, `_` und Zeichen außerhalb von ASCII; Bindestrich,
  Leerzeichen, Satzzeichen, Anführungszeichen („“ » «), Auslassungspunkte, Gedankenstriche und das geschützte
  Leerzeichen trennen. Kein regulärer Ausdruck, keine Suche über mehrere Zeilen.
- Die **Treffer** stehen je Datei mit ihrer Zahl, darunter „Zeile: Text“ mit dem Treffer farbig hinterlegt; rechts der
  Reiter steht, wie viele Treffer in wie vielen Dateien. Ab 1.000 Treffern zeigt die Liste die ersten 1.000 und sagt
  „Mindestens 1000 Treffer“; dann die Suche genauer fassen. Dateien über 4 MiB werden übersprungen, ohne gelesen zu
  werden. Im ablenkungsfreien Modus beendet der Befehl den Modus und zeigt den unteren Bereich.
- Ein **Klick** auf einen Treffer öffnet die Datei und wählt genau den Treffer im Skripteditor; ein Treffer in einer
  Szene öffnet die Szene und wählt die Entity, in deren Block die Zeile steht. Pfeiltasten und die rechte Taste wählen
  in der Liste, ohne zu öffnen; **Eingabe** und Doppelklick öffnen. Ein Klick auf eine Datei wählt nur, Eingabe oder
  Doppelklick klappen sie auf und zu. Hat sich die Datei seit der Suche geändert und steht der Treffer nicht mehr dort,
  springt die Marke nur an den Anfang der Zeile, und die Statuszeile sagt „Treffer veraltet, neu suchen“.
- Große Projekte: Die Suche läuft über mehrere Bilder verteilt, der Editor bleibt bedienbar.
- **Ersetzen** über alle Dateien gibt es nicht: Szenen und Materialien sind Dokumente mit Feldern, kein freier Text,
  und ein Ersetzen am Rückgängig vorbei wollen wir nicht. Ersetzen in einer Datei: Strg+H im Skripteditor.

Die **Fokusansicht** steht als schmale **Gliederung** am rechten Rand des Skripteditors (**Ansicht → Gliederung**,
Strg+Umschalt+I) und zeigt zu einer Komponente die `component`-Erklärung, ihre Methoden (auch
aus anderen Dateien) und oberste `fn`-Formen, die nur sie benutzt; kommt ein Name auch woanders vor, erscheint er als
Verweis mit Datei und Zeile. Geöffnet wird sie über das Quelltextsymbol im Inspektorkopf oder das
Komponentenmenü im Szenenbaum. Ein Klick auf eine Zeile öffnet die Datei über die Sitzung und wählt genau den
Bytebereich der Form im Skripteditor; die Statuszeile nennt „Sprung: datei:zeile“. Solange der Text eine offene
Klammer oder ein offenes Anführungszeichen hat (beim Tippen), bleibt die letzte vollständige Gliederung gedämpft
stehen („unvollständig“ unter dem Titel), bis der Text wieder vollständig ist. Der Knopf **+** hängt eine neue
Methode hinter die letzte Methode dieses Typs. Die Ansicht **schreibt nie selbst**; geschrieben wird nur im
Skripteditor. Quellen außerhalb des Projekts (etwa eine Engine-Komponente) findet die Suche über Projekt →
Engine.

## Spielen

**Spielen → Projekt spielen** (Strg+Eingabe) startet das geöffnete Projekt in einem **eigenen Prozess mit eigenem
Fenster** (`--game <projekt>`); **Diese Szene spielen** startet es mit der Szene, die der Bereich „Szene“ zeigt
(`--start-scene <szene>`, wirkt bei Spielen, die ihre Szene über `start-scene` aufstellen). Vorher speichert der
Editor jedes schmutzige Dokument einzeln; bei einer fremden Änderung erscheint der Konfliktdialog, und der Start
wartet auf die Entscheidung. „Abbrechen“ bricht den Start ab.

- **Stoppen** (Strg+Umschalt+Eingabe) bittet um ein geordnetes Ende (SIGTERM); der Editor fragt den Zustand in jedem
  Schritt ab, meldet „Spiel beendet mit n“ und gibt das Kind frei. Ein Spiel, das SIGTERM ignoriert, bliebe stehen.
- **Neu starten** (↻, Strg+Alt+R, Menü Spielen, Palette) steht, solange ein Spiel läuft, in der Spielgruppe neben den
  Startknöpfen: Es stoppt das Spiel, wartet auf sein Ende und startet es gleich wieder, mit derselben Szene;
  schmutzige Dokumente werden dabei wieder gespeichert. Endet das Spiel binnen fünf Sekunden nicht, wird es hart
  beendet. Ein Druck auf „Stoppen“ in der Wartezeit nimmt den Neustart zurück. Godot macht aus dem Spielen-Knopf
  selbst ein ↻, Unity und Unreal haben nur Stopp und Spielen; hier bleibt der Startknopf des laufenden Spiels (Projekt
  oder Szene) mit der Akzentfläche an seinem Ort, und ↻ wiederholt genau diesen Start.
- **Statuszeile und Konsole** zeigen „spielt“, „beendet mit n“ (ohne Spiel bleibt der Abschnitt leer) und die
  Meldungen des Starts; stirbt das Spiel durch ein Signal, steht dort „abgestürzt (Signal 9, SIGKILL)“ statt „beendet
  mit -9“ (nach „Stoppen“ „beendet durch Signal 15, SIGTERM“, wenn das Spiel das Signal nicht selbst abfängt);
  „beendet, Code unbekannt“, wenn SIGCHLD im Editor ignoriert ist (etwa von einem Skript; ein beim Start geerbtes
  Ignorieren hebt die Engine auf): Dann sammelt das System das Spiel ein, bevor der Editor seinen Code lesen kann;
  Ende, Knöpfe und Ausgabe sind wie sonst. Die Ausgabe des Spiels (`print`, Warnungen, Skriptfehler) steht ebenfalls
  in der Konsole, Fehler mit Verweis auf Datei und Zeile (Abschnitt „Konsole und Statuszeile“).
- **Der Editorstand bleibt unverändert:** Dokumente, Auswahl, Kamera, Teilerlagen und Fenster waren nie im
  Spielzustand. Das Spiel schreibt nur Spielstände unter `build/saves/<projekt>/` und Abzüge unter `build/`.
- **Nur Entwicklungsmodus:** `process-start` ist mit `--release` gesperrt. Dort lässt sich daher kein Programm
  nachladen; „Spielen“ meldet die Ursache. Es gibt höchstens ein Kind je Prozess und keinen Shell-Aufruf.

### Pause und Einzelschritt

Solange ein Spiel läuft, trägt die Spielgruppe der Kopfleiste vor „Stoppen“
zusätzlich **Pause** und **Einzelschritt**, wie Godot (Pause) und Unity (Play, Pause, Step; bei Unreal Pause und Frame
Skip). „Projekt spielen“ bleibt dabei an seinem Ort; endet das Spiel, fallen beide Knöpfe wieder fort.

- **Pause** (Strg+Alt+P, auch im Menü Spielen und in der Palette) hält die Spiellogik des Spiels an: keine Schritte,
  kein Skript, kein Ton; das Bild steht. Der Knopf ist ein Umschalter und bleibt gedrückt, die Statuszeile zeigt
  „angehalten“. Ein zweiter Druck lässt das Spiel weiterlaufen.
- **Einzelschritt** (Strg+Alt+N) geht im angehaltenen Spiel genau einen Schritt der Spiellogik (1/60 s) weiter und
  hält dann wieder. Ohne Pause ist er gesperrt.
- Beides wirkt über den Befehlskanal des Spiels (`--listen`, Kurzformen `pause` und `step 1`); der Editor startet
  jedes Spiel deshalb mit einem Kanal und nennt ihn in der Konsole. Direkt nach dem Start wartet ein Druck, bis das
  Spiel lauscht (höchstens 20 s). Ein Projekt ohne Skript lauscht nicht; dann bleiben beide gesperrt.
- Die Tasten der Engine (F8 Pause, F9 Einzelschritt) im Fenster des Spiels wirken im Spiel selbst; der Knopf im
  Editor folgt binnen einer Sekunde.
- Stopp beendet auch ein angehaltenes Spiel; danach ist nichts mehr angehalten.

### Laufende Welt im Szenenbaum

Solange ein Spiel läuft, trägt der Kopf des Szenenbaums den Umschalter
**Szene | Laufend**, wie „Lokal | Remote“ im Szenen-Dock von Godot (Unity: Hierarchy im Play Mode, Unreal: Outliner im
PIE). „Szene“ ist der gewohnte Baum der Szenendatei; ein Klick auf **Laufend** zeigt stattdessen die Entities des
laufenden Spiels:

- Je Entity eine Zeile mit Namen (aus der Szene oder vom Skript vergeben, sonst „Entity <Kennung>“) und Komponenten
  (Modell, Körper, Licht, Spielkomponenten); was angehängt ist, steht unter seinem Eltern. Was das Spiel erzeugt,
  erscheint, was es entfernt, verschwindet; der Baum folgt einmal je Sekunde. Darüber filtert ein Feld nach Name oder
  Komponente, darunter stehen die Zahl der Einträge und der Schritt des Spiels. Knoten der Szene ohne Entity (ein
  Licht oder eine Marke ohne Modell) stehen wie im Baum der Szenendatei darin, ein Licht, das das Skript an eine Entity
  hängt, ebenso. Damit der Editor auch bei vielen Entities ruhig bleibt, schickt das Spiel nach einer Änderung nur die
  geänderten Zeilen, und der Baum setzt sie ein, statt sich neu aufzubauen.
- Ein Klick auf eine Zeile zeigt ihre Werte zur Laufzeit im Inspektor: Lage, Drehung, Größe, Modell, Körper
  (Art, Zustand, Geschwindigkeit), Licht, Bewegungsablauf und die Felder der Spielkomponenten. **Nur lesen**: Werte
  ändert man in der Szene (Ansicht „Szene“). Die Wahl bleibt, solange es
  die Entity gibt.
- Solange „Laufend“ gilt, wirken Befehle der Szene und von Bearbeiten (Entf, Strg+D, Kopieren, Einfügen, Strg+Z der
  Szene) nicht: Sie träfen die verborgene Szene. Ein Klick in die 3D-Ansicht wählt in der Szene und schaltet zurück
  nach „Szene“.
- In der Pause stehen Baum und Werte; ein Einzelschritt zeigt sich mit der nächsten Aktualisierung. Antwortet das
  Spiel nicht oder mit einem Fehler, bleibt der letzte Stand stehen, und die Zeile unter dem Baum nennt den Grund.
- Endet das Spiel, verschwindet der Umschalter, und der Bereich zeigt wieder die Szene.
- Ein Projekt ohne Skript lauscht nicht; dann gibt es den Umschalter nicht.

## Exportieren

**Datei → Exportieren …** packt das offene Projekt wie Godots „Projekt → Exportieren“ in einen Ordner, der ohne
Engine-Checkout startet (`start.sh`; Inhalt und Start: [Projekte ausliefern](projekte-ausliefern.md)). Sind Dokumente
ungespeichert, fragt der Befehl zuerst (der Export packt den gespeicherten Stand). Das Fenster fragt nur den Ordner:
leer gilt `dist/<Name>` im Projekt, ein relativer Pfad zählt ab dem Projekt; darunter steht das aufgelöste Ziel.
„Exportieren“ (oder Eingabe im Feld) startet den Packer `tools/package.sh` der Engine als eigenen Prozess. Im Checkout
baut er das Programm im Profil `dist` (läuft auf anderen Linux-Rechnern mit x86-64-v2) und braucht deshalb beim ersten
Mal Minuten; in einer installierten Engine nimmt er das laufende Programm. Das Fenster zeigt die sechs Schritte mit
Dauer, jede Zeile des Packers steht mit „Export:“ in der Konsole. „Im Hintergrund“ schließt nur das Fenster (die
Statuszeile nennt den Schritt, der Befehl zeigt den Fortschritt wieder), „Abbrechen“ beendet den Packer, und das
vorige Paket bleibt unverändert; ebenso nach 30 Minuten. Scheitert der Export, nennt das Fenster Schritt, Meldung und
einen Hinweis (etwa „Der Ordner enthält anderes“); nach einem Erfolg steht ein geänderter Ordner als `export-path` in
`project.game` (Strg+Z nimmt ihn zurück). Beenden während eines Exports fragt zuerst. Den Befehl gibt es nur im
Entwicklungsmodus und wenn die Engine den Packer hat, nicht mit `--release` und nicht in einem Paket.

## Konsole und Statuszeile

Die **Konsole** im unteren Bereich (Reiter Konsole) sammelt Meldungen von Rahmen, Dokumenten, Projekt, Ansicht und
Spiel: geöffnet, gespeichert, Rückgängig, Konflikt, Öffnen des Projekts, Start und Ende des Spiels, Ablehnungen von
Befehlen. Sie hat ein Filterfeld (jeder Begriff muss vorkommen, Groß- und Kleinschreibung gleich), **Pause** (hält
neue Zeilen aus dem Bild) und **Folgen** (die zuletzt geschriebene Zeile bleibt unten; ein Rad nach oben schaltet es
ab). Lange Zeilen brechen um, statt über den Rand zu laufen; die Spaltenzahl kommt aus der Breite der Monoschrift.
Eine schmale Bildlaufleiste rechts erscheint, sobald die Ausgabe höher ist als der Bereich. Konsole und Skripteditor
zeichnen in **Adwaita Mono** in der Größe des übrigen Textes.

Neben dem Filter stehen drei **Umschalter mit Zähler**: Fehler (×, rot), Warnungen (Dreieck, gelb) und Meldungen
(Blatt), wie in Godot und Unity. Ein Klick blendet die Zeilen dieser Art aus, ein zweiter wieder ein; gelöscht wird
nichts, und Filter und Umschalter gelten zusammen. Der Editor merkt sich, welche Arten aus sind. Fehler sind
Skriptfehler des Spiels („Spiel: …“), fehlgeschlagene Antworten des Spiels und Fehler der Fenneleingabe;
Warnungen sind Zeilen, die mit „Warnung“ beginnen; alles andere zählt als Meldung. Jede Zeile beginnt mit dem Zeichen
ihrer Art: **✕** Fehler, **⚠** Warnung, Meldungen ohne Zeichen (eingerückt wie die anderen). Der **Papierkorb** leert
die Konsole und setzt die Zähler auf null.

**Ausgabe des Spiels.** Spielt das Projekt im eigenen Fenster („Projekt spielen“, „Diese Szene spielen“), steht alles,
was es schreibt, in der Konsole statt im Terminal: `print` als Meldung, Zeilen „Warnung …“ als Warnung, Skriptfehler
rot mit dem Weg darunter (eingerückt, zählt nicht extra). Ein Fehler mit Datei und Zeile ist ein **Verweis**: Ein
Klick auf die Zeile öffnet die Datei im Skripteditor und wählt die Zeile, wie in Godot. Schreibt ein Spiel sehr viel
(etwa `print` in jedem Schritt), zeigt die Konsole höchstens 120 Zeilen je Sekunde (die neuesten) und meldet, wie
viele sie ausgelassen hat; Fehler haben eine eigene, höhere Grenze, ihr Weg darunter höchstens 30 Zeilen. Eine lange
Ausgabe (etwa beim Laden) kommt über einige Bilder verteilt ganz an; was über 64 KiB wartet, sagt eine Warnung, wie
viele Zeilen ausgelassen sind. Fehler des Editors selbst stehen nicht in der Konsole.

Kommen Fehler, während die Konsole verdeckt ist (Reiter Projekt vorn oder unterer Bereich zugeklappt), trägt der
Reiter **Konsole** einen roten Punkt, bei nur Warnungen einen gelben. Er verschwindet, sobald die Konsole zu sehen ist.

Unter der Ausgabe liegt die **Fenneleingabe**: Sie wertet Ausdrücke im laufenden Editor aus (derselbe Weg wie die
REPL im Terminal), das Ergebnis steht in der Konsole, ein Fehler rot und ohne Abbruch. Eingabe wertet aus, sobald
alle Klammern geschlossen sind; bei offenen Klammern gilt die Zeile als Fortsetzung. Umschalt+Eingabe fügt eine
Zeile ein, ↑/↓ blättert im Verlauf. Fokus mit **Strg+\`** oder „Ansicht → Fennel-Eingabe“; den Verlauf merkt sich der
Editor unter `build/saves/`. Mit `--release` ist die Zeile schreibgeschützt: keine Eingabe und kein Befehl.

Die **Statuszeile** hat fünf Abschnitte; leere Abschnitte fallen fort und geben ihre Breite an die Meldung:

| Abschnitt | Inhalt |
|---|---|
| Projekt | Name des geöffneten Projekts (leer ohne Projekt) |
| Dokument | aktives Dokument mit `*` bei Schmutz und `(Platte)` bei fremder Änderung; bei einem Skript zusätzlich Zeile und Spalte der Marke |
| Auswahl | gemeinsame Auswahl als Name des Blocks (`Auswahl Boden`) oder Pfad mit Komponente |
| Spiel | „spielt“ oder „beendet mit n“ (leer ohne Spiel) |
| Meldung | die letzte Aktion; zu lange Texte kürzt die Mitte mit „…“, der ganze Text steht als Hinweis beim Überfahren |

## Modell ansehen

Der Reiter eines Modells (Doppelklick auf eine glb, glTF oder OBJ im Projektbrowser, oder „Einstellungen des Modells“ am
Kopf der Komponente Modell) zeigt das Modell auf einer eigenen Bühne mit neutralem Licht und einem Gitter am Boden
(y = 0 des Modells, Schritt nach seiner Größe). Die Kamera bedient sich wie die der Szene ([Ansicht und
Kamera](#ansicht-und-kamera)): mittlere Taste kreist, Umschalt+mittlere verschiebt, das Rad zoomt, rechte Taste halten
fliegt mit WASD und Q/E (Tempo nach der Größe des Modells, das Rad ändert es dabei). **F** und **Pos1** rahmen das
Modell, der Ziffernblock (1, 3, 7, mit Strg die Gegenseite) und ein Klick auf das Achsenkreuz oben rechts stellen die
Ansichten von vorn bis unten. Beim Öffnen rahmt die Kamera das Modell, gleich ob es 5 cm oder 1 km groß ist. Jeder
Reiter merkt seine Sicht für die Sitzung; die Datei `.model` ändert das Ansehen nicht. Ein Klick ins Bild beendet die
Eingabe in einem Feld (Suche, Inspektor). Ist die glb zugleich eine Szene, zeigt der Reiter sie wie die Szene: ohne
Messpunkt-, Flächen- und Auslöserknoten und ohne Fernfassungen; die Statuszeile nennt, was fehlt („5 Knoten nicht
gezeigt (wie in der Szene): Lichtgitter, Fernfassungen (4)“). Griffe, Teilung und Gehen gibt
es hier nicht (Godot: drehbare Vorschau der Importeinstellungen; Unreal: Static-Mesh-Editor).

## Animationen ansehen

Der Reiter eines Modells hat über der Bühne eine Leiste mit den Bereichen **Einstellungen** und **Animationen**; ein
Doppelklick auf eine glb im Projektbrowser öffnet ihn gleich im Bereich Animationen (wie Unity die Animationen eines
Modells in seinen Import-Einstellungen zeigt). Links stehen die Animationen nach Quellen: zuerst die eigenen der glb,
dann die aus jeder Animationsquelle der `.model` (Zeile `clips`). Ein Klick wählt eine Animation; die Figur nimmt ihre
Pose an der Abspielmarke an. Unter der Bühne liegt die Zeitleiste mit einer Spur je bewegtem Knoten und seinen
Schlüsseln, darüber die Transportleiste: Zum Anfang, Bild zurück, Abspielen/Pause (Leertaste), Bild vor, Stopp, Zum
Ende und Schleife; ← und → gehen ein Bild weiter. Der Schalter **Knochen** zeigt das Gerüst als Linien im Bild. Ein
Klick auf den Namen einer Spur wählt ihren Knoten: Rechts stehen seine Lage, Drehung (Grad) und Größe zur Zeit der
Marke, gegen den Elternknoten gerechnet wie in Blender. Schlüssel lassen sich hier nicht verschieben (die Bewegung
kommt aus Blender).

## Animationen nachbessern

Im selben Bereich lässt sich eine Animation nachbessern, ohne die glb anzufassen (wie in Unitys Import-Einstellungen,
nur ohne „Apply“). Die Zeitleiste zeigt dann die Zeit des Originals mit drei Bereichen: **Original** (die ganze
Animation), **Ausschnitt** (an Anfang und Ende ziehen; davor und danach fällt weg) und **Naht** (ihren Anfang nach
links ziehen: die letzten Sekunden blenden auf den Anfang über, die Schleife schließt ohne Sprung). Unter den Spuren
stehen die **Ereignisse** als Punkte: Ziehen verschiebt eins, ein Klick in die Spur legt ein neues an der Stelle an,
ein Doppelklick benennt um, Entf löscht (ein Ereignis aus der glb wird abgeschaltet). Rechts unter den Angaben stehen
dieselben Werte als Felder samt **Tempo**; ein Wert aus der glb ist gedämpft, ein geänderter trägt den Knopf „Auf glb
zurücksetzen“. Der Kopf nennt die Datei, in die geschrieben wird, etwa „mensch.clips · für alle Modelle mit
mensch.glb“: Eine Animation aus einer Bibliothek ändert sich für jede Figur, die diese Bibliothek nutzt. Nach jeder
Änderung baut der Editor das Modell neu, die Figur zeigt sie sofort; Strg+Z und Strg+Y gehen wie überall. Der Schalter
**Original** in der Leiste zeigt die Animation, wie die glb sie mitbringt. Strg+S speichert die `.clips` mit dem
Modell.

Der Abschnitt **Wurzel** nimmt den Weg einer Animation heraus (wie „Bake Into Pose“ aus in Unity): Unter **Weg** „am
Boden (xz)“ oder „mit Höhe (xyz)“ wählen, die Animation läuft dann am Ort, und eine blaue Linie am Boden der Figur zeigt
den Weg samt Punkt an der Marke; **Drehung** nimmt auch die Drehung um die Hochachse heraus. Der **Knoten** steht schon
auf der Wurzel der Bewegung (dem obersten bewegten Knoten), nur bei einem anderen Gerüst wählt man ihn. **Tempo des
Gehens** zeigt, für welches Tempo die Animation gemacht ist (aus dem Weg gerechnet, gedämpft); ein eigener Wert gilt vor
dem gerechneten. Damit die Figur im Spiel dem Weg folgt, bekommt sie `:root-motion true`.

Rechtsklick auf eine Animation in der Liste bietet **Gespiegelt ableiten** (wie „Mirror“ in Unity): Es entsteht „…
gespiegelt“ mit links und rechts getauscht, eingerückt unter ihrer Quelle und gleich gewählt; ein Schritt der
Geschichte. Ihr Inspektor hat den Abschnitt **Spiegeln** (Schalter „Gespiegelt (x)“) und darüber **Namensregeln**:
„eingebaut“ erkennt `.L`/`.R`, `Left`/`Right`, `links`/`rechts` und das Biped (`Bip01 L …`); heißen die Knochen
anders, trägt man dort Paare wie `Li=Re` ein, Zurücksetzen nimmt die eingebauten wieder. Findet ein bewegter seitlicher
Knochen keinen Partner, bleibt die Animation ungespiegelt, und die Statuszeile nennt ihn. Eine schon gespiegelte
Animation lässt sich nicht noch einmal spiegeln: Ihr Spiegelbild ist die Animation, aus der sie entsteht.

Einen Knochen nachbessern (wie eine additive Schicht in Unreal): Klick auf seine Spur, dann im Abschnitt **Versatz**
die **Drehung** (Grad, um die eigenen Achsen des Knochens) und den **Ort** (Meter) eintragen; das gilt über die ganze
Animation. Das „+“ im Kopf des Abschnitts setzt einen **Schlüssel an der Marke**: Er erscheint als violette Raute in
der Spur „<Knochen> · Versatz“ unter der des Knochens, steht die Marke auf ihm, zeigt der Inspektor seine Werte.
Rauten lassen sich ziehen, Entf löscht sie; die Schlüssel der glb bleiben unverändert. Zwischen Schlüsseln wird
gemischt, vor dem ersten und nach dem letzten gehalten.

Wertkurven (wie „Curves“ am Clip in Unity): Der Abschnitt **Kurven** listet die Kurven der Animation (eigene und
geerbte); der Pfeil einer Zeile wählt sie, ebenso ein Klick auf ihre Spur „Kurve · <Name>“ ganz oben in der Zeitleiste.
Das „+“ im Kopf des Abschnitts legt eine neue Kurve mit einem Schlüssel an der Marke an. Oben im Inspektor steht dann
**Kurve: <Name>** mit dem Namen (umbenennen benennt alle Schlüssel um; der Name ist zugleich der Parameter gleichen
Namens im Animationsgraphen) und einem „+“, das einen Schlüssel an der Marke mit dem Wert setzt, den die Kurve dort hat;
steht die Marke auf einem Schlüssel, folgen Zeit und **Wert**. Ein Klick auf eine Raute setzt die Marke auf sie. Rauten
lassen sich ziehen, Entf löscht sie; geerbte Schlüssel einer abgeleiteten Animation stehen blass in einer eigenen Spur,
ein „+“ an einer geerbten Kurve legt einen eigenen Schlüssel an.

**Kurven** in der Leiste des Reiters (wie „Curves“ statt „Dopesheet“ im Animationsfenster von Unity) zeigt statt der
Zeitleiste das Kurvenfenster: links die Kurven (Klick wählt alle Schlüssel einer Kurve, das Rad rollt die Liste),
daneben die Werteachse, oben das Lineal (Klick oder Ziehen setzt die Marke). Rauten ziehen ändert Zeit (auf ganze
Bilder) und Wert zugleich, mit Umschalt nur eins davon, mit Strg ohne Einrasten; Rahmen ziehen wählt mehrere, Umschalt
nimmt dazu, Strg schaltet um; Doppelklick auf eine Kurve legt dort einen Schlüssel an, Entf löscht. Rad zoomt beide
Achsen um den Zeiger (Strg nur die Zeit, Umschalt nur den Wert), mittlere Taste verschiebt, F passt Auswahl oder alles
ein. Wertkurven der Animationen tragen Tangenten wie die Zeitleisten: Auto, Flach, Frei und Gebrochen an den gewählten
Schlüsseln, die Griffe an glatten Abschnitten ziehen. Ohne Tangente bleibt ein Abschnitt linear; „Glatt“ setzt
automatische Tangenten, „Linear“ nimmt sie heraus (dem gewählten Schlüssel und seinem nächsten in der gezeigten Kurve;
trägt der nächste eine geerbte Tangente, meldet der Editor es und ändert nichts), „Stufe“ gibt es für Wertkurven
nicht. Eigene und geerbte Schlüssel einer Kurve stehen als eine Kurve da, wie das Spiel sie rechnet (dieselbe
Vergleichsregel, auch für Zeiten, die nur in einfacher Genauigkeit zusammenfallen); geerbte Rauten sind blass und
lassen sich nicht ziehen, eine Kurve mit nur geerbten Schlüsseln ist ganz zum Ansehen.

## Zeitleisten bearbeiten

Eine Zeitleiste der Szene (`.timeline`) öffnet als Reiter
**Zeitleiste** im unteren Bereich, neben Projekt und Konsole. Dorthin kommt sie auf drei Wegen: ein Doppelklick auf
eine `.timeline` im Projektbrowser, **Fenster → Zeitleiste** (der Befehl klappt den Reiter auch wieder zu) oder das
Kopfwerkzeug **Zeitleiste öffnen** an einer Komponente `timeline` (im Menü „⋮“ ihres Kopfs im Inspektor). Die Zeile
`scene` der Datei nennt die Szene; ist sie nicht offen, öffnet der Editor sie.

Der Reiter zeigt die Spuren der Datei mit ihren Schlüsseln (Name der Spur: Kennung und Ziel, etwa `tor
transform.rotation`) und die Marken. Mit **Vorschau** (Augen-Symbol im Kopf des Reiters, beim Öffnen an) zeigt die
Szene immer den Stand der Marke: Die Transportleiste bewegt sie, Abspielen läuft mit der echten Laufzeit, und der
Umschalter **Kamera folgen** (Kamera-Symbol) setzt die Ansicht auf die Kamera der Zeitleiste — in der Perspektive, im
Isoliermodus nicht. Beim Ausschalten, Schließen, Spielen und Backen stellt der Editor die Szene wieder aus der Datei
her; die Szenendatei ändert die Vorschau nie. Rechts in der Titelzeile steht, was die Vorschau nicht kann (etwa Spuren
auf Spielkomponenten). Ein laufender Zug — ein Zahlenfeld im Inspektor, ein Griff in der Szene, Marke oder Bereich im
Reiter — wird nicht je Schritt von der Vorschau überschrieben: Die Vorschau folgt dem Zug, und die Marke gilt wieder,
sobald man loslässt. Eine Spur entsteht, indem man eine Entity aus dem Szenenbaum auf den Reiter zieht: Ein Menü
bietet ihre animierbaren Ziele an (Lage, Drehung, Streckung, Sichtbarkeit, Licht, Kamera und Felder ihrer
Spielkomponenten). Eine Wahl schreibt die Spur in die Datei; eine vorhandene Spur wird nicht doppelt angelegt. Die
rechte Maustaste auf einem Spurnamen löscht die Spur samt Schlüsseln. Alles ist ein Schritt der Geschichte: Strg+Z und
Strg+Y wirken, ohne den Reiter zu wechseln. Strg+S im Zeitleistenreiter speichert die Zeitleiste. In der zugehörigen
Szene speichert es die Szene und ihre Zeitleiste gemeinsam. Der Reiter hält die Datei versteckt offen; schließen lässt
sie sich über das × im Kopf des Reiters (das Dokument bleibt offen) oder mit den übrigen Dokumenten beim Beenden.

**Kurven.** Der Schalter **Kurven** im Kopf ersetzt die Spurenfläche durch ein Kurvenfenster. Transport und Marke
bleiben sichtbar. Einen Schlüssel zieht man in Zeit und Wert. Die Leiste stellt die Interpolation auf **Glatt**,
**Linear** oder **Stufe** und die Tangenten auf **Auto**, **Flach**, **Frei** oder **Gebrochen**. In schmalen Fenstern
stehen die Interpolation, fehlende Tangentenarten und **Einpassen** im Menü „⋮“. Streifen lassen sich in der Textdatei
bearbeiten.

**Aufnahme.** Jedes animierbare Feld im Inspektor trägt rechts eine **Raute**: Ein Klick schreibt den gezeigten Wert
(Datei, Erbe, Vorgabe oder – bei laufender Vorschau – den Wert der Marke) als Schlüssel an der Marke (gibt es die Spur
noch nicht, legt er sie an) — ein Schritt der Geschichte. Der Schalter **Aufnahme** in der Transportleiste (Symbol mit
dem Punkt, Vorgabe aus) schreibt bei jeder Änderung im Inspektor und bei jedem Zug am Transform-Griff statt der Szene
einen Schlüssel; die Ansicht trägt dann einen roten Rand, und der ganze Zug ist ein Schritt. Escape oder die rechte
Taste nimmt einen laufenden Aufnahmezug samt seiner Schlüssel zurück; der Rücksetzpfeil eines Felds schreibt bei
Aufnahme nichts (einen Schlüssel setzt die Raute), und Kinder mit `parent` sind keine Aufnahmeziele (die Zeitleiste
führt Weltlagen). Die Szenendatei bleibt frei von animierten Werten. Solange die Vorschau an und die Aufnahme aus ist,
sind Felder mit Spur schreibgeschützt und zeigen getönt den Wert der Marke; Felder ohne Spur schreiben wie bisher. Die
Aufnahme geht beim Schließen des Reiters, beim Spielen, beim Szenenwechsel und nach F5 von selbst aus.

## Animationsgraphen bearbeiten

Eine `.animgraph` öffnet als
eigener Reiter, wie der Animator in Unity oder der AnimationTree in Godot. Oben steht die Pfadleiste (`main ›
Bewegung`): Ein Doppelklick auf einen Knoten **Zustandsmaschine** oder einen Zustand mit Teilgraph steigt hinein, ein
Glied der Leiste wieder hinaus. Im Mischbaum sind die Kabel Posen; ein Zahleneingang zeigt seine Zahl (ziehen ändert
sie) oder das Wort des Parameters, an den er gebunden ist, und ein Klick darauf wählt einen anderen Parameter oder
„Zahl“. In einer Zustandsmaschine steht **Jeder Zustand** links; ein Zug vom Griff eines Zustands auf einen anderen
legt einen Übergang an (am Ende der Animation, mit dem kleinsten Vorrang). Links davon steht abgesetzt der
**Eintritt**, der auf den Ausgangszustand (den ersten der Datei) zeigt. Übergänge aus „Jeder Zustand“ haben keine
Linie: Ein Abzeichen `*` links am Zielzustand steht für sie (`* 2` bei mehreren); fährt man über das Abzeichen oder
über „Jeder Zustand“ oder wählt den Zustand, erscheinen die Linien, ein Klick auf das Abzeichen wählt die Übergänge.
Pfeile sind Kurven ohne Text, wie in Unity; liegt ein Zustand im Weg, führen sie um ihn herum. Beim Überfahren zeigt
ein Hinweis die Bedingung. Eine Ebene öffnet bei 100 %; passt sie nicht ins Bild, rollt man oder passt mit dem Knopf
der Leiste ein. Der Titel eines gewählten Knotens steht in der Auswahlfarbe, der laufende Zustand trägt einen Rahmen.

Rechts zeigt der Inspektor oben das Gewählte: Knoten, Zustand, die Übergänge eines Pfeils (Vorrang mit den Pfeilen im
Kopf) oder einen Parameter (Name, Art, Vorgabe, bei einer Auswahl die Wörter; umbenennen ändert jeden Verweis, „⋮“
entfernt ihn). Eine Bedingung wird beim Schreiben geprüft und mit Grund abgelehnt, wenn sie falsch ist. Darunter steht
immer der Abschnitt **Parameter** wie im Inspektor des AnimationTree von Godot: je Parameter der Name (ein Klick wählt
ihn) und sein Wert für die Vorschau (Zahl, Kästchen, Auswahl oder „Auslösen“); diese Werte stehen nicht in der Datei.
„+“ legt einen Parameter an. **Hinzufügen** (auch Umschalt+A oder Rechtsklick ins Leere) legt Knoten oder Zustände an.
Rechts unten in der Fläche folgt die Vorschau den Parametern des Graphen. Ein Modellpfad (`layout preview=…`) zeigt
die Figur auf der Bühne. Ohne Angabe erscheint die Testfigur. Der Pfeil im Kopf des Eckfensters klappt es ein. Der
laufende Zustand ist hervorgehoben, der Anteil jedes Knotens steht als Balken im Titel. Jede Änderung ist eine Zeile
der Datei und lässt sich mit Strg+Z zurücknehmen; Unverändertes speichert der Editor Byte für Byte.

**Raster** (Material- und Animationsgraph): Der Magnet in der Leiste der Fläche schaltet ein Raster ein; Knoten rasten
beim Ziehen auf seine Punkte (16 Einheiten), und der Knopf daneben, **Am Raster ausrichten**, setzt alle Knoten darauf
(ein Schritt der Geschichte). Der Editor merkt sich den Schalter für alle Knotenflächen.

## Kürzel

Die Kürzel des Editors liegen meist auf Strg-Kombinationen; die Tasten der 3D-Ansicht (Q/W/E/R, T, Y, I, F, V und
der Ziffernblock) wirken nur im Bild. Die Funktionstasten der Engine (Konsole F1, freie Kamera F2, Zeit F7 bis F11,
Merktaste) gehen im Editor mit **Strg+Umschalt** (Strg+Umschalt+F1 …); F2 allein benennt im Szenenbaum um, F5 lädt
den Editor neu.
Solange ein Textfeld oder der Skripteditor den Fokus hat, löst Tippen keine Editoraktion aus (`actions.respect-ui`).
Die Tabelle nennt die Vorgaben; jedes Kürzel lässt sich unter [Kürzel belegen](#kürzel-belegen) ändern.

| Kürzel | Befehl |
|---|---|
| Strg+Umschalt+P | Befehlspalette … |
| Strg+O, Strg+P | Datei öffnen (Suchliste der Projektdateien) |
| Strg+J | Konsole ein/aus (Reiter unten; öffnet oder schließt den Bereich) |
| Strg+\` | Fenneleingabe der Konsole (nur Entwicklungsmodus) |
| Strg+Umschalt+J | Unterer Bereich ein/aus (Menü Fenster) |
| Strg+N | Neue Szene … (wie Godot, Unity und Unreal) |
| Strg+Umschalt+L | Szene (linker Bereich) ein/aus |
| Strg+Umschalt+V | Ansicht ein/aus |
| Strg+I | Inspektor ein/aus |
| Strg+Umschalt+I | Gliederung ein/aus |
| Strg+Umschalt+M | Ablenkungsfreier Modus ein/aus |
| Strg+Umschalt+U | Statuszeile ein/aus |
| Strg+0 | Aufteilung zurücksetzen |
| Strg+Q | Beenden |
| Strg+R | Aktualisieren |
| Strg+G | In Knotengruppe umwandeln (Materialreiter) |
| Strg+S | Speichern |
| Strg+Umschalt+S | Speichern unter … |
| Strg+W | Schließen |
| Strg+Z / Strg+Y (auch Strg+Umschalt+Z) | Rückgängig / Wiederholen |
| Strg+, | Einstellungen … |
| Strg+F | Suchen im Bereich: im Skripteditor die Suche, in der Szene der Filter des Inspektors |
| Strg+Umschalt+F | In Dateien suchen (Reiter „Suche“ im unteren Bereich) |
| Strg+L | Gehe zu Zeile … (Skripteditor) |
| Strg+/ (QWERTZ: Strg+-, auch Strg+Num /) | Zeilen kommentieren (Fennel, Lua) |
| Strg+Eingabe | Projekt spielen |
| Strg+Alt+Eingabe | Diese Szene spielen |
| Strg+Umschalt+Eingabe | Stoppen |
| Strg+Alt+R | Neu starten |
| Strg+Alt+P / Strg+Alt+N | Pause / Einzelschritt des laufenden Spiels |
| Strg+Umschalt+N | Neue Entity (wie Unitys „Create Empty“) |
| Strg+D | Duplizieren |
| Entf | Löschen |
| Strg+X / Strg+C / Strg+V | Ausschneiden / Kopieren / Einfügen (Entities als Szenentext; Einfügen als Kind der Auswahl) |
| F2 | Umbenennen (Szenenbaum, Projektbrowser) |
| Alt+↑ / Alt+↓ | Nach oben / unten schieben (Szenenbaum mit Fokus) |
| Q / W / E / R | Auswählen / Verschieben / Drehen / Skalieren (nur im Kreisen) |
| T / Y | Raum Welt/lokal / Einrasten |
| I | Isoliert bearbeiten (Escape: Zug, Auswahl, dann eine Ebene hinaus) |
| F / Pos1 | Auswahl / alles einpassen |
| Ziffernblock 1, 3, 7 (mit Strg die Gegenseite) | Ansicht Vorne, Rechts, Oben (Hinten, Links, Unten) |
| Strg+Umschalt+R | Raster |
| Umschalt+F / Strg+Umschalt+G | Fliegen / Gehen (derselbe Modus schaltet zurück) |

Die **Befehlspalette** (Strg+Umschalt+P) zeigt alle Befehle in Gruppen wie die Menüs (Datei, Bearbeiten, Szene …,
danach Befehle, die nur in der Palette stehen), mit Symbol und Kürzel rechts; oben stehen unter **Zuletzt benutzt**
die fünf zuletzt aus der Palette ausgeführten Befehle (für die Sitzung). Tippen filtert (jedes Wort als Teiltext,
„neu sz“ findet „Neue Szene“), Gruppen ohne Treffer verschwinden; Eingabe löst den gewählten Treffer aus, Escape
schließt und gibt den Fokus zurück. Gesperrte Befehle erscheinen und werden übersprungen. Die Kopfleiste trägt mittig
Projekt spielen, Diese Szene spielen und Stoppen (beim Spielen dazu Neu starten, Pause und Einzelschritt); Fliegen,
Gehen und Einpassen sitzen in der Leiste der 3D-Ansicht. Die Hinweise nennen die Kürzel.

### Kürzel belegen

Wie in Godot (Editoreinstellungen → Kürzel), Unitys Shortcuts Manager und Unreals Keyboard Shortcuts lassen sich die
Kürzel im Editor selbst ändern: **Bearbeiten → Einstellungen …** (Strg+,), Reiter **Kürzel**. Die Seite listet jeden
Befehl in den Gruppen der Befehlspalette mit seiner Taste; das Suchfeld oben findet Befehle nach Name oder Taste
(„Strg+S“).

- **Belegen:** Klick auf die Taste, dann die neue Kombination drücken (der Knopf zeigt „Taste drücken …“). Die neue
  Taste ersetzt die alte und gilt sofort in Menüs, Befehlspalette, Hinweisen der Leisten und als Kürzel. Escape oder
  ein zweiter Klick bricht ab.
- **Entfernen** (Mülleimer) nimmt das Kürzel, **Zurücksetzen** (Pfeil) stellt die Vorgabe wieder her; er steht nur an
  Befehlen, deren Taste von der Vorgabe abweicht (wie in Godot). **Alle zurücksetzen** unten gilt für alle Befehle.
- **Kürzel in Menüs zeigen** (Haken oben auf der Seite) blendet die Kürzel in Menüs und Palette aus und ein; die
  Belegung bleibt.
- **Konflikte:** Hat ein zweiter Befehl dieselbe Taste, tragen beide Zeilen ein Warnzeichen; der Hinweis nennt den
  anderen Befehl, die Fußzeile die Zahl. Der Editor ändert nichts von selbst: Man belegt einen der beiden neu.
- **Nicht belegbar** sind Tasten der Engine: F3 bis F6 (Zeiten, Ansichten, Neuladen) und Strg+Umschalt mit F1, F2,
  F7 bis F11. Die Seite sagt das und wartet auf eine andere Taste. Andere F-Tasten gehen.
- Die **Einzeltasten der 3D-Ansicht** (Q, W, E, R, T, Y, I, F, V, Pos1, Ziffernblock) stehen fest in der Liste; sie
  gelten nur dort und nur ohne Umschalter.
- Gespeichert wird nur, was von der Vorgabe abweicht, als Zeile `shortcut.<befehl> = …` in `editor.settings` (siehe
  [Einstellungen](#einstellungen)); ohne Änderung bleibt die Datei unverändert.

## Einstellungen

Der Editor schreibt seinen Zustand unter `build/saves/engine/editor/`, nie ins Projekt:

| Datei | Inhalt |
|---|---|
| `editor.settings` | Teilerlagen (`split.main`, `split.bottom`, `split.right`, `split.side` als Größe ihrer ersten Fläche bzw. als Höhe des unteren Bereichs, `split.project` als Breite des Ordnerbaums), Fensterlagen (`window.palette` und gelöste Reiter `window.tab-…` als `x,y,Breite,Höhe`; Zeilen entfallener Fenster fallen beim nächsten Schreiben fort), Sichtbarkeit der Bereiche (`area.<name> = 1`/`0`), der Reiter des unteren Bereichs (`bottom.tab`), gelöste Reiter (`detached.*`) und die Editor-Einstellungen (`editor.theme`, `editor.tone`, `editor.corners`, `editor.accent`, `editor.font`, `editor.symbol`, `editor.darken`, `editor.camera`, `editor.show-shortcuts`, `editor.language`, `editor.snap-*`, `editor.node-grid`) und, nur wenn gewählt, die Farben der Artsymbole (`symbol-color.<art> = rrggbb`) und geänderte Kürzel (`shortcut.<befehl> = ctrl+shift+s`, leer: keins; [Kürzel belegen](#kürzel-belegen)) |
| `recent.projects` | zuletzt geöffnete Projekte, das jüngste zuerst, höchstens acht |
| `recent.files` | zuletzt geöffnete Dateien je Projekt (Datei → Zuletzt geöffnet ▸) |
| `repl.history` | Verlauf der Fennel-Eingabe der Konsole (höchstens 200 Zeilen) |

Fehlt eine Datei oder eine Zeile, gelten die Vorgaben; verdorbene Zeilen werden übergangen, Zahlen geklemmt, nie
gemeldet. Geschrieben wird nur bei geändertem Text: nach jedem Ziehschritt eines Teilers, beim Loslassen, bei
Tastenlage, bei „Aufteilung zurücksetzen“ und wenn ein Fenster (gelöster Reiter, Palette) bewegt oder in der Größe
geändert wurde. **Löschen setzt die Vorgaben**; der nächste Start baut die feste Aufteilung aus
`assets/editor/editor.ui`.

**Einstellungsfenster:** „Bearbeiten → Einstellungen …“ (Strg+,) öffnet ein Fenster mit einem Suchfeld über drei
Reitern (Projekt, Editor, [Kürzel](#kürzel-belegen)). Das Suchfeld hat den Fokus; Tippen blendet in allen Reitern alle
Einstellungen aus, deren Name, Beschreibung, Schlüssel oder Abschnitt den Text nicht enthält, und die Reiter nennen
die Zahl der Treffer. Escape leert erst die Suche und schließt dann das Fenster (in einem bearbeiteten Feld nimmt das
erste Escape die Eingabe zurück). **Projekt** zeigt die Angaben der Projektdatei in den Abschnitten Anwendung (Titel,
Startskript, Startszene, Szenenverzeichnisse, Umwandler), Fenster (Breite, Höhe, hohe Dichte, Fensterrahmen), Bildrate
(höchstens Bilder, Bilder im Hintergrund) und Bild (diffuse Beleuchtung, Kantenglättung, Mehrfachabtastung, Schärfung)
als Formular. Text bleibt die Quelle: Jede Änderung ist ein Befehl auf der geöffneten Projektdatei, lässt alle übrigen
Zeilen Byte für Byte stehen, ist rückgängig zu machen und beim Speichern dem üblichen Konflikt unterworfen. Das
Fenster wechselt dabei den Reiter nicht: Die Mitte bleibt, wo sie war; der Reiter der Projektdatei entsteht erst mit
dem Knopf **Quelltext** unten im Reiter Projekt (im Reiter Editor steht dort „Änderungen wirken sofort.“). Strg+S im
Fenster schreibt die Projektdatei, und die Fußzeile zeigt „Ungespeicherte Änderungen – Strg+S speichert“ (mit dem
jeweils belegten Kürzel) bzw. „Gespeichert“. Leere Felder zeigen die wirksame Vorgabe gedämpft („Vorgabe 1280“; bei
Höchstens Bilder und Bilder im Hintergrund heißt 0 „Vorgabe: aus“), ein geleertes Feld nimmt seine Zeile aus der
Datei. **Editor** stellt in den Abschnitten Allgemein, Darstellung und 3D-Ansicht Sprache, Thema (hell/dunkel),
Grauton (warm/neutral), Ecken (fein/rund), Akzent (Vorgabe, Bernstein, Schiefer, Petrol, Graphit), Schriftgröße (9 bis
14 dp), Symbolgröße (12 bis 20 dp), Schriftdunkelung (Dosis 0 bis 1), Kamera-Empfindlichkeit und die Kürzelanzeige
ein, im Abschnitt Symbolfarben je Art eine Farbe mit dem Farbwähler (ohne Wahl „einfarbig“) und die Knöpfe „Vorschlag“
und „Zurücksetzen“; Thema, Grauton, Ecken, Akzent, Symbolfarben, Kamera und Kürzel wirken sofort, Sprache, Schrift,
Symbol und Schriftdunkelung bauen die Oberfläche neu (das Fenster bleibt offen). Die Werte stehen in
`editor.settings`; Löschen setzt die Vorgaben.

Eine Bildschirmskalierung setzt bereits gebaute Rechtecke nicht neu; der Rahmen liest die Fenstergröße, nicht die
Skalierung.

## Grenzen

- **Entwicklungsmodus:** Mit `--release` startet und bearbeitet der Editor, aber F5 und der Start eines Spiels
  fehlen. Der Editor ist kein Release-Werkzeug.
- **Ein Ansichtsfenster, eine Szene:** Ein zweites volles Bild der Szene und zwei aufgestellte Szenen zugleich sind
  nicht gebaut.
- **Keine Mehrfachauswahl.**
- **Anlegen ohne Dateibrowser:** Der Ordner kommt aus dem Menü oder dem Projektbrowser.
- **Kein freies Andocken**: feste Aufteilung und schwebende Fenster im Programm; Andockbäume, geteilte Ansichten,
  frei umsortierbare Bereiche und Fenster des Betriebssystems bleiben draußen.
- **Größenwechsel:** Konsole und Skripteditoren behalten Marke und Bildlauf, die Gliederung legt sich um. Unter
  560 dp Breite blendet der Skripteditor die Ersetzen-Werkzeuge und den Status aus; tiefer schneidet
  die Ansichtsfläche ab (der Teiler lässt sich ziehen).
- **Skripteditor:** kein IME im Zellraster, kein Falten, kein Einrücken mit der Tabulatortaste (Tab wechselt den
  Fokus, nur bei offener Vorschlagsliste übernimmt er); keine Signaturhilfe beim Tippen der Argumente, kein Zurück nach
  F12; die Vorschläge kennen keinen Gültigkeitsbereich (lokale Namen stehen als Wörter der Datei darin); Zeilen über
  1.024 Anzeigespalten und mehr als 65.536 Zeilen werden nicht dargestellt.
- **Fremde Änderungen** werden alle 30 Schritte über Größe und Änderungszeit bemerkt; zwei Änderungen mit gleicher
  Größe und Zeit erkennt erst der Textvergleich beim Speichern. Ein Dateiwächter ist nicht gebaut.
- **Ein Kindprozess, kein Prozessbaum:** Stopp beendet nur das direkte Kind, keine Prozesse, die das Spiel selbst
  gestartet hat; ein „quit“ über den Befehlskanal ist nicht gebaut (Pause und Einzelschritt gehen über den Kanal, auch
  beim Spiel im eigenen Fenster; der Stopp bleibt ein Signal).
- **Ein Reiterband**, kein Teilen der Ansicht; abgedockte Reiter sind Fenster im Programm. Zwischen Reitern führt
  Tab/Eingabe/Leertaste; ein Ziehen löst den Reiter, es ordnet ihn nicht um. Von einer Szene ist nur eine Ansicht
  lebendig.
- **Konflikt in der Statuszeile ist kein Knopf:** Die Statuszeile nimmt keinen Treffer; der Konfliktdialog erscheint
  beim Speichern (oder beim Start eines Spiels).
