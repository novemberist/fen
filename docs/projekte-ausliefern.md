# Projekte ausliefern

Teil des Handbuchs von Fen; die Übersicht steht in der [README](../README.md).

Ein Projekt ist ein Ordner mit `project.game`, `scripts/`, `assets/` und Szenen, an beliebigem Ort. Dieses Kapitel
beschreibt zwei Wege aus dem Checkout der Engine hinaus: die **Installation** der Engine als Befehl `fen`, mit dem man
Projekte überall entwickelt, und das **Paket** eines Projekts, das ein Spieler ohne Engine startet.

## Die Engine installieren

```bash
./build.sh install                      # baut im Profil dist und installiert nach ~/.local/opt/fen
ln -s ~/.local/opt/fen/bin/fen ~/.local/bin/fen
fen ~/Spiele/meinspiel                  # startet das Projekt (wie --game ~/Spiele/meinspiel)
fen --editor                            # Editor mit Projektwahl; fen --editor <projekt> öffnet eines
fen ~/Spiele/meinspiel --editor         # dasselbe wie fen --editor ~/Spiele/meinspiel
fen ~/Spiele/meinspiel/project.game     # die Projektdatei steht für ihren Ordner, auch nach --editor
fen package ~/Spiele/meinspiel          # packt das Projekt mit dem Packer der Installation (siehe unten)
fen --version                           # fen 0.1.0 (Commit <sha>, Profil dist)
```

- `--prefix <ordner>` installiert anderswohin. Vorgabe ist das Profil `dist` (generisch für x86-64-v2, läuft auf
  anderen Rechnern gleich); `PROFILE=release ./build.sh install` baut stattdessen für die eigene CPU.
- In `<ordner>/versions/` liegt je Installation eine schreibgeschützte Fassung: Programm, übersetzte Skripte und
  Shader, Fennel-Quellen der Engine, `assets/`, die Beispiele, das Handbuch und `LICENSE.md`. `current` zeigt auf die
  aktive, `bin/fen` ist der Starter. Eine neue Installation tauscht `current` erst, wenn sie vollständig ist; laufende
  Programme behalten ihre Fassung. Die vorige bleibt liegen, ältere werden entfernt. Liegt unter `versions/` etwas,
  das keine solche Fassung ist, installiert `build.sh` nicht und löscht nichts; dann ein anderes `--prefix` wählen.
- Fennel liegt als `vendor/fennel.lua` bei, seine Lizenz (MIT) daneben in `vendor/fennel-LICENSE.txt`. Die Beispiele
  kommen ohne Prüfskripte, `build/` und `dist/`; dazu der Packer unter `tools/` (siehe unten).
- `fen` läuft wie `./run.sh` im Entwicklungsmodus; `--release` wie gewohnt. Pfade
  der Kommandozeile gelten im Verzeichnis, in dem man `fen` aufruft.
- Die Installation wird nie beschrieben, auch wenn sie beschreibbar ist (etwa für root). Ein Projekt schreibt in sein
  eigenes `build/` (Spielstände unter `build/saves/`, Fotos unter `build/screenshots/`); der Editor ohne Projekt und
  die Beispiele der Installation schreiben nach `~/.local/share/fen/userdata/<Name>/`, übersetzte Skripte liegen unter
  `~/.cache/fen/`.
- `fen --version` nennt in einer Installation Commit und Profil; `-dirty` hinter dem Commit heißt, dass der Checkout
  beim Installieren nicht committete Änderungen hatte. Im Checkout nennt es nur die Fassung. Ein Quellbaum ohne Git
  (etwa ein entpacktes Archiv) nennt den Commit in einer Datei `COMMIT` an seiner Wurzel; `build.sh install` nimmt
  dann nur sie.

### Aus den Paketquellen (ab der ersten Veröffentlichung)

Mit der ersten veröffentlichten Fassung kommt Fen als Paket für Fedora (COPR) und Arch Linux (AUR); bis dahin gibt
es diese Quellen noch nicht.

```bash
sudo dnf copr enable <konto>/fen && sudo dnf install fen       # Fedora; <konto> steht mit der Veröffentlichung fest
yay -S fen                                                     # Arch Linux, mit einem AUR-Helfer
```

Das Paket legt die Engine nach `/usr/lib64/fen` (Arch: `/usr/lib/fen`) und den Befehl `fen` nach `/usr/bin`, dazu
einen Eintrag im Anwendungsmenü und die Zuordnung von `project.game`: Ein Doppelklick darauf öffnet das Projekt im
Editor (`fen --editor <…/project.game>`). Bedienung, Schreiborte und `fen package` sind dieselben wie oben; Fassungen
nebeneinander gibt es hier nicht, der Paketmanager ersetzt die alte. Die Pakete sind wie `build.sh install` für
x86-64-v2 gebaut (Prozessoren etwa ab 2009) und brauchen einen Vulkan-Treiber (unter Fedora `mesa-vulkan-drivers`,
unter Arch ein Paket, das `vulkan-driver` bereitstellt).

Godot liefert ebenso eine Programmdatei, die Projekte per Pfad öffnet (`godot --path`, `godot -e`); Unity und Unreal
halten Editor-Fassungen nebeneinander über Hub und Launcher. Fen hält Fassungen nebeneinander, eine davon aktiv.

## Ein Paket bauen

```bash
fen package ~/Spiele/meinspiel                      # packt nach ~/Spiele/meinspiel/dist/meinspiel
tools/package.sh examples/crystal_hunt build/pakete/crystal_hunt
build/pakete/crystal_hunt/start.sh                  # startet das Paket, aus jedem Verzeichnis
```

`fen package <projekt> [ziel]` ruft den Packer der Engine, aus der `fen` stammt, mit genau diesem Programm (wie
`--program`); weitere Argumente gehen an den Packer. Im Checkout ist das `tools/package.sh` mit dem gerade gebauten
Programm (`./run.sh -- package <projekt>`), in einer Installation ihr Packer. Ein Projektordner, der `package` heißt,
startet als `fen ./package`.

Im Editor dasselbe über **Datei → Exportieren …**, mit Fortschritt und Abbruch ([Der Editor](editor.md)).

- Im Checkout baut `tools/package.sh` das Programm im Profil `dist` (generisch für x86-64-v2, wie die Installation);
  `--program <datei>` nimmt ein schon gebautes Programm samt den übersetzten Skripten und Shadern des Checkouts.
- In einer Installation liegt der Packer unter `~/.local/opt/fen/current/tools/package.sh` (`fen package` ruft ihn).
  Er baut dort nichts, nimmt das Programm der Installation (deren Profil, `fen --version`) und schreibt nichts in sie.
  Übersetzt werden nur die Skripte des Projekts; dafür braucht der Rechner `lua` und `luajit` wie beim Bauen der
  Engine.
- Der Name des Projektordners ist zugleich Name des Pakets und des Programms: Buchstaben, Ziffern, `_` und `-`, nicht
  `assets`, `build`, `licenses` oder `project`.
- Ziel: das zweite Argument, sonst `export-path` aus `project.game` (relativ zum Projekt), sonst `<projekt>/dist/<Name>`
  (in Git am besten ignoriert, wie `examples/*/dist/` in der Engine). Das Ziel darf auf jeder Platte liegen; der
  Packer arbeitet in einem versteckten Ordner `.package-project.*` daneben.
- Der Packer zeigt sechs Schritte (Prüfen, Bauen, Skripte, Shader, Assets, Paket prüfen) und am Ende die Größe. Er
  arbeitet in einem eigenen Ordner und legt das fertige Paket in einem Zug ab: Ein Abbruch (Strg+C) lässt ein altes
  Paket unverändert. Ersetzt wird nur ein Paket, das der Packer selbst gebaut hat (`MANIFEST.txt` mit der Zeile
  `Fen Package 1`) für dasselbe Projekt (Zeile `Projekt: <Name>`), in dem nichts Fremdes liegt und das beschreibbar
  ist; ein leerer Ordner gilt wie ein fehlendes Ziel. Jeden anderen Ordner lässt er stehen und sagt im ersten Schritt,
  warum.
- Warnungen ohne Abbruch nennen Elternmaterialien, Knotengruppen und Bilder, die das Paket nicht mitnimmt.
- Verweise (symbolische Links) unter `assets/` und in den Szenenordnern dürfen ins Projekt oder in `assets/` der
  Engine zeigen; ein Verweis anderswohin lässt das Packen im ersten Schritt scheitern.

Godot exportiert über „Projekt → Exportieren“ eine Programmdatei mit `.pck`, Unity („Build Profiles“) und Unreal
(„Package Project“) einen Ordner. Fen baut einen Ordner mit Starter; Exportvorlagen braucht es nicht, das Programm
entsteht beim Packen.

## Was im Paket liegt

| Pfad | Inhalt |
|---|---|
| `<Name>` | das Programm |
| `start.sh` | der Starter |
| `MANIFEST.txt` | Marke `Fen Package 1`, Projektname, SHA-256 jeder Datei |
| `build/scripts/`, `build/shaders/` | übersetzte Skripte und Shader der Engine (ohne Prüfskripte) |
| `assets/` | Assets der Engine ohne die des Editors |
| `project/<Name>/` | `project.game`, `assets/`, `scenes/`, `prefabs/`, `materials/`, die unter `scenes =` genannten Ordner, `*.md`, `LICENSE*` und `COPYING*` der Projektwurzel (etwa `SOURCES.md`) |
| `build/project/<Name>/` | die übersetzten Skripte des Projekts |
| `licenses/` | Lizenz der Engine samt der eingebauten SDL3-Bindung (`LICENSE.md`) und jede Lizenzdatei unter `assets/` der Engine (Schriften, Tabellen) |

Die Fennel-Quellen des Projekts kommen nicht mit; das Paket startet mit `--release` und lädt die vorab übersetzten
Skripte. Prüfskripte unter `scripts/` (`test*`, `bench_*`, `play_*`) bleiben draußen, außer sie sind Verhalten. Was
das Projekt aus `assets/` der Engine nimmt, ist im Paket da; was es aus anderen Ordnern außerhalb seines Ordners lädt,
fehlt. Ein Lauf des Pakets mit `--frames 60` zeigt mit `0 Ersatz` in der Ausgabe, dass alle Modelle und Texturen da
sind.

Fen steht unter der MIT-Lizenz; sie, die Lizenz der eingebauten SDL3-Bindung `fortran-sdl3` (ISC, in
`LICENSE.md`) und die Lizenzen der mitgelieferten Schriften liegen jedem Paket unter `licenses/` bei. Herkunft und
Lizenz eigener Assets nennt das Projekt in einer `*.md`, `LICENSE*` oder `COPYING*` an seiner Wurzel.

### Bibliotheken auf dem Zielrechner

Paket und Installation bringen die Bibliotheken des Systems nicht mit. Das Programm ist gegen diese gemeinsamen
Bibliotheken gebunden (`ldd`): SDL3 (`libSDL3.so.0`), SDL3_image (`libSDL3_image.so.0`), LuaJIT
(`libluajit-5.1.so.2`), die Laufzeit von gfortran (`libgfortran.so.5`), OpenMP (`libgomp.so.1`) sowie `libgcc_s`,
`libm` und `libc`. Der Zielrechner braucht sie in passender Fassung, unter Fedora etwa die Pakete `SDL3`,
`SDL3_image`, `luajit`, `libgfortran` und `libgomp`, dazu einen Vulkan-Treiber. Fehlt eine, meldet der Start
`error while loading shared libraries`. Pakete mit eigenen Bibliotheken für fremde Distributionen gibt es noch nicht.

## Ein Paket starten

`<paket>/start.sh [Optionen]` startet aus jedem Verzeichnis; Optionen gehen an das Programm (etwa `--frames 60`). Das
Paket selbst bleibt unverändert und darf schreibgeschützt liegen, etwa unter `/opt`. Alles, was ein Lauf schreibt,
landet im Benutzerordner `${XDG_DATA_HOME:-~/.local/share}/fen/userdata/<Name>/`:

- Spielstände unter `saves/` (`save-directory` in Skripten),
- Fotos aus Skripten unter `screenshots/`.

Das entspricht `user://` in Godot, `Application.persistentDataPath` in Unity und `Saved/` in Unreal. Das Programm ohne
`start.sh` findet seine Skripte nicht; der Starter setzt dafür `FEN_ROOT` (das Paket) und `FEN_WRITE_DIR` (den
Benutzerordner).
