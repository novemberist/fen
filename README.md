# Fen

Eine leichtgewichtige 3D-Engine in Fortran 2018 mit SDL3 GPU (Vulkan) und Skripten in Fennel/LuaJIT, für Linux.

**Stand:** Der Umzug aus der älteren Engine ist abgeschlossen (Schichten F0–F9): Bild, Welt, Physik, Klang, GUI,
Editor und Pakete laufen; die Beispiele unter `examples/` zeigen sie. Ziele und Grenzen: `LEITLINIEN.md`.

## Bauen und starten

Voraussetzungen: gfortran ab 13, fpm ab 0.13, glslc, SDL3, SDL3_image, LuaJIT, Fennel.

```bash
./build.sh
./run.sh examples/crystal_hunt
./run.sh -- --editor examples/crystal_hunt
tools/check.sh
```

## Handbuch

| Thema | Inhalt | Kapitel |
|---|---|---|
| Editor | Projekte öffnen, Szene, Inspektor, Material- und Animationsgraph, Code-Editor, Spiel starten, Ladehinweis beim Kaltstart | [editor.md](docs/editor.md) |
| Projekte ausliefern | Engine als Befehl `fen` installieren (`./build.sh install`, künftig aus COPR und AUR samt Menüeintrag und Doppelklick auf `project.game`), Projekte überall starten, ein Projekt mit `fen package` oder „Datei → Exportieren …“ als Ordner mit Starter packen | [projekte-ausliefern.md](docs/projekte-ausliefern.md) |

## Lizenz

Fen steht unter der MIT-Lizenz (`LICENSE.md`). Mitgelieferte Schriften, Shader und Assets mit eigener Lizenz nennt
`LICENSE.md`; jedes Paket legt alle Lizenzen bei.
