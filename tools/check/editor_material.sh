#!/usr/bin/env bash
# Gruppe: Materialeditor: .material öffnen, Knoten einfügen und verbinden, Wert ziehen, Vorschau folgt, Fehler gemeldet, Speichern (Bild gegen Referenz)
# Area: editor
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1
dir=build/check/editor_material
rm -rf "$dir"
mkdir -p "$dir/project/assets/materials"
printf 'title = Material probe\n' > "$dir/project/project.game"
printf 'material 1\ntitle "Probe"\n\nsurface base=0.8,0.62,0.45 rough=0.7 metal=0\nlayout surface=0,0 output=216,0\n' \
    > "$dir/project/assets/materials/probe.material"
printf 'material 1\nsurface base=0.5,0.5,0.5\nparam nosuch=2\n' > "$dir/project/assets/materials/broken.material"

expect "editor_material: alle 11 Prüfungen bestanden" "$FEN_MAIN" --no-validation --editor "$dir/project" \
    --script scripts/test_editor_material.fnl --size 1280 720 --frames 600 --screenshot "$dir/editor.png"
python3 tools/check/compare_png.py same "$dir/editor.png" test/reference/editor_material.png
