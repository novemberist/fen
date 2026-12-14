#!/usr/bin/env bash
# Gruppe: Skripteditor: Skript per Doppelklick öffnen, Einfärbung, Tippen, Vervollständigung, Hinweis, In Dateien suchen, Speichern, Fehlerstrich (Bild gegen Referenz)
# Area: editor
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1
dir=build/check/editor_code
rm -rf "$dir"
mkdir -p "$dir/project/scripts"
printf 'title = Code probe\n' > "$dir/project/project.game"
printf ';; Kristalle legen\n(fn spawn-crystal [x z]\n  (print x z))\n\n(spawn-crystal 1 2)\n' \
    > "$dir/project/scripts/game.fnl"

expect "editor_code: alle 25 Prüfungen bestanden" "$FEN_MAIN" --no-validation --editor "$dir/project" \
    --script scripts/test_editor_code.fnl --size 1280 720 --frames 700 --screenshot "$dir/editor.png"
python3 tools/check/compare_png.py same "$dir/editor.png" test/reference/editor_code.png
