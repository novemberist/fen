#!/usr/bin/env bash
# Gruppe: Oberflächen im Spiel: Anzeige aus einer .ui-Datei mit Spielmenü (Bild gegen Referenz), Untertitel aus Abfolgen (Bild gegen Referenz), Video in einem Kasten der Oberfläche
# Area: gui
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1
shots=build/check/gui_game
mkdir -p "$shots"
rm -f "$shots"/*.png

expect "ui_game: alle 33 Prüfungen bestanden" "$FEN_MAIN" --no-validation --script scripts/test_ui_game.fnl \
    --size 1280 720 --frames 37 --screenshot-at 20 "$shots/menu.png"
python3 tools/check/compare_png.py same "$shots/menu.png" test/reference/gui_game_menu.png

expect "sequences: alle 14 Prüfungen bestanden" "$FEN_MAIN" --no-validation --script scripts/test_sequences.fnl \
    --size 1280 720 --frames 58 --screenshot-at 40 "$shots/caption.png"
python3 tools/check/compare_png.py same "$shots/caption.png" test/reference/gui_game_caption.png

# Der Kasten ist rot getönt: Solange das Video läuft, zeigt er dessen Bild, nach remove-video nur seine Farbe.
expect "ui_video: alle 9 Prüfungen bestanden" "$FEN_MAIN" --no-validation --script scripts/test_ui_video.fnl \
    --size 1280 720 --frames 29 --screenshot-at 20 "$shots/video.png" --screenshot "$shots/video_closed.png"
python3 tools/check/compare_png.py mixed "$shots/video.png" 12,12,316,236 255,0,0
python3 tools/check/compare_png.py solid "$shots/video_closed.png" 12,12,316,236 255,0,0
