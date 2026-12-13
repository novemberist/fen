#!/usr/bin/env bash
# Gruppe: Widgets: übliche Widgets aus einer .ui-Datei (Bild gegen Referenz), Eingabe und Fokus, Formularfelder, Menüs, Lage von Hinweis, Popup und Dialog, Bildlauf in Liste und Baum, Sprachschlüssel der Widgets
# Area: gui
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1
shots=build/check/gui_widgets
mkdir -p "$shots"
rm -f "$shots"/*.png

expect "ui_widgets_input: alle 15 Prüfungen bestanden" "$FEN_MAIN" --no-validation \
    --script scripts/test_ui_widgets_input.fnl --size 1280 720 --frames 24 --screenshot-at 1 "$shots/widgets.png"
python3 tools/check/compare_png.py same "$shots/widgets.png" test/reference/gui_widgets.png
expect "ui_widgets_form: alle 10 Prüfungen bestanden" "$FEN_MAIN" --no-validation \
    --script scripts/test_ui_widgets_form.fnl --size 1280 720 --frames 44
expect "ui_widgets_menus: alle 16 Prüfungen bestanden" "$FEN_MAIN" --no-validation \
    --script scripts/test_ui_widgets_menus.fnl --size 1280 720 --frames 33
