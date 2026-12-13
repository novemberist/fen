#!/usr/bin/env bash
# Gruppe: Layout und Text der Oberfläche: .ui-Datei mit include über das native Layout, Umbruch, Typografie, Kürzel, Neuladen nach #name
# Area: gui
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1

expect "ui_layout: alle 16 Prüfungen bestanden" "$FEN_MAIN" --no-validation --script scripts/test_ui_layout.fnl \
    --size 1280 720 --frames 7
