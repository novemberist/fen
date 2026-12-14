#!/usr/bin/env bash
# Gruppe: Editor-Widgets ohne Editor: Inspektor (Felder je Typ, Eingabe, Rückgängig, Zurücksetzen, Tags, Verweis), Szenenbaum (Auswahl, Sichtbarkeit, Umhängen), Konsole (Arten, Filter, Fennel-Zeile)
# Area: editor
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1
expect "editor_widgets: alle" "$FEN_MAIN" --no-validation \
    --script scripts/test_editor_widgets.fnl --size 1280 720 --frames 24
