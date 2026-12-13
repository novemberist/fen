#!/usr/bin/env bash
# Gruppe: Szenen zur Laufzeit: aufstellen, Abzug, Datei nachführen und freigeben; Welten mit Nachladen und Gedächtnis; Streuen aus Szenen
# Area: world
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1

expect "scene_setup: alle 15 Prüfungen bestanden" "$FEN_MAIN" --no-validation \
    --script scripts/test_scene_setup.fnl --frames 6
expect "world_stream: alle 13 Prüfungen bestanden" "$FEN_MAIN" --no-validation \
    --script scripts/test_world_stream.fnl --frames 7
expect "area_scatter: alle 8 Prüfungen bestanden" "$FEN_MAIN" --no-validation \
    --script scripts/test_area_scatter.fnl --frames 6
