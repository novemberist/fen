#!/usr/bin/env bash
# Gruppe: Spiellogik zur Laufzeit: Animationsgraphen, Zeitleisten, Verhalten an Entities mit ihren Haken und Zeitgeber
# Area: script
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1

expect "animgraph_runtime: alle 14 Prüfungen bestanden" "$FEN_MAIN" --no-validation \
    --script scripts/test_animgraph_runtime.fnl --frames 235
expect "timelines: alle 14 Prüfungen bestanden" "$FEN_MAIN" --no-validation \
    --script scripts/test_timelines.fnl --frames 205
expect "entity_hooks: alle 16 Prüfungen bestanden" "$FEN_MAIN" --no-validation \
    --script scripts/test_entity_hooks.fnl --frames 130
