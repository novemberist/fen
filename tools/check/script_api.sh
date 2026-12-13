#!/usr/bin/env bash
# Gruppe: Skript-API: Kennungen und die Regel „mit nil geschieht nichts“, Eingabe ohne Geräte, Strahl mit allen Treffern
# Area: script
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1

expect "script_handles: alle 20 Prüfungen bestanden" "$FEN_MAIN" --no-validation \
    --script scripts/test_script_handles.fnl --frames 8
expect "input_check: alle 20 Prüfungen bestanden" "$FEN_MAIN" --no-validation --script scripts/test_input.fnl --frames 9
expect "raycast_all: alle 22 Prüfungen bestanden" "$FEN_MAIN" --no-validation \
    --script scripts/test_raycast_all.fnl --frames 7
