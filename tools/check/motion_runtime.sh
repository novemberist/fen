#!/usr/bin/env bash
# Gruppe: Bewegung zur Laufzeit: Steuerung (Figur, freie Kamera) und Fahrzeuge, Mover (Aufzug, Türen, Schloss), Wegfindung der NPCs
# Area: physics
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1

expect "figure_control: alle 10 Prüfungen bestanden" "$FEN_MAIN" --no-validation \
    --script scripts/test_figure_control.fnl --frames 215
expect "movers: alle 12 Prüfungen bestanden" "$FEN_MAIN" --no-validation --script scripts/test_movers.fnl --frames 165
expect "npc_paths: alle 8 Prüfungen bestanden" "$FEN_MAIN" --no-validation \
    --script scripts/test_npc_paths.fnl --frames 425
