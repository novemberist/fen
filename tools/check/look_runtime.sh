#!/usr/bin/env bash
# Gruppe: Aussehen zur Laufzeit: Materialdateien an Modellen und Decals samt Nachführen, Umgebungen mit Überblenden und Spielstand
# Area: render
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1

expect "material_apply: alle 12 Prüfungen bestanden" "$FEN_MAIN" --no-validation \
    --script scripts/test_material_apply.fnl --frames 6
expect "environments: alle 17 Prüfungen bestanden" "$FEN_MAIN" --no-validation \
    --script scripts/test_environments.fnl --frames 75
