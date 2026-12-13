#!/usr/bin/env bash
# Baut und startet ein Programm oder ein Spiel:
#   ./run.sh [Name] [-- Argumente]          ein Programm der Engine; ohne Name das Hauptprogramm fen, also auch
#                                           ./run.sh -- --frames 60
#   ./run.sh examples/<Spiel> [[--] Argumente]   ein Spiel (Verzeichnis mit project.game), wie fen --game
# PROFILE=release wählt den optimierten Build.
set -euo pipefail
here="$(dirname "$0")"
if [ -n "${1:-}" ] && [ -f "$here/${1%/}/project.game" ]; then
    game="${1%/}"
    shift
    # Ein „--“ vor den Argumenten ist erlaubt wie beim Programmnamen.
    if [ "${1:-}" = -- ]; then shift; fi
    FPM_COMMAND=run exec "$here/build.sh" fen -- --game "$game" "$@"
fi
if [ "$#" -eq 0 ] || [ "$1" = -- ]; then
    set -- fen "$@"
fi
FPM_COMMAND=run exec "$here/build.sh" "$1" "${@:2}"
