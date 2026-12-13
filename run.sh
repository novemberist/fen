#!/usr/bin/env bash
# Baut und startet ein Programm: ./run.sh [Name] [-- Argumente]; ohne Name das Hauptprogramm fen, also auch
# ./run.sh -- --frames 60. PROFILE=release wählt den optimierten Build.
set -euo pipefail
here="$(dirname "$0")"
if [ "$#" -eq 0 ] || [ "$1" = -- ]; then
    set -- fen "$@"
fi
FPM_COMMAND=run exec "$here/build.sh" "$1" "${@:2}"
