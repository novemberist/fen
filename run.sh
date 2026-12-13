#!/usr/bin/env bash
# Baut und startet ein Programm: ./run.sh [Name] [-- Argumente]; ohne Name das Hauptprogramm fen.
# PROFILE=release wählt den optimierten Build.
set -euo pipefail
here="$(dirname "$0")"
FPM_COMMAND=run exec "$here/build.sh" "${1:-fen}" "${@:2}"
