#!/usr/bin/env bash
# Gruppe: das Hauptprogramm startet und meldet sich
# Area: core
source tools/check/lib.sh
# Die Fassung steht nur in fpm.toml (build.sh liest sie ebenso).
fen_version="$(sed -n 's/^version *= *"\([^"]*\)".*$/\1/p' fpm.toml | head -n 1)"
[ "$("$FEN_MAIN" --version)" = "fen $fen_version" ] || { echo "FEHLER: --version: $("$FEN_MAIN" --version)"; exit 1; }
