#!/usr/bin/env bash
# Gruppe: das Hauptprogramm startet und meldet sich
# Area: core
source tools/check/lib.sh
expect "fen 0.1.0" "$FEN_MAIN" --version
