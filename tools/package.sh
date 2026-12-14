#!/usr/bin/env bash
# Packt ein Projekt (Ordner mit project.game) in einen Ordner mit Starter: tools/package.sh <Projekt> [Ziel]
# [--program Pfad]. Vorgabeziel <Projekt>/dist/<Name>; Einzelheiten im Kopf von tools/package_project.py.
set -euo pipefail
exec python3 "$(dirname "$0")/package_project.py" "$@"
