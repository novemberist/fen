#!/usr/bin/env bash
# Gruppe: Selbsttests der Prüfwerkzeuge (Budgets, Anweisungsdateien, Namen)
# Area: tools
source tools/check/lib.sh
expect "Selbsttest bestanden" python3 tools/check_budgets.py --self-test
expect "Selbsttest bestanden" python3 tools/check_guides.py --self-test
expect "Selbsttest bestanden" python3 tools/check_names.py --self-test
