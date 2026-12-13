#!/usr/bin/env bash
# Gruppe: alle Modultests (test/*.f90) im Profil debug; gebaut hat sie der Prüflauf schon
# Area: core
source tools/check/lib.sh
log=build/check/unit_tests.log
if ! PROFILE=debug FPM_COMMAND=test ./build.sh > "$log" 2>&1; then
    grep -iE "FEHLER|failed|error|STOP" "$log" | head -20
    echo "FEHLER: Modultests gescheitert (ganzes Protokoll: $log)"
    exit 1
fi
