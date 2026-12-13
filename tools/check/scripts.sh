#!/usr/bin/env bash
# Gruppe: Fennel-Laufzeit: jedes Modul unter scripts/ lädt, Haupt- und Probeskript laufen ohne Fenster, auch mit --release
# Area: script
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1

# start TEXT ARGUMENTE …: startet das Hauptprogramm; TEXT muss in der Ausgabe stehen, ein Skriptfehler nicht.
start() {
    local wanted="$1" output status
    shift
    set +e
    output="$("$FEN_MAIN" --no-validation "$@" 2>&1)"
    status=$?
    set -e
    if [ "$status" -ne 0 ] || [[ "$output" != *"$wanted"* ]] || [[ "$output" == *Skriptfehler* ]] \
        || [[ "$output" == *"Fehler in --report-at"* ]]; then
        printf '%s\n' "$output" | tail -20
        echo "FEHLER: erwartet „$wanted“ ohne Skriptfehler (Status $status): $*"
        return 1
    fi
}

start "require_all: alle" --script scripts/test_require_all.fnl --frames 2
start "ffi abs(-42) = 42" --script scripts/hello.fnl --frames 3
start "Abzug im Schritt 2" --frames 3 --report-at 2 world
start "3 Frames gezeichnet" --release --frames 3
