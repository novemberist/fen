#!/usr/bin/env bash
# Gruppe: Beispiele unter examples/: Crystal Hunt (Berührungen, Wellen, Spielende, Feldprüfung, Kamerawechsel mit C) und Courier City (gehaltene Pfeiltaste, Nachladen der Welt, Menüs, Zustellung) nach ihrem Prüfskript
# Area: script
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1

# play BEISPIEL TEXT ARGUMENTE …: startet das Beispiel; TEXT muss in der Ausgabe stehen, ein Skriptfehler nicht.
play() {
    local game="$1" wanted="$2" output status
    shift 2
    set +e
    output="$("$FEN_MAIN" --no-validation --game "examples/$game" "$@" 2>&1)"
    status=$?
    set -e
    # „nicht ladbar“ außer in der Summenzeile „0 nicht ladbar“.
    if [ "$status" -ne 0 ] || [[ "$output" != *"$wanted"* ]] || [[ "$output" == *Skriptfehler* ]] \
        || grep -v ' 0 nicht ladbar' <<< "$output" | grep -q 'nicht ladbar'; then
        printf '%s\n' "$output" | tail -20
        echo "FEHLER: examples/$game: erwartet „$wanted“ ohne Skriptfehler (Status $status): $*"
        return 1
    fi
}

play crystal_hunt "crystal_hunt_check: alle 27 Prüfungen bestanden" --script scripts/test_crystal_hunt.fnl --frames 60
play courier_city "courier_city_check: alle 26 Prüfungen bestanden" --script scripts/test_courier_city.fnl --frames 95
