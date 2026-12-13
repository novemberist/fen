# Gemeinsame Hilfen der Prüfgruppen (tools/check/<gruppe>.sh). Jede Gruppe beginnt mit den Kopfzeilen
#   # Gruppe: <eine Zeile Beschreibung>
#   # Area: <Gebiet aus tools/budgets.txt>
#   # Stufen: täglich (<Grund>)       nur, wenn die Gruppe nur im Tageslauf läuft
#   # Variants: <Grund>               nur die eine Gruppe mit anderen Fenstergrößen oder Skalierung
# und danach `source tools/check/lib.sh`. Eine Gruppe baut nicht, sie startet fertige Programme.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
cd "$ROOT"
PROFILE_DIR() { find build -maxdepth 1 -type d -name 'gfortran_*' -newer fpm.toml 2> /dev/null | head -1; }

# expect TEXT BEFEHL …: startet den Befehl und scheitert, wenn TEXT nicht in seiner Ausgabe steht.
expect() {
    local wanted="$1" output status
    shift
    set +e
    output="$("$@" 2>&1)"
    status=$?
    set -e
    if [ "$status" -ne 0 ] || [[ "$output" != *"$wanted"* ]]; then
        printf '%s\n' "$output" | tail -20
        echo "FEHLER: erwartet „$wanted“ (Status $status): $*"
        return 1
    fi
}

# Gebiet eines Modultests: die Kopfzeile `! Area:` im Kommentarkopf (wie tools/check_budgets.py sie liest).
unit_area_of() {
    awk 'tolower($0) ~ /^[[:space:]]*!/ { line = $0; sub(/^[[:space:]]*![[:space:]]*/, "", line);
             if (tolower(line) ~ /^area:/) { sub(/^[^:]*:[[:space:]]*/, "", line); print line; exit } next }
         /[^[:space:]]/ { exit }' "$1"
}

# Fährt die Modultests der genannten Gebiete im Profil debug; gebaut hat sie der Prüflauf schon. Vorher prüft sie, dass
# jeder Test ein Gebiet hat, das genau eine Gruppe tools/check/unit_*.sh nennt: Sonst fiele ein Test still heraus.
# Aufruf: unit_tests_of <protokollname> <gebiet …>
unit_tests_of() {
    local log="build/check/$1.log" names=() file area wanted owners
    shift
    for file in test/*.f90; do
        area=$(unit_area_of "$file")
        if [ -z "$area" ]; then
            echo "FEHLER: $file ohne Kopfzeile ! Area:"
            return 1
        fi
        owners=$(grep -l -E "^unit_tests_of [a-z_]+( [a-z_]+)* $area( |\$)" tools/check/unit_*.sh 2> /dev/null | wc -l || true)
        if [ "$owners" -ne 1 ]; then
            echo "FEHLER: Gebiet $area ($file) steht in $owners statt einer Gruppe tools/check/unit_*.sh"
            return 1
        fi
        for wanted in "$@"; do
            [ "$area" = "$wanted" ] && names+=("$(basename "$file" .f90)")
        done
    done
    if [ "${#names[@]}" -eq 0 ]; then
        echo "FEHLER: keine Modultests für $*"
        return 1
    fi
    # Modultests ohne Tonausgabe: SDL nimmt den Dummy-Treiber.
    if ! SDL_AUDIODRIVER=dummy PROFILE=debug FPM_COMMAND=test ./build.sh "${names[@]}" > "$log" 2>&1; then
        grep -iE "FEHLER|failed|error|STOP" "$log" | head -20
        echo "FEHLER: Modultests gescheitert (ganzes Protokoll: $log)"
        return 1
    fi
    local passed
    passed=$(grep -c "alle Prüfungen bestanden" "$log" || true)
    if [ "$passed" -ne "${#names[@]}" ]; then
        echo "FEHLER: $passed von ${#names[@]} Modultests melden „alle Prüfungen bestanden“ ($log)"
        return 1
    fi
}
