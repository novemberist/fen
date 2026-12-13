#!/usr/bin/env bash
# Einziger Einstiegspunkt für den Build: später Fennel und Shader übersetzen, danach fpm.
#   ./build.sh [fpm-Argumente]                  baut alles im Profil $PROFILE (Vorgabe debug)
#   ./build.sh --profile-flags [Profil …]       nennt je Profil die Compileroptionen, baut nichts
# Schalter FPM_COMMAND: der fpm-Befehl statt build (run, test).
set -euo pipefail
cd "$(dirname "$0")"

# Die Compileroptionen je Profil stehen an genau einer Stelle: hier.
profile_flag_of() {
    case "$1" in
        debug) echo "-g -O0 -fcheck=all,no-array-temps -fbacktrace -fopenmp" ;;
        # -ffp-contract=off: sonst verschmilzt gfortran a*b+c zu FMA, und Bilder weichen von debug ab.
        release) echo "-O3 -march=native -fno-trapping-math -fopenmp -ffp-contract=off" ;;
        dist) echo "-O3 -march=x86-64-v2 -mtune=generic -fno-trapping-math -fopenmp" ;;
        # Beim Start ASAN_OPTIONS=detect_leaks=0 setzen: Systembibliotheken melden sonst Lecks.
        sanitize) echo "-g -O0 -fcheck=all,no-array-temps -fbacktrace -fsanitize=address,undefined -fopenmp" ;;
        temps) echo "-g -O0 -fcheck=all -fbacktrace -fopenmp" ;;
        *) return 1 ;;
    esac
}
if [ "${1:-}" = --profile-flags ]; then
    shift
    [ "$#" -gt 0 ] || set -- debug release dist sanitize temps
    for profile in "$@"; do
        flags="$(profile_flag_of "$profile")" || { echo "Unbekanntes PROFILE: $profile" >&2; exit 2; }
        printf '%s\t%s\n' "$profile" "$flags"
    done
    exit 0
fi

profile="${PROFILE:-debug}"
flags="$(profile_flag_of "$profile")" || { echo "Unbekanntes PROFILE: $profile (debug, release, dist, sanitize, temps)" >&2; exit 2; }

mkdir -p build
# Zwei Aufrufe im selben Verzeichnis warten aufeinander; ein laufendes Programm hält die Sperre nicht.
exec 8> build/.lock
if ! flock -n 8; then
    echo "build.sh: wartet auf einen anderen Build in diesem Verzeichnis …" >&2
    flock 8
fi

command="${FPM_COMMAND:-build}"
fpm=(fpm)
if [ "$command" = build ]; then
    exec "${fpm[@]}" build --flag "$flags" "$@"
fi
# run und test: erst unter der Sperre bauen, dann die Sperre zurückgeben und starten.
before=()
for argument in "$@"; do
    [ "$argument" != "--" ] || break
    before+=("$argument")
done
"${fpm[@]}" "$command" --flag "$flags" "${before[@]}" --runner true > /dev/null
flock -u 8
exec 8>&-
exec "${fpm[@]}" "$command" --flag "$flags" "$@"
