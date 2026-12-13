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
