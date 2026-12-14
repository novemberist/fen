#!/usr/bin/env bash
# Fragt ein laufendes Spiel, das mit --listen gestartet ist, und druckt dessen Antwort (Befehlskanal).
#   tools/ask.sh [--to name] [--timeout s] [--wait s] [--json] '<Kurzform oder Fennel-Ausdruck>'
#   tools/ask.sh --list                    nennt, welche Spiele gerade lauschen
# Beispiele:
#   tools/ask.sh world                     Abzug der Welt (ebenso things oder ein Suchtext)
#   tools/ask.sh '(report (find-things "kristall"))'  ein Fennel-Ausdruck; Anführungszeichen kommen unverändert an
#   tools/ask.sh shot                      Foto des Bildes nach build/screenshots/ask/ (die Antwort nennt den Pfad)
#   tools/ask.sh pause                     Zeit anhalten; resume lässt sie weiterlaufen; scale 0.25 ist Viertelzeit
#   tools/ask.sh --timeout 60 step 600     600 Schritte weiter, dann wieder Pause; antwortet nach dem letzten
#   tools/ask.sh remember Tür schwingt falsch    Merktaste: Ordner build/reports/<Schritt>/ mit Foto, Welt, Bildmitte,
#                                          Kamera, Zeiten und dieser Notiz
#   tools/ask.sh quit                      beendet das Spiel und wartet, bis der Prozess fort ist
#   tools/ask.sh help                      alle Kurzformen, vom Spiel selbst genannt
#   tools/ask.sh pointer 120 40            Eingaben wie von Hand: pointer, move, click, dclick, drag, dragby, wheel, key, type …
#   tools/ask.sh click '"Szene"'           klickt die Mitte des Elements mit diesem Text (auch #name, role:rolle, kind:art)
#   tools/ask.sh find '"Spieler"'          Elemente suchen: Rechteck, Mitte, Zustand, Pfad; commands und run <befehl> für das Register
#   tools/ask.sh --json find '#bar'        Antwort als ein JSON-Objekt {ok, step, paused, scale, text, result}, ohne Auslagerung
# Die erste Zeile der Ausgabe nennt den Schritt der Spiellogik (und Pause oder Zeitfaktor), danach stehen Ausgabe und
# Ergebnis; ein Abzug über 30 Zeilen liegt als Datei unter build/reports/, die Antwort nennt Pfad und Zeilenzahl.
#
# --to name       der Kanal, wie bei --listen name (Vorgabe: main)
# --timeout s     so lange auf die Antwort warten (Vorgabe 10 s; Kommazahlen gehen nicht)
# --json          die Antwort als eine Zeile JSON: {"ok":…,"step":n,"paused":…,"scale":x,"text":"…","result":…}; ein langer
#                 Abzug steht ganz darin (keine Datei unter build/reports/), result trägt, was ein Ausdruck lieferte (output:
#                 was er ausgab, results: seine Werte) beziehungsweise die Daten der Kurzform. Status wie sonst.
# --wait s        vorher bis zu s Sekunden warten, bis das Spiel lauscht: für die erste Frage gleich nach dem Start
#                 (ein Spiel lauscht erst, wenn sein Skript geladen ist); ohne die Option steht sofort da, dass
#                 niemand lauscht
# Status: 0 Antwort da; 1 das Spiel meldet einen Fehler in der Anfrage; 2 kein Spiel lauscht (oder falscher Aufruf);
# 3 keine Antwort binnen der Zeitgrenze.
#
# Ein langer Lauf ohne Fenster, den man befragt, statt je Frage neu zu starten: das Spiel im Hintergrund mit --listen
# starten, mit diesem Werkzeug fragen, mit quit beenden. Dieses Werkzeug wartet selbst, mit Zeitgrenze: Niemand
# braucht dafür eine eigene Schleife über Dateien.
#
# Die Kanäle liegen unter control/ der Schreibwurzel: $FEN_WRITE_DIR/control/, sonst build/control/ der Engine (wie
# beim Spiel; ein Spiel, das FEN_WRITE_DIR gesetzt bekam, fragt man mit derselben Variable).
set -euo pipefail
root="build/"
if [ -n "${FEN_WRITE_DIR:-}" ]; then
    root="$(realpath -m -- "$FEN_WRITE_DIR")/"
fi
cd "$(dirname "$0")/.."

name=main
timeout=10
start_wait=0
json=0
while [ $# -gt 0 ]; do
    case "$1" in
        --to) name="${2:?--to erwartet einen Namen}"; shift 2 ;;
        --timeout) timeout="${2:?--timeout erwartet Sekunden}"; shift 2 ;;
        --wait) start_wait="${2:?--wait erwartet Sekunden}"; shift 2 ;;
        --json) json=1; shift ;;
        --list) name=""; shift ;;
        --help|-h) sed -n '2,/^set -euo/p' "$0" | sed '$d' | sed -E 's/^# ?//'; exit 0 ;;
        --) shift; break ;;
        *) break ;;
    esac
done

# Ob der Prozess lebt. Ein beendeter, auf den sein Elternprozess noch nicht gewartet hat, lebt nicht mehr.
alive() {
    local state=""
    kill -0 "$1" 2> /dev/null || return 1
    { read -r state < "/proc/$1/stat"; } 2> /dev/null || return 1
    state="${state##*) }"
    [ "${state:0:1}" != Z ]
}

# Ob unter diesem Verzeichnis ein lebender Prozess lauscht; nennt ihn in $listener.
listener=""
listens() {
    listener=""
    [ -f "$1/pid" ] || return 1
    read -r listener < "$1/pid" || return 1
    [[ "$listener" =~ ^[0-9]+$ ]] || return 1
    alive "$listener"
}

living=""
for directory in "${root}control"/*/; do
    [ -d "$directory" ] || continue
    if listens "${directory%/}"; then living="$living $(basename "$directory")"; fi
done
if [ -z "$name" ]; then
    if [ -n "$living" ]; then echo "Es lauschen:$living"; else echo "Kein Spiel lauscht."; fi
    exit 0
fi

[[ "$name" =~ ^[A-Za-z0-9_-]+$ ]] || { echo "ask.sh: Der Name eines Kanals besteht aus Buchstaben, Ziffern, _ und -." >&2; exit 2; }
[[ "$timeout" =~ ^[0-9]+$ ]] && [[ "$start_wait" =~ ^[0-9]+$ ]] || { echo "ask.sh: --timeout und --wait erwarten ganze Sekunden." >&2; exit 2; }
[ $# -gt 0 ] || { echo "Aufruf: tools/ask.sh [--to name] [--timeout s] [--wait s] '<Kurzform oder Fennel-Ausdruck>' (tools/ask.sh --help)" >&2; exit 2; }
text="$*"

directory="${root}control/$name"
# Zeit in Millisekunden (EPOCHREALTIME trägt je nach Sprache Punkt oder Komma).
now() {
    local stamp="${EPOCHREALTIME/[.,]/}"
    echo $(( stamp / 1000 ))
}
nobody() {
    echo "ask.sh: $1" >&2
    if [ -n "$living" ]; then
        echo "        Es lauschen:$living (tools/ask.sh --to <name> …)." >&2
    else
        echo "        Gerade lauscht kein Spiel; starten mit: ./run.sh -- --listen $name   oder   ./run.sh examples/<Spiel> --listen $name" >&2
        [ "$start_wait" -gt 0 ] || echo "        Eben erst gestartet? Mit --wait 30 wartet ask.sh, bis es lauscht." >&2
    fi
    exit 2
}
# Eben gestartet: Ein Spiel lauscht erst, wenn sein Skript geladen ist.
started=$(( $(now) + start_wait * 1000 ))
while ! listens "$directory" && [ "$(now)" -lt "$started" ]; do
    sleep 0.05
done
if ! listens "$directory"; then
    if [ -n "$listener" ]; then
        nobody "Unter $directory lauscht niemand mehr: Der Prozess $listener lebt nicht (abgebrochen, ohne aufzuräumen)."
    fi
    nobody "Unter $directory lauscht kein Spiel."
fi

deadline=$(( $(now) + timeout * 1000 ))

id="$$-$RANDOM"
draft="$directory/.ask.$id"
reply="$directory/reply.$id"
cleanup() {
    rm -f "$draft" "$reply"
}
trap cleanup EXIT

# Die Anfrage entsteht unter anderem Namen und kommt mit einem Verweis an ihren Platz: Das gelingt nur, wenn dort
# keine liegt (eine Anfrage nach der anderen), und das Spiel sieht nie eine halbe Datei.
if [ "$json" -eq 1 ]; then
    printf '%s\n@json\n%s\n' "$id" "$text" > "$draft"
else
    printf '%s\n%s\n' "$id" "$text" > "$draft"
fi
while ! ln "$draft" "$directory/request" 2> /dev/null; do
    if [ "$(now)" -ge "$deadline" ]; then
        echo "ask.sh: Das Spiel unter $directory nimmt binnen $timeout s keine Anfrage an (es arbeitet noch an einer früheren)." >&2
        exit 3
    fi
    listens "$directory" || nobody "Das Spiel unter $directory hat sich beendet, bevor es die Anfrage annahm."
    sleep 0.02
done
rm -f "$draft"

# Auf die Antwort warten: Das Spiel benennt sie fertig geschrieben an ihren Platz.
while [ ! -f "$reply" ]; do
    if [ "$(now)" -ge "$deadline" ]; then
        if [ -f "$directory/request" ] && [ "$(head -n 1 "$directory/request" 2> /dev/null)" = "$id" ]; then
            rm -f "$directory/request"
            echo "ask.sh: keine Antwort binnen $timeout s; das Spiel hat die Anfrage nicht gelesen (hängt es?). Anfrage zurückgezogen." >&2
        else
            echo "ask.sh: keine Antwort binnen $timeout s; das Spiel arbeitet noch an der Anfrage (--timeout verlängert das Warten)." >&2
        fi
        exit 3
    fi
    if ! listens "$directory" && [ ! -f "$reply" ]; then
        nobody "Das Spiel unter $directory hat sich beendet, bevor es antwortete."
    fi
    sleep 0.02
done

status=0
{
    read -r verdict || verdict=error
    [ "$verdict" = ok ] || status=1
    cat
} < "$reply"

# Nach quit: warten, bis der Prozess fort ist, damit der Aufrufer danach sicher aufräumen kann.
if [ "$text" = quit ] && [ "$status" -eq 0 ]; then
    while alive "$listener"; do
        if [ "$(now)" -ge "$deadline" ]; then
            echo "ask.sh: Der Prozess $listener läuft $timeout s nach quit noch." >&2
            exit 3
        fi
        sleep 0.02
    done
fi
exit "$status"
