#!/usr/bin/env bash
# Gruppe: Editor, Spielen und Konsole: Projekt als Kindprozess starten und stoppen (Ende gemeldet, kein Kind bleibt), Pause und Einzelschritt über den Kanal bei eigener Schreibwurzel, Ausgabe des Spiels in der Konsole, Fennel-Zeile der Konsole, Einstellungen geschrieben, Einstellungsfenster
# Area: editor
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1
dir=build/check/editor_play
rm -rf "$dir"
mkdir -p "$dir"
cp -r examples/crystal_hunt "$dir/project"
# Ausgabe des Spiels: eine Meldung und eine Warnung mit Verweis auf eine Skriptzeile beim Laden.
printf '\n(print "Spielausgabe: Probe")\n(print "Warnung: Probe in %s/scripts/crystal_hunt.fnl:1")\n' \
    "$dir/project" >> "$dir/project/scripts/crystal_hunt.fnl"
# Eigene Schreibwurzel: Einstellungen und „Zuletzt geöffnet“ des Editors bleiben unberührt.
export FEN_WRITE_DIR="$PWD/$dir/write"

expect "editor_play: alle 19 Prüfungen bestanden" "$FEN_MAIN" --no-validation --editor "$dir/project" \
    --script scripts/test_editor_play.fnl --size 1280 720 --frames 20000
if pgrep -f -- "$dir/project" > /dev/null; then
    echo "FEHLER: ein Kind des Editors läuft nach dem Ende weiter"
    exit 1
fi
