#!/usr/bin/env bash
# Gruppe: Editor, Rahmen und Projekt: Sprachschlüssel, Projektwahl ohne Projekt, Neues Projekt anlegen und starten, Handbuch; Projekt öffnen (Baum, Dateien, Menü, Befehle), Eintrag duplizieren, Speichern schreibt die Szene, Rückgängig, Papierkorb und neues Skript, Beenden mit Rückfrage (Bild gegen Referenz)
# Area: editor
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1
dir=build/check/editor_frame
rm -rf "$dir"
mkdir -p "$dir"
cp -r examples/crystal_hunt "$dir/project"
# Eigene Schreibwurzel: Einstellungen und „Zuletzt geöffnet“ des Editors bleiben unberührt.
export FEN_WRITE_DIR="$PWD/$dir/write"
# Eigener Papierkorb (Freedesktop): Das Drehbuch löscht eine Datei des Projekts.
export XDG_DATA_HOME="$PWD/$dir/xdg"
mkdir -p "$XDG_DATA_HOME/Trash/files" "$XDG_DATA_HOME/Trash/info"

expect "editor_chooser: alle 14 Prüfungen bestanden" "$FEN_MAIN" --no-validation --editor \
    --script scripts/test_editor_chooser.fnl --size 1280 720 --frames 20000
# Das neu angelegte Projekt startet als Spiel ohne Skriptfehler.
output="$("$FEN_MAIN" --no-validation --game "$dir/new/demo" --frames 3 2>&1)" || true
if [[ "$output" != *"main: 3 Frames gezeichnet"* ]] || [[ "$output" == *"Skriptfehler"* ]]; then
    printf '%s\n' "$output" | tail -20
    echo "FEHLER: das neue Projekt $dir/new/demo startet nicht sauber"
    exit 1
fi
expect "editor_frame: alle 31 Prüfungen bestanden" "$FEN_MAIN" --no-validation --editor "$dir/project" \
    --script scripts/test_editor_frame.fnl --size 1280 720 --frames 2000 --screenshot "$dir/editor.png"
python3 tools/check/compare_png.py same "$dir/editor.png" test/reference/editor_frame.png
