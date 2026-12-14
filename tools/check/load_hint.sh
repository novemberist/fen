#!/usr/bin/env bash
# Gruppe: Ladehinweis mit leerem Shader-Cache: Editor mit Projekt, Materialeditor mit Knotenmaterial (spezialisierte Pipeline im Lauf) und ein Beispiel als Spiel (auch mit 4 Abtastungen und Pixelansicht, mit Szenenrechteck und Farbfilter) zeigen während des Ladens mehrere Bilder des Hinweises, und kein Bild legt mehr selbst eine Pipeline an (prepare_frame zieht alle vor)
# Area: render
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1
dir=build/check/load_hint
rm -rf "$dir"
mkdir -p "$dir"
export FEN_WRITE_DIR="$PWD/$dir/write"

# hint NAME ARGUMENTE …: startet mit eigenem, leerem Shader-Cache des Treibers (unter build/tmp, nicht im RAM) und
# verlangt die Zeile „Ladehinweis: n Bilder; Pipelines im Bild: 0“ mit n ≥ 2 (der Wartehaken zeichnet nach).
hint() {
    local name="$1" cache output status line
    shift
    cache="$PWD/build/tmp/check_load_hint_$name"
    rm -rf "$cache"
    mkdir -p "$cache"
    set +e
    output="$(MESA_SHADER_CACHE_DIR="$cache" "$FEN_MAIN" --no-validation "$@" 2>&1)"
    status=$?
    set -e
    rm -rf "$cache"
    line="$(grep -o 'Ladehinweis: [0-9]* Bilder; Pipelines im Bild: [0-9]*' <<< "$output" || true)"
    if [ "$status" -ne 0 ] || [[ ! "$line" =~ ^Ladehinweis:\ ([2-9]|[1-9][0-9]+)\ Bilder\;\ Pipelines\ im\ Bild:\ 0$ ]] \
        || [[ "$output" == *Skriptfehler* ]]; then
        printf '%s\n' "$output" | tail -20
        echo "FEHLER: $name: erwartet mindestens zwei Bilder des Ladehinweises und keine Pipeline im Bild (Status $status): ${line:-keine Zeile}"
        return 1
    fi
    echo "$name: $line"
}

cp -r examples/crystal_hunt "$dir/project"
hint editor --editor "$dir/project" --size 1280 720 --frames 30
hint courier_city --game examples/courier_city --frames 60
# variant NAME ZEILE: Kopie des Beispiels mit 4 Abtastungen, ZEILE (Fennel) nach dem Objektiv in init.
variant() {
    local name="$1" line="$2" copy="$dir/$1"
    cp -r examples/courier_city "$copy"
    echo "multisampling = 4" >> "$copy/project.game"
    if ! grep -q '^  (set-camera-lens 60 0.2 1200)$' "$copy/scripts/courier_city.fnl"; then
        echo "FEHLER: $name: Ankerzeile in examples/courier_city/scripts/courier_city.fnl fehlt"
        return 1
    fi
    sed -i "s|^  (set-camera-lens 60 0.2 1200)\$|&\n  $line|" "$copy/scripts/courier_city.fnl"
    hint "$name" --game "$copy" --frames 60
}
variant pixels "(engine.set-scene-pixels 320 180 :integer)"
variant vision "(engine.set-viewport 0 0 640 360) (engine.set-color-vision :deuteranopia)"
# Das Drehbuch des Materialeditors fügt Knoten ein: Die spezialisierte Pipeline entsteht mitten im Lauf.
mkdir -p "$dir/material/assets/materials"
printf 'title = Material probe\n' > "$dir/material/project.game"
printf 'material 1\ntitle "Probe"\n\nsurface base=0.8,0.62,0.45 rough=0.7 metal=0\nlayout surface=0,0 output=216,0\n' \
    > "$dir/material/assets/materials/probe.material"
printf 'material 1\nsurface base=0.5,0.5,0.5\nparam nosuch=2\n' > "$dir/material/assets/materials/broken.material"
hint material --editor "$dir/material" --script scripts/test_editor_material.fnl --size 1280 720 --frames 600
