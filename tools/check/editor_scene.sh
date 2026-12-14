#!/usr/bin/env bash
# Gruppe: Editor, Szene: Knoten im Baum wählen, mit dem Griff verschieben, Rückgängig, Feld einer Komponente setzen, Speichern; Umgebung öffnen, Farbe setzen, Rückgängig, Quelltext; kleine Szene backen (Bild gegen Referenz)
# Area: editor
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1
dir=build/check/editor_scene
rm -rf "$dir"
mkdir -p "$dir"
cp -r examples/crystal_hunt "$dir/project"
# Kleine Szene zum Backen: Lichtgitter und Reflexionsprobe über Boden und Kiste.
cat > "$dir/project/scenes/bake_room.scene" <<'SCENE'
scene 1

entity ground "Boden"
  transform position=0,-0.75,0
  model path=assets/models/ground.glb

entity box "Kiste"
  model path=assets/models/glass_box.glb

entity grid "Lichtgitter"
  transform position=0,0.5,0 scale=4,2,4
  probes spacing=2

entity mirror "Spiegelprobe"
  transform position=0,0.5,0 scale=4,2,4
  reflection-probe resolution=32
SCENE
# Eigene Schreibwurzel: Einstellungen und „Zuletzt geöffnet“ des Editors bleiben unberührt.
export FEN_WRITE_DIR="$PWD/$dir/write"

expect "editor_scene: alle 30 Prüfungen bestanden" "$FEN_MAIN" --no-validation --editor "$dir/project" \
    --script scripts/test_editor_scene.fnl --size 1280 720 --frames 20000 --screenshot "$dir/editor.png"
python3 tools/check/compare_png.py same "$dir/editor.png" test/reference/editor_scene.png
