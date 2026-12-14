#!/usr/bin/env bash
# Gruppe: Editor, Animation: Zeitleiste (Schlüssel über die Raute, Rückgängig), Reiter eines Modells mit Abläufen (gespiegelt ableiten), Animationsgraph (Parameter im Inspektor umbenennen)
# Area: editor
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1
dir=build/check/editor_animation
project="$dir/project"
rm -rf "$dir"
mkdir -p "$project/scenes" "$project/assets/models" "$project/assets/animations"
cp assets/models/walker.glb "$project/assets/models/"
cp assets/animations/figure.animgraph "$project/assets/animations/"
printf 'title = Animation\nstart-scene = scenes/yard.scene\n' > "$project/project.game"
printf 'scene 1\n\nentity camera "Kamera"\n  transform position=0,1.6,3 rotation=-12,0,0\n  camera\n\n%s\n\n%s\n\n%s\n' \
    'entity gate "Tor"
  transform position=0,1.5,-6 scale=2,3,0.2' \
    'entity lamp "Lampe"
  transform position=2,2,0
  light color=1,0.9,0.8 power=40' \
    'entity show "Show"
  transform position=0,0,-3
  timeline path=scenes/yard.timeline' > "$project/scenes/yard.scene"
printf 'timeline 1\nscene scenes/yard.scene\nlength 4\nrate 30\ntrack gate transform.rotation\n%s\n' \
    '  key at=0 value=0,0,0 ease=linear
  key at=1 value=0,90,0' > "$project/scenes/yard.timeline"
export FEN_WRITE_DIR="$PWD/$dir/write"

expect "editor_animation: alle 10 Prüfungen bestanden" "$FEN_MAIN" --no-validation --editor "$project" \
    --script scripts/test_editor_animation.fnl --size 1280 720 --frames 3000
