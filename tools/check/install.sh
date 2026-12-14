#!/usr/bin/env bash
# Gruppe: Installation (build.sh install mit dem Programm des Prüflaufs): Beispiel und Editor starten über den Starter aus fremdem Verzeichnis, Bild gleich dem aus dem Checkout, Installation schreibgeschützt und unberührt, --version mit Commit und Profil (unbekannt ohne PROFILE), zweite Installation tauscht und behält die vorige; Gegenproben ohne Starter, mit anderem Schritt, ohne Installation
# Area: tools
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1
dir="$PWD/build/check/install"
[ ! -d "$dir" ] || chmod -R u+w "$dir"
rm -rf "$dir"
mkdir -p "$dir/away" "$dir/data" "$dir/cache"
# Fennel-Cache und Benutzerdaten in den Wegwerfordner; der Shader-Cache des Treibers bleibt, wo er ist.
export MESA_SHADER_CACHE_DIR="${XDG_CACHE_HOME:-$HOME/.cache}/mesa_shader_cache"
export XDG_CACHE_HOME="$dir/cache" XDG_DATA_HOME="$dir/data"
inst="$dir/inst"
fail() { echo "FEHLER: $*"; exit 1; }
# Die Installation ist schreibgeschützt; danach wieder löschbar machen, auch nach einem Fehler.
trap 'chmod -R u+w "$dir" 2> /dev/null' EXIT

# Gegenprobe: Liegt unter versions/ etwas Fremdes, installiert build.sh nicht und löscht nichts.
mkdir -p "$inst/versions" && echo Notiz > "$inst/versions/my-notes"
if env PROFILE=debug ./build.sh install --prefix "$inst" --program "$FEN_MAIN" > "$dir/foreign.log" 2>&1; then
    fail "Installation über fremdes versions/my-notes gelang"
fi
grep -q "my-notes gehört nicht zur Installation" "$dir/foreign.log" && [ "$(cat "$inst/versions/my-notes")" = Notiz ] \
    && [ ! -e "$inst/current" ] || fail "fremdes versions/my-notes: $(tail -1 "$dir/foreign.log")"
rm "$inst/versions/my-notes"
expect "Profil debug" env PROFILE=debug ./build.sh install --prefix "$inst" --program "$FEN_MAIN"
first="$(readlink "$inst/current")"
[ -z "$(find -L "$inst/current/" -perm /222 -print -quit)" ] || fail "Installation nicht schreibgeschützt"
version="$("$inst/bin/fen" --version)"
[[ "$version" =~ ^fen\ 0\.1\.0\ \(Commit\ [0-9a-f]+(-dirty)?,\ Profil\ debug\)$ ]] || fail "--version: $version"
grep -q "Calvin Rose" "$inst/current/vendor/fennel-LICENSE.txt" || fail "Lizenz von Fennel fehlt"
# Gegenprobe: ohne Installation (Wurzel des Checkouts) nennt --version keinen Commit.
[[ "$(FEN_ROOT="$PWD" "$FEN_MAIN" --version)" == "fen 0.1.0" ]] || fail "--version im Checkout nennt mehr als die Fassung"

cp -r examples/crystal_hunt "$dir/project"
rm -f "$dir/project"/scripts/test_*
touch "$dir/marker"
cd "$dir/away"
expect "Bildschirmfoto gespeichert" "$inst/bin/fen" "$dir/project" --no-validation --frames 60 --screenshot shot.png
expect "Bildschirmfoto gespeichert" "$inst/bin/fen" --editor ../project --no-validation --frames 30 --screenshot editor.png
# fen <projekt> --editor öffnet dasselbe Projekt (ohne Projektwahl): dasselbe Bild.
expect "Bildschirmfoto gespeichert" "$inst/bin/fen" ../project --editor --no-validation --frames 30 \
    --screenshot editor_positional.png
python3 "$ROOT/tools/check/compare_png.py" same editor_positional.png editor.png \
    || fail "fen <projekt> --editor zeigt anderes als fen --editor <projekt>"
# Der Packer der Installation baut nicht, nimmt ihr Programm und schreibt nicht in sie; das Paket startet.
cp -r ../project ../my_game
expect "Paket: $dir/package " "$inst/current/tools/package.sh" ../my_game "$dir/package"
cmp -s "$dir/package/my_game" "$inst/current/fen" || fail "Paket nimmt nicht das Programm der Installation"
"$dir/package/start.sh" --no-validation --frames 30 > package.log 2>&1 || fail "Paket aus der Installation startet nicht"
grep -q "main: 30 Frames gezeichnet" package.log && grep -q "^Modelle: .*, 0 Ersatz" package.log \
    && ! grep -q Skriptfehler package.log || fail "Paket aus der Installation: $(tail -3 package.log)"
# Gegenprobe: das Programm der Installation ohne Starter (ohne FEN_ROOT) findet aus fremdem Verzeichnis nichts.
if "$inst/current/fen" "$dir/project" --no-validation --frames 5 > without_root.log 2>&1; then
    fail "Start ohne FEN_ROOT aus fremdem Verzeichnis gelang"
fi
grep -q "build/scripts fehlt" without_root.log || fail "Start ohne FEN_ROOT: Meldung fehlt"
cd "$ROOT"
[ -z "$(find "$inst/versions" -newer "$dir/marker" -print -quit)" ] || fail "Lauf hat in die Installation geschrieben"
[ -n "$(find "$dir/cache/fen/fennel-cache" -type f -print -quit 2> /dev/null)" ] || fail "kein Fennel-Cache unter XDG_CACHE_HOME"

"$FEN_MAIN" --no-validation --game examples/crystal_hunt --frames 60 --screenshot-at 30 "$dir/checkout_30.png" \
    --screenshot "$dir/checkout.png" > "$dir/checkout.log" 2>&1 || fail "Lauf im Checkout gescheitert"
python3 tools/check/compare_png.py same "$dir/away/shot.png" "$dir/checkout.png"
# Gegenprobe: Das Bild eines anderen Schritts weicht ab.
if python3 tools/check/compare_png.py same "$dir/away/shot.png" "$dir/checkout_30.png" > /dev/null; then
    fail "Bildvergleich unterscheidet Schritt 30 nicht von Schritt 60"
fi

# Ohne PROFILE kennt build.sh das Profil eines übergebenen Programms nicht und behauptet keines.
expect "Profil unbekannt" env -u PROFILE ./build.sh install --prefix "$inst" --program "$FEN_MAIN"
second="$(readlink "$inst/current")"
[ "$second" != "$first" ] || fail "zweite Installation hat current nicht getauscht"
[ -x "$inst/$first/fen" ] || fail "zweite Installation hat die vorige entfernt"
expect ", Profil unbekannt)" "$inst/bin/fen" --version
# Eine dritte Installation entfernt die älteste und behält die vorige.
expect "Installiert: " env PROFILE=debug ./build.sh install --prefix "$inst" --program "$FEN_MAIN"
third="$(readlink "$inst/current")"
[ "$third" != "$second" ] && [ -x "$inst/$second/fen" ] && [ -x "$inst/$third/fen" ] && [ ! -e "$inst/$first" ] \
    || fail "dritte Installation: $(ls "$inst/versions")"
