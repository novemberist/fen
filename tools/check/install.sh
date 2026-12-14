#!/usr/bin/env bash
# Gruppe: Installation (build.sh install mit dem Programm des Prüflaufs): Beispiel (auch als project.game) und Editor starten über den Starter aus fremdem Verzeichnis, Bild gleich dem aus dem Checkout, Installation schreibgeschützt und unberührt, auch beschreibbar, --version mit Commit und Profil (unbekannt ohne PROFILE), Commit aus COMMIT unter fremdem Git-Repo, fen package, Lizenzen, zweite Installation tauscht und behält die vorige; Gegenproben ohne Starter, mit anderem Schritt, ohne Installation, ohne COMMIT, mit build.sh, ohne Packer; systemweite Ablage (--system) mit Starter, Menüeintrag, MIME-Typ und metainfo, Gegenproben nicht leere Wurzel und fremder Starter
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
# refused TEXT BEFEHL …: Der Befehl muss scheitern und TEXT melden.
refused() {
    local wanted="$1" output
    shift
    if output="$("$@" 2>&1)"; then fail "gelang: $*"; fi
    [[ "$output" == *"$wanted"* ]] || { printf '%s\n' "$output" | tail -5; fail "erwartet „$wanted“: $*"; }
}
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
# Die Fassung steht nur in fpm.toml (build.sh liest sie ebenso).
fen_version="$(sed -n 's/^version *= *"\([^"]*\)".*$/\1/p' fpm.toml | head -n 1)"
version="$("$inst/bin/fen" --version)"
[[ "$version" =~ ^fen\ ${fen_version//./\\.}\ \(Commit\ [0-9a-f]+(-dirty)?,\ Profil\ debug\)$ ]] || fail "--version: $version"
grep -q "Calvin Rose" "$inst/current/vendor/fennel-LICENSE.txt" || fail "Lizenz von Fennel fehlt"
grep -q "Philipp Engel" "$inst/current/LICENSE.md" || fail "Lizenz von fortran-sdl3 fehlt in der Installation"
# Gegenprobe: ohne Installation (Wurzel des Checkouts) nennt --version keinen Commit.
[[ "$(FEN_ROOT="$PWD" "$FEN_MAIN" --version)" == "fen $fen_version" ]] \
    || fail "--version im Checkout nennt mehr als die Fassung"

cp -r examples/crystal_hunt "$dir/project"
rm -f "$dir/project"/scripts/test_*
touch "$dir/marker"
cd "$dir/away"
# Die Projektdatei steht für ihren Ordner (fen <…/project.game>); das Bild vergleicht unten mit dem Checkout.
expect "Bildschirmfoto gespeichert" "$inst/bin/fen" "$dir/project/project.game" --no-validation --frames 60 \
    --screenshot shot.png
# Gegenprobe: eine andere Datei ist kein Projekt.
refused "SOURCES.md/project.game fehlt" "$inst/bin/fen" ../project/SOURCES.md --no-validation --frames 5
expect "Bildschirmfoto gespeichert" "$inst/bin/fen" --editor ../project --no-validation --frames 30 --screenshot editor.png
# fen <projekt> --editor und fen --editor <…/project.game> öffnen dasselbe Projekt (ohne Projektwahl): dasselbe Bild.
expect "Bildschirmfoto gespeichert" "$inst/bin/fen" ../project --editor --no-validation --frames 30 \
    --screenshot editor_positional.png
python3 "$ROOT/tools/check/compare_png.py" same editor_positional.png editor.png \
    || fail "fen <projekt> --editor zeigt anderes als fen --editor <projekt>"
expect "Bildschirmfoto gespeichert" "$inst/bin/fen" --editor ../project/project.game --no-validation --frames 30 \
    --screenshot editor_file.png
python3 "$ROOT/tools/check/compare_png.py" same editor_file.png editor.png \
    || fail "fen --editor <…/project.game> zeigt anderes als fen --editor <projekt>"
# fen package nimmt den Packer der Installation: Er baut nicht, nimmt ihr Programm und schreibt nicht in sie; das
# Paket startet und trägt die Lizenz von fortran-sdl3.
cp -r ../project ../my_game
expect "Paket: $dir/package " "$inst/bin/fen" package ../my_game "$dir/package"
cmp -s "$dir/package/my_game" "$inst/current/fen" || fail "Paket nimmt nicht das Programm der Installation"
grep -q "Philipp Engel" "$dir/package/licenses/LICENSE.md" || fail "Lizenz von fortran-sdl3 fehlt im Paket"
# Gegenprobe: Eine Wurzel ohne Packer (ein Paket) packt nicht.
refused "tools/package.sh fehlt" env FEN_ROOT="$dir/package" "$dir/package/my_game" package ../my_game "$dir/package2"
[ ! -e "$dir/package2" ] || fail "fen package ohne Packer hat geschrieben"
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
# Die dritte Installation kommt aus einem Quellbaum ohne .git mit Datei COMMIT unter einem fremden Git-Repo (wie ein
# entpacktes Archiv im Klon eines Paketbaus): build/version nennt nur den Commit aus COMMIT, ohne -dirty. Der Baum
# besteht aus festen Verweisen auf das, was build.sh install liest, statt aus Kopien.
outer="$dir/outer"
tree="$outer/fen-source"
mkdir -p "$tree/build"
git -C "$outer" init -q
git -C "$outer" -c user.name=probe -c user.email=probe@invalid -c core.hooksPath=/dev/null -c commit.gpgsign=false \
    commit -q --allow-empty -m probe
cp -al build.sh scripts assets examples docs tools README.md LICENSE.md "$tree/"
[ ! -d vendor ] || cp -al vendor "$tree/"
cp -al build/scripts build/shaders build/editor "$tree/build/"
commit="$(git rev-parse HEAD)"
main="$(readlink -f "$FEN_MAIN")"
echo "$commit" > "$tree/COMMIT"
expect "Installiert: " env PROFILE=debug "$tree/build.sh" install --prefix "$inst" --program "$main"
[ "$(cat "$inst/current/build/version")" = "Commit ${commit:0:12}, Profil debug" ] \
    || fail "Installation mit COMMIT: $(cat "$inst/current/build/version")"
# Eine dritte Installation entfernt die älteste und behält die vorige.
third="$(readlink "$inst/current")"
[ "$third" != "$second" ] && [ -x "$inst/$second/fen" ] && [ -x "$inst/$third/fen" ] && [ ! -e "$inst/$first" ] \
    || fail "dritte Installation: $(ls "$inst/versions")"
# Gegenprobe: Ohne COMMIT fragt build.sh Git und bekommt das fremde Repo (anderer Commit, nicht verfolgte Dateien).
rm "$tree/COMMIT"
expect "-dirty, Profil debug" env PROFILE=debug "$tree/build.sh" install --prefix "$inst" --program "$main"
[[ "$(cat "$inst/current/build/version")" == "Commit $(git -C "$outer" rev-parse --short=12 HEAD)-dirty, Profil debug" ]] \
    || fail "Gegenprobe ohne COMMIT: $(cat "$inst/current/build/version")"

# Auch eine beschreibbare Installation (root, eigene) wird nicht beschrieben: build/version ohne build.sh genügt.
version="$(readlink -f "$inst/current")"
chmod -R u+w "$version"
touch "$dir/marker"
cd "$dir/away"
expect "main: 5 Frames gezeichnet" "$inst/bin/fen" "$version/examples/crystal_hunt" --no-validation --frames 5
[ -z "$(find "$version" -newer "$dir/marker" -print -quit)" ] \
    || fail "Lauf hat in die beschreibbare Installation geschrieben: $(find "$version" -newer "$dir/marker" | head -3)"
# Gegenprobe: Mit build.sh gilt dieselbe Wurzel als Checkout, und der Lauf schreibt in sie.
touch "$version/build.sh" "$dir/marker"
expect "main: 5 Frames gezeichnet" "$inst/bin/fen" "$version/examples/crystal_hunt" --no-validation --frames 5
[ -n "$(find "$version" -newer "$dir/marker" -print -quit)" ] || fail "Gegenprobe: Lauf im Checkout schrieb nichts"
cd "$ROOT"

# Systemweite Ablage für Paketbauer (--system): flach unter <libdir>/fen, Starter mit eingeschriebener Wurzel, Menü,
# Symbol, MIME-Typ, AppStream; nicht schreibgeschützt, ohne versions/. DESTDIR / installiert an Ort und Stelle.
sys="$dir/sys"
expect "Installiert: $sys/lib/fen " env PROFILE=debug ./build.sh install --system --destdir / --libdir "$sys/lib" \
    --prefix "$sys/usr" --program "$FEN_MAIN"
share="$sys/usr/share"
for file in "$sys/lib/fen/fen" "$sys/lib/fen/build/version" "$sys/lib/fen/tools/package.sh" \
    "$share/applications/io.github.novemberist.fen.desktop" "$share/mime/packages/io.github.novemberist.fen.xml" \
    "$share/icons/hicolor/scalable/apps/io.github.novemberist.fen.svg" \
    "$share/metainfo/io.github.novemberist.fen.metainfo.xml"; do
    [ -f "$file" ] || fail "--system: $file fehlt"
done
[ ! -e "$sys/lib/fen/versions" ] && [ ! -e "$sys/lib/fen/current" ] && [ -w "$sys/lib/fen/assets" ] \
    || fail "--system: Ablage nicht flach oder schreibgeschützt"
grep -qxF "FEN_ROOT='$sys/lib/fen' exec '$sys/lib/fen/fen' \"\$@\"" "$sys/usr/bin/fen" \
    || fail "--system: Starter ohne eingeschriebene Wurzel"
grep -qx 'Exec=fen --editor %f' "$share/applications/io.github.novemberist.fen.desktop" \
    && grep -q '<glob pattern="project.game"' "$share/mime/packages/io.github.novemberist.fen.xml" \
    && grep -q "<release version=\"$fen_version\"" "$share/metainfo/io.github.novemberist.fen.metainfo.xml" \
    || fail "--system: Menüeintrag, MIME-Typ oder metainfo passen nicht"
if command -v desktop-file-validate > /dev/null; then
    desktop-file-validate "$share/applications/io.github.novemberist.fen.desktop" || fail "--system: .desktop ungültig"
else
    echo "Hinweis: desktop-file-validate fehlt, Menüeintrag nicht geprüft"
fi
if command -v appstream-util > /dev/null; then
    appstream-util validate-relax --nonet "$share/metainfo/io.github.novemberist.fen.metainfo.xml" > /dev/null \
        || fail "--system: metainfo ungültig"
else
    echo "Hinweis: appstream-util fehlt, metainfo nicht geprüft"
fi
[[ "$("$sys/usr/bin/fen" --version)" =~ ^fen\ ${fen_version//./\\.}\ \(Commit\ [0-9a-f]+(-dirty)?,\ Profil\ debug\)$ ]] \
    || fail "--system: --version"
touch "$dir/marker"
cd "$dir/away"
# Die Projektdatei als Argument wie beim Doppelklick (--editor …/project.game prüft der Benutzerweg oben).
expect "Bildschirmfoto gespeichert" "$sys/usr/bin/fen" ../project/project.game --no-validation --frames 60 \
    --screenshot shot_system.png
python3 "$ROOT/tools/check/compare_png.py" same shot_system.png "$dir/checkout.png" || fail "--system: Bild weicht ab"
cd "$ROOT"
[ -z "$(find "$sys" -newer "$dir/marker" -print -quit)" ] || fail "--system: Lauf hat in die Installation geschrieben"
# Gegenprobe: Eine zweite Installation in dieselbe, nicht leere Wurzel schreibt nichts.
refused "ist nicht leer; nichts geschrieben" env PROFILE=debug ./build.sh install --system --destdir / \
    --libdir "$sys/lib" --prefix "$sys/usr" --program "$FEN_MAIN"
[ -z "$(find "$sys" -newer "$dir/marker" -print -quit)" ] || fail "--system: Gegenprobe hat geschrieben"
# Gegenprobe: Einen fremden Starter ersetzt --system nicht.
mkdir -p "$dir/sys2/usr/bin" && echo fremd > "$dir/sys2/usr/bin/fen"
refused "stammt nicht von build.sh; nichts geschrieben" env PROFILE=debug ./build.sh install --system --destdir / \
    --libdir "$dir/sys2/lib" --prefix "$dir/sys2/usr" --program "$FEN_MAIN"
[ "$(cat "$dir/sys2/usr/bin/fen")" = fremd ] && [ ! -e "$dir/sys2/lib" ] || fail "--system: fremder Starter ersetzt"
