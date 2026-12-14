#!/usr/bin/env bash
# Gruppe: Paket eines Projekts (tools/package.sh mit dem Programm des Prüflaufs): Crystal Hunt packt, startet aus / mit Bild gleich dem aus dem Projekt, ein Projekt außerhalb des Repos schreibt schreibgeschützt nur in den Benutzerordner, Courier City packt über fen package und startet gepackt, Lizenz von fortran-sdl3 im Paket; Gegenproben ohne Asset, ohne scenes/, ohne FEN_ROOT, ohne FEN_WRITE_DIR, über fremden Ordner; Selbsttest des Packers
# Area: tools
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1
# Leerzeichen im Pfad des Wegwerfordners: Packer, Starter und Engine nehmen Pfade ganz.
[ ! -d build/check/package ] || chmod -R u+w build/check/package
rm -rf build/check/package
dir="$PWD/build/check/package/mit leerzeichen"
mkdir -p "$dir/data"
export XDG_DATA_HOME="$dir/data"
# Ein schreibgeschütztes Paket wieder löschbar machen, auch nach einem Fehler.
trap 'chmod -R u+w "$dir" 2> /dev/null' EXIT
fail() { echo "FEHLER: $*"; exit 1; }
# run LOG BEFEHL …: startet aus / und hält die Ausgabe in LOG; der Status geht an den Aufrufer.
run() {
    local log="$1"
    shift
    (cd / && "$@") > "$log" 2>&1
}
# clean LOG: kein Skriptfehler, keine Meldung einer Szenendatei, kein Ersatz für Modelle und Texturen.
clean() {
    ! grep -E "Skriptfehler|Szenendatei:|nicht ladbar" "$1" | grep -v " 0 nicht ladbar" || fail "$1: Fehler oben"
    [ "$(grep -c ", 0 Ersatz" "$1")" = 2 ] || fail "$1: Ersatz statt Modellen oder Texturen"
}
# foreign PAKET: Dateien im Paket, die sein MANIFEST.txt nicht nennt (dort Geschriebenes).
foreign() {
    python3 -c 'import sys; sys.path.insert(0, "tools"); from pathlib import Path
from package_project import foreign_files; print(*foreign_files(Path(sys.argv[1])))' "$1"
}

expect "Selbsttest bestanden" python3 tools/test_package_project.py

# Crystal Hunt packen: Manifest stimmt, Größen unter den Grenzen (das Programm des Prüflaufs ist ein Debug-Bau und zählt
# nicht).
pkg="$dir/crystal_hunt"
expect "Paket: $pkg " tools/package.sh examples/crystal_hunt "$pkg" --program "$FEN_MAIN"
python3 - "$pkg" <<'PYTHON' || fail "Manifest oder Größen des Pakets"
import hashlib, sys
from pathlib import Path
sys.path.insert(0, 'tools')
from package_project import MARKER, check_sizes
root = Path(sys.argv[1])
lines = (root / 'MANIFEST.txt').read_text().splitlines()
assert lines[0] == MARKER, lines[0]
listed = {line[66:]: line[:64] for line in lines[3:]}
files = {str(p.relative_to(root)) for p in root.rglob('*') if p.is_file()} - {'MANIFEST.txt'}
assert set(listed) == files, set(listed) ^ files
for name, digest in listed.items():
    assert hashlib.sha256((root / name).read_bytes()).hexdigest() == digest, name
check_sizes(root, 'crystal_hunt', skip=('Programm',))
PYTHON
# Die Lizenz der statisch gebundenen fortran-sdl3 steht wörtlich in LICENSE.md und damit unter licenses/ des Pakets.
# Gegenprobe: dieselbe Prüfung mit einem veränderten Text der Bindung (ein Wort anders) scheitert.
python3 - "$pkg" <<'PYTHON' || fail "Lizenz von fortran-sdl3"
import sys
from pathlib import Path
def carried(text):
    """Ob der Lizenztext der Bindung in LICENSE.md und im Paket steht."""
    return text in Path('LICENSE.md').read_text() and text in (Path(sys.argv[1]) / 'licenses/LICENSE.md').read_text()
text = next(Path('build/dependencies/fortran-sdl3').glob('LICEN[CS]E*')).read_text().strip()
assert carried(text), 'Text der Bindung fehlt in LICENSE.md oder im Paket'
changed = text.replace('Permission to use', 'Permission to sell', 1)
assert changed != text and not carried(changed), 'Gegenprobe: veränderter Text gilt als vorhanden'
PYTHON

# Start aus / ohne den Checkout; Bild gleich dem aus dem Projekt (gleiche Schritte), im Paket entsteht nichts.
run "$dir/package.log" "$pkg/start.sh" --no-validation --frames 120 --screenshot "$dir/package.png" || fail "Paket startet nicht"
grep -q "main: 120 Frames gezeichnet" "$dir/package.log" || fail "Paket: keine 120 Bilder"
clean "$dir/package.log"
expect "Bildschirmfoto gespeichert" "$FEN_MAIN" --no-validation --game examples/crystal_hunt --frames 120 --screenshot "$dir/project.png"
python3 tools/check/compare_png.py same "$dir/package.png" "$dir/project.png" || fail "Paket zeigt ein anderes Bild als das Projekt"
[ -z "$(foreign "$pkg")" ] || fail "Im Paket entstand: $(foreign "$pkg")"
# Gegenprobe: Fehlt dem Paket ein Modell, meldet es Ersatz, und das Bild weicht ab.
mv "$pkg/project/crystal_hunt/assets/models/crystal.glb" "$dir/aside.glb"
run "$dir/missing.log" "$pkg/start.sh" --no-validation --frames 120 --screenshot "$dir/missing.png" || true
mv "$dir/aside.glb" "$pkg/project/crystal_hunt/assets/models/crystal.glb"
! grep -q ", 0 Ersatz" <(grep "^Modelle:" "$dir/missing.log") || fail "Gegenprobe: Paket ohne Modell meldet keinen Ersatz"
! python3 tools/check/compare_png.py same "$dir/missing.png" "$dir/project.png" > /dev/null || fail "Gegenprobe: Bild ohne Modell gleich"
# Gegenprobe: ohne scenes/ meldet das Paket die fehlende Szenendatei.
mv "$pkg/project/crystal_hunt/scenes" "$dir/scenes_aside"
run "$dir/no_scenes.log" "$pkg/start.sh" --no-validation --frames 5 || true
mv "$dir/scenes_aside" "$pkg/project/crystal_hunt/scenes"
grep -q "Szenendatei: scenes/arena.scene: lässt sich nicht öffnen" "$dir/no_scenes.log" || fail "Gegenprobe: ohne scenes/ keine Meldung"
# Gegenprobe: das Programm ohne Starter (ohne FEN_ROOT) findet aus / nichts und scheitert sichtbar.
if run "$dir/no_root.log" "$pkg/crystal_hunt" --release --game "$pkg/project/crystal_hunt" --frames 5; then
    fail "Gegenprobe: Start ohne FEN_ROOT aus / gelang"
fi
grep -q "build/scripts fehlt" "$dir/no_root.log" || fail "Gegenprobe: Start ohne FEN_ROOT ohne Meldung"
# Gegenprobe: Packen über einen fremden Ordner ohne Marke wird abgewiesen, der Ordner bleibt.
mkdir "$dir/foreign" && echo keep > "$dir/foreign/keep"
if tools/package.sh examples/crystal_hunt "$dir/foreign" --program "$FEN_MAIN" > "$dir/foreign.log" 2>&1; then
    fail "Gegenprobe: fremder Ordner überschrieben"
fi
grep -q "kein eigenes Paket" "$dir/foreign.log" && [ "$(ls "$dir/foreign")" = keep ] || fail "Gegenprobe: fremder Ordner"

# Ein Projekt außerhalb des Repos schreibt im dritten Schritt ein Foto und einen Spielstand. Beschreibbar und
# schreibgeschützt landen beide im Benutzerordner, im Paket entsteht nichts.
mkdir -p "$dir/elsewhere/probe_writes/scripts"
printf 'title = Probe\nscript = scripts/probe_writes.fnl\n' > "$dir/elsewhere/probe_writes/project.game"
cat > "$dir/elsewhere/probe_writes/scripts/probe_writes.fnl" <<'FENNEL'
(local view (require :engine_view))
(local saves (require :engine_saves))
(var steps 0)
(fn _G.update [_dt]
  (set steps (+ steps 1))
  (when (= steps 3)
    (view.screenshot "probe.png")
    (let [file (io.open (.. (saves.save-directory "slot" true) "probe.save") "w")]
      (file:write "probe\n")
      (file:close))))
FENNEL
probe="$dir/probe_writes"
expect "Paket: $probe " tools/package.sh "$dir/elsewhere/probe_writes" "$probe" --program "$FEN_MAIN"
user="$dir/data/fen/userdata/probe_writes"
run "$dir/writable.log" "$probe/start.sh" --no-validation --frames 6 || { tail -5 "$dir/writable.log"; fail "Paket startet nicht"; }
[ -z "$(foreign "$probe")" ] || fail "Im beschreibbaren Paket entstand: $(foreign "$probe")"
rm -rf "$user"
chmod -R a-w "$probe"
run "$dir/readonly.log" "$probe/start.sh" --no-validation --frames 6 || { tail -5 "$dir/readonly.log"; fail "schreibgeschütztes Paket startet nicht"; }
chmod -R u+w "$probe"
[ -f "$user/screenshots/probe.png" ] && [ -f "$user/saves/slot/probe.save" ] || fail "Foto oder Spielstand nicht im Benutzerordner"
[ -z "$(foreign "$probe")" ] || fail "Im Paket entstand: $(foreign "$probe")"
# Gegenprobe: ohne FEN_WRITE_DIR (Programm mit FEN_ROOT, aber ohne Starter) schreibt der Lauf in das beschreibbare
# Paket, und die Probe oben sähe es.
run "$dir/no_write_dir.log" env FEN_ROOT="$probe" "$probe/probe_writes" --release --game "$probe/project/probe_writes" \
    --no-validation --frames 6 || fail "Gegenprobe ohne FEN_WRITE_DIR startet nicht"
[ -n "$(foreign "$probe")" ] || fail "Gegenprobe: ohne FEN_WRITE_DIR entstand im Paket nichts"

# Courier City (Nachladen der Welt, Klang) packt über fen package (Packer des Checkouts, eigenes Programm) und startet
# gepackt.
city="$dir/courier_city"
expect "Paket: $city " "$FEN_MAIN" package examples/courier_city "$city"
cmp -s "$city/courier_city" "$FEN_MAIN" || fail "fen package nimmt nicht das eigene Programm"
run "$dir/city.log" "$city/start.sh" --no-validation --frames 60 || fail "Courier City startet gepackt nicht"
grep -q "main: 60 Frames gezeichnet" "$dir/city.log" || fail "Courier City: keine 60 Bilder"
clean "$dir/city.log"
echo "ok: Pakete starten aus /, Bild gleich dem Projekt, Schreiben nur in den Benutzerordner"
