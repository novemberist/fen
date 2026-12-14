#!/usr/bin/env bash
# Prüft ein Quellarchiv aus tools/release.sh vor der Veröffentlichung in frischen Podman-Containern; nicht im
# Prüflauf. Lädt die Basisbilder, Pakete aus den Paketquellen und fortran-fpm aus dem AUR.
#   tools/packaging_check.sh [--name präfix] build/release/fen-<version>.tar.gz [fedora] [arch]
# Je System: Bauabhängigkeiten nach Spec bzw. .SRCINFO in einen Container, als Zwischenbild festgehalten; darin der Bau
# (rpmbuild bzw. makepkg) mit --network none; dann Installation in einem frischen Container und als Benutzer ohne root:
# fen --version, Beispiel crystal_hunt offscreen mit lavapipe (Bild gegen das des Checkouts), fen package eines
# Beispiels und Start des Pakets; Paketdateien unverändert (rpm -V bzw. pacman -Qkk), nichts in die Installation
# geschrieben. Beim Arch-Bau muss makepkg --printsrcinfo gleich packaging/arch/.SRCINFO sein.
# Ausgaben: build/tmp/packaging_check.<präfix>.<system>/ (Protokolle, Pakete, Bilder), Zusammenfassung
# build/tmp/packaging_check.<präfix>.log. Container und Zwischenbilder heißen <präfix>-<PID>-… (Vorgabe fen-check)
# und werden am Ende entfernt, auch nach einem Fehler; nur sie, die Basisbilder bleiben.
set -euo pipefail
cd "$(dirname "$0")/.."
export LC_ALL=C
prefix=fen-check
if [ "${1:-}" = --name ]; then prefix="${2:?--name erwartet einen Präfix}"; shift 2; fi
archive="$(readlink -f "${1:?Aufruf: tools/packaging_check.sh [--name präfix] <archiv> [fedora] [arch]}")"
shift
systems=("$@")
[ "${#systems[@]}" -gt 0 ] || systems=(fedora arch)
name="$(basename "$archive" .tar.gz)"
version="${name#fen-}"
[[ "$name" =~ ^fen-[0-9]+\.[0-9]+\.[0-9]+$ ]] && [ -f "$archive" ] || { echo "Kein Archiv fen-x.y.z.tar.gz: $archive" >&2; exit 2; }
FEDORA_IMAGE=registry.fedoraproject.org/fedora:45
ARCH_IMAGE=docker.io/library/archlinux:latest
id="$prefix-$$"
results="$PWD/build/tmp/packaging_check.$prefix"
summary="$results.log"
mkdir -p build/tmp
: > "$summary"
say() { echo "$*" | tee -a "$summary"; }
containers=()
images=()
cleanup() {
    local item
    for item in "${containers[@]}"; do podman rm -f -i "$item" > /dev/null 2>&1 || true; done
    for item in "${images[@]}"; do podman rmi -f "$item" > /dev/null 2>&1 || true; done
}
trap cleanup EXIT
# box NAME SEKUNDEN [podman-run-Optionen …] BILD BEFEHL …: ein eigener Container mit Zeitgrenze; Name gemerkt.
box() {
    local box_name="$id-$1" seconds="$2"
    shift 2
    containers+=("$box_name")
    timeout "$seconds" podman run --name "$box_name" "$@"
}
# Pakete und Ladeumfang aus den Protokollen (dnf: „Total size of inbound packages“, pacman: „Total Download Size“).
downloads() { grep -hE "Total size of inbound packages|Total Download Size" "$@" 2> /dev/null | sed 's/^ *//' | sort | uniq -c || true; }

# Bild des Checkouts als Maß: dasselbe Beispiel, dieselben Schritte, Programm des Profils debug.
reference="$results.checkout.png"
main="$(PROFILE=debug FPM_COMMAND=run ./build.sh fen --runner echo 2> /dev/null | tail -1)"
SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1 timeout 120 "$main" --no-validation \
    --game examples/crystal_hunt --frames 60 --screenshot "$reference" > "$results.checkout.log" 2>&1 \
    || { echo "Bild des Checkouts gescheitert ($results.checkout.log)" >&2; exit 1; }
# Gegenprobe: Ein Bild mit schwarzem Feld muss als ungleich gelten, sonst sagt der Vergleich unten nichts.
python3 -I -c 'import sys; from PIL import Image, ImageDraw
image = Image.open(sys.argv[1]).convert("RGB"); ImageDraw.Draw(image).rectangle((0, 0, 199, 199), fill=(0, 0, 0))
image.save(sys.argv[2])' "$reference" "$results.altered.png"
if python3 tools/check/compare_png.py same "$results.altered.png" "$reference" > /dev/null; then
    echo "Gegenprobe: Bildvergleich hält ein verändertes Bild für gleich" >&2
    exit 1
fi

# Prüfung als Benutzer ohne root im Installationscontainer: test_user.sh <Engine-Wurzel> <Fassung>.
write_user_test() {
    cat > "$1/test_user.sh" <<'EOF'
#!/bin/bash
set -euo pipefail
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1 XDG_DATA_HOME="$HOME/.local/share"
root="$1" version="$2"
cd "$HOME"
fen --version | tee version.txt
grep -Eq "^fen ${version//./\\.} \(Commit [0-9a-f]+, Profil dist\)$" version.txt || { echo "FEHLER: --version"; exit 1; }
fen "$root/examples/crystal_hunt" --no-validation --frames 60 --screenshot "$HOME/shot.png" > run.log 2>&1 \
    || { tail -20 run.log; echo "FEHLER: Beispiel startet nicht"; exit 1; }
grep -q "^Modelle: .*, 0 Ersatz" run.log && ! grep -q Skriptfehler run.log || { tail -20 run.log; echo "FEHLER: Beispiel"; exit 1; }
grep -iE "llvmpipe|lavapipe|Gerät|device" run.log | head -3 || true
cp -r "$root/examples/crystal_hunt" "$HOME/crystal_hunt"
fen package "$HOME/crystal_hunt" "$HOME/package" > package.log 2>&1 || { tail -20 package.log; echo "FEHLER: fen package"; exit 1; }
tail -1 package.log
"$HOME/package/start.sh" --no-validation --frames 30 > package_run.log 2>&1 || { tail -20 package_run.log; echo "FEHLER: Paket startet nicht"; exit 1; }
grep -q "main: 30 Frames gezeichnet" package_run.log && grep -q "^Modelle: .*, 0 Ersatz" package_run.log \
    || { tail -20 package_run.log; echo "FEHLER: Paket"; exit 1; }
echo "Benutzerprüfung bestanden"
EOF
}

# Nach der Benutzerprüfung (als root): Ergebnisse nach /work, nichts in die Installation geschrieben.
ROOT_AFTER='cp /home/player/shot.png /home/player/*.log /home/player/version.txt /work/
written="$(find "$ROOT_DIR" -newer /marker -print -quit)"
[ -z "$written" ] || { echo "FEHLER: in die Installation geschrieben: $written"; exit 1; }'

check_image() {
    local out="$1"
    if python3 tools/check/compare_png.py same "$out/shot.png" "$reference"; then
        say "  Bild gleich dem des Checkouts"
    else
        say "  FEHLER: Bild weicht vom Checkout ab ($out/shot.png)"
        return 1
    fi
}

check_fedora() {
    local out="$results.fedora" start
    rm -rf "$out"
    mkdir -p "$out"
    cp "$archive" "$out/"
    tar -xzOf "$archive" "$name/packaging/rpm/fen.spec" > "$out/fen.spec"
    write_user_test "$out"
    # fortran-fpm liegt nicht in den Paketquellen von Fedora (COPR braucht dafür eine Zusatzquelle): Fehlt es dort,
    # setzt die Prüfung fpm des Rechners ein und baut mit rpmbuild --nodeps; jede andere fehlende Bauabhängigkeit
    # bleibt ein Fehler.
    command -v fpm > /dev/null || { say "  FEHLER: fpm fehlt auf dem Rechner (Ersatz für fortran-fpm, das Fedora nicht hat)"; return 1; }
    cp "$(command -v fpm)" "$out/fpm.host"
    start=$SECONDS
    box fedora-deps 1800 -v "$out:/work:Z" "$FEDORA_IMAGE" bash -euc '
        dnf -y install rpm-build dnf5-plugins
        dnf -y builddep --skip-unavailable /work/fen.spec
        missing=$(rpmspec -q --buildrequires /work/fen.spec | while read -r wanted; do
            rpm -q --whatprovides "$wanted" > /dev/null || echo "$wanted"; done)
        echo "Fehlende Bauabhängigkeiten: ${missing:-keine}"
        case "$missing" in
            "") ;;
            fortran-fpm) install -m 755 /work/fpm.host /usr/local/bin/fpm; touch /work/fpm_from_host ;;
            *) exit 1 ;;
        esac' > "$out/deps.log" 2>&1 || { tail -20 "$out/deps.log"; return 1; }
    podman commit -q "$id-fedora-deps" "localhost/$id-fedora-build" > /dev/null || return 1
    images+=("localhost/$id-fedora-build")
    podman rm "$id-fedora-deps" > /dev/null
    say "  Bauabhängigkeiten: $((SECONDS - start)) s"
    [ ! -e "$out/fpm_from_host" ] || say "  HINWEIS: fortran-fpm nicht in Fedora; fpm des Rechners, rpmbuild --nodeps"
    start=$SECONDS
    box fedora-build 3600 --rm --network none -v "$out:/work:Z" "localhost/$id-fedora-build" bash -euc "
        mkdir -p /root/rpmbuild/SOURCES && cp /work/$name.tar.gz /root/rpmbuild/SOURCES/
        rpmbuild -ba \$([ ! -e /work/fpm_from_host ] || echo --nodeps) /work/fen.spec
        cp /root/rpmbuild/RPMS/x86_64/fen-*.rpm /root/rpmbuild/SRPMS/fen-*.rpm /work/" > "$out/build.log" 2>&1 \
        || { tail -30 "$out/build.log"; return 1; }
    say "  rpmbuild ohne Netz: $((SECONDS - start)) s, $(cd "$out" && ls fen-*.rpm | tr '\n' ' ')"
    podman rmi -f "localhost/$id-fedora-build" > /dev/null
    start=$SECONDS
    box fedora-install 1800 --rm -v "$out:/work:Z" "$FEDORA_IMAGE" bash -euc "
        dnf -y install /work/fen-$version-*.x86_64.rpm mesa-vulkan-drivers util-linux
        useradd -m player && touch /marker
        runuser -l player -c 'bash /work/test_user.sh /usr/lib64/fen $version'
        ROOT_DIR=/usr/lib64/fen; $ROOT_AFTER
        rpm -V fen && echo 'rpm -V: sauber'" > "$out/install.log" 2>&1 \
        || { tail -30 "$out/install.log"; return 1; }
    say "  Installation und Prüfung: $((SECONDS - start)) s; $(grep -E '^Paket: |rpm -V' "$out/install.log" | tr '\n' ' ')"
    check_image "$out"
}

check_arch() {
    local out="$results.arch" start sum deps
    rm -rf "$out"
    mkdir -p "$out"
    cp "$archive" "$out/"
    sum="$(sha256sum "$archive" | cut -d' ' -f1)"
    # Wie release.sh: Prüfsumme statt SKIP.
    tar -xzOf "$archive" "$name/packaging/arch/PKGBUILD" | sed "s/^sha256sums=('SKIP')$/sha256sums=('$sum')/" \
        > "$out/PKGBUILD"
    tar -xzOf "$archive" "$name/packaging/arch/.SRCINFO" | sed "s/^\tsha256sums = SKIP$/\tsha256sums = $sum/" \
        > "$out/SRCINFO.expected"
    deps="$(sed -n 's/^\t\(make\)\{0,1\}depends = //p' "$out/SRCINFO.expected" | grep -vx fortran-fpm | sort -u | tr '\n' ' ')"
    write_user_test "$out"
    start=$SECONDS
    # fortran-fpm liegt im AUR: im Container aus dem Schnappschuss des AUR bauen (lädt dessen Quellarchiv).
    box arch-deps 3600 -v "$out:/work:Z" "$ARCH_IMAGE" bash -euc "
        pacman -Syu --noconfirm --needed base-devel $deps
        useradd -m builder
        cd /home/builder
        curl -fsSL -o fortran-fpm.tar.gz https://aur.archlinux.org/cgit/aur.git/snapshot/fortran-fpm.tar.gz
        tar -xzf fortran-fpm.tar.gz && chown -R builder fortran-fpm
        fpm_deps=\$(sed -n 's/^\t\(make\)\{0,1\}depends = //p' fortran-fpm/.SRCINFO | tr '\n' ' ')
        [ -z \"\$fpm_deps\" ] || pacman -S --noconfirm --needed \$fpm_deps
        runuser -l builder -c 'cd fortran-fpm && makepkg --noconfirm'
        pacman -U --noconfirm fortran-fpm/fortran-fpm-*.pkg.tar.zst
        rm -rf fortran-fpm fortran-fpm.tar.gz" > "$out/deps.log" 2>&1 \
        || { tail -20 "$out/deps.log"; return 1; }
    podman commit -q "$id-arch-deps" "localhost/$id-arch-build" > /dev/null || return 1
    images+=("localhost/$id-arch-build")
    podman rm "$id-arch-deps" > /dev/null
    say "  Bauabhängigkeiten samt fortran-fpm aus dem AUR: $((SECONDS - start)) s"
    start=$SECONDS
    box arch-build 3600 --rm --network none -v "$out:/work:Z" "localhost/$id-arch-build" bash -euc "
        mkdir /home/builder/fen && cp /work/PKGBUILD /work/$name.tar.gz /home/builder/fen/
        chown -R builder /home/builder/fen
        runuser -l builder -c 'cd fen && makepkg --printsrcinfo > SRCINFO && makepkg --noconfirm'
        cp /home/builder/fen/fen-*.pkg.tar.zst /home/builder/fen/SRCINFO /work/" > "$out/build.log" 2>&1 \
        || { tail -30 "$out/build.log"; return 1; }
    say "  makepkg ohne Netz: $((SECONDS - start)) s, $(cd "$out" && ls fen-*.pkg.tar.zst)"
    podman rmi -f "localhost/$id-arch-build" > /dev/null
    if ! diff -u "$out/SRCINFO.expected" "$out/SRCINFO" > "$out/srcinfo.diff"; then
        say "  FEHLER: packaging/arch/.SRCINFO weicht von makepkg --printsrcinfo ab ($out/srcinfo.diff)"
        return 1
    fi
    start=$SECONDS
    box arch-install 1800 --rm -v "$out:/work:Z" "$ARCH_IMAGE" bash -euc "
        pacman -Syu --noconfirm
        pacman -U --noconfirm /work/fen-$version-*.pkg.tar.zst
        pacman -S --noconfirm --needed vulkan-swrast
        useradd -m player && touch /marker
        runuser -l player -c 'bash /work/test_user.sh /usr/lib/fen $version'
        ROOT_DIR=/usr/lib/fen; $ROOT_AFTER
        pacman -Qkk fen && echo 'pacman -Qkk: sauber'" > "$out/install.log" 2>&1 \
        || { tail -30 "$out/install.log"; return 1; }
    say "  Installation und Prüfung: $((SECONDS - start)) s; $(grep -E '^Paket: |pacman -Qkk|altered' "$out/install.log" | tr '\n' ' ')"
    check_image "$out"
}

failed=()
for system in "${systems[@]}"; do
    case "$system" in fedora|arch) ;; *) echo "Unbekanntes System $system (fedora, arch)" >&2; exit 2 ;; esac
    say "$system:"
    started=$SECONDS
    if "check_$system"; then say "  bestanden ($((SECONDS - started)) s)"; else say "  GESCHEITERT"; failed+=("$system"); fi
    say "  geladen: $(downloads "$results.$system"/*.log | tr '\n' ';')"
done
say "Basisbilder: $(podman image inspect --format '{{.RepoTags}} {{.Size}}' "$FEDORA_IMAGE" "$ARCH_IMAGE" 2> /dev/null | tr '\n' ' ')"
if [ "${#failed[@]}" -eq 0 ]; then say "packaging_check BESTANDEN ($archive)"; exit 0; fi
say "packaging_check GESCHEITERT: ${failed[*]}"
exit 1
