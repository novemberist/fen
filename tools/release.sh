#!/usr/bin/env bash
# Quellarchiv einer Veröffentlichung, ohne Netz: tools/release.sh <version>
# Prüft: Tag v<version> zeigt auf HEAD, der Arbeitsbaum ist sauber, die Fassung in fpm.toml, packaging/rpm/fen.spec,
# packaging/arch/PKGBUILD, packaging/arch/.SRCINFO und die neueste <release> der metainfo ist <version>; die Bindung
# fortran-sdl3 liegt im Bau-Cache build/dependencies/fortran-sdl3 auf dem Commit aus fpm.toml.
# Schreibt nach build/release/:
#   fen-<version>.tar.gz   git archive des Tags unter fen-<version>/, dazu COMMIT und vendor/fortran-sdl3 (samt Lizenz);
#                          fpm.toml dort mit path = "vendor/fortran-sdl3", damit Paketbauer ohne Netz bauen
#   SHA256SUMS             Prüfsumme des Archivs
#   aur/PKGBUILD, aur/.SRCINFO   mit der Prüfsumme statt SKIP, für das AUR-Repo
# Ablauf der Veröffentlichung: docs/intern/verteilung.md
set -euo pipefail
cd "$(dirname "$0")/.."
umask 022
export LC_ALL=C
die() { echo "release.sh: $*" >&2; exit 1; }
version="${1:-}"
[[ "$version" =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]] || die "Aufruf: tools/release.sh <x.y.z>"
tag="v$version"
name="fen-$version"

# Tag, HEAD, sauberer Baum.
git rev-parse -q --verify "refs/tags/$tag" > /dev/null || die "Tag $tag fehlt (git tag -a $tag)"
commit="$(git rev-parse "$tag^{commit}")"
[ "$commit" = "$(git rev-parse HEAD)" ] || die "Tag $tag zeigt nicht auf HEAD"
[ -z "$(git status --porcelain)" ] || die "Arbeitsbaum nicht sauber (git status)"

# Eine Fassung überall: fpm.toml, Spec, PKGBUILD, .SRCINFO, metainfo.
check_version() {
    local file="$1" found="$2"
    [ "$found" = "$version" ] || die "$file nennt Fassung „$found“ statt $version"
}
check_version fpm.toml "$(sed -n 's/^version *= *"\([^"]*\)".*$/\1/p' fpm.toml | head -n 1)"
check_version packaging/rpm/fen.spec "$(sed -n 's/^Version: *\([^ ]*\)$/\1/p' packaging/rpm/fen.spec)"
check_version packaging/arch/PKGBUILD "$(sed -n 's/^pkgver=\(.*\)$/\1/p' packaging/arch/PKGBUILD)"
check_version packaging/arch/.SRCINFO "$(sed -n 's/^\tpkgver = \(.*\)$/\1/p' packaging/arch/.SRCINFO)"
metainfo=packaging/linux/io.github.novemberist.fen.metainfo.xml
check_version "$metainfo" "$(grep -o '<release version="[^"]*"' "$metainfo" | head -n 1 | cut -d'"' -f2)"
# Neue Fassung: Paketstand 1 und ein Eintrag im %changelog der Spec.
grep -qx 'Release: *1%{?dist}' packaging/rpm/fen.spec || die "packaging/rpm/fen.spec: Release ist nicht 1%{?dist}"
grep -qE "^\* .* - $version-1\$" packaging/rpm/fen.spec || die "packaging/rpm/fen.spec: kein %changelog-Eintrag $version-1"
grep -qx 'pkgrel=1' packaging/arch/PKGBUILD && grep -qx '	pkgrel = 1' packaging/arch/.SRCINFO \
    || die "packaging/arch: pkgrel ist nicht 1"
for file in packaging/arch/PKGBUILD packaging/arch/.SRCINFO; do
    [ "$(grep -cE "^(sha256sums=\('SKIP'\)|	sha256sums = SKIP)$" "$file")" = 1 ] \
        || die "$file: Prüfsumme muss im Repo SKIP sein (release.sh setzt sie)"
done

# Bindung aus dem Bau-Cache: ein eigenes Git-Repo (sonst fände git -C das Repo der Engine) mit dem festen Commit.
sdl3=build/dependencies/fortran-sdl3
rev="$(sed -n 's/^fortran-sdl3 *= *{.*rev *= *"\([0-9a-f]\{40\}\)".*$/\1/p' fpm.toml)"
[ -n "$rev" ] || die "fpm.toml: keine Zeile fortran-sdl3 mit rev (40 Zeichen)"
[ -e "$sdl3/.git" ] && [ "$(git -C "$sdl3" rev-parse --show-toplevel)" = "$(cd "$sdl3" && pwd -P)" ] \
    || die "$sdl3 fehlt oder ist kein Git-Repo (erst ./build.sh)"
git -C "$sdl3" cat-file -e "$rev^{commit}" 2> /dev/null || die "$sdl3 kennt Commit $rev nicht"

work="build/tmp/release.$$"
rm -rf "$work"
mkdir -p "$work" build/release
archive="build/release/$name.tar.gz"
trap 'rm -rf "$work" "$archive.tmp"' EXIT
git archive --format=tar --prefix="$name/" "$tag" | tar -x -C "$work"
git -C "$sdl3" archive --format=tar --prefix="$name/vendor/fortran-sdl3/" "$rev" | tar -x -C "$work"
[ -s "$work/$name/vendor/fortran-sdl3/LICENCE" ] || die "Lizenz der Bindung (LICENCE) fehlt in $rev"
echo "$commit" > "$work/$name/COMMIT"
# Die Git-Angabe der Bindung wird ein Pfad; genau eine Zeile ändert sich.
sed -i 's|^fortran-sdl3 *= *{.*}.*$|fortran-sdl3 = { path = "vendor/fortran-sdl3" }|' "$work/$name/fpm.toml"
[ "$(grep -c '^fortran-sdl3 = { path = "vendor/fortran-sdl3" }$' "$work/$name/fpm.toml")" = 1 ] \
    && ! grep -q 'git *=' "$work/$name/fpm.toml" || die "fpm.toml im Archiv: Bindung nicht umgestellt"

# Wiederholbar: feste Reihenfolge, Besitzer, Rechte (ohne Schreibrecht für andere) und Zeit (die des Commits).
tar --sort=name --owner=0 --group=0 --numeric-owner --mode=go-w --mtime="@$(git log -1 --format=%ct "$commit")" --format=gnu \
    -C "$work" -cf - "$name" | gzip -n -9 > "$archive.tmp"
mv -f "$archive.tmp" "$archive"
sum="$(sha256sum "$archive" | cut -d' ' -f1)"
printf '%s  %s\n' "$sum" "$name.tar.gz" > build/release/SHA256SUMS
mkdir -p build/release/aur
sed "s/^sha256sums=('SKIP')$/sha256sums=('$sum')/" packaging/arch/PKGBUILD > build/release/aur/PKGBUILD
sed "s/^\tsha256sums = SKIP$/\tsha256sums = $sum/" packaging/arch/.SRCINFO > build/release/aur/.SRCINFO
echo "Archiv: $archive ($(du -k "$archive" | cut -f1) KB, Commit ${commit:0:12}), SHA256SUMS, aur/PKGBUILD, aur/.SRCINFO"
