# Verteilung

Einzelheiten für die Arbeit an Quellarchiv, Distributionspaketen und Veröffentlichung (`tools/release.sh`,
`tools/packaging_check.sh`, `packaging/`, `build.sh install --system`; Wegweiser: `CLAUDE.md`). Vor der Arbeit an
diesem Gebiet ganz lesen. Installation im Benutzerverzeichnis, Packer und Starter: `docs/intern/pakete.md`; für Nutzer:
`docs/projekte-ausliefern.md`.

## Systemweite Installation

- `build.sh install --system --destdir d --libdir pfad [--prefix p] [--program datei]` (`install_system`, Vorgabe
  `p=/usr`): Engine-Wurzel `<libdir>/fen` (Fedora `/usr/lib64/fen`, Arch `/usr/lib/fen`), gefüllt wie im
  Benutzerweg über `fill_engine_root`; Starter `<p>/bin/fen` (`/bin/sh`, Wurzel eingeschrieben, setzt `FEN_ROOT`);
  unter `<p>/share` `applications/io.github.novemberist.fen.desktop` (`Exec=fen --editor %f`),
  `icons/hicolor/scalable/apps/…svg`, `mime/packages/io.github.novemberist.fen.xml` (`application/x-fen-project`,
  Glob `project.game`), `metainfo/…metainfo.xml`. Quellen dieser Dateien: `packaging/linux/`.
- Ohne `versions/`, ohne `current`, ohne `chmod a-w`: Rechte 755/644 (`chmod -R u+w,go-w,a+rX`), den Rest setzt der
  Paketmanager. Alles wird unter `d` geschrieben; Pfade im Starter sind die ohne `d`. Eine nicht leere Wurzel unter `d`
  bricht ab, ohne etwas zu schreiben (nichts wird gelöscht); ebenso ein vorhandener Starter ohne die Kopfzeile von
  `build.sh` und eine vorhandene Datei unter `share/` mit anderem Inhalt. Ein abgebrochener Lauf nimmt fort, was er
  angelegt hat. `--destdir` (absolut) und `--libdir` gibt es nur mit `--system`.
- Commit: wie im Benutzerweg (`COMMIT` vor Git, `git_commit`); `-dirty` zählt hier auch `packaging/`.
- Die Installation gilt der Engine als Installation (`build/version`, kein `build.sh`): kein Schreiben in die Wurzel,
  auch nicht als root (`choose_write_root`).
- Gruppe `install`, Fall `--system` (`--destdir /`, Wurzel im Wegwerfordner): Ablage, beschreibbar, Starter mit
  Wurzel, `.desktop`, MIME und metainfo (mit `desktop-file-validate` und `appstream-util validate-relax`, sonst
  Zeile `Hinweis: … übersprungen`), `--version`, Spiel über `project.game` (Bild gleich dem Checkout; `--editor
  …/project.game` prüft der Benutzerweg), nichts geschrieben; Gegenproben: zweite Installation in die nicht leere
  Wurzel und Installation über einen fremden Starter scheitern und schreiben nichts.

## Fassung

Die Fassung steht in fünf Dateien, `tools/release.sh` verlangt überall dieselbe: `version` in `fpm.toml` (die
Engine liest nur sie), `Version:` in `packaging/rpm/fen.spec` (dazu `Release:` auf 1 und ein Eintrag in `%changelog`),
`pkgver` in `packaging/arch/PKGBUILD` und `.SRCINFO` (dazu `pkgrel=1`), die erste `<release version=… date=…>` in
`packaging/linux/io.github.novemberist.fen.metainfo.xml` (neue Fassung oben, Datum des Tags). `release.sh` prüft auch
`Release: 1%{?dist}`, den `%changelog`-Eintrag `<x.y.z>-1` und `pkgrel` 1; das Datum der metainfo prüft es nicht. `.SRCINFO` wird von Hand
gepflegt; `tools/packaging_check.sh` vergleicht es mit `makepkg --printsrcinfo`. Im Repo steht als Prüfsumme in
PKGBUILD und `.SRCINFO` `SKIP`; die Prüfsumme des Archivs setzt `release.sh` in seine Kopien unter
`build/release/aur/`.

## Paketbeschreibungen

- `packaging/rpm/fen.spec`: `ExclusiveArch: x86_64`, `%global debug_package %{nil}` (Profil `dist` ohne `-g`),
  `License: MIT AND ISC AND OFL-1.1 AND OFL-1.1-RFN` (wie `LICENSE.md`: Fen, SMAA, CORTAO, Fennel MIT;
  fortran-sdl3 ISC; Adwaita OFL-1.1; Liberation OFL-1.1-RFN), `Provides: bundled(lua-fennel)` und
  `bundled(fortran-sdl3)`; `%build` `PROFILE=dist ./build.sh`, `%install` `build.sh install --system --program` mit
  dem Programm aus `%build`, `%check` `--version`, `desktop-file-validate`, `appstreamcli validate --no-net`.
  `%license`: `LICENSE.md`, die Lizenzen von Fennel, fortran-sdl3 und den Schriften. `Requires`: `python3 lua luajit
  vulkan-loader` (Packer und Übersetzer laufen aus der Installation) und `hicolor-icon-theme`; Bibliotheken ermittelt
  rpm selbst.
- `packaging/arch/PKGBUILD`: `arch=(x86_64)`, `options=('!debug')`, depends `sdl3 sdl3_image luajit lua python
  gcc-libs vulkan-icd-loader`, optdepends `vulkan-driver`, makedepends `gcc-fortran shaderc fennel python
  fortran-fpm` (`fortran-fpm` aus dem AUR); `package()` nimmt mit `--program` das Programm aus `build()`.
- `fortran-fpm` liegt nicht in den Paketquellen von Fedora (nur in einem fremden COPR): Das COPR-Projekt braucht
  dafür eine Zusatzquelle oder baut `fortran-fpm` selbst mit. `packaging_check.sh` setzt in dem Fall `fpm` des
  Rechners ein und baut mit `rpmbuild --nodeps` (Zeile `HINWEIS` im Ergebnis); jede andere fehlende Bauabhängigkeit
  bleibt ein Fehler.
- Arch: `fennel` gehört zu Lua 5.4 (`/usr/share/lua/5.4`), `lua` ist neuer; das PKGBUILD setzt deshalb `LUA_PATH`.
  Das gfortran von Arch exportiert private `bind(C)`-Prozeduren nicht: `tools/gen_script_api.py` erklärt jede
  `engine_*`-Funktion ausdrücklich `public` (sonst „undefined symbol“ beim Start).
- Neue Abhängigkeit der Engine (Bibliothek, Werkzeug im Bau oder im Packer): in beide Dateien und `.SRCINFO`, dann
  `tools/packaging_check.sh`. Das Profil `dist` (x86-64-v2) gilt auch für die Pakete.

## Quellarchiv

`tools/release.sh <x.y.z>` (lädt nichts): Tag `v<x.y.z>` gleich HEAD, Baum sauber, Fassung überall gleich, Bindung
`fortran-sdl3` im Bau-Cache `build/dependencies/fortran-sdl3` (eigenes Git-Repo) auf dem `rev` aus `fpm.toml`.
Schreibt `build/release/fen-<x.y.z>.tar.gz`: `git archive` des Tags unter `fen-<x.y.z>/`, dazu `COMMIT` (voller
Commit) und `vendor/fortran-sdl3` (`git archive` des `rev`, samt `LICENCE`); `fpm.toml` im Archiv mit
`fortran-sdl3 = { path = "vendor/fortran-sdl3" }`, damit COPR und makepkg ohne Netz bauen. Wiederholbar (Reihenfolge,
Besitzer 0, Zeit des Commits, `gzip -n`). Dazu `build/release/SHA256SUMS` und `build/release/aur/{PKGBUILD,.SRCINFO}`.

## Prüfung vor der Veröffentlichung

`nice -n 19 tools/packaging_check.sh build/release/fen-<x.y.z>.tar.gz [fedora] [arch]` (nicht im Prüflauf; lädt die
Basisbilder `registry.fedoraproject.org/fedora:45` und `docker.io/library/archlinux:latest`, Pakete aus den
Paketquellen und `fortran-fpm` aus dem AUR samt Quellarchiv). Je System: Bauabhängigkeiten (`dnf builddep` aus der Spec
bzw. depends und makedepends aus `.SRCINFO`, `fortran-fpm` mit makepkg gebaut) in ein Zwischenbild, darin rpmbuild
bzw. makepkg mit `--network none`; Installation in frischem Container mit lavapipe (`mesa-vulkan-drivers` bzw.
`vulkan-swrast`), als Benutzer ohne root `fen --version`, `examples/crystal_hunt` 60 Schritte offscreen (Bild gegen das
des Checkouts, `tools/check/compare_png.py`), `fen package` einer Kopie und Start des Pakets; als root `rpm -V` bzw.
`pacman -Qkk` und nichts unter der Wurzel neu. Gegenprobe vorab: ein Bild mit schwarzem Feld gilt als ungleich.
Ausgaben unter `build/tmp/packaging_check.<präfix>.*`. Container und Zwischenbilder heißen `<präfix>-<PID>-…`
(`--name`, Vorgabe `fen-check`) und gehen am Ende, auch nach einem Fehler.
Ein Lauf beider Systeme dauert rund 13 min (Zeiten und Ladeumfang je Schritt stehen in
`build/tmp/packaging_check.<präfix>.log`).

## Veröffentlichen

Konten (Fedora-Konto mit COPR, AUR-Konto mit SSH-Schlüssel) legt der Nutzer an; jede Veröffentlichung gibt er frei.
Ablauf für Fassung `X` (etwa `0.1.0`), aus dem Hauptverzeichnis:

```bash
# 1. Fassung in den fünf Dateien (Abschnitt Fassung), Prüflauf, Commit, landen
git tag -a vX -m "Fen X"
tools/release.sh X
nice -n 19 tools/packaging_check.sh build/release/fen-X.tar.gz
# 2. Tag und GitHub-Release
git push origin main vX
gh release create vX build/release/fen-X.tar.gz build/release/SHA256SUMS --title "Fen X" --notes-file <notizen>
# 3. COPR (Projekt einmal anlegen, siehe unten: Weg a oder b)
rpmbuild -bs --define "_sourcedir $PWD/build/release" --define "_srcrpmdir $PWD/build/release" packaging/rpm/fen.spec
copr-cli build fen build/release/fen-X-1.*.src.rpm
# 4. AUR (einmal: git clone ssh://aur@aur.archlinux.org/fen.git build/release/aur-repo)
cp build/release/aur/PKGBUILD build/release/aur/.SRCINFO build/release/aur-repo/
git -C build/release/aur-repo commit -am "X-1" && git -C build/release/aur-repo push
```

**COPR-Projekt und `fortran-fpm` (offen, Weg noch nicht gewählt):** Fedora hat `fortran-fpm` nicht; ohne Quelle dafür
scheitert jeder COPR-Bau an der Bauabhängigkeit. Zwei Wege:

```bash
# a) Fremdes COPR als Zusatzquelle der Bauumgebung (hängt an dessen Pflege und Zielfassungen)
copr-cli create fen --chroot fedora-44-x86_64 --chroot fedora-45-x86_64 --chroot fedora-rawhide-x86_64 \
    --repo 'copr://mostlygames/fortran-fpm'
# b) fortran-fpm im eigenen Projekt mitbauen (eigene Spec oder SRPM von fortran-fpm, einmal je neuer fpm-Fassung)
copr-cli create fen --chroot fedora-44-x86_64 --chroot fedora-45-x86_64 --chroot fedora-rawhide-x86_64
copr-cli build fen <fortran-fpm-…src.rpm>     # vor dem ersten Bau von fen, danach wie oben
```

Bei a und b kommt `fortran-fpm` nur in die Bauumgebung; Nutzer des Pakets brauchen es nicht. `fennel` hat Fedora; eine
Zielfassung ohne es fällt weg. Im AUR hängt `fen` an `fortran-fpm` aus dem AUR (Helfer wie `yay` lösen das; `makepkg`
von Hand braucht es vorher).
