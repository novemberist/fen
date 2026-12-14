#!/usr/bin/env bash
# Einziger Einstiegspunkt für den Build: Skript-API erzeugen, Fennel und Shader übersetzen, danach fpm.
#   ./build.sh [fpm-Argumente]                  baut alles im Profil $PROFILE (Vorgabe debug)
#   ./build.sh --profile-flags [Profil …]       nennt je Profil die Compileroptionen, baut nichts
# Schalter FPM_COMMAND: der fpm-Befehl statt build (run, test).
set -euo pipefail
cd "$(dirname "$0")"

# Die Compileroptionen je Profil stehen an genau einer Stelle: hier.
profile_flag_of() {
    case "$1" in
        debug) echo "-g -O0 -fcheck=all,no-array-temps -fbacktrace -fopenmp" ;;
        # -ffp-contract=off: sonst verschmilzt gfortran a*b+c zu FMA, und Bilder weichen von debug ab.
        release) echo "-O3 -march=native -fno-trapping-math -fopenmp -ffp-contract=off" ;;
        dist) echo "-O3 -march=x86-64-v2 -mtune=generic -fno-trapping-math -fopenmp" ;;
        # Beim Start ASAN_OPTIONS=detect_leaks=0 setzen: Systembibliotheken melden sonst Lecks.
        sanitize) echo "-g -O0 -fcheck=all,no-array-temps -fbacktrace -fsanitize=address,undefined -fopenmp" ;;
        temps) echo "-g -O0 -fcheck=all -fbacktrace -fopenmp" ;;
        *) return 1 ;;
    esac
}
if [ "${1:-}" = --profile-flags ]; then
    shift
    [ "$#" -gt 0 ] || set -- debug release dist sanitize temps
    for profile in "$@"; do
        flags="$(profile_flag_of "$profile")" || { echo "Unbekanntes PROFILE: $profile" >&2; exit 2; }
        printf '%s\t%s\n' "$profile" "$flags"
    done
    exit 0
fi

# Installiert die Engine als schreibgeschützte Engine-Wurzel; Aufbau und Starter siehe unten.
#   ./build.sh install [--prefix p] [--program datei]
#   ./build.sh install --system --destdir d --libdir pfad [--prefix p] [--program datei]
# --system ist der Weg der Paketbauer (rpm, makepkg): flache Ablage unter d (Engine-Wurzel <libdir>/fen, Starter
# <p>/bin/fen mit eingeschriebener Wurzel, Vorgabe p=/usr, Menüeintrag, Symbol, MIME-Typ und AppStream-Daten unter
# <p>/share), ohne versions/ und ohne Schreibschutz (Rechte setzt der Paketmanager).
# Ohne --program baut es zuerst im Profil $PROFILE (Vorgabe hier dist); --program übernimmt ein schon gebautes Programm
# dieses Checkouts samt den übersetzten Skripten und Shadern, ohne zu bauen. Sein Profil kennt build.sh dann nur aus
# einem ausdrücklich gesetzten $PROFILE; ohne heißt es in build/version „unbekannt“.
# Ob ein Eintrag unter versions/ eine Fassung von install_engine ist: Name <Datum>-<Zeit>-<Commit>[-dirty][-PID],
# Ordner (kein Verweis) mit build/version.
own_version() {
    [[ "$(basename "$1")" =~ ^[0-9]{8}-[0-9]{6}-([0-9a-f]+|none)(-dirty)?(-[0-9]+)?$ ]] && [ -d "$1" ] && [ ! -L "$1" ] \
        && [ -f "$1/build/version" ]
}
# Ob ein Eintrag die Bühne eines abgebrochenen Laufs ist: .<Fassung>.<PID>, Ordner.
own_stage() {
    [[ "$(basename "$1")" =~ ^\.[0-9]{8}-[0-9]{6}-([0-9a-f]+|none)(-dirty)?(-[0-9]+)?\.[0-9]+$ ]] && [ -d "$1" ] \
        && [ ! -L "$1" ]
}
# Füllt eine leere Engine-Wurzel $1 aus dem gebauten Checkout: Programm $2, build/version mit Commit $3 und Profil $4.
fill_engine_root() {
    local stage="$1" program="$2" source
    mkdir -p "$stage/build/scripts" "$stage/build/shaders" "$stage/build/editor" "$stage/scripts" "$stage/vendor" \
        "$stage/tools"
    cp "$program" "$stage/fen"
    # Engine-Schichten (übersetzt und als Quelle für den Entwicklungsmodus) ohne Prüfskripte, Spielwiesen, Messungen.
    find build/scripts -maxdepth 1 -name '*.lua' ! -name 'test_*' ! -name 'play_*' ! -name 'bench_*' \
        -exec cp -t "$stage/build/scripts" {} +
    find scripts -maxdepth 1 -type f \( -name '*.fnl' -o -name '*.lua' \) ! -name 'test_*' ! -name 'play_*' \
        ! -name 'bench_*' -exec cp -t "$stage/scripts" {} +
    cp build/shaders/*.spv "$stage/build/shaders/"
    cp build/editor/script_function_table.lua "$stage/build/editor/"
    cp -r assets "$stage/"
    # Beispiele als Vorlagen des Editors, ohne ihre Prüfskripte und Bauausgaben.
    cp -r examples "$stage/"
    find "$stage/examples" \( -path '*/scripts/test_*' -o -path '*/scripts/*_check*' -o -name build \
        -o -path "$stage/examples/*/dist" \) -prune -exec rm -rf {} +
    # Der Packer samt Übersetzer läuft auch aus der Installation (tools/package.sh <projekt> --program <wurzel>/fen).
    cp tools/package.sh tools/package_project.py tools/package_start.sh.in tools/fennel_compile.lua \
        tools/fennel_globals.lua "$stage/tools/"
    mkdir -p "$stage/docs"
    find docs -maxdepth 1 -type f -exec cp -t "$stage/docs" {} +
    for source in README.md LICENSE.md; do
        [ ! -e "$source" ] || cp "$source" "$stage/"
    done
    # Fennel fest in der Installation: dieselbe Datei, die die Engine im Checkout fände (scripting.f90).
    for source in vendor /usr/share/lua/5.5 /usr/share/lua/5.4 /usr/share/lua/5.3 /usr/share/lua/5.1; do
        if [ -e "$source/fennel.lua" ]; then cp "$source/fennel.lua" "$stage/vendor/"; break; fi
    done
    [ -e "$stage/vendor/fennel.lua" ] || { echo "build.sh install: fennel.lua nicht gefunden" >&2; exit 1; }
    # Lizenz von Fennel neben die Datei: Kopfzeilen der Datei (SPDX: MIT, Rechteinhaber) und der MIT-Text aus LICENSE.md
    # (ab „Permission is hereby granted“ bis zum Ende des Haftungsausschlusses).
    grep -q '^-- SPDX-License-Identifier: MIT$' "$stage/vendor/fennel.lua" \
        || { echo "build.sh install: Lizenz von fennel.lua unbekannt (keine Zeile SPDX-License-Identifier: MIT)" >&2; exit 1; }
    { echo "Fennel (vendor/fennel.lua): MIT License"; echo
      sed -n 's/^-- SPDX-FileCopyrightText: /Copyright (c) /p' "$stage/vendor/fennel.lua" | head -1; echo
      sed -n '/^Permission is hereby granted/,/^SOFTWARE\.$/p' LICENSE.md; } > "$stage/vendor/fennel-LICENSE.txt"
    printf 'Commit %s, Profil %s\n' "$3" "$4" > "$stage/build/version"
}
# Commit des Checkouts für build/version, wenn keine Datei COMMIT ihn nennt: git rev-parse, mit -dirty bei geänderten
# verfolgten Dateien oder nicht verfolgten unter dem, was die Installation kopiert (weitere Pfade als Argumente).
git_commit() {
    local commit
    commit="$(git rev-parse --short=12 HEAD 2> /dev/null || echo none)"
    if [ -n "$(git status --porcelain --untracked-files=no 2> /dev/null)" ] \
        || [ -n "$(git status --porcelain --untracked-files=all -- scripts assets examples docs tools README.md \
                   LICENSE.md "$@" 2> /dev/null)" ]; then
        commit="$commit-dirty"
    fi
    echo "$commit"
}
# Systemweite Installation für Paketbauer: install_system DESTDIR LIBDIR PREFIX PROGRAMM COMMIT PROFIL. Schreibt nur
# unter DESTDIR, in eine noch leere Engine-Wurzel; Pfade ohne DESTDIR sind die nach der Installation. Starter und
# Dateien unter share/ ersetzt es nur, wenn sie von hier stammen (Starter mit unserer Kopfzeile, sonst gleicher Inhalt).
DESKTOP_ID=io.github.novemberist.fen
STARTER_MARK='# Starter der systemweit installierten Engine (geschrieben von build.sh install --system).'
install_system() {
    local destdir="${1%/}" libdir="$2" prefix="${3%/}" root target bin share item source
    local -a sources targets created=()
    root="${libdir%/}/fen"
    target="$destdir$root"
    bin="$destdir$prefix/bin"
    share="$destdir$prefix/share"
    case "$root" in *\'*|*$'\n'*) echo "build.sh install: Ziel mit ' oder Zeilenumbruch" >&2; exit 2 ;; esac
    if [ -e "$target" ] && [ -n "$(ls -A "$target")" ]; then
        echo "build.sh install --system: $target ist nicht leer; nichts geschrieben" >&2
        exit 2
    fi
    sources=("packaging/linux/$DESKTOP_ID.desktop" "packaging/linux/$DESKTOP_ID.svg" "packaging/linux/$DESKTOP_ID.mime.xml"
             "packaging/linux/$DESKTOP_ID.metainfo.xml")
    targets=("$share/applications/$DESKTOP_ID.desktop" "$share/icons/hicolor/scalable/apps/$DESKTOP_ID.svg"
             "$share/mime/packages/$DESKTOP_ID.xml" "$share/metainfo/$DESKTOP_ID.metainfo.xml")
    if [ -e "$bin/fen" ] && ! grep -qxF "$STARTER_MARK" "$bin/fen"; then
        echo "build.sh install --system: $bin/fen stammt nicht von build.sh; nichts geschrieben" >&2
        exit 2
    fi
    for item in 0 1 2 3; do
        if [ -e "${targets[$item]}" ] && ! cmp -s "${sources[$item]}" "${targets[$item]}"; then
            echo "build.sh install --system: ${targets[$item]} gibt es schon mit anderem Inhalt; nichts geschrieben" >&2
            exit 2
        fi
    done
    # Ein abgebrochener Lauf nimmt fort, was er angelegt hat (die Wurzel war leer), sonst wiese der nächste es ab.
    for item in "$target" "$bin/fen" "${targets[@]}"; do
        [ -e "$item" ] || created+=("$item")
    done
    # Die Liste steht fertig in der Falle: Bei einem Abbruch durch set -e sind die lokalen Namen schon fort.
    trap "rm -rf $(printf '%q ' "${created[@]}")" EXIT
    fill_engine_root "$target" "$4" "$5" "$6"
    mkdir -p "$bin"
    # Starter mit eingeschriebener Wurzel: Sie wechselt nur mit dem Paket, kein Verweis ist aufzulösen.
    printf '%s\n' '#!/bin/sh' "$STARTER_MARK" "FEN_ROOT='$root' exec '$root/fen' \"\$@\"" > "$bin/fen"
    for item in 0 1 2 3; do
        install -Dm644 "${sources[$item]}" "${targets[$item]}"
    done
    # Rechte wie in Paketen üblich: Ordner und Programme 755, sonst 644.
    chmod -R u+w,go-w,a+rX "$target"
    chmod 755 "$bin/fen"
    trap - EXIT
    echo "Installiert: $target (Commit $5, Profil $6); Starter $bin/fen"
}
install_engine() {
    local prefix= program= profile="${PROFILE:-dist}" commit name stage previous source shown system= destdir= libdir=
    while [ "$#" -gt 0 ]; do
        case "$1" in
            --prefix) prefix="${2:?--prefix erwartet ein Verzeichnis}"; shift 2 ;;
            --program) program="${2:?--program erwartet ein Programm}"; shift 2 ;;
            --system) system=1; shift ;;
            --destdir) destdir="${2:?--destdir erwartet ein Verzeichnis}"; shift 2 ;;
            --libdir) libdir="${2:?--libdir erwartet einen Pfad}"; shift 2 ;;
            *) echo "build.sh install: unbekanntes Argument $1 (--prefix, --program, --system, --destdir, --libdir)" >&2
               exit 2 ;;
        esac
    done
    if [ -n "$system" ]; then
        prefix="${prefix:-/usr}"
        [ -n "$destdir" ] && [ -n "$libdir" ] \
            || { echo "build.sh install --system: --destdir und --libdir fehlen" >&2; exit 2; }
        for source in "$destdir" "$libdir" "$prefix"; do
            [[ "$source" == /* ]] || { echo "build.sh install --system: $source ist kein absoluter Pfad" >&2; exit 2; }
        done
    elif [ -n "$destdir$libdir" ]; then
        echo "build.sh install: --destdir und --libdir nur mit --system" >&2; exit 2
    fi
    prefix="${prefix:-${HOME:?}/.local/opt/fen}"
    profile_flag_of "$profile" > /dev/null || { echo "Unbekanntes PROFILE: $profile" >&2; exit 2; }
    # Eine Datei COMMIT in der Wurzel (Quellarchiv ohne .git) nennt den Commit allein; Git wird dann nicht gefragt, sonst
    # nähme es ein umgebendes fremdes Repo (Paketbau in einem anderen Klon) und meldete -dirty. Vor dem Bau geprüft.
    commit=
    if [ -e COMMIT ]; then
        commit="$(head -n 1 COMMIT)"
        [[ "$commit" =~ ^[0-9a-f]{7,40}$ ]] \
            || { echo "build.sh install: COMMIT nennt keinen Commit (7 bis 40 Zeichen 0-9a-f)" >&2; exit 2; }
        commit="${commit:0:12}"
    fi
    if [ -z "$program" ]; then
        PROFILE="$profile" ./build.sh
        program="$(PROFILE="$profile" FPM_COMMAND=run ./build.sh fen --runner echo | tail -1)"
        shown="$profile"
    elif [ -n "${PROFILE:-}" ]; then
        shown="$profile"
    else
        shown=unbekannt
    fi
    [ -x "$program" ] || { echo "build.sh install: kein Programm $program" >&2; exit 1; }
    program="$(readlink -f "$program")"
    [ -s build/scripts/_layer_names.lua ] && [ -e build/shaders/.stamp ] \
        || { echo "build.sh install: Skripte oder Shader nicht übersetzt (erst ./build.sh)" >&2; exit 1; }
    if [ -n "$system" ]; then
        exec 8> build/.lock
        flock 8
        [ -n "$commit" ] || commit="$(git_commit packaging)"
        install_system "$destdir" "$libdir" "$prefix" "$program" "$commit" "$shown"
        return 0
    fi
    mkdir -p "$prefix/versions" "$prefix/bin"
    prefix="$(cd "$prefix" && pwd)"
    case "$prefix" in *\'*|*$'\n'*) echo "build.sh install: Ziel mit ' oder Zeilenumbruch" >&2; exit 2 ;; esac
    # Unter versions/ liegen nur eigene Fassungen (Name nach own_version, Datei build/version) und Bühnen
    # abgebrochener Läufe (.<Fassung>.<PID>). Alles andere gehört jemand anderem: nicht installieren, nichts löschen.
    for source in "$prefix"/versions/* "$prefix"/versions/.[!.]*; do
        [ -e "$source" ] || [ -L "$source" ] || continue
        own_version "$source" || own_stage "$source" || {
            echo "build.sh install: $source gehört nicht zur Installation; anderes --prefix wählen oder es entfernen" >&2
            exit 2
        }
    done
    # Während des Kopierens baut niemand in diesem Verzeichnis.
    exec 8> build/.lock
    flock 8
    [ -n "$commit" ] || commit="$(git_commit)"
    name="$(date +%Y%m%d-%H%M%S)-$commit"
    [ ! -e "$prefix/versions/$name" ] || name="$name-$$"
    stage="$prefix/versions/.$name.$$"
    # Pfad beim Setzen einsetzen: Bei einem Abbruch durch set -e ist die lokale Variable fort, wenn die Falle läuft.
    trap "chmod -R u+w $(printf '%q' "$stage") 2> /dev/null; rm -rf $(printf '%q' "$stage")" EXIT
    fill_engine_root "$stage" "$program" "$commit" "$shown"
    chmod -R a-w "$stage"
    mv -T "$stage" "$prefix/versions/$name"
    trap - EXIT
    # Tausch über einen Verweis: Laufende Programme behalten ihre Version (der Starter löst ihn beim Start auf).
    previous="$(readlink "$prefix/current" 2> /dev/null || true)"
    ln -sfn "versions/$name" "$prefix/.current.$$"
    mv -T "$prefix/.current.$$" "$prefix/current"
    # Starter: setzt FEN_ROOT auf die aufgelöste Version und ruft deren Programm.
    cat > "$prefix/bin/.fen.$$" <<EOF
#!/usr/bin/env bash
# Starter der installierten Engine (geschrieben von build.sh install): fen [Optionen] [projekt].
set -euo pipefail
root="\$(readlink -f '$prefix/current')"
FEN_ROOT="\$root" exec "\$root/fen" "\$@"
EOF
    chmod a+rx,a-w "$prefix/bin/.fen.$$"
    mv -T "$prefix/bin/.fen.$$" "$prefix/bin/fen"
    # Die vorige Version bleibt für Programme, die noch laufen; ältere eigene fallen weg (nur Name und Marke einer
    # Fassung, die oben geprüft sind).
    for source in "$prefix"/versions/*; do
        case "$source" in */"$name"|*/"${previous#versions/}") continue ;; esac
        own_version "$source" || continue
        chmod -R u+w "$source"
        rm -rf "$source"
    done
    # Bühnen abgebrochener Läufe (die Sperre schließt einen laufenden aus).
    for source in "$prefix"/versions/.[!.]*; do
        own_stage "$source" || continue
        chmod -R u+w "$source"
        rm -rf "$source"
    done
    echo "Installiert: $prefix/versions/$name (Commit $commit, Profil $shown); Starter $prefix/bin/fen"
}
if [ "${1:-}" = install ]; then
    shift
    install_engine "$@"
    exit 0
fi

profile="${PROFILE:-debug}"
profile_flags="$(profile_flag_of "$profile")" || { echo "Unbekanntes PROFILE: $profile (debug, release, dist, sanitize, temps)" >&2; exit 2; }

mkdir -p build
# Zwei Aufrufe im selben Verzeichnis warten aufeinander; ein laufendes Programm hält die Sperre nicht.
exec 8> build/.lock
if ! flock -n 8; then
    echo "build.sh: wartet auf einen anderen Build in diesem Verzeichnis …" >&2
    flock 8
fi

# Erlaubte globale Namen beim Übersetzen: Die Engine lädt Fennel-Quellen im Entwicklungsmodus über fennel.dofile und
# prüft dabei mit Fennels Vorgabe allowedGlobals = die Namen der Lua-Umgebung (Standardbibliotheken und
# scripts/dev_bootstrap.lua); ein unbekannter Name beendet den Start dort mit „unknown identifier“. Dieselbe Liste holt
# der Bau einmal über tools/fennel_globals.lua (eine Quelle: engine_allowed_globals in dev_bootstrap.lua) und übersetzt
# mit `--globals-only`: Ein unbekannter Name scheitert so schon hier, mit Datei, Zeile und Namen, statt erst beim Laden.
fennel_globals_list=
ensure_fennel_globals() {
    [ -n "$fennel_globals_list" ] && return 0
    if ! fennel_globals_list="$(luajit tools/fennel_globals.lua)"; then
        echo "build.sh: FEHLER: tools/fennel_globals.lua konnte die erlaubten globalen Namen nicht ermitteln" >&2
        exit 1
    fi
}

# Übersetzt eine Quelle in ihre Ausgabe; die Ausgabe erscheint erst bei Erfolg, sonst bliebe eine leere .lua stehen,
# die auch eine Rücknahme der Änderung nicht mehr repariert. Scheitert die Übersetzung, endet der ganze Bau sofort mit
# Status 1 und nennt die Quelle (die Meldung des Übersetzers steht davor). Die Ausgabe prüft danach LuaJIT auf Syntax:
# Fennel übersetzt auch Dateien, die Lua nicht lädt (mehr als 200 lokale Namen in einer Funktion, mehr als 60
# Upvalues), und der Fehler erschiene sonst erst beim Start.
#
# Übersetzt wird mit tools/fennel_compile.lua auf demselben Lua wie `fennel --compile` (gleiche Optionen, gleiches
# Lua für Quellen mit vollständigem Kopf). Scheitert eine Quelle an einem unbekannten Namen, löst der Treiber die Namen
# der Standardschichten auf (automatische Importe, scripts/auto_import.lua; Liste build/scripts/_layer_names.lua aus
# tools/layer_names.lua) und schreibt die aufgelösten Namen nach <Ausgabe>.imports.
compile_fennel() {
    local out="$1" src="$2" tmp
    shift 2
    tmp="$out.tmp.$$"
    ensure_fennel_globals
    if ! lua tools/fennel_compile.lua --layer-names build/scripts/_layer_names.lua "$@" \
        --globals-only "$fennel_globals_list" --imports "$out.imports" --compile "$src" > "$tmp"; then
        rm -f "$tmp" "$out.imports"
        echo "build.sh: FEHLER: Fennel hat $src nicht übersetzt (Meldung des Übersetzers oben)" >&2
        exit 1
    fi
    if [ ! -s "$tmp" ]; then
        rm -f "$tmp"
        echo "build.sh: FEHLER: Fennel gab für $src keine Ausgabe" >&2
        exit 1
    fi
    if ! luajit -bl "$tmp" > /dev/null 2> "$tmp.err"; then
        echo "build.sh: FEHLER: Die Übersetzung von $src ist kein gültiges Lua:" >&2
        sed "s|$tmp|$src (übersetzt)|" "$tmp.err" >&2
        rm -f "$tmp" "$tmp.err"
        exit 1
    fi
    rm -f "$tmp.err"
    mv -f "$tmp" "$out"
}

# Die Engine-Skripte (scripts/) misst build.sh am Inhalt, nicht am Zeitstempel: build/scripts/.manifest hält je Quelle
# (scripts/*.fnl, scripts/*.lua) den SHA-256 und einen Rezeptwert (Fennel-Fassung, Aufruf, build.sh, Treiber). Übersetzt
# wird nur, was sich geändert hat; ein geändertes Makro (*-macros.fnl oder als import-macros eingebunden) übersetzt
# alle neu, weil seine Nutzer selbst unverändert sind. Erst nach erfolgreicher Übersetzung ersetzt die neue
# Manifestdatei die alte: Ein gescheiterter Lauf übersetzt beim nächsten Mal wieder alles Geänderte. Eine Quelle, die
# während des Übersetzens neu geschrieben wird, weicht beim nächsten Lauf ab und wird dann übersetzt.
translate_fennel_scripts() {
    local manifest=build/scripts/.manifest
    local manifest_new="$manifest.new"
    local recipe src path module name compiled full= manifest_missing= layer_names_changed
    local -a sources=() changed=() compile=() lua_modules=() auto=()
    mkdir -p build/scripts
    # Das Rezept nimmt auch den Treiber und die automatischen Importe auf: Ihr Ergebnis steckt in jeder Übersetzung.
    recipe="$(fennel --version 2>&1 | head -n 1) | tools/fennel_compile.lua --add-macro-path scripts/?.fnl --compile | $(sha256sum build.sh tools/fennel_compile.lua tools/layer_names.lua scripts/auto_import.lua | cut -d' ' -f1 | tr '\n' ' ')"
    for src in scripts/*.fnl scripts/*.lua; do
        if [ -e "$src" ]; then sources+=("$src"); fi
    done
    {
        printf '%s\trecipe\n' "$(printf '%s\n' "$recipe" | sha256sum | cut -d' ' -f1)"
        if [ "${#sources[@]}" -gt 0 ]; then
            LC_ALL=C sha256sum "${sources[@]}" | awk '{ print $1 "\t" $2 }'
        fi
    } > "$manifest_new"

    if [ ! -e "$manifest" ]; then
        # Erster Lauf (oder Manifest gelöscht): alles übersetzen.
        manifest_missing=1
        changed=(recipe "${sources[@]}")
    elif ! cmp -s "$manifest" "$manifest_new"; then
        mapfile -t changed < <(
            awk -F'\t' '
                NR == FNR { old[$2] = $1; next }
                { new[$2] = $1 }
                END {
                    for (path in new) if (!(path in old) || old[path] != new[path]) print path
                    for (path in old) if (!(path in new)) print path
                }' "$manifest" "$manifest_new")
    fi

    # Fehlt eine Ausgabe oder ist sie leer (Bauordner aufgeräumt, Übersetzung abgebrochen), gilt die Quelle als
    # geändert; sonst bliebe eine gelöschte build/scripts/x.lua für immer weg.
    for src in "${sources[@]}"; do
        case "$src" in *-macros.fnl) continue ;; esac
        if [ ! -s "build/scripts/$(basename "${src%.*}").lua" ]; then
            case " ${changed[*]} " in
                *" $src "*) ;;
                *) changed+=("$src") ;;
            esac
        fi
    done
    # Ohne Liste der Namen (gelöscht, erster Bau) läuft der Block unten, der sie erzeugt.
    [ -s build/scripts/_layer_names.lua ] || changed+=(layer-names)

    if [ "${#changed[@]}" -eq 0 ]; then
        rm -f "$manifest_new"
        return 0
    fi
    # Ein geändertes Rezept oder Makro übersetzt alles neu, ebenso ein geändertes Modul, das jemand als Makro
    # einbindet: Sein erzeugter Code steckt in den Nutzern, die selbst unverändert sind.
    for path in "${changed[@]}"; do
        case "$path" in
            recipe|*-macros.fnl) full=1 ;;
            *.fnl)
                module="$(basename "${path%.fnl}")"
                # Nur die Einbindung selbst zählt, nicht irgendein Vorkommen des Namens in der Datei.
                if grep -lE "\((import-macros|require-macros)[^)]*:$module([^[:alnum:]_-]|$)" \
                    scripts/*.fnl > /dev/null 2>&1; then
                    full=1
                fi ;;
        esac
    done
    if [ -n "$full" ]; then
        for src in "${sources[@]}"; do
            case "$src" in
                *.fnl) compile+=("$src") ;;
                *.lua) lua_modules+=("$src") ;;
            esac
        done
    else
        for path in "${changed[@]}"; do
            case "$path" in
                *.fnl) if [ -e "$path" ]; then compile+=("$path"); fi ;;
                *.lua) if [ -e "$path" ]; then lua_modules+=("$path"); fi ;;
            esac
        done
    fi

    # Übersetzte Skripte, deren Quelle es nicht mehr gibt (umbenannt, verschoben), fliegen heraus; sie würden sonst
    # weiter gefunden. Gelöscht wird nur, wenn unter scripts/ weder x.fnl noch x.lua steht: Sonst nähme die
    # Umbenennung x.lua → x.fnl die frische Übersetzung gleich wieder weg. Beim ersten Lauf fehlt die Auskunft des
    # Manifests; dann prüft die Schleife danach jede Ausgabe.
    for path in "${changed[@]}"; do
        case "$path" in
            scripts/*.fnl|scripts/*.lua)
                if [ ! -e "$path" ]; then
                    name="$(basename "${path%.*}")"
                    [ -e "scripts/$name.fnl" ] || [ -e "scripts/$name.lua" ] || rm -f "build/scripts/$name.lua"
                fi ;;
        esac
    done
    if [ -n "$manifest_missing" ]; then
        for compiled in build/scripts/*.lua; do
            [ -e "$compiled" ] || continue
            name="$(basename "${compiled%.lua}")"
            case "$name" in _layer_names|_layer_hints) continue ;; esac
            [ -e "scripts/$name.fnl" ] || [ -e "scripts/$name.lua" ] || rm -f "$compiled"
        done
    fi

    # Das alte Manifest gilt ab hier nicht mehr: Bricht der Lauf mitten im Übersetzen ab und wird die Änderung danach
    # zurückgenommen, passte es sonst wieder zu den Quellen, und schon geschriebene Ausgaben des abgebrochenen Standes
    # blieben liegen. Ohne Manifest übersetzt der nächste Lauf alles.
    rm -f "$manifest"
    # Erst die Schichten (ohne automatische Importe), dann die Liste ihrer Namen, dann Prüfskripte, Spielwiesen und
    # Messskripte (test_, play_, bench_: mit automatischen Importen, brauchen die Liste).
    for src in "${compile[@]}"; do
        # Makro-Module laufen nur im Compiler und werden nicht selbst übersetzt.
        case "$src" in *-macros.fnl) continue ;; esac
        case "$(basename "$src")" in test_*|play_*|bench_*) auto+=("$src"); continue ;; esac
        compile_fennel "build/scripts/$(basename "${src%.fnl}").lua" "$src" --add-macro-path "scripts/?.fnl"
    done
    # Reine Lua-Module (etwa die erzeugte scripts/engine_c.lua) werden unverändert übernommen, über eine Zwischendatei,
    # damit ein Abbruch kein halbes Modul hinterlässt.
    for src in "${lua_modules[@]}"; do
        cp "$src" "build/scripts/.$(basename "$src").tmp" || exit 1
        mv -f "build/scripts/.$(basename "$src").tmp" "build/scripts/$(basename "$src")"
    done
    # Liste der Namen der Standardschichten. Hat sie sich geändert, verlieren nur die Übersetzungen ihre Gültigkeit,
    # die einen nun anders oder nicht mehr gelieferten Namen aufgelöst hatten (<Ausgabe>.imports); die Prüfung unten
    # auf fehlende Ausgaben übersetzt sie neu.
    layer_names_changed="$(luajit tools/layer_names.lua build/scripts build/scripts/_layer_names.lua)" || exit 1
    if [ -n "$layer_names_changed" ]; then
        find build/scripts -name '*.lua.imports' | lua tools/fennel_compile.lua \
            --stale-imports build/scripts/_layer_names.lua > /dev/null || exit 1
    fi
    for src in scripts/test_*.fnl scripts/play_*.fnl scripts/bench_*.fnl; do
        [ -e "$src" ] || continue
        if [ ! -s "build/scripts/$(basename "${src%.fnl}").lua" ]; then
            case " ${auto[*]} " in
                *" $src "*) ;;
                *) auto+=("$src") ;;
            esac
        fi
    done
    for src in "${auto[@]}"; do
        compile_fennel "build/scripts/$(basename "${src%.fnl}").lua" "$src" --add-macro-path "scripts/?.fnl"
    done
    mv -f "$manifest_new" "$manifest"
}

# Die Fassung steht nur in fpm.toml (version); src/core/build_version.f90 (nicht eingecheckt) macht sie zur Konstante
# FEN_VERSION für das Hauptprogramm, geschrieben nur bei geändertem Inhalt.
fen_version="$(sed -n 's/^version *= *"\([^"]*\)".*$/\1/p' fpm.toml | head -n 1)"
[[ "$fen_version" =~ ^[0-9A-Za-z.+-]+$ ]] || { echo "build.sh: keine Zeile version = \"…\" in fpm.toml" >&2; exit 1; }
fen_version_text="! Erzeugt von build.sh aus version in fpm.toml; nicht von Hand ändern.
module build_version
    implicit none
    private
    character(len=*), parameter, public :: FEN_VERSION = \"$fen_version\"
end module build_version"
if [ "$(cat src/core/build_version.f90 2> /dev/null)" != "$fen_version_text" ]; then
    printf '%s\n' "$fen_version_text" > src/core/build_version.f90
fi

# Die Skript-API aus ihrer Beschreibung erzeugen (src/script/script_api.f90, scripts/engine_c.lua; beide nicht
# eingecheckt). Steht ein Name zweimal in api/script_api.txt, endet der Bau hier mit der Zeilennummer.
python3 tools/gen_script_api.py > /dev/null || exit 1
translate_fennel_scripts

# Shader werden nur neu übersetzt, wenn sich eine Quelle geändert hat (dann alle: Ein geändertes Makro oder ein
# eingebundener Shader-Teil betrifft auch Dateien, die selbst unverändert sind).
newer_than() {
    # Ob es unter den übrigen Argumenten (Verzeichnisse) eine Datei gibt, die neuer ist als die Marke $1.
    local stamp="$1"
    shift
    [ ! -e "$stamp" ] || [ -n "$(find "$@" -type f -newer "$stamp" -print -quit 2> /dev/null)" ]
}

# Datentabelle der Skript-Funktionen für den Editor (Hilfe → Skript-Funktionen, Hinweis und Vervollständigung im
# Skripteditor): aus den Docstrings unter scripts/ und api/script_api.txt, nicht eingecheckt.
if newer_than build/editor/script_function_table.lua scripts api/script_api.txt tools/list_script_functions.py \
        tools/fennel_forms.py; then
    python3 tools/list_script_functions.py --table build/editor/script_function_table.lua || exit 1
fi

mkdir -p build/shaders
# Die Kachelseite des Tiefenfelds steht als eine Konstante in Fortran (src/scene/probe_depth.f90, DEPTH_SIDE), die
# Schranke der Atlastextur in src/render/light_probes.f90 (FIELD_ATLAS_SIDE). Die Shader lesen beide als -D. Ein leerer
# Fund endet hier mit Meldung: -DDEPTH_SIDE= ließe sich übersetzen, das #error in probe_field.glsl greift nur bei
# fehlender Angabe, und der Bau bräche erst an einem Syntaxfehler. Ändert sich eine Zahl, wird die Marke der Shader
# gelöscht: Sonst blieben die Kacheln alt, obwohl unter shaders/ nichts neuer ist.
depth_side=$(sed -n 's/.*DEPTH_SIDE = \([0-9][0-9]*\).*/\1/p' src/scene/probe_depth.f90 | head -1)
if ! [[ "$depth_side" =~ ^[0-9]+$ ]]; then
    echo "FEHLER: DEPTH_SIDE nicht in src/scene/probe_depth.f90 gefunden (die Shader brauchen -DDEPTH_SIDE)." >&2
    exit 1
fi
atlas_side=$(sed -n 's/.*FIELD_ATLAS_SIDE = \([0-9][0-9]*\).*/\1/p' src/render/light_probes.f90 | head -1)
if ! [[ "$atlas_side" =~ ^[0-9]+$ ]]; then
    echo "FEHLER: FIELD_ATLAS_SIDE nicht in src/render/light_probes.f90 gefunden (die Shader brauchen -DFIELD_ATLAS_SIDE)." >&2
    exit 1
fi
field_side_flags=(-DDEPTH_SIDE="$depth_side" -DFIELD_ATLAS_SIDE="$atlas_side")
field_sides="DEPTH_SIDE=$depth_side FIELD_ATLAS_SIDE=$atlas_side"
if [ "$(cat build/shaders/.field_sides 2> /dev/null)" != "$field_sides" ]; then
    rm -f build/shaders/.stamp
    printf '%s\n' "$field_sides" > build/shaders/.field_sides
fi

if newer_than build/shaders/.stamp shaders build.sh; then
    # Marke mit der Zeit des Beginns: Eine Quelle, die während des Übersetzens neu geschrieben wird, bleibt neuer als
    # die Marke und wird beim nächsten Bau übersetzt.
    touch build/shaders/.stamp.start
    for src in shaders/*.vert shaders/*.frag shaders/*.comp; do
        [ -e "$src" ] || continue
        glslc -I shaders "${field_side_flags[@]}" "$src" -o "build/shaders/$(basename "$src").spv"
    done
    # Hautnormalenvarianten mit gewichteten Normalen.
    for vertex in mesh mesh_tangent mesh_uvs mesh_tangent_uvs mesh_uvprog mesh_tangent_uvprog \
                  mesh_uvspec mesh_tangent_uvspec mesh_uvspecwide mesh_tangent_uvspecwide; do
        normal_flags=(-DSKINNED -DSKIN_NORMALS_WEIGHTED)
        [[ "$vertex" == *tangent* ]] && normal_flags+=(-DTANGENTS)
        [[ "$vertex" == *uv* ]] && normal_flags+=(-DMATERIAL_UVS)
        [[ "$vertex" == *uvprog* || "$vertex" == *uvspec* ]] && normal_flags+=(-DUV_PROGRAMS)
        [[ "$vertex" == *uvspec* ]] && normal_flags+=(-DUV_SPECIALIZED)
        # Der breite Eckpunktstrom mit gewichteten Hautnormalen; create_pipeline verlangt ihn.
        [[ "$vertex" == *wide ]] && normal_flags+=(-DUV_VERTEX_WIDE)
        glslc -I shaders "${normal_flags[@]}" -fshader-stage=vert shaders/mesh.vert \
            -o "build/shaders/${vertex}_skinned_weighted.vert.spv"
    done
    # Belichtungsmessung mit Ausreißergrenze; die gewöhnliche adapt_exposure.frag.spv bleibt ohne diesen Zweig.
    glslc -I shaders -DEXPOSURE_PERCENTILE -fshader-stage=frag shaders/adapt_exposure.frag -o build/shaders/adapt_exposure_percentile.frag.spv
    # Bühnenansicht: Abschluss mit Deckung im Alpha und vormultiplizierter Kasten.
    glslc -I shaders -DSTAGE_ALPHA -fshader-stage=frag shaders/tonemap.frag -o build/shaders/tonemap_stage.frag.spv
    glslc -I shaders -DSTAGE_ALPHA -fshader-stage=frag shaders/fxaa.frag -o build/shaders/fxaa_stage.frag.spv
    glslc -I shaders -DPREMULTIPLIED -fshader-stage=frag shaders/ui.frag -o build/shaders/ui_premultiplied.frag.spv
    # Dieselben Vertex-Shader noch einmal für Modelle mit Haut über Knochen.
    glslc -DSKINNED -fshader-stage=vert shaders/mesh.vert -o build/shaders/mesh_skinned.vert.spv
    glslc -DSKINNED -fshader-stage=vert shaders/shadow.vert -o build/shaders/shadow_skinned.vert.spv
    # Nur ausdrückliche Tangenten und vorhandene Glanzkarten brauchen diese Varianten.
    glslc -I shaders -DTANGENTS -fshader-stage=vert shaders/mesh.vert -o build/shaders/mesh_tangent.vert.spv
    glslc -I shaders -DTANGENTS -DSKINNED -fshader-stage=vert shaders/mesh.vert -o build/shaders/mesh_tangent_skinned.vert.spv
    glslc -I shaders "${field_side_flags[@]}" -DTANGENTS -fshader-stage=frag shaders/mesh.frag -o build/shaders/mesh_tangent.frag.spv
    glslc -I shaders "${field_side_flags[@]}" -DTANGENTS -DATMOSPHERE -fshader-stage=frag shaders/mesh.frag -o build/shaders/atmosphere_mesh_tangent.frag.spv
    # UV-Lage und feste Transformation je Materialkarte: eigene Vertex- und Fragmentvarianten zu allen
    # Material-Varianten.
    for vertex in mesh mesh_tangent; do
        vertex_flags=(-DMATERIAL_UVS)
        [[ "$vertex" == *tangent* ]] && vertex_flags+=(-DTANGENTS)
        glslc -I shaders "${vertex_flags[@]}" -fshader-stage=vert shaders/mesh.vert -o "build/shaders/${vertex}_uvs.vert.spv"
        glslc -I shaders "${vertex_flags[@]}" -DSKINNED -fshader-stage=vert shaders/mesh.vert \
            -o "build/shaders/${vertex}_uvs_skinned.vert.spv"
    done
    for material in mesh mesh_tangent; do
        material_flags=("${field_side_flags[@]}" -DMATERIAL_UVS)
        [[ "$material" == *tangent* ]] && material_flags+=(-DTANGENTS)
        glslc -I shaders "${material_flags[@]}" -fshader-stage=frag shaders/mesh.frag -o "build/shaders/${material}_uvs.frag.spv"
        glslc -I shaders "${material_flags[@]}" -DATMOSPHERE -fshader-stage=frag shaders/mesh.frag \
            -o "build/shaders/atmosphere_${material}_uvs.frag.spv"
    done
    # UV-Programme je Materialkarte: eigene Vertex- und Fragmentvarianten, die den Weg mit eigener UV-Lage
    # (MATERIAL_UVS) einschließen, auch mit Atmosphäre.
    for vertex in mesh mesh_tangent; do
        vertex_flags=(-DMATERIAL_UVS -DUV_PROGRAMS)
        [[ "$vertex" == *tangent* ]] && vertex_flags+=(-DTANGENTS)
        glslc -I shaders "${vertex_flags[@]}" -fshader-stage=vert shaders/mesh.vert -o "build/shaders/${vertex}_uvprog.vert.spv"
        glslc -I shaders "${vertex_flags[@]}" -DSKINNED -fshader-stage=vert shaders/mesh.vert \
            -o "build/shaders/${vertex}_uvprog_skinned.vert.spv"
        # Eckpunktprogramme spezialisiert: derselbe Eckpunkt-Shader mit dem Strom der Eckpunktprogramme als
        # Spezialisierungskonstanten; gehört zu den *_uvspec-Fragmentshadern.
        glslc -I shaders "${vertex_flags[@]}" -DUV_SPECIALIZED -fshader-stage=vert shaders/mesh.vert \
            -o "build/shaders/${vertex}_uvspec.vert.spv"
        glslc -I shaders "${vertex_flags[@]}" -DUV_SPECIALIZED -DSKINNED -fshader-stage=vert shaders/mesh.vert \
            -o "build/shaders/${vertex}_uvspec_skinned.vert.spv"
        # Derselbe Strom mit 96 Schritten für Teile, deren Eckpunktprogramme mehr als 32 Schritte brauchen; nur
        # solche Teile nehmen ihn, alle anderen bleiben beim schmalen Strom.
        glslc -I shaders "${vertex_flags[@]}" -DUV_SPECIALIZED -DUV_VERTEX_WIDE -fshader-stage=vert shaders/mesh.vert \
            -o "build/shaders/${vertex}_uvspecwide.vert.spv"
        glslc -I shaders "${vertex_flags[@]}" -DUV_SPECIALIZED -DUV_VERTEX_WIDE -DSKINNED -fshader-stage=vert \
            shaders/mesh.vert -o "build/shaders/${vertex}_uvspecwide_skinned.vert.spv"
    done
    for material in mesh mesh_tangent; do
        material_flags=("${field_side_flags[@]}" -DMATERIAL_UVS -DUV_PROGRAMS)
        [[ "$material" == *tangent* ]] && material_flags+=(-DTANGENTS)
        glslc -I shaders "${material_flags[@]}" -fshader-stage=frag shaders/mesh.frag -o "build/shaders/${material}_uvprog.frag.spv"
        glslc -I shaders "${material_flags[@]}" -DATMOSPHERE -fshader-stage=frag shaders/mesh.frag \
            -o "build/shaders/atmosphere_${material}_uvprog.frag.spv"
        # Spezialisiert: dieselben Bindungen, die Programme als Spezialisierungskonstanten
        # (uv_program_special.glsl); die Engine schreibt deren Werte je Programmkombination in die SPIR-V.
        glslc -I shaders "${material_flags[@]}" -DUV_SPECIALIZED -fshader-stage=frag shaders/mesh.frag \
            -o "build/shaders/${material}_uvspec.frag.spv"
        glslc -I shaders "${material_flags[@]}" -DUV_SPECIALIZED -DATMOSPHERE -fshader-stage=frag shaders/mesh.frag \
            -o "build/shaders/atmosphere_${material}_uvspec.frag.spv"
        # Lichtprogramme: spezialisiert mit dem dritten Strom je direktem Licht; nur für Teile mit Lichtprogramm.
        glslc -I shaders "${material_flags[@]}" -DUV_SPECIALIZED -DUV_LIGHT_PROGRAMS -fshader-stage=frag \
            shaders/mesh.frag -o "build/shaders/${material}_uvlit.frag.spv"
        glslc -I shaders "${material_flags[@]}" -DUV_SPECIALIZED -DUV_LIGHT_PROGRAMS -DATMOSPHERE -fshader-stage=frag \
            shaders/mesh.frag -o "build/shaders/atmosphere_${material}_uvlit.frag.spv"
    done
    # Parallax: die Materialvarianten ohne eigene UV-Lage und UV-Programme mit dem Abhängigkeitsplatz und dem
    # längeren Material-Block, je mit Atmosphäre; keine eigenen Vertex-Shader.
    for material in mesh mesh_tangent; do
        material_flags=("${field_side_flags[@]}" -DPARALLAX)
        [[ "$material" == *tangent* ]] && material_flags+=(-DTANGENTS)
        glslc -I shaders "${material_flags[@]}" -fshader-stage=frag shaders/mesh.frag \
            -o "build/shaders/${material}_parallax.frag.spv"
        glslc -I shaders "${material_flags[@]}" -DATMOSPHERE -fshader-stage=frag shaders/mesh.frag \
            -o "build/shaders/atmosphere_${material}_parallax.frag.spv"
    done
    # Szenentiefe im Farbprogramm (-DSCENE_DEPTH): ein Sampler mehr für Teile mit :scene-depth (nur durchscheinend
    # gezeichnet), Interpreter, spezialisiert und mit Lichtprogramm, je mit Atmosphäre. Acht Übersetzer zugleich.
    depth_jobs=()
    depth_compile() {
        glslc "$@" &
        depth_jobs+=("$!")
        if (( ${#depth_jobs[@]} >= 8 )); then
            wait "${depth_jobs[0]}"
            depth_jobs=("${depth_jobs[@]:1}")
        fi
    }
    for material in mesh mesh_tangent; do
        material_flags=("${field_side_flags[@]}" -DMATERIAL_UVS -DUV_PROGRAMS -DSCENE_DEPTH)
        [[ "$material" == *tangent* ]] && material_flags+=(-DTANGENTS)
        depth_compile -I shaders "${material_flags[@]}" -fshader-stage=frag shaders/mesh.frag \
            -o "build/shaders/${material}_uvprog_scenedepth.frag.spv"
        depth_compile -I shaders "${material_flags[@]}" -DATMOSPHERE -fshader-stage=frag shaders/mesh.frag \
            -o "build/shaders/atmosphere_${material}_uvprog_scenedepth.frag.spv"
        depth_compile -I shaders "${material_flags[@]}" -DUV_SPECIALIZED -fshader-stage=frag shaders/mesh.frag \
            -o "build/shaders/${material}_uvspec_scenedepth.frag.spv"
        depth_compile -I shaders "${material_flags[@]}" -DUV_SPECIALIZED -DATMOSPHERE -fshader-stage=frag shaders/mesh.frag \
            -o "build/shaders/atmosphere_${material}_uvspec_scenedepth.frag.spv"
        depth_compile -I shaders "${material_flags[@]}" -DUV_SPECIALIZED -DUV_LIGHT_PROGRAMS -fshader-stage=frag \
            shaders/mesh.frag -o "build/shaders/${material}_uvlit_scenedepth.frag.spv"
        depth_compile -I shaders "${material_flags[@]}" -DUV_SPECIALIZED -DUV_LIGHT_PROGRAMS -DATMOSPHERE -fshader-stage=frag \
            shaders/mesh.frag -o "build/shaders/atmosphere_${material}_uvlit_scenedepth.frag.spv"
    done
    # Dieselben Familientokens bestimmen die direkten Module und ihre MSAA-Fassungen.
    mesh_flags() {
        local name="$1"
        flags=()
        [[ "$name" == atmosphere_* ]] && flags+=(-DATMOSPHERE)
        [[ "$name" == *_tangent* ]] && flags+=(-DTANGENTS)
        [[ "$name" == *_parallax* ]] && flags+=(-DPARALLAX)
        case "${name}_" in
            *_uvs_*) flags+=(-DMATERIAL_UVS) ;;
            *_uvprog_*) flags+=(-DMATERIAL_UVS -DUV_PROGRAMS) ;;
            *_uvspec_*) flags+=(-DMATERIAL_UVS -DUV_PROGRAMS -DUV_SPECIALIZED) ;;
            *_uvlit_*) flags+=(-DMATERIAL_UVS -DUV_PROGRAMS -DUV_SPECIALIZED -DUV_LIGHT_PROGRAMS) ;;
            *_uvspecproc_*) flags+=(-DMATERIAL_UVS -DUV_PROGRAMS -DUV_SPECIALIZED -DUV_PROCEDURAL -DUV_SPECIAL_LONG) ;;
            *_uvspecshort_*) flags+=(-DMATERIAL_UVS -DUV_PROGRAMS -DUV_SPECIALIZED -DUV_PROCEDURAL -DUV_SPECIAL_SHORT) ;;
        esac
        [[ "$name" == *_scenedepth* ]] && flags+=(-DSCENE_DEPTH)
        return 0
    }
    for material in mesh mesh_tangent; do
        for family in uvspecproc uvspecshort; do
            for prefix in "" atmosphere_; do
                for suffix in "" _scenedepth; do
                    name="${prefix}${material}_${family}${suffix}"
                    mesh_flags "$name"
                    depth_compile -I shaders "${flags[@]}" "${field_side_flags[@]}" -fshader-stage=frag shaders/mesh.frag \
                        -o "build/shaders/${name}.frag.spv"
                done
            done
        done
    done
    for job in "${depth_jobs[@]}"; do wait "$job"; done
    # Prüfkerne der spezialisierten Programme.
    glslc -I shaders -DUV_SPECIALIZED -fshader-stage=compute shaders/uv_program_probe.comp \
        -o build/shaders/uv_program_probe_special.comp.spv
    glslc -I shaders -DUV_SPECIALIZED -DUV_SPECIAL_VERTEX -fshader-stage=compute shaders/uv_program_probe.comp \
        -o build/shaders/uv_program_probe_vertex.comp.spv
    # Ausgestanzte Materialien, deren Schatten die Deckkraft des Bilds braucht.
    glslc -DCUTOUT -fshader-stage=vert shaders/shadow.vert -o build/shaders/shadow_cutout.vert.spv
    # Ausgestanzte Modelle mit eigener UV-Lage und Transformation lesen im Schatten dieselbe Farbkarten-UV wie im
    # Bild (map_uvs in morph.glsl).
    glslc -DCUTOUT -DMATERIAL_UVS -fshader-stage=vert shaders/shadow.vert -o build/shaders/shadow_cutout_uvs.vert.spv
    # Die Eckpunkte des Programms der Maske im Schatten (shadow_mask.frag), starr und mit Haut.
    glslc -I shaders -DSHADOW_PROGRAM -fshader-stage=vert shaders/shadow.vert -o build/shaders/shadow_mask.vert.spv
    glslc -I shaders -DSHADOW_PROGRAM -DSKINNED -fshader-stage=vert shaders/shadow.vert \
        -o build/shaders/shadow_mask_skinned.vert.spv
    # Das Programm der Maske spezialisiert, je Familie wie mesh.frag (spec, proc, short).
    glslc -I shaders -DUV_SPECIALIZED -fshader-stage=frag shaders/shadow_mask.frag -o build/shaders/shadow_mask_uvspec.frag.spv
    glslc -I shaders -DUV_SPECIALIZED -DUV_PROCEDURAL -DUV_SPECIAL_LONG -fshader-stage=frag shaders/shadow_mask.frag \
        -o build/shaders/shadow_mask_uvspecproc.frag.spv
    glslc -I shaders -DUV_SPECIALIZED -DUV_PROCEDURAL -DUV_SPECIAL_SHORT -fshader-stage=frag shaders/shadow_mask.frag \
        -o build/shaders/shadow_mask_uvspecshort.frag.spv
    # Decals in ihrer zweiten Mischart (abdunkeln statt übermalen).
    glslc -I shaders -DMULTIPLY -fshader-stage=frag shaders/decals.frag -o build/shaders/decals_multiply.frag.spv
    # Decals mit Material (Programm, Satz, Eigenleuchten), je Mischart und mit Atmosphäre, und die Schichten vor dem
    # Licht (DBuffer).
    glslc -I shaders -DMATERIAL -fshader-stage=frag shaders/decals.frag -o build/shaders/decals_material.frag.spv
    glslc -I shaders -DMATERIAL -DMULTIPLY -fshader-stage=frag shaders/decals.frag \
        -o build/shaders/decals_material_multiply.frag.spv
    glslc -I shaders -DMATERIAL -DDBUFFER -fshader-stage=frag shaders/decals.frag -o build/shaders/decals_layers.frag.spv
    glslc -I shaders -DATMOSPHERE -DMATERIAL -fshader-stage=frag shaders/decals.frag \
        -o build/shaders/atmosphere_decals_material.frag.spv
    glslc -I shaders -DATMOSPHERE -DMATERIAL -DMULTIPLY -fshader-stage=frag shaders/decals.frag \
        -o build/shaders/atmosphere_decals_material_multiply.frag.spv
    for kind in mesh decals sprites world_text; do
        glslc -I shaders "${field_side_flags[@]}" -DATMOSPHERE -fshader-stage=frag "shaders/$kind.frag" -o "build/shaders/atmosphere_$kind.frag.spv"
    done
    # Spiegelungen im Bildraum: reflect.frag mit Halbierungen nach dem Treffer (-DREFINE), mit Reflexionsproben
    # (-DPROBES) und mit beidem.
    for variant in refine probes probes_refine; do
        reflect_flags=()
        [[ "$variant" == *probes* ]] && reflect_flags+=(-DPROBES)
        [[ "$variant" == *refine* ]] && reflect_flags+=(-DREFINE)
        glslc -I shaders "${reflect_flags[@]}" "${field_side_flags[@]}" -fshader-stage=frag shaders/reflect.frag \
            -o "build/shaders/reflect_$variant.frag.spv"
    done
    for kind in relight_rays relight_gather; do
        glslc -I shaders -DATMOSPHERE -fshader-stage=compute "shaders/$kind.comp" -o "build/shaders/atmosphere_$kind.comp.spv"
    done
    glslc -I shaders -DATMOSPHERE -DMULTIPLY -fshader-stage=frag shaders/decals.frag -o build/shaders/atmosphere_decals_multiply.frag.spv
    glslc -I shaders -DPIXEL_HUD shaders/upscale.frag -o build/shaders/upscale_hud.frag.spv
    # Mehrfachabtastung: jede Fassung von mesh.frag noch einmal mit -DMSAA_TARGETS (Oberfläche und Tiefe als Bits in
    # Ganzzahlzielen) als *_msaa.frag.spv, für die Pipelines des Durchgangs mit mehreren Abtastungen. Die Angaben
    # folgen aus dem Namen der Fassung (mesh_flags). Acht Übersetzer zugleich.
    msaa_jobs=()
    for spv in build/shaders/mesh*.frag.spv build/shaders/atmosphere_mesh*.frag.spv; do
        name="$(basename "$spv" .frag.spv)"
        [[ "$name" == *_msaa ]] && continue
        # Teile mit Szenentiefe zeichnen nur durchscheinend, also immer mit einer Abtastung: kein Zwilling.
        [[ "$name" == *_scenedepth* ]] && continue
        mesh_flags "$name"
        glslc -I shaders "${flags[@]}" -DMSAA_TARGETS "${field_side_flags[@]}" -fshader-stage=frag shaders/mesh.frag \
            -o "build/shaders/${name}_msaa.frag.spv" &
        msaa_jobs+=("$!")
        if (( ${#msaa_jobs[@]} >= 8 )); then
            wait "${msaa_jobs[0]}"
            msaa_jobs=("${msaa_jobs[@]:1}")
        fi
    done
    for job in "${msaa_jobs[@]}"; do wait "$job"; done
    # Helle Kanten: die Himmel mit gestauchten hellen Werten für den Durchgang mit mehreren Abtastungen
    # (msaa_compress.glsl) und der Abschluss, der die Farbe entpackt.
    glslc -I shaders -DMSAA_COMPRESS -fshader-stage=frag shaders/sky.frag -o build/shaders/sky_msaa.frag.spv
    glslc -I shaders -DMSAA_COMPRESS -fshader-stage=frag shaders/atmosphere_sky.frag \
        -o build/shaders/atmosphere_sky_msaa.frag.spv
    glslc -I shaders -DMSAA_COMPRESSED -fshader-stage=frag shaders/msaa_settle.frag -o build/shaders/msaa_unpack.frag.spv
    mv -f build/shaders/.stamp.start build/shaders/.stamp
fi

command="${FPM_COMMAND:-build}"
# -rdynamic exportiert die bind(C)-Prozeduren, damit die LuaJIT-FFI sie findet.
fpm=(fpm)
# dist erzwingt dieselbe CPU-Grenze auch für den C-Anteil des SDL-Bindings.
c_flags=()
[ "$profile" != dist ] || c_flags=(--c-flag "-O3 -march=x86-64-v2 -mtune=generic")
if [ "$command" = build ]; then
    exec "${fpm[@]}" build --flag "$profile_flags" --link-flag "-rdynamic" "${c_flags[@]}" "$@"
fi
# run und test: erst unter der Sperre bauen, dann die Sperre zurückgeben und starten.
before=()
for argument in "$@"; do
    [ "$argument" != "--" ] || break
    before+=("$argument")
done
"${fpm[@]}" "$command" --flag "$profile_flags" --link-flag "-rdynamic" "${c_flags[@]}" "${before[@]}" --runner true > /dev/null
flock -u 8
exec 8>&-
exec "${fpm[@]}" "$command" --flag "$profile_flags" --link-flag "-rdynamic" "${c_flags[@]}" "$@"
