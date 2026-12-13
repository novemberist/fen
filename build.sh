#!/usr/bin/env bash
# Einziger Einstiegspunkt für den Build: Shader übersetzen, danach fpm.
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

profile="${PROFILE:-debug}"
flags="$(profile_flag_of "$profile")" || { echo "Unbekanntes PROFILE: $profile (debug, release, dist, sanitize, temps)" >&2; exit 2; }

mkdir -p build
# Zwei Aufrufe im selben Verzeichnis warten aufeinander; ein laufendes Programm hält die Sperre nicht.
exec 8> build/.lock
if ! flock -n 8; then
    echo "build.sh: wartet auf einen anderen Build in diesem Verzeichnis …" >&2
    flock 8
fi

# Shader werden nur neu übersetzt, wenn sich eine Quelle geändert hat (dann alle: Ein geändertes Makro oder ein
# eingebundener Shader-Teil betrifft auch Dateien, die selbst unverändert sind).
newer_than() {
    # Ob es unter den übrigen Argumenten (Verzeichnisse) eine Datei gibt, die neuer ist als die Marke $1.
    local stamp="$1"
    shift
    [ ! -e "$stamp" ] || [ -n "$(find "$@" -type f -newer "$stamp" -print -quit 2> /dev/null)" ]
}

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
# Die Skript-API aus ihrer Beschreibung erzeugen (src/script/script_api.f90, scripts/engine_c.lua; beide nicht
# eingecheckt). Steht ein Name zweimal in api/script_api.txt, endet der Bau hier mit der Zeilennummer.
python3 tools/gen_script_api.py > /dev/null || exit 1
fpm=(fpm)
if [ "$command" = build ]; then
    exec "${fpm[@]}" build --flag "$flags" "$@"
fi
# run und test: erst unter der Sperre bauen, dann die Sperre zurückgeben und starten.
before=()
for argument in "$@"; do
    [ "$argument" != "--" ] || break
    before+=("$argument")
done
"${fpm[@]}" "$command" --flag "$flags" "${before[@]}" --runner true > /dev/null
flock -u 8
exec 8>&-
exec "${fpm[@]}" "$command" --flag "$flags" "$@"
