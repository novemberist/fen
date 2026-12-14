#!/usr/bin/env bash
# Prüflauf von Fen, vor jedem Commit.
#   tools/check.sh            voller Lauf: Profile debug und release bauen, alle Gruppen außer denen des Tageslaufs
#   tools/check.sh daily      dazu die Gruppen mit „# Stufen: täglich“
#   tools/check.sh quick      nur Profil debug, alle Gruppen des vollen Laufs; belegt keinen Commit
#   tools/check.sh docs       nur Dokumentation geändert (jede andere Änderung ist ein Fehler), Wächter ohne Bau
#   tools/check.sh <gruppe …> nur die genannten Gruppen (debug); belegt keinen Commit
# Am Ende stehen die Budgets (tools/check_budgets.py) und die Wächter für Anweisungen und Namen. Ein bestandener
# voller Lauf, Tageslauf oder docs-Lauf schreibt den Beleg build/check/receipt (Baum-Hash aller Änderungen); der Hook
# pre-commit verlangt ihn. Zeiten je Gruppe: build/check/times.tsv; Ergebnisverlauf: build/check/history.tsv.
set -uo pipefail
export LC_ALL=C
cd "$(dirname "$0")/.."
ROOT="$(pwd)"
out=build/check
# Modultests und Gruppen legen Zwischenstände in build/tmp ab; ein frischer Klon hat es noch nicht.
mkdir -p "$out" build/tmp
stage="${1:-full}"
groups=()
case "$stage" in
    full|daily|quick|docs) shift || true ;;
    *) stage=named; groups=("$@") ;;
esac

# Baum-Hash des Arbeitsstands (alle Änderungen und neuen Dateien, wie nach `git add -A`), ohne den Index zu berühren.
tree_hash() {
    local index
    index="$ROOT/build/check/index.$$"
    rm -f "$index"
    cp "$(git rev-parse --git-dir)/index" "$index" 2> /dev/null || true
    GIT_INDEX_FILE="$index" git add -A > /dev/null 2>&1
    GIT_INDEX_FILE="$index" git write-tree
    rm -f "$index"
}

failed=()
guards() {
    # Die Sperrklinke senkt nur im vollen Lauf und im Tageslauf (zweites Argument), nie in Zwischenständen.
    python3 tools/check_budgets.py ${1:+--times "$1"} ${2:+--lower} > "$out/budgets.log" 2>&1 || failed+=(budgets)
    grep -E '^(FEHLER|Budget gesenkt)' "$out/budgets.log" || true
    python3 tools/check_guides.py > "$out/guides.log" 2>&1 || failed+=(guides)
    python3 tools/check_names.py > "$out/names.log" 2>&1 || failed+=(names)
    grep -h '^FEHLER' "$out/guides.log" "$out/names.log" || true
}

# Der Beleg gilt für den Stand zu Beginn des Laufs; hat sich während des Laufs etwas geändert, gibt es keinen.
start_tree="$(tree_hash)"
finish() {
    if [ "${#failed[@]}" -eq 0 ] && [ "$(tree_hash)" != "$start_tree" ]; then
        echo "FEHLER: Während des Laufs hat sich der Stand geändert; kein Beleg. Noch einmal fahren."
        failed+=(stand)
    fi
    if [ "${#failed[@]}" -eq 0 ]; then
        if [ "$stage" = full ] || [ "$stage" = daily ] || [ "$stage" = docs ]; then
            printf '%s\t%s\n' "$start_tree" "$stage" > "$out/receipt"
        fi
        echo "Prüflauf ($stage) BESTANDEN"
        exit 0
    fi
    rm -f "$out/receipt"
    echo "Prüflauf ($stage) GESCHEITERT: ${failed[*]}"
    exit 1
}

if [ "$stage" = docs ]; then
    changed="$( (git diff --name-only HEAD 2> /dev/null; git ls-files -o --exclude-standard) | sort -u)"
    while IFS= read -r path; do
        [ -n "$path" ] || continue
        case "$path" in
            *.md|docs/*) ;;
            *) echo "FEHLER: Stufe docs, aber $path ist keine Dokumentation"; failed+=(docs) ;;
        esac
    done <<< "$changed"
    guards
    finish
fi

profiles=(debug)
[ "$stage" = quick ] || [ "$stage" = named ] || profiles+=(release)
for profile in "${profiles[@]}"; do
    start=$SECONDS
    if ! PROFILE="$profile" ./build.sh > "$out/build_$profile.log" 2>&1 \
        || ! PROFILE="$profile" FPM_COMMAND=test ./build.sh --runner true > "$out/build_tests_$profile.log" 2>&1; then
        tail -20 "$out/build_$profile.log" "$out/build_tests_$profile.log" 2> /dev/null
        failed+=("build_$profile")
        finish
    fi
    echo "Bau $profile: $((SECONDS - start)) s"
done
FEN_MAIN="$(PROFILE=debug FPM_COMMAND=run ./build.sh fen --runner echo 2> /dev/null | tail -1)"
export FEN_MAIN

if [ "$stage" != named ]; then
    for group in tools/check/*.sh; do
        name="$(basename "$group" .sh)"
        [ "$name" != lib ] || continue
        if [ "$(python3 tools/check_budgets.py --stage-of "$group")" = daily ] && [ "$stage" != daily ]; then
            continue
        fi
        groups+=("$name")
    done
fi

: > "$out/times.tsv"
commit="$(git rev-parse --short HEAD 2> /dev/null || echo none)"
for name in "${groups[@]}"; do
    file="tools/check/$name.sh"
    [ -f "$file" ] || { echo "FEHLER: Gruppe $name gibt es nicht"; failed+=("$name"); continue; }
    kind="$(python3 tools/check_budgets.py --stage-of "$file")"
    start="$(date +%s.%N)"
    # Harte Grenze gegen hängende Gruppen; das Budget je Gruppe (60 s) prüft der Wächter danach.
    if timeout 300 bash "$file" > "$out/$name.log" 2>&1; then status=bestanden; else status=gescheitert; failed+=("$name"); fi
    seconds="$(echo "$(date +%s.%N) - $start" | bc)"
    printf '%s\t%s\t%.1f\n' "$name" "$kind" "$seconds" >> "$out/times.tsv"
    [ "$stage" = named ] || printf '%s\t%s\t%s\t%s\n' "$(date -Iseconds)" "$commit" "$name" "$status" >> "$out/history.tsv"
    printf '%-30s %-11s %6.1f s\n' "$name" "$status" "$seconds"
    [ "$status" = bestanden ] || tail -15 "$out/$name.log"
done

if [ "$stage" = named ] || [ "$stage" = quick ]; then
    guards
elif [ "$stage" = full ] || [ "$stage" = daily ]; then
    guards "$out/times.tsv" lower
else
    guards "$out/times.tsv"
fi
finish
