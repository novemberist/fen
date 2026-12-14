#!/usr/bin/env bash
# Gruppe: Editor, Datei → Exportieren …: Crystal Hunt mit dem echten Packer (Programm des Prüflaufs) bis zum fertigen Paket mit Fortschritt und gemerktem Ordner; Fehlerfall (fremder Zielordner, Hinweis, Projektdatei unverändert); Abbruch eines laufenden Exports (Ersatzpacker, SIGTERM, kein Enkel bleibt)
# Area: editor
source tools/check/lib.sh
export SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1
dir="$PWD/build/check/editor_export"
rm -rf "$dir"
mkdir -p "$dir"
# Der Projektordner heißt wie das Paket und das Programm darin.
cp -r examples/crystal_hunt "$dir/crystal_hunt"
# Eigene Schreibwurzel: Einstellungen, „Zuletzt geöffnet“ und die Ausgabe des Packers bleiben in der Gruppe.
export FEN_WRITE_DIR="$dir/write"
main="$(realpath "$FEN_MAIN")"

# Packer des Drehbuchs (engine.state.editor-export :tool): schreibt seine Argumente nach args.txt und ruft den echten
# Packer mit dem Programm des Prüflaufs statt eines eigenen Baus; mit der Datei mode = abort spielt er zwei Schritte
# und wartet, bis SIGTERM kommt (Marke term.mark). Sein Kind beendet er nicht selbst: Das muss das Signal an die ganze
# Gruppe tun (job-stop des Editors).
cat > "$dir/packer.sh" << PACKER
#!/bin/sh
dir=\$(dirname "\$0")
printf '%s\n' "\$@" > "\$dir/args.txt"
if [ "\$(cat "\$dir/mode" 2> /dev/null)" = abort ]; then
    trap 'echo "FEHLER: Abgebrochen (SIGTERM); altes Paket unverändert" >&2; echo term > "\$dir/term.mark"; exit 1' TERM
    echo "Schritt 1/6 Prüfen"
    echo "Schritt 2/6 Bauen"
    sleep 60 & child=\$!
    echo \$child > "\$dir/child.pid"
    wait \$child
    exit 0
fi
exec "$PWD/tools/package.sh" "\$@" --program "$main"
PACKER
chmod +x "$dir/packer.sh"

expect "editor_export: alle 56 Prüfungen bestanden" "$FEN_MAIN" --no-validation --editor "$dir/crystal_hunt" \
    --script scripts/test_editor_export.fnl --size 1280 720 --frames 20000
# Kein Kind des Ersatzpackers bleibt.
if [ -f "$dir/child.pid" ] && kill -0 "$(cat "$dir/child.pid")" 2> /dev/null; then
    echo "FEHLER: das Kind des abgebrochenen Packers läuft weiter"
    exit 1
fi
# Das Paket des Editors startet.
expect "main: 5 Frames gezeichnet" env XDG_DATA_HOME="$dir/data" "$dir/pkg/crystal_hunt/start.sh" --no-validation \
    --frames 5
