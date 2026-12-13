#!/usr/bin/env bash
# Gruppe: Skriptbausteine ohne Engine unter LuaJIT, mit und ohne JIT: Zufall (dice), Signale und Countdown-Listen, Spielstände (saves)
# Area: script
source tools/check/lib.sh

# Jede Prüfung zweimal, mit dem JIT-Übersetzer und ohne (-joff): Die Ergebnisse dürfen nicht davon abhängen, ob
# LuaJIT eine Stelle übersetzt hat. Die Drehbücher prüfen auch, dass Würfe, Zustellen und Schritte nichts anlegen.
for flag in "" -joff; do
    expect "dice_check: alle 81 Prüfungen bestanden" \
        bash -c "cd build/scripts && luajit $flag test_dice.lua" # scripts/test_dice.fnl
    expect "signals_alone_check: alle 246 Prüfungen bestanden" \
        bash -c "cd build/scripts && luajit $flag test_signals_alone.lua" # scripts/test_signals_alone.fnl
    expect "saves_check: alle 65 Prüfungen bestanden" \
        bash -c "cd build/scripts && luajit $flag test_saves.lua" # scripts/test_saves.fnl
done
