#!/usr/bin/env bash
# Gruppe: Szenendaten ohne Engine unter LuaJIT: Komponentenschema und Werte (component_values), Knoten aus Szenentext (scene_nodes)
# Area: world
source tools/check/lib.sh

for flag in "" -joff; do
    expect "component_values_check: alle 566 Prüfungen bestanden" \
        bash -c "cd build/scripts && luajit $flag test_component_values_alone.lua" # scripts/test_component_values_alone.fnl
    expect "scene_nodes_check: alle 108 Prüfungen bestanden" \
        bash -c "cd build/scripts && luajit $flag test_scene_nodes_alone.lua" # scripts/test_scene_nodes_alone.fnl
done
