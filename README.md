# Fen

Eine leichtgewichtige 3D-Engine in Fortran 2018 mit SDL3 GPU (Vulkan) und Skripten in Fennel/LuaJIT, für Linux.

**Stand:** im Aufbau. Fen entsteht Schicht für Schicht aus einer älteren Engine; heute baut nur das Gerüst
(Schicht F0). Ziele und Grenzen: `LEITLINIEN.md`.

## Bauen

Voraussetzungen: gfortran ab 13, fpm ab 0.13.

```bash
./build.sh
./run.sh fen -- --version
tools/check.sh
```
