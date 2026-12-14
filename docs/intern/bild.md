# Bild: Ablauf eines Bildes und Ladehinweis

Einzelheiten für die Arbeit am Renderer (`src/render/`; Wegweiser: `CLAUDE.md`). Vor der Arbeit an diesem Gebiet ganz
lesen.

## Pipelines vor dem Bild

- `renderer%draw` ruft vor `sdl_acquire_gpu_command_buffer` `prepare_frame` (`renderer_prepare.f90`): Es legt die
  Pipelines an, die das Bild sonst beim ersten Gebrauch anlegte (Oberfläche, Schatten der Materialmasken,
  Nebenansichten, Szene oder Ansichtsrechtecke, Abschluss und Verdeckung), über dieselben Auswahlfunktionen in
  derselben Reihenfolge wie `draw`. Deshalb sind die Bilder bitgleich mit und ohne das Vorziehen.
- Wer eine Pipeline beim ersten Gebrauch im Bild anlegt (neues `ensure_*`, neue Fassung je Auftrag), zieht sie in
  `prepare_frame` mit vor: Die Gruppe `load_hint` verlangt „Pipelines im Bild: 0“. Teilt die Entscheidung das Bild mit
  dem Vorziehen, gehört sie in eine gemeinsame Funktion (Muster: `batch_material_pipeline`, `post_settings_of`,
  `setup_secondary`, `shadow_mask_pipelines`, `post_chain%prepare_pipelines`).
- Die Zahl der Abtastungen stellt `prepare_msaa` schon vor dem Bild um (Pipelines; die Ziele in Bildgröße entstehen
  weiter in `ensure_depth_texture`). Was erst im Bild feststeht (Flares, Dauerblendung, ob eine Tiefenkopie oder ein
  Ziel sich anlegen lässt), bleibt dort; fällt so eine Entscheidung anders aus als vorhergesagt, entsteht höchstens
  eine Pipeline zu viel oder eine im Bild.
- Ausnahme: Fotos (`record_photo`, `renderer_screenshot.f90`) rufen kein `prepare_frame`; ihre Pipelines entstehen
  im Befehlspuffer des Fotos. Fotos laufen nur in Läufen ohne Hinweis von Bedeutung (Prüfungen, Abzüge).

## Ladehinweis

- `load_hint.f90`: Bild aus festem Text (Titel aus `project.game`, darunter „Lädt …“, nach 0,5 s Übersetzungszeit
  „Shader werden übersetzt (n)“) mit eigenem kleinem Zeichenvorrat, mittig über einer grauen Fläche, Pixeldichte aus
  `window_extent`. Das erste Bild direkt nach dem Gerät, vor `scene%init` (`app/main.f90`), danach während des Ladens
  alle 0,2 s an jedem `load_enter` (Haken `load_set_wait` in `load_timing.f90`, nur im Hauptthread) und bei jedem
  `require`, solange `scripting%load` läuft (`load_pulse`: Hülle um `require`, kein Haken des Interpreters, der
  LuaJIT vom Übersetzen abhielte). Stumm bleibt er in jedem langen Stück ohne diese Stellen: ein einzelner
  Treiberaufruf, Decodieren und glTF-Lesen ohne eigenen Abschnitt, Lua-Rechnung zwischen zwei `require`.
  Gezählt wird ein Hinweisbild nur, wenn der Text darin steht.
- Im laufenden Spiel erscheint er nur, wenn `prepare_frame` länger als 0,5 s Pipelines übersetzt. Er zählt keinen
  Schritt, steht in keinem Foto; `--headless` hat keinen. Beim Laden verwirft er Tasten, Text und Maus (Drücken und
  Loslassen); im Lauf bleiben Ereignisse für die Schleife stehen. Schließen beim Laden beendet den Lauf ohne
  Spielstart („Ladehinweis: Fenster beim Laden geschlossen; Ende ohne Spielstart“).
- Mit `--frames` endet der Lauf mit „Ladehinweis: n Bilder; Pipelines im Bild: m“ (m: im Befehlspuffer eines
  Bildes angelegte Pipelines). Die Gruppe `load_hint` fährt Editor, Materialeditor mit Knotenmaterial und ein
  Beispiel (auch mit 4 Abtastungen samt Pixelansicht oder samt Szenenrechteck und Farbfilter) mit leerem Shader-Cache
  des Treibers (`MESA_SHADER_CACHE_DIR` unter `build/tmp`) und verlangt n ≥ 2 und m = 0.
