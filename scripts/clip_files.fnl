;; Nachbesserungen an Abläufen anwenden: <Datei>.clips neben jeder Datei mit Abläufen, gefunden ohne Angabe wie
;; .model und .material. model_files.fnl ruft register vor dem ersten Laden eines Modells für die glb des Modells und
;; für jede Ablaufquelle seiner .model; die Schicht liest die Datei einmal je Pfad und Lauf und meldet ihre
;; Nachbesserungen der Engine (model_rules.clip-edits), die sie an der Datei anwendet, bevor ihre Abläufe einem Modell
;; zugeordnet werden. Ohne Datei geschieht nichts als ein Blick, ob es sie gibt: Jedes Bild bleibt bitgleich.
;;
;; Neuladen (F6): Die Engine ruft vor dem Neuladen der Assets engine-assets-reloading; reload liest jede bekannte
;; .clips neu und meldet einen geänderten Stand, die Engine baut betroffene Modelle neu.
(local ct (require :clip_text))
(local rules (require :model_rules))
(local lookup (require :material_lookup))

(local state (or (rawget _G :__engine-clip-files)
                 (let [fresh {:files {} :order [] :told {} :told-count 0}]
                   (rawset _G :__engine-clip-files fresh)
                   fresh)))
(local TOLD_MOST 20)

(fn tell [text]
  (when (not (. state.told text))
    (tset state.told text true)
    (set state.told-count (+ state.told-count 1))
    (when (<= state.told-count TOLD_MOST)
      (print (.. "Nachbesserungen: " text)))))

(fn read-all [path]
  (let [file (and path (io.open path "rb"))]
    (when file
      (let [text (file:read "*a")]
        (file:close)
        text))))

(fn file-text [glb]
  "Der Text der .clips zur Datei glb (Projektpfad) oder false."
  (let [path (ct.clips-path glb)
        found (and state.engine state.engine.asset-file (state.engine.asset-file path))]
    (or (read-all (or found path)) false)))

(fn apply [glb text]
  "Meldet den Stand einer .clips der Engine; ohne Text (oder unlesbar) nimmt sie die Nachbesserungen zurück."
  (let [(document cause) (if text (ct.read-text text (ct.clips-path glb)) (values nil nil))]
    (when (and text (not document)) (tell cause))
    (when document
      (each [_ problem (ipairs document.problems)] (tell problem)))
    (let [(ok problem) (pcall rules.clip-edits glb (if document (ct.edits document) []))]
      (when (not ok) (tell (.. glb ": " (tostring problem)))))))

(fn clean-path [glb]
  (let [plain (and (= (type glb) :string) (or (glb:match "^(.-)#") glb))]
    (and plain (not= plain "") (lookup.project-path plain))))

(fn register [glb]
  "Vor dem Laden: die .clips zur Datei glb einmal je Pfad lesen und melden (ohne Datei: nichts)."
  (let [clean (clean-path glb)]
    (when (and clean (= (. state.files clean) nil))
      (let [text (file-text clean)]
        (tset state.files clean text)
        (table.insert state.order clean)
        (when text (apply clean text))))))

(fn note-change []
  "Ein neuer Stand der Nachbesserungen ging an die Engine (Neuladen, Editor); laufende
  Animationsgraphen schlagen ihre Abläufe danach neu nach (animation_graphs.edits-stamp)."
  (rawset _G :__engine-clip-edits-stamp (+ 1 (or (rawget _G :__engine-clip-edits-stamp) 0))))

(fn reload []
  "F6: jede bekannte .clips neu lesen; ein geänderter oder entfernter Stand geht an die Engine."
  (each [_ clean (ipairs state.order)]
    (let [old (. state.files clean)
          text (file-text clean)]
      (when (not= old text)
        (tset state.files clean text)
        (apply clean text)
        (note-change)
        (print (.. "Nachbesserungen neu gelesen: " (ct.clips-path clean)))))))

(fn forget [glb]
  "Vergisst den gelesenen Stand zu einer Datei (Editor nach dem Speichern): das nächste register liest neu."
  (let [clean (clean-path glb)]
    (when clean
      (tset state.files clean nil)
      (for [index (length state.order) 1 -1]
        (when (= (. state.order index) clean) (table.remove state.order index))))))

(fn forget-all []
  "Weltleeren und Projektwechsel: Gelesenes gilt nicht mehr (die Engine vergisst ihre Nachbesserungen dabei auch)."
  (each [key (pairs state.files)] (tset state.files key nil))
  (for [index (length state.order) 1 -1] (table.remove state.order index)))

(fn report [glb]
  "Die .clips zu einer Datei und ihre Nachbesserungen, oder nil ohne Datei."
  (let [clean (clean-path glb)
        text (and clean (file-text clean))
        document (and text (ct.read-text text (ct.clips-path clean)))]
    (when document {:file (ct.clips-path clean) :edits (ct.edits document)})))

(fn before-reload []
  "Vorhaken des Neuladens (F6): erst die .clips, dann die Materialdateien (materials.reload-begin)."
  (reload)
  (let [materials (. package.loaded :materials)]
    (when (and materials materials.reload-begin) (materials.reload-begin))))

(fn install [exports]
  (set state.engine exports)
  (set _G.engine-assets-reloading before-reload)
  exports)

{: install : register : reload : forget : forget-all : report : note-change}
