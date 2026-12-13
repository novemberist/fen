;; Drehbuch der Widgets aus einer .ui-Datei: Bau von assets/ui/widgets.ui, dazu Menüleiste, Liste, Baum, Zeitleiste und
;; Knotenfläche aus Daten in den Ankern der Datei (das Bild nach Schritt 1 ist die Referenz der Gruppe); dann Klick auf
;; einen Knopf, Fokus und Tippen in ein Textfeld, Rücktaste, Tab zum nächsten Fokusziel. Eingaben über den Befehlskanal
;; (control-pointer, control-button, control-key, type-text). Zuvor: Jeder Sprachschlüssel w.* der Module unter
;; scripts/ (wörtlich oder zusammengesetzt) steht in den Tabellen de und en. Am Ende steht eine Zeile mit dem Ergebnis.
(local bit (require :bit))
(local engine (require :engine))
(local ui (require :ui))
(local source (require :ui_source))
(local theme (require :ui_theme))
(local widgets (require :ui_widgets))
(local form (require :ui_widgets_form))
(local menus (require :ui_widgets_menus))
(local data (require :ui_widgets_data))
(local tree (require :ui_widgets_data_tree))
(local timeline (require :ui_widgets_timeline))
(local graph (require :ui_widgets_graph))
(local lang (require :lang))
(local timeline-model (require :ui_timeline_model))

(local path "assets/ui/widgets.ui")
(local state engine.state)
(var passed 0)
(var failed 0)
(var tick 0)
(local seen {:clicks 0 :texts []})

(fn check [text ok]
  (if ok
      (set passed (+ passed 1))
      (do (set failed (+ failed 1))
          (print (.. "ui_widgets_input: FEHLER: " text)))))

(fn id [name] (. state.ids name))

(fn center [name]
  (let [(x y w h) (engine.element-rect (id name))]
    (values (+ x (/ w 2)) (+ y (/ h 2)))))

(fn rect-of [name]
  (let [(x y w h) (engine.element-rect (id name))] [x y w h]))

(fn fill-anchors [root routes]
  "Setzt die Widgets aus Daten in die freien Anker der Datei."
  (let [font state.fonts.body]
    (menus.bar {:root root :routes routes :root-name :main :parent (id "menu") :rect (rect-of "menu") :font font
                :items [{:label "File" :items [{:id "new" :label "New" :shortcut "Ctrl+N"} {:id "open" :label "Open"}]}
                        {:label "Edit" :items [{:id "undo" :label "Undo"}]}]})
    (data.add-root :main root routes)
    (data.list {:parent (id "list") :rect (rect-of "list") :font font :selection :single
                :rows (fcollect [i 1 30] {:label (.. "Row " i)})})
    (tree.add-root :main root routes)
    (tree.create {:parent (id "tree") :rect (rect-of "tree") :font font
                  :nodes [{:id "a" :label "Scene" :depth 0 :expanded true} {:id "a1" :label "Yard" :depth 1}
                          {:id "a2" :label "House" :depth 1 :expanded true} {:id "a21" :label "Door" :depth 2}]})
    (timeline.add-root :main root routes)
    (timeline.create {:parent (id "timeline") :rect (rect-of "timeline") :fps 30
                      :data {:tracks [{:id "door" :name "Door" :keys [0 0.5 1]} {:id "lamp" :name "Lamp" :keys [0.25 1.5]}]
                             :ranges [{:id "play" :label "Playback" :start 0 :end 2 :shade true}]}})
    (graph.add-root :main root routes)
    (let [port (fn [name] {:id name :label name :kind :vec4})]
      (graph.create {:parent (id "graph") :rect (rect-of "graph")
                     :graph {:nodes [{:id "uv" :title "uv" :inputs [] :outputs [(port "out")]}
                                     {:id "mul" :title "mul" :inputs [(port "a") (port "b")] :outputs [(port "out")]}
                                     {:id "out" :title "out" :sink true :inputs [(port "color")]}]
                             :edges [{:from "uv" :from-port "out" :to "mul" :to-port "a"}
                                     {:from "mul" :from-port "out" :to "out" :to-port "color"}]}}))))

;; Zusammengesetzte Schlüssel: Präfix im Code, Endungen aus den Modulen (Modi und Übergänge der Kurven, Gründe der
;; Knotenfläche aus ui_graph_model, Farben der Marken).
(fn composed-keys []
  (let [keys []]
    (each [_ mode (ipairs [:auto :flat :free :broken :smooth :linear :step])]
      (table.insert keys (.. "w.curves." mode))
      (table.insert keys (.. "w.curves." mode "_hint")))
    (each [_ reason (ipairs [:same-side :self :kind :cycle :exists])]
      (table.insert keys (.. "w.graph.reason." reason)))
    (each [_ color (ipairs timeline-model.MARKER-COLORS)]
      (table.insert keys (.. "w.timeline.color_" color)))
    keys))

(fn literal-keys []
  "Wörtliche Schlüssel w.* aus den Modulen unter scripts/ (ohne Prüfskripte); Präfixe (Ende . oder _) zählen nicht."
  (let [found {}
        keys []
        listing (io.popen "ls scripts")]
    (each [file (listing:lines)]
      (when (and (file:match "%.fnl$") (not (file:match "^test_")))
        (with-open [handle (assert (io.open (.. "scripts/" file) :rb))]
          (each [key (string.gmatch (handle:read :*a) "[\":](w%.[%w_%.%-]+)")]
            (when (and (not (key:match "[%._]$")) (not (. found key)))
              (tset found key true)
              (table.insert keys key))))))
    (listing:close)
    (table.sort keys)
    keys))

(fn check-language-keys []
  (let [keys (literal-keys)]
    (check "wörtliche Schlüssel gefunden" (> (length keys) 50))
    (each [_ key (ipairs (composed-keys))] (table.insert keys key))
    (each [_ code (ipairs [:de :en])]
      (let [entries (or (lang.table-of code) {})
            missing (icollect [_ key (ipairs keys)] (when (= nil (. entries key)) key))]
        (check (.. "Sprache " code ": fehlende Schlüssel " (table.concat missing ", ")) (= (length missing) 0))))))

(fn point-at [name]
  (engine.control-pointer (center name)))

(fn key [name down]
  (engine.control-key (engine.input-code :key name) down))

(local callbacks
  {:saved (fn [_ kind] (when (= kind :click) (set seen.clicks (+ seen.clicks 1))) true)
   :named (fn [_ text] (table.insert seen.texts text) false)})

(fn _G.init []
  (check-language-keys)
  (set state.fonts (theme.use :dark))
  (let [(root ids routes) (source.build-file path)]
    (check (.. "baut " path) root)
    (set state.root root)
    (set state.ids ids)
    (widgets.add-root :main root routes)
    (form.add-root :main root routes)
    (fill-anchors root routes)))

(fn _G.update [_dt]
  (set tick (+ tick 1))
  (case tick
    1 (do (check "Knopftext" (= (engine.element-text (id "save.label")) "Save"))
          (check "Platzhalter des Felds" (= (engine.element-text (id "name.placeholder")) "Name"))
          (check "Kästchen gesetzt" (not= 0 (bit.band (or (engine.element-state (id "grid.box")) 0) 32)))
          (check "Knopf nimmt den Treffer" (= (engine.ui-hit -1 (center "save")) (id "save")))
          (point-at "save"))
    2 (engine.control-button 1 true)
    3 (engine.control-button 1 false)
    5 (do (check "Klick auf den Knopf" (= seen.clicks 1))
          (point-at "name.text"))
    6 (engine.control-button 1 true)
    7 (engine.control-button 1 false)
    9 (do (check "Feld hat den Fokus" (= (engine.focused-element) (id "name.text")))
          (engine.type-text "Tom"))
    11 (do (check "Feld zeigt den Text" (= (engine.element-text (id "name.text")) "Tom"))
           (check "on-change meldet den Text" (= (. seen.texts (length seen.texts)) "Tom")))
    12 (key :backspace true)
    13 (key :backspace false)
    15 (do (check "Rücktaste löscht das Zeichen vor der Marke" (= (engine.element-text (id "name.text")) "To"))
           (check "on-change meldet den gekürzten Text" (= (. seen.texts (length seen.texts)) "To")))
    16 (key :tab true)
    17 (key :tab false)
    19 (check "Tab nimmt dem Feld den Fokus" (not= (engine.focused-element) (id "name.text")))
    22 (do (engine.control-release)
           (if (= failed 0)
               (print (.. "ui_widgets_input: alle " passed " Prüfungen bestanden"))
               (print (.. "ui_widgets_input: " failed " von " (+ passed failed) " Prüfungen gescheitert"))))
    _ nil)
  (ui.step callbacks))
