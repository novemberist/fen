;; Drehbuch der Editor-Widgets ohne Editor: Inspektor (Felder je Typ, Eingabe als ein Befehl, Rückgängig,
;; Zurücksetzen, Tags, Verweis), Szenenbaum (Auswahl, Sichtbarkeit, Umhängen) und Konsole (Arten, Filter, Fennel-Zeile)
;; an einer kleinen Szene aus Text. Eingaben über den Befehlskanal. Am Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))
(local ui (require :ui))
(local theme (require :ui_theme))
(local documents (require :documents))
(require :scene_document)
(local editor (require :ui_widgets_editor))
(local tree (require :ui_widgets_editor_tree))
(local console (require :ui_widgets_editor_console))
(local tags (require :ui_widgets_editor_tags))

(local state engine.state)
(var passed 0)
(var failed 0)
(var tick 0)
(local seen {:selected []})

(local SCENE (.. "scene 1\n\n"
                 "entity crate \"Crate\"\n  transform position=1,0.5,-2\n  body kind=dynamic mass=5\n"
                 "  look visible=true\n  tags list=red,big\n\n"
                 "entity lamp \"Lamp\"\n  transform position=0,2,0\n  light kind=point color=1,0.8,0.6 power=80\n\n"
                 "entity child \"Child\"\n  parent entity=crate\n  transform position=0,1,0\n"))

(fn check [text ok]
  (if ok
      (set passed (+ passed 1))
      (do (set failed (+ failed 1))
          (print (.. "editor_widgets: FEHLER: " text)))))

(fn key [name down]
  (engine.control-key (engine.input-code :key name) down))

(fn value [unit component field] (documents.value-at state.doc unit component field))
(fn row [component field] (editor.find-row state.inspector component field))
(fn near? [a b] (and (= (type a) :number) (< (math.abs (- a b)) 0.001)))

(fn console-has? [text]
  (accumulate [found false _ line (ipairs state.console.lines) &until found] (= line.text text)))

(fn evaluate [source]
  "Auswertung der Fennel-Zeile ohne die Brücke des Entwicklungsmodus."
  (let [(ok result) (pcall (. (require :fennel) :eval) source)]
    (values ok (tostring result))))

(local callbacks
  {:selected (fn [_record key] (table.insert seen.selected key))})

(fn _G.init []
  (set state.fonts (theme.use :dark))
  (set state.doc (assert (documents.open :scene SCENE "test.scene")))
  (let [(root _ routes) (ui.build [:free {:owner :window :units :dp :layer 4 :rect [0 0 1280 720] :style :window}])]
    (editor.add-root :main root routes)
    (tree.add-root :main root routes)
    (console.add-root :main root routes)
    (set state.tree (tree.create {:parent root :rect [20 20 320 420] :doc state.doc :font state.fonts.body
                                  :on-select "selected"}))
    (set state.inspector (editor.inspector {:parent root :rect [360 20 460 680] :doc state.doc :unit "crate"
                                            :reset-to-default true :font state.fonts.body :area [1280 720]}))
    (set state.console (console.create {:parent root :rect [840 20 420 680] :font state.fonts.mono :kinds true
                                         :fore 0 :repl {:eval evaluate}}))))

(fn _G.update [_dt]
  (set tick (+ tick 1))
  (case tick
    2 (do (check "Zahl" (= (. (row :body :mass) :kind) :number))
          (check "Vektor" (= (. (row :transform :position) :kind) :vector))
          (check "Schalter" (= (. (row :look :visible) :kind) :switch))
          (check "Tags" (= (. (row :tags :list) :kind) :tags))
          (check "Masse gezeigt" (near? (tonumber (editor.display (row :body :mass))) 5))
          (check "Baum mit drei Zeilen" (= (length state.tree.nodes) 3))
          (engine.focus-element (. (row :body :mass) :widget :field)))
    3 (do (engine.set-element-text (. (row :body :mass) :widget :field) "")
          (engine.type-text "7"))
    4 (key :return true)
    5 (key :return false)
    7 (do (check "Eingabe schreibt die Masse" (near? (value "crate" :body :mass) 7))
          (check "ein Schritt der Geschichte" (= (length state.doc.history) 1))
          (documents.undo state.doc))
    9 (do (check "Rückgängig zeigt den alten Wert" (near? (tonumber (editor.display (row :body :mass))) 5))
          (editor.set-row (row :transform :position) [3 2 1]))
    10 (do (let [p (value "crate" :transform :position)]
             (check "Vektor als ein Befehl" (and p (near? (. p 1) 3) (near? (. p 3) 1))))
           (editor.reset-row (row :transform :position)))
    11 (do (check "Zurücksetzen nimmt das Feld heraus" (= nil (string.find (documents.text state.doc) "3,2,1" 1 true)))
           (tags.tags-add (row :tags :list) "new"))
    12 (do (check "Tag hinzugefügt" (let [list (tags.current-tags (row :tags :list))]
                                     (= (. list (length list)) "new")))
           (tree.set-selected state.tree "lamp"))
    13 (do (check "Auswahl im Baum meldet die Kennung" (= (. seen.selected (length seen.selected)) "lamp"))
           (editor.set-unit state.inspector state.doc "lamp"))
    14 (do (check "Farbe" (= (. (row :light :color) :kind) :color))
           (tree.toggle-visible state.tree))
    15 (do (check "Auge schreibt look.visible" (= (tostring (value "lamp" :look :visible)) "false"))
           (tree.reparent state.tree "child" "lamp"))
    16 (do (check "Umhängen schreibt parent" (= (tostring (value "child" :parent :entity)) "lamp"))
           (editor.set-unit state.inspector state.doc "child")
           (console.append state.console "Fehler im Skript" {:kind :error})
           (console.append state.console "Hinweis eins")
           (console.append state.console "Hinweis zwei"))
    17 (do (check "Verweis" (= (. (row :parent :entity) :kind) :entity))
           (check "Arten gezählt" (and (= (. (console.counts state.console) :error) 1)
                                       (= (. (console.counts state.console) :message) 2)))
           (console.set-filter state.console "zwei")
           (check "Filter wählt Zeilen" (= state.console.matched 1))
           (console.set-filter state.console "")
           (console.focus-repl state.console))
    18 (engine.type-text "(+ 1 2)")
    19 (key :return true)
    20 (key :return false)
    22 (do (check "Fennel-Zeile wertet aus" (and (console-has? ">> (+ 1 2)") (console-has? "3")))
           (engine.control-release)
           (if (= failed 0)
               (print (.. "editor_widgets: alle " passed " Prüfungen bestanden"))
               (print (.. "editor_widgets: " failed " von " (+ passed failed) " Prüfungen gescheitert"))))
    _ nil)
  (ui.step callbacks))
