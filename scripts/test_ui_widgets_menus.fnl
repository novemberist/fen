;; Drehbuch für Menüs und Bildlauf: Menüleiste (Klick auf den Titel, Pfeil und Eingabe lösen eine Aktion aus, Escape
;; schließt), Kontextmenü, Liste mit dreißig Zeilen (Rad rollt, die Zeile bleibt in der Auswahl) und Baum (Pfeil
;; links klappt zu). Dazu die Lage von Hinweis und Popup unter ihrem Anker, des Dialogs in der Mitte und des
;; Kontextmenüs am Zeiger; ein Klick außerhalb schließt das Kontextmenü. Eingaben über den Befehlskanal. Am Ende steht
;; eine Zeile mit dem Ergebnis.
(local engine (require :engine))
(local ui (require :ui))
(local theme (require :ui_theme))
(local menus (require :ui_widgets_menus))
(local popups (require :ui_widgets_popups))
(local data (require :ui_widgets_data))
(local tree (require :ui_widgets_data_tree))
(local hint (require :ui_widgets_hint))
(local window (require :ui_widgets_window))

(local state engine.state)
(var passed 0)
(var failed 0)
(var tick 0)
(local seen {:actions [] :expanded []})

(fn check [text ok]
  (if ok
      (set passed (+ passed 1))
      (do (set failed (+ failed 1))
          (print (.. "ui_widgets_menus: FEHLER: " text)))))

(fn last [list] (. list (length list)))

(fn point-at [element]
  (let [(x y w h) (engine.element-rect element)]
    (engine.control-pointer (+ x (/ w 2)) (+ y (/ h 2)))))

(fn key [name down]
  (engine.control-key (engine.input-code :key name) down))

(fn open-menus [] (length (popups.all)))

(fn near [a b] (< (math.abs (- a b)) 0.51))

(fn below? [panel anchor]
  "Wahr, wenn panel linksbündig mit dem Abstand 4 (Vorgabe von ui_widgets_place) unter anchor steht."
  (let [(ax ay _ ah) (engine.element-rect anchor)
        (px py) (engine.element-rect panel)]
    (and (near px ax) (near py (+ ay ah 4)))))

(local callbacks
  {:menu-action (fn [id] (table.insert seen.actions id))
   :expanded (fn [_ index open] (table.insert seen.expanded [index open]))})

(local items [{:id "new" :label "New" :shortcut "Ctrl+N"} {:id "open" :label "Open"} {:id "quit" :label "Quit"}])

(fn _G.init []
  (set state.fonts (theme.use :dark))
  (let [(root _ routes) (ui.build [:free {:owner :window :units :dp :layer 4 :rect [0 0 1280 720] :style :window}])]
    (set state.root root)
    (set state.routes routes)
    (set state.bar (menus.bar {:root root :routes routes :root-name :main :parent root :rect [0 0 1280 28]
                               :font state.fonts.body :area [1280 720] :on-action "menu-action"
                               :items [{:label "File" :items items} {:label "Edit" :items [{:id "undo" :label "Undo"}]}]}))
    (data.add-root :main root routes)
    (set state.list (data.list {:parent root :rect [40 60 260 200] :font state.fonts.body :selection :single
                                :rows (fcollect [i 1 30] {:label (.. "Row " i)})}))
    (tree.add-root :main root routes)
    (set state.tree (tree.create {:parent root :rect [340 60 280 200] :font state.fonts.body :on-expand "expanded"
                                  :nodes [{:id "a" :label "Scene" :depth 0 :expanded true}
                                          {:id "a1" :label "Yard" :depth 1}
                                          {:id "a2" :label "House" :depth 1}]}))))

(fn _G.update [_dt]
  (set tick (+ tick 1))
  (case tick
    1 (point-at (. state.bar.titles 1 :box))
    2 (engine.control-button 1 true)
    3 (engine.control-button 1 false)
    5 (do (check "Klick auf den Titel öffnet das Menü" (= (open-menus) 1))
          (key :down true))
    6 (key :down false)
    7 (key :return true)
    8 (key :return false)
    10 (do (check "Pfeil und Eingabe lösen eine Aktion aus" (= (last seen.actions) "new"))
           (check "Das Menü ist danach zu" (= (open-menus) 0))
           (menus.context {:point [500 400] :items items :area [1280 720] :font state.fonts.body
                           :on-action "menu-action"}))
    12 (do (check "Kontextmenü ist offen" (= (open-menus) 1))
           (key :escape true))
    13 (key :escape false)
    15 (do (check "Escape schließt das Kontextmenü" (= (open-menus) 0))
           (check "ohne Aktion" (= (length seen.actions) 1))
           (data.set-selected state.list 2)
           (point-at state.list.viewport))
    16 (engine.control-wheel 0 -3)
    18 (do (check "Rad rollt die Liste" (> state.list.offset 0))
           (check "Auswahl bleibt beim Rollen" (data.row-selected? state.list 2))
           (data.set-offset state.list 1e6)
           (engine.focus-element state.tree.view.viewport)
           (tree.select-node state.tree 1))
    20 (do (check "Rollen hält am Ende an" (<= (+ state.list.offset state.list.viewport-h) (* 30 state.list.row-height)))
           (key :left true))
    21 (key :left false)
    23 (do (check "Pfeil links klappt den Knoten zu" (= (. (last seen.expanded) 2) false))
           (set state.hint (hint.open {:anchor state.list.viewport :area [1280 720] :text "Hinweis" :header "Kopf"}))
           (set state.pop (popups.open {:anchor (. state.bar.titles 2 :box) :area [1280 720] :size [200 120]
                                        :content [[:text {:id "probe.item" :text "Eintrag"}]]}))
           (set state.dialog (window.dialog-open {:area [1280 720] :title "Dialog" :message "Text"
                                                  :buttons [{:id :ok :label "OK"}]})))
    25 (do (hint.place state.hint)
           (check "Hinweis unter seinem Anker" (below? state.hint.panel state.list.viewport))
           (check "Popup unter seinem Anker" (below? state.pop.panel (. state.bar.titles 2 :box)))
           (let [(x y w h) (engine.element-rect state.dialog.panel)]
             (check "Dialog in der Mitte" (and (> w 0) (near (+ x (/ w 2)) 640) (near (+ y (/ h 2)) 360))))
           (popups.close state.pop)
           (popups.remove state.pop)
           (hint.close state.hint)
           (window.dialog-close state.dialog)
           (menus.context {:point [900 600] :items items :area [1280 720] :font state.fonts.body
                           :on-action "menu-action"}))
    27 (let [all (popups.all)
             (x y) (if (= (length all) 1) (engine.element-rect (. all 1 :panel)) (values -1 -1))]
         (check "Kontextmenü am Zeiger" (and (near x 900) (near y 600)))
         (engine.control-pointer 100 650))
    28 (engine.control-button 1 true)
    29 (engine.control-button 1 false)
    31 (do (check "Klick außerhalb schließt das Kontextmenü" (= (open-menus) 0))
           (check "ohne Aktion" (= (length seen.actions) 1))
           (engine.control-release)
           (if (= failed 0)
               (print (.. "ui_widgets_menus: alle " passed " Prüfungen bestanden"))
               (print (.. "ui_widgets_menus: " failed " von " (+ passed failed) " Prüfungen gescheitert"))))
    _ nil)
  (ui.step callbacks))
