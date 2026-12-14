;; Grund im Kopf des Inspektors: voller Text unter der Kurzzeile, umbrochen; reicht er über die Hälfte des
;; Platzes, rollt er für sich, damit Zeilen darunter bleiben. Eingehängt in ui_widgets_editor über das Makro fault-ui
;; (ohne eigenen lokalen Namen dort); ohne Grund entsteht kein Element.
(local engine (require :engine))
(local ui (require :ui))
(local basic (require :ui_widgets_basic))
(local metrics (require :ui_metrics))
(local scrollbar (require :ui_widgets_scrollbar))
(local graph-model (require :ui_graph_model))

(fn place [record top]
  "Bricht den Grund in der Breite des Inspektors um und legt ihn unter den Kopf (top); merkt seine Höhe."
  (let [fault record.fault]
    (when fault
      (let [(x y w h) (table.unpack record.rect)
            pad (metrics.get :padding)
            gap (metrics.get :gap)
            width (math.max 1 (- w (* 2 pad) record.bar-width))
            part fault.label.label
            size (* (or (engine.element-font-size part) 0) (engine.ui-text-scale))
            font (or (engine.element-font part) 0)
            ;; Wie am Knoten: an Zeilenenden und Leerzeichen, ein zu langes Wort (Pfad) an Zeichengrenzen.
            lines (graph-model.wrap-text fault.text (- width 1) (fn [text] (engine.text-width text size font)))
            high (math.ceil (* size (length lines)))
            room (math.floor (* 0.5 (- h top (metrics.get :row-height))))
            shown (math.max (math.ceil size) (math.min high room))]
        (basic.set-text fault.label (table.concat lines "\n"))
        (engine.set-element-rect fault.viewport x (+ y top) (math.max 1 (- w record.bar-width)) shown)
        (basic.set-rect fault.label (+ x pad) (+ y top) width high)
        (engine.set-element-min-size fault.body (math.max 1 (- w record.bar-width)) high)
        (set fault.height (+ shown gap))))))

(fn height [record]
  (if record.fault record.fault.height 0))

(fn set-text [record text]
  "Setzt den Grund (nil: keiner). Liefert wahr, wenn sich etwas geändert hat; das Umlegen macht der Aufrufer."
  (let [text (if (and text (not= text "")) text nil)
        fault record.fault]
    (if (= text (and fault fault.text)) false
        (not text) (do (engine.remove-element fault.viewport)
                       (set record.fault nil)
                       true)
        fault (do (set fault.text text) true)
        (let [viewport (ui.build-under [:box {:id (.. record.prefix ".reason") :layout :scroll :color [0 0 0 0]
                                              :pointer {:hit true :wheel true}}]
                                       {:parent record.root})
              body (ui.build-under [:free {:id (.. record.prefix ".reason-content")}] {:parent viewport})
              label (basic.label {:parent body :rect [0 0 1 1] :text "" :wrap true
                                  :font record.font :size record.size})]
          (set record.fault {: text : viewport : body : label :height 0})
          (when (> record.bar-width 0)
            (scrollbar.attach {:target viewport :parent record.root :bar-width record.bar-width}))
          true))))

{: place : height : set-text}
