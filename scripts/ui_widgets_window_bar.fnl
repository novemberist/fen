;; Werkzeugleiste und Statuszeile. Die Werkzeugleiste ist eine Reihe von Knöpfen mit Symbol und/oder
;; Text, dazwischen Trenner; was nicht mehr in die Breite passt, wandert hinter einen Überlaufknopf, der die übrigen
;; Einträge als Popup zeigt. Die Statuszeile ist eine Reihe von Textabschnitten und Fortschritten ohne Treffer.
;;
;;   (local bar (require :ui_widgets_window_bar))
;;   (local tools (bar.toolbar {:parent root :rect [900 540 320 44] :area [1280 720]
;;                              :items [{:symbol "save" :on-click "sichern" :hint "Sichern" :shortcut "Strg+S"}
;;                                      {:kind :separator}
;;                                      {:symbol "search" :on-click "suchen" :hint "Suchen"}]}))
;;   (local status (bar.status {:parent root :rect [40 680 1200 32]
;;                              :items [{:text "Bereit" :width 200} {:progress 0.4 :width 120}]}))
;;   (bar.set-text status 1 "Gesichert")   (bar.set-value status 2 0.75)
;;
;; Beide bauen ihre Einträge aus den Grundelementen (ui_widgets_basic); die Werkzeugleiste nutzt deren Hinweis und
;; Rückrufe.
;; Die Verteilung rechnet nur bei geänderter Breite neu (kein Tabellenbau je Schritt).
(local {: t} (require :lang))
(local engine (require :engine))
(local ui (require :ui))
(local basic (require :ui_widgets_basic))
(local popups (require :ui_widgets_popups))
(local window (require :ui_widgets_window))
(local metrics (require :ui_metrics))
(local rect-source (require :ui_widgets_rect))

(local KEY-ESCAPE 41)

(fn button-height [] (metrics.get :button-height))
(fn overflow-width [] (metrics.get :overflow-width))

;; Maße der Leiste kommen aus dem Aufruf (:icon-size, :button-height, :button-width); ohne Angabe gelten die
;; Vorgaben des Themas.

(fn store []
  (when (not engine.state.ui-widgets-window-bar)
    (set engine.state.ui-widgets-window-bar {:toolbars [] :statuses [] :step -1 :counter 0}))
  engine.state.ui-widgets-window-bar)

(fn next-prefix [kind]
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. kind "-" state.counter)))

(fn role-of [name]
  (or (engine.style-role (tostring name)) 0))

(fn rect-of [id] (rect-source.rect id))

(fn complete-rect? [x y w h]
  "Ob alle vier Werte Zahlen sind. `engine.element-rect` liefert für ein entferntes Element nil; die Leiste darf damit
  nicht rechnen (sonst stünde die Oberfläche still, wenn ein Fenster seine Leiste mitnimmt)."
  (and (= (type x) :number) (= (type y) :number) (= (type w) :number) (= (type h) :number)))

(fn set-place [id x y w h] (engine.set-element-rect id x y w h))

(fn item-width [entry item]
  (or item.width
      (if (= item.kind :separator) 9
          (if (and (> (length (or item.text "")) 0) (> (length (or item.symbol "")) 0)) 132
              (if (> (length (or item.text "")) 0) 96 (or entry.button-width (metrics.get :toolbar-button-width)))))))

(fn item-gap [entry index]
  "Abstand vor dem Eintrag: 4, oder :gap-before des Eintrags (die Leiste der 3D-Ansicht rückt einen Pfeilteil an seinen Knopf)."
  (if (> index 1)
      (let [item (. entry.items index)]
        (or (and item item.gap-before) 4))
      0))

(fn gap-after [entry index]
  "Abstand nach Eintrag index. Vorgabe (alt): der des Eintrags selbst, so dass der erste Knopf ohne Lücke vor dem
  zweiten steht. :even-gap: der des Nachfolgers, alle Knöpfe gleich weit auseinander."
  (if entry.even-gap (item-gap entry (+ index 1)) (item-gap entry index)))

(fn flat-style [record]
  "Macht aus einem Grundelement-Knopf einen flachen Werkzeugknopf (Rolle button-flat, Symbol als Tinte)."
  (when (engine.element? record.root)
    (engine.set-element-style record.root (role-of :button-flat)))
  (when (and record.label (engine.element? record.label))
    (engine.set-element-style record.label (role-of :button-flat)))
  ;; Der flache Werkzeugknopf trägt im gewählten Zustand die Akzentfläche; sein Symbol bleibt dort hell.
  (when (and record.icon (engine.element? record.icon))
    (engine.set-element-style record.icon (role-of :symbol-on-toggle)))
  record)

(fn toolbar-measure [entry available]
  "Welche Einträge in die Breite passen. Liefert {:hidden [Index …] :overflow Wahrheitswert}."
  (var total 0)
  (for [i 1 (length entry.items)]
    (set total (+ total (item-width entry (. entry.items i)) (item-gap entry i))))
  (if (<= total (or available 0))
      {:hidden [] :overflow false}
      (let [limit (math.max 0 (- available (or entry.overflow-width (overflow-width)) (metrics.get :padding)))
            hidden []]
        (var used 0)
        (var cut false)
        (for [i 1 (length entry.items)]
          (set used (+ used (item-width entry (. entry.items i)) (item-gap entry i)))
          (when (or cut (> used limit))
            (set cut true)
            (table.insert hidden i)))
        {:hidden hidden :overflow true})))

(fn toolbar-layout [entry rect]
  "Verteilt Knöpfe und Trenner; was nicht passt, wird ausgeblendet und steht im Überlauf. Rechnet nur bei geänderter
  Größe neu. Ohne Rechteck (Element fort) und ohne Breite bleibt der letzte Stand stehen. rect (freiwillig) ist das
  gerade gesetzte Rechteck der Leiste; dann wird es nicht gelesen (der Aufrufer kennt es aus seinem Layout)."
  (let [(x y w h) (if rect
                      (values (. rect 1) (. rect 2) (. rect 3) (. rect 4))
                      (rect-of entry.root))]
    (when (and (complete-rect? x y w h)
               (or (not= entry.last-width w) (not= entry.last-height h) (not= entry.last-limit entry.max-width)
                   (not= entry.last-x x) (not= entry.last-y y)))
      (set entry.last-x x)
      (set entry.last-y y)
      (set entry.last-width w)
      (set entry.last-height h)
      (set entry.last-limit entry.max-width)
      (let [w (if entry.max-width (math.min w entry.max-width) w)
            ;; Leere Breite (verborgene Fläche, Rechteck 0): nichts passt, auch der Überlaufknopf nicht.
            roomy (>= w 1)
            result (toolbar-measure entry (math.max 0 (- w (* 2 (metrics.get :padding)))))
            overflow result.overflow
            hidden result.hidden]
        (set entry.hidden-items hidden)
        (var cursor (+ x (metrics.get :padding)))
        (for [i 1 (length entry.buttons)]
          (let [button (. entry.buttons i)
                item (. entry.items i)
                width (item-width entry item)]
            (var covered (not roomy))
            (for [j 1 (length hidden) &until covered]
              (when (= (. hidden j) i) (set covered true)))
            (engine.set-element-hidden button.root covered)
            (when (not covered)
              (if (= item.kind :separator)
                  (do
                    (set-place button.root cursor (+ y (metrics.get :padding)) 1 (math.max 1 (- h (* 2 (metrics.get :padding)))))
                    (set cursor (+ cursor width (gap-after entry i))))
                  (do
                    (set-place button.root cursor (+ y (math.floor (/ (- h entry.button-height) 2)))
                               width entry.button-height)
                    (set cursor (+ cursor width (gap-after entry i))))))))
        (engine.set-element-hidden entry.overflow.root (not (and roomy overflow)))
        (when (and roomy overflow)
          (set-place entry.overflow.root (- (+ x w) (or entry.overflow-width (overflow-width)) (metrics.get :padding))
                     (+ y (math.floor (/ (- h entry.button-height) 2)))
                     (or entry.overflow-width (overflow-width)) entry.button-height))))
    entry))

(fn hint-text [item]
  "Hinweis eines Knopfs: Text des Eintrags, dahinter das Kürzel."
  (let [text (or item.hint (or item.text (or item.symbol "")))]
    (if item.shortcut (.. text "  " item.shortcut) text)))

(fn retext-shortcuts [shortcut-of]
  "Führt die Kürzel in den Hinweisen aller Leisten nach. shortcut-of ist eine
  Funktion (Befehl) → Text oder nil; gefragt werden nur Knöpfe, deren Eintrag :command trägt. Nur Knöpfe mit
  geändertem Text bekommen einen neuen Hinweis. Liefert die Zahl der geänderten (Bauarbeit, nicht je Schritt)."
  (var changed 0)
  (each [_ entry (ipairs (. (store) :toolbars))]
    (when (and entry.root (engine.element? entry.root))
      (each [_ button (ipairs entry.buttons)]
        (let [item button.item]
          (when (and item item.command button.root (engine.element? button.root))
            (let [text (shortcut-of item.command)
                  text (if (and text (> (length text) 0)) text nil)]
              (when (not= text item.shortcut)
                (set item.shortcut text)
                (set changed (+ changed 1))
                (basic.hint button (hint-text item) {:header (or item.header "")}))))))))
  changed)

(fn toolbar-create [options]
  "Werkzeugleiste. options: :parent (Pflicht), :rect [x y Breite Höhe] (Pflicht), :area (Fläche für das
  Überlauf-Popup), :items (Liste aus {:kind :button/:separator, :text, :symbol, :on-click, :hint, :header,
  :shortcut, :enabled, :width}), dazu die Maße :icon-size (Vorgabe :icon-size des Themas), :button-height
  (Vorgabe :button-height), :button-width (Vorgabe :toolbar-button-width) und :overflow-width; je Eintrag zusätzlich
  :symbol-size, :gap-before (Abstand vor dem Eintrag, Vorgabe 4) und :menu-text (Text im Überlauf); :skip-separators
  lässt Trenner im Überlauf-Popup weg; :even-gap gleicher Abstand zwischen allen Knöpfen (Vorgabe: der Abstand des
  Eintrags selbst folgt ihm, so dass zwischen den ersten beiden keiner liegt). Jeder Knopf trägt seinen Eintrag als
  :item. Liefert :root, :items, :buttons, :overflow."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 400 44]))
        prefix (next-prefix :leiste)
        ids {}
        root (ui.build-under [:box {:id (.. prefix ".root") :rect [x y w h] :style :toolbar}]
                              {:parent opts.parent :ids ids})
        entry {:root root :items (or opts.items []) :buttons [] :area (or opts.area [1280 720])
               :icon-size (or opts.icon-size (metrics.get :icon-size))
               :button-height (or opts.button-height (metrics.get :button-height))
               :button-width (or opts.button-width (metrics.get :toolbar-button-width))
               :overflow-width opts.overflow-width :skip-separators (= opts.skip-separators true)
               :even-gap opts.even-gap
               :overflow-popup nil :overflow-buttons [] :hidden-items []
               :last-width nil :last-height nil}]
    (each [_ item (ipairs entry.items)]
      (if (= item.kind :separator)
          (table.insert entry.buttons (basic.separator {:parent root :rect [0 0 1 1]}))
          (let [button (basic.button {:parent root :rect [0 0 entry.button-width entry.button-height]
                                      :text (or item.text "") :symbol (or item.symbol "")
                                      :symbol-size (or item.symbol-size entry.icon-size)
                                      :on-click item.on-click :enabled (not= item.enabled false)})]
            (flat-style button)
            (set button.item item)
            (when (or item.hint item.shortcut)
              (basic.hint button (hint-text item) {:header (or item.header "")}))
            (table.insert entry.buttons button))))
    (let [overflow (basic.button {:parent root
                                  :rect [0 0 (or entry.overflow-width (overflow-width)) entry.button-height]
                                  :symbol (or opts.overflow-symbol "arrow-right") :symbol-size entry.icon-size})]
      (flat-style overflow)
      (basic.hint overflow (t :w.window_bar.overflow_hint) {:header (t :w.window_bar.overflow_title)})
      (set entry.overflow overflow))
    (table.insert (. (store) :toolbars) entry)
    (toolbar-layout entry)
    entry))

(fn overflow-close [entry]
  "Schließt das Überlauf-Popup, falls es offen ist."
  (let [popup entry.overflow-popup]
    (when popup
      (when popup.open (popups.close popup nil))
      (popups.remove popup)
      (set entry.overflow-popup nil)
      (set entry.overflow-buttons [])))
  entry)

(fn overflow-open [entry]
  "Öffnet die ausgeblendeten Einträge als Popup am Überlaufknopf."
  (overflow-close entry)
  (toolbar-layout entry)
  (let [hidden entry.hidden-items]
    (when (> (length hidden) 0)
      (let [(x _ w _) (rect-of entry.root)
            width (math.max 160 (- (or w 160) 12))
            rows (if entry.skip-separators
                     (let [counter {:n 0}]
                       (each [_ item-index (ipairs hidden)]
                         (when (not= (. entry.items item-index :kind) :separator) (set counter.n (+ counter.n 1))))
                       counter.n)
                     (length hidden))
            height (+ (* 2 (metrics.get :padding)) (* rows entry.button-height))
            popup (popups.open {:anchor entry.overflow.root :area entry.area :size [width height]
                                :place {:align :right} :watches [:basic :fenster] :panel-layout :free})]
        (set entry.overflow-popup popup)
        (set entry.overflow-buttons [])
        (let [(px py _ _) (rect-of popup.panel)]
          (var index 0)
          (each [_ item-index (ipairs hidden)]
            (when (not (and entry.skip-separators (= (. entry.items item-index :kind) :separator)))
              (set index (+ index 1)))
            (let [item (. entry.items item-index)]
              (when (not= item.kind :separator)
                (let [button (basic.button {:parent popup.panel
                                            :rect [(+ px (metrics.get :padding)) (+ py (metrics.get :padding) (* (- index 1) entry.button-height)) (- width (* 2 (metrics.get :padding))) entry.button-height]
                                            :text (or item.menu-text item.text "") :symbol (or item.symbol "")
                                            :on-click item.on-click :enabled (not= item.enabled false)})]
                  (flat-style button)
                  (set button.item item)
                  (table.insert entry.overflow-buttons button))))))))
    entry))

(fn toolbar-handler [entry callbacks]
  (for [index 1 (engine.ui-event-count)]
    (let [(kind target _related button _x _y _dx _dy _wx _wy key) (engine.ui-event index)]
      (when target
        (if (= kind :click)
            (when (= button 1)
              (if (= target entry.overflow.root)
                  (if (and entry.overflow-popup entry.overflow-popup.open)
                      (overflow-close entry)
                      (overflow-open entry))
                  (when entry.overflow-popup
                    (var inside false)
                    (for [i 1 (length entry.overflow-buttons) &until inside]
                      (when (window.inside? target (. entry.overflow-buttons i :root))
                        (set inside true)))
                    (when inside (overflow-close entry)))))
            (= kind :key)
            (when (and (= key KEY-ESCAPE) entry.overflow-popup entry.overflow-popup.open)
              (overflow-close entry))
            nil))))
  entry)

;; --- Statuszeile ---

(fn status-create [options]
  "Statuszeile. options: :parent (Pflicht), :rect [x y Breite Höhe] (Pflicht), :items (Liste aus
  {:text :width} oder {:progress Wert :text :width}), :gap (Abstand zwischen Abschnitten, Vorgabe 12; ein Abschnitt der
  Breite 0 hat keinen, damit leere Abschnitte keinen Raum lassen). Liefert :root, :items und die Einträge der
  Abschnitte."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 400 30]))
        prefix (next-prefix :status)
        ids {}
        root (ui.build-under [:box {:id (.. prefix ".root") :rect [x y w h] :style :statusbar
                                     :pointer {:ignore true}}]
                              {:parent opts.parent :ids ids})
        entry {:root root :items [] :records [] :kinds [] :gap (or opts.gap 12)}]
    (var cursor (+ x (metrics.get :padding)))
    (each [_ item (ipairs (or opts.items []))]
      (let [width (or item.width (if item.progress 120 160))]
        (if item.progress
            (let [record (basic.progress {:parent root :rect [cursor (+ y (metrics.get :gap-small)) width (math.max (metrics.get :font-body) (- h (* 2 (metrics.get :gap-small))))]
                                          :value (or item.progress 0) :text (or item.text "")})]
              (engine.set-element-style record.label (role-of :statusbar))
              (table.insert entry.records record)
              (table.insert entry.kinds :progress))
            (let [record (basic.label {:parent root :rect [cursor (+ y (metrics.get :gap-small)) width (math.max (metrics.get :font-body) (- h (* 2 (metrics.get :gap-small))))]
                                       :text (or item.text "") :role :statusbar :valign :center})]
              (table.insert entry.records record)
              (table.insert entry.kinds :text)))
        (table.insert entry.items item)
        ;; Ein Fortschritt mit Text trägt seine Prozentangabe rechts neben dem Balken; der nächste Abschnitt
        ;; beginnt erst danach.
        (set cursor (+ cursor width (if (and item.progress (> (length (or item.text "")) 0)) 76
                                        (= width 0) 0
                                        entry.gap)))))
    ;; Abgeräumte Statuszeilen (ein Neubau bei Breitenwechsel) fallen aus der Liste, bevor die neue dazukommt.
    (let [statuses (. (store) :statuses)]
      (for [i (length statuses) 1 -1]
        (when (not (engine.element? (. statuses i :root))) (table.remove statuses i)))
      (table.insert statuses entry))
    entry))

(fn status-layout [entry]
  "Verteilt die Abschnitte einer Statuszeile aus ihrem jetzigen Rechteck; rechnet nur bei geänderter Größe neu.
  Ohne diese Nachführung blieben die Abschnitte nach einem Größenwechsel an ihrer alten Stelle."
  (let [(x y w h) (rect-of entry.root)]
    (when (and (complete-rect? x y w h)
               (or (not= entry.last-width w) (not= entry.last-height h)))
      (set entry.last-width w)
      (set entry.last-height h)
      (var cursor (+ x (metrics.get :padding)))
      (each [index item (ipairs entry.items)]
        (let [record (. entry.records index)
              width (or item.width (if item.progress 120 160))]
          (when (and record (. record :root) (engine.element? (. record :root)))
            (set-place (. record :root) cursor (+ y (metrics.get :gap-small)) width
                       (math.max (metrics.get :font-body) (- h (* 2 (metrics.get :gap-small))))))
          (set cursor
               (+ cursor width
                  (if (and item.progress
                           (> (length (or item.text "")) 0))
                      76
                      (if (= width 0) 0 (or entry.gap 12)))))))))
  entry)

(fn status-resize [entry x y w h]
  "Legt eine fertige Statuszeile auf ein neues Rechteck um, ohne Abschnitte neu zu bauen. Die
  Breiten der Abschnitte stehen vorher in entry.items; last-width wird zurückgesetzt, damit status-layout rechnet."
  (when (and entry entry.root (engine.element? entry.root))
    (set-place entry.root x y w h)
    (rect-source.forget-element entry.root)
    (set entry.last-width nil)
    (set entry.last-height nil)
    (status-layout entry))
  entry)

(fn set-text [entry index text]
  "Setzt den Text eines Statusabschnitts."
  (let [record (. entry.records index)]
    (when record (basic.set-text record text)))
  entry)

(fn set-value [entry index value]
  "Setzt den Wert eines Fortschritts in der Statuszeile (0 bis 1)."
  (let [record (. entry.records index)]
    (when record (basic.set-value record value)))
  entry)

(fn bars-handler [_entry callbacks]
  (let [state (store)
        step (engine.raw.engine_step_number)]
    (when (not= state.step step)
      (set state.step step)
      (let [toolbars state.toolbars]
        (for [i 1 (length toolbars)]
          (let [entry (. toolbars i)]
            (when (engine.element? entry.root)
              (toolbar-layout entry)
              (toolbar-handler entry callbacks))))
        ;; Abgeräumte Leisten fallen danach aus der Liste.
        (for [i (length toolbars) 1 -1]
          (when (not (engine.element? (. toolbars i :root))) (table.remove toolbars i))))))
  nil)

(window.add-handler bars-handler)

{:toolbar toolbar-create :toolbar-layout toolbar-layout :retext-shortcuts retext-shortcuts :status status-create :status-layout status-layout
 :set-text set-text :set-value set-value :status-resize status-resize :flat-style flat-style}
