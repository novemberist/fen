;; Spielmenü als Widget. Ein Menü ist eine Liste von Einträgen; die Art folgt aus dem Eintrag:
;;
;;   {:text "Weiter" :action :resume :back true}          Knopf (action); :back true: auch Escape/Ost löst ihn aus
;;   {:text "Lautstärke" :value 0.8 :action :volume}       Regler (value; dazu :min, :max, :step, Vorgabe 0 bis 1 in Zehnteln)
;;   {:text "Schatten" :checked true :action :shadows}     Schalter (checked)
;;   {:text "Kanten" :choices ["aus" "FXAA"] :choice 2 :action :aa}   Auswahl (choices; links/rechts, Auslösen weiter)
;;   {:text "Version 1.0"}                                 nur Text, nicht wählbar
;;
;; :action ist der Name eines Rückrufs in der Tabelle, die (ui.step callbacks) bekommt (wie on-event; übersteht F5).
;; Er bekommt den neuen Wert: nichts beim Knopf, die Zahl beim Regler, den Wahrheitswert beim Schalter, Nummer und
;; Namen bei der Auswahl. Öffentlich über ui_game (menu, open, back, close, open?); hier stehen Bau, Stapel und Wächter.
;;
;; Aufbau je Menü: eine eigene Wurzel (window, Ebene 6, füllt die Fläche, verborgen, solange zu), darin der Schleier als
;; modale Region über allem und das Panel in der Mitte (Titel, Zeilen). Nur das oberste offene Menü ist zu sehen. Die
;; Zeilen sind fokussierbar und nehmen die Pfeile (takes-arrows): hoch und runter wählen mit Umlauf, links und rechts
;; stellen Regler und Auswahl, Eingabe/Leertaste/Süd lösen aus, Escape/Ost geht zurück. Das Steuerkreuz und der linke
;; Stick kommen über den Fokus der Engine als Pfeile an (mit Wiederholung); WASD gilt wie die Pfeile. Die Maus wählt beim
;; Überfahren (nur wenn sie sich bewegt hat), ein Klick löst aus, Ziehen auf der Schiene stellt den Regler.
;; Solange ein Menü offen ist, sperrt die modale Region die Eingabe des Spiels (actions.respect-ui), und die Maus ist
;; frei; beim Schließen des letzten kommt der Fang der Maus zurück, wie er beim Öffnen war (ui_mouse_free: steht
;; zugleich die Dialoganzeige, bleibt sie frei, bis auch diese fort ist).
(local engine (require :engine))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local actions (require :actions))
(local game-theme (require :ui_game_theme))
(local pointer-units (require :ui_pointer_units))
(local mouse-free (require :ui_mouse_free))
(local {: t} (require :lang))

(local LAYER 6)
(local ROW-FACTOR 1.7)
(local PADDING 28)
(local TRACK-LENGTH 150)
(local VALUE-CHARACTERS 6)
;; Abstand des Panels zum oberen und unteren Rand, wenn die Zeilen (große Schrift) nicht mehr passen; dann rollt
;; die Liste der Zeilen (Rad, Fokus zieht die gewählte Zeile herein).
(local EDGE 24)
(local WATCH :game-menu)

;; Tasten (SDL-Scancodes): Pfeile und WASD, Eingabe, Leertaste, Escape. Süd und Ost meldet der Fokus als 40 und 41.
(local UP {82 true 26 true})
(local DOWN {81 true 22 true})
(local LEFT {80 true 4 true})
(local RIGHT {79 true 7 true})
(local ACCEPT {40 true 44 true 88 true})
(local ESCAPE 41)

(fn store []
  (when (not engine.state.ui-game-menus)
    (set engine.state.ui-game-menus {:menus {} :by-root {} :stack []}))
  engine.state.ui-game-menus)

(fn selectable? [item]
  (or (not= item.action nil) (not= item.value nil) (not= item.checked nil) (not= item.choices nil)))

(fn valued? [item]
  (or (not= item.value nil) (not= item.checked nil) (not= item.choices nil)))

(fn value-text [item]
  (if (not= item.choices nil) (. item.choices item.choice)
      (not= item.checked nil) (if item.checked (t :w.game_menu.on) (t :w.game_menu.off))
      (not= item.value nil) (if (and (= item.min 0) (= item.max 1))
                                (string.format "%3.0f %%" (* 100 item.value))
                                (string.format "%g" item.value))
      ""))

(fn value-width [item size font]
  "Breite der Wertspalte: sechs halbe Zeilenhöhen wie die eingebaute Schrift, mehr für einen längeren Namen."
  (var widest (* 0.5 size VALUE-CHARACTERS))
  (each [_ name (ipairs (or item.choices []))]
    (set widest (math.max widest (engine.text-width name size font))))
  (when (not= item.value nil)
    (set widest (math.max widest (engine.text-width (value-text item) size font))))
  widest)

(fn copy-item [source]
  (assert (= (type source.text) :string) "ui_game.menu: jeder Eintrag braucht :text")
  (assert (or (= source.action nil) (= (type source.action) :string))
          "ui_game.menu: :action ist der Name eines Rückrufs (Text)")
  (let [item {:text source.text :action source.action :back (= source.back true)
              :value source.value :checked source.checked :choices source.choices
              :choice (when source.choices (or source.choice 1))}]
    (when (not= item.value nil)
      (set item.min (or source.min 0))
      (set item.max (or source.max 1))
      (set item.step (or source.step (/ (- item.max item.min) 10))))
    item))

(fn share [item]
  (math.max 0 (math.min 1 (/ (- item.value item.min) (- item.max item.min)))))

(fn row-description [prefix index item size font scale]
  ;; Zeilenhöhe und Wertspalte folgen dem Faktor der Textgröße (engine.ui-text-scale); die Texte vergrößert die
  ;; Engine selbst. Mit 1 gelten die Grundmaße.
  (let [id (fn [part] (.. prefix "." part "." index))
        on (selectable? item)
        row [:box {:id (id :row) :style :game-row :layout :line :dir :row :align :center
                   :height (* ROW-FACTOR size scale) :padding [(* 0.5 PADDING) 0 (* 0.5 PADDING) 0] :gap PADDING
                   :pointer {:hit true :capture true} :focusable on :takes-arrows true}
             [:text {:id (id :label) :style (if on :game-text :game-dim) :size size :grow 1 :text item.text}]]]
    (when (not= item.value nil)
      (let [v (share item)]
        (table.insert row [:box {:id (id :track) :style :game-track :width TRACK-LENGTH :height (* 0.3 size)
                                 :layout :line :dir :row}
                           [:box {:id (id :fill) :style :game-fill :grow v}]
                           [:free {:id (id :rest) :grow (- 1 v)}]])))
    (when (valued? item)
      (table.insert row [:text {:id (id :value) :style :game-text :size size
                                :min-width (value-width item (* size scale) font) :text (value-text item)}]))
    row))

(fn show-record [record visible]
  (engine.set-element-hidden record.root (not visible)))

(fn list-limit [title size scale]
  "Höchste Höhe der Zeilenliste: Fläche ohne Ränder, Innenrand des Panels und Titel."
  (- (engine.ui-height) (* 2 EDGE) PADDING (if title (+ (* 1.3 size scale) (* 0.5 PADDING) (* 0.9 size)) 0)))

(fn reveal [record index]
  "Rollt die Zeilenliste so, dass Zeile index ganz zu sehen ist (nur wenn sie überläuft)."
  (let [row (. record.rows index)
        list (. record.ids (.. record.prefix ".list"))]
    (when (and row list)
      (engine.ui-layout)
      (let [(_ ly _ lh) (engine.element-rect list)
            (_ ry _ rh) (engine.element-rect row)
            y (engine.element-scroll-y list)]
        (if (< ry ly) (engine.set-element-scroll list 0 (- y (- ly ry)))
            (> (+ ry rh) (+ ly lh)) (engine.set-element-scroll list 0 (+ y (- (+ ry rh) (+ ly lh)))))))))

(fn fit-list [record]
  "Passen die Zeilen nicht in list-limit, rollt die Liste (Layout scroll mit Höchsthöhe), sonst ist sie eine
  einfache Spalte (ein Rollbereich schneidet ab und änderte sonst eine Bildpunktzeile am Rand)."
  (let [list (. record.ids (.. record.prefix ".list"))
        scale record.text-scale
        limit (list-limit record.title record.size scale)
        need (* (length record.items) ROW-FACTOR record.size scale)
        rolling (> need limit)]
    (when list
      (when (not= rolling record.rolling)
        (set record.rolling rolling)
        (engine.set-element-layout list (if rolling :scroll :line))
        (when (not rolling)
          (engine.set-element-direction list :column)
          (engine.set-element-scroll list 0 0)
          (engine.set-element-max-size list nil nil)))
      (when rolling (engine.set-element-max-size list nil limit)))))

(fn mark [record index]
  "Setzt die Marke auf Zeile index (selected), nimmt sie den anderen und rollt sie herein."
  (set record.selected index)
  (each [i row (ipairs record.rows)]
    (engine.set-element-selected row (= i index)))
  (when index (reveal record index)))

(fn fit-text-scale [record]
  "Hat sich der Faktor der Textgröße seit dem Bau geändert, bekommen Zeilen und Wertspalten ihre neuen Maße; bei
  neuem Faktor oder neuer Höhe der Fläche die Zeilenliste ihre Höchsthöhe (die gewählte Zeile bleibt zu sehen)."
  (let [scale (engine.ui-text-scale)
        height (engine.ui-height)
        list (. record.ids (.. record.prefix ".list"))
        rescaled (not= scale record.text-scale)]
    (when rescaled
      (set record.text-scale scale)
      (let [font (game-theme.font)]
        (each [index item (ipairs record.items)]
          (let [row (. record.ids (.. record.prefix ".row." index))
                value-id (. record.ids (.. record.prefix ".value." index))]
            (when row (engine.set-element-size row nil (* ROW-FACTOR record.size scale)))
            (when value-id
              (engine.set-element-min-size value-id (value-width item (* record.size scale) font) 0))))))
    (when (and list (or rescaled (not= height record.surface-height)))
      (set record.surface-height height)
      (fit-list record)
      (when record.selected (reveal record record.selected)))))

(fn focus-row [record]
  "Fokus auf die gewählte Zeile; ein Menü ohne wählbaren Eintrag fokussiert sein Panel, damit Escape und
  Ost dort ankommen."
  (mark record record.selected)
  (engine.focus-element (if record.selected (. record.rows record.selected) record.panel)))

(fn top []
  (let [stack (. (store) :stack)]
    (. stack (length stack))))

(fn record-of [name]
  (assert (. (store) :menus name) (.. "ui_game: kein Menü " (tostring name))))

(fn open? [name]
  "Ob das Menü name offen ist (im Stapel); ohne Namen, ob überhaupt eines offen ist."
  (let [stack (. (store) :stack)]
    (if (= name nil)
        (> (length stack) 0)
        (do
          (var found false)
          (each [_ entry (ipairs stack)] (when (= entry name) (set found true)))
          found))))

(fn open [name]
  "Öffnet das Menü name über allem, auch über einem schon offenen (Untermenü); das darunter wartet verborgen."
  (let [state (store)
        record (record-of name)
        below (top)]
    (when (not= below name)
      (if below
          (show-record (record-of below) false)
          (mouse-free.hold :game-menu))
      (for [i (length state.stack) 1 -1]
        (when (= (. state.stack i) name) (table.remove state.stack i)))
      (table.insert state.stack name)
      (show-record record true)
      (fit-text-scale record)
      (set record.sliding nil)
      (let [(x y) (pointer-units.pointer-in-units)]
        (set record.mouse-x x)
        (set record.mouse-y y))
      (focus-row record))
    record))

(fn back []
  "Schließt das oberste Menü; darunter erscheint wieder das vorige. Mit dem letzten kommt der Fang der Maus zurück."
  (let [state (store)
        name (table.remove state.stack)]
    (when name
      (let [record (. state.menus name)]
        (when record (show-record record false)))
      (let [below (top)]
        (if below
            (let [record (record-of below)]
              (show-record record true)
              (focus-row record))
            (mouse-free.release :game-menu))))
    name))

(fn close [name]
  "Schließt das Menü name und alles, was darüber liegt; ist es nicht offen, geschieht nichts."
  (when (open? name)
    (var done false)
    (while (not done)
      (set done (= (back) name)))))

(fn remove [name]
  "Entfernt ein Menü samt seiner Wurzel (etwa vor einem Neubau unter demselben Namen). Ist es offen, schließt es
  zuvor wie close: Das Menü darunter erscheint wieder, mit dem letzten kommt der Fang der Maus zurück."
  (let [state (store)
        record (. state.menus name)]
    (when record
      (close name)
      (widgets.remove-root record.root-name)
      (tset state.by-root record.root nil)
      (when (engine.element? record.root) (engine.remove-element record.root))
      (tset state.menus name nil))))

(fn define [name options]
  "Legt das Menü name an (noch zu). options: :title, :items (Liste der Einträge), :size (Zeilenhöhe der Schrift,
  Vorgabe 30), :width (Mindestbreite, Vorgabe 480). Ein zweiter Aufruf mit demselben Namen ersetzt das Menü."
  (assert (= (type name) :string) "ui_game.menu: Name als Text")
  (let [opts (or options {})
        _ (game-theme.ensure)
        _r (remove name)
        state (store)
        size (or opts.size 30)
        scale (engine.ui-text-scale)
        font (game-theme.font)
        prefix (.. "game-menu." name)
        items []
        any-selectable (do (var found false)
                           (each [_ source (ipairs (or opts.items []))]
                             (when (selectable? source) (set found true)))
                           found)
        ;; Ohne wählbaren Eintrag ist das Panel selbst das Fokusziel: Sonst käme keine Taste an, und
        ;; Escape/Ost könnten das Menü nicht schließen, während sein Schleier das Spiel sperrt.
        panel [:box {:id (.. prefix ".panel") :style :game-panel :anchor :center :layout :line :dir :column
                     :min-width (or opts.width 480)
                     :padding [(* 0.5 PADDING) (if opts.title 0 PADDING) (* 0.5 PADDING) PADDING]
                     :focus-scope true :focusable (not any-selectable)}]]
    (when opts.title
      (table.insert panel [:text {:id (.. prefix ".title") :style :game-text :size (* 1.3 size) :text opts.title
                                  :margin [(* 0.5 PADDING) PADDING (* 0.5 PADDING) (* 0.9 size)]}]))
    ;; Die Zeilen stehen in einer Liste, die bei großer Schrift höchstens so hoch wird wie die Fläche erlaubt und
    ;; dann rollt (fit-list).
    (let [rows-box [:line {:id (.. prefix ".rows") :dir :column}]]
      (each [index source (ipairs (or opts.items []))]
        (let [item (copy-item source)]
          (table.insert items item)
          (table.insert rows-box (row-description prefix index item size font scale))))
      (table.insert panel [:line {:id (.. prefix ".list") :dir :column :pointer {:hit true}} rows-box]))
    (let [tree [:free {:owner :window :layer LAYER :layout :stack :hidden true}
                [:box {:id (.. prefix ".shade") :style :game-shade :layout :anchor :pointer {:modal true :hit true}}
                 panel]]
          (root ids routes) (ui.build tree)
          rows []
          parts {}]
      (each [index _ (ipairs items)]
        (let [row (. ids (.. prefix ".row." index))]
          (table.insert rows row)
          (tset parts row index)))
      (var first nil)
      (each [index item (ipairs items) &until first]
        (when (selectable? item) (set first index)))
      (let [record {:name name :root root :ids ids :prefix prefix :items items :rows rows :parts parts
                    :panel (. ids (.. prefix ".panel")) :selected first :size size :text-scale scale :title opts.title :rolling false
                    :surface-height (engine.ui-height) :root-name (.. "game-menu:" name)
                    :sliding nil :mouse-x nil :mouse-y nil}]
        (fit-list record)
        (tset state.menus name record)
        (tset state.by-root root record)
        (widgets.add-root record.root-name root routes {:watch WATCH :fill true})
        ;; Solange ein Menü offen ist, sperrt sein Schleier (modal) die Eingabe; das Spiel sieht das nur mit dieser
        ;; Einwilligung, dann ruhen seine Aktionen auch im Schritt, in dem Escape das Menü schließt.
        (actions.respect-ui true)
        record))))

;;; Bedienung

(fn call [callbacks item a b]
  (when item.action
    (let [callback (and callbacks (. callbacks item.action))]
      (assert callback (.. "ui_game: Rückruf fehlt: " item.action))
      (callback a b))))

(fn write-value [record index]
  (let [item (. record.items index)
        value-id (. record.ids (.. record.prefix ".value." index))]
    (when value-id (engine.set-element-text value-id (value-text item)))
    (when (not= item.value nil)
      (let [v (share item)]
        (engine.set-element-grow (. record.ids (.. record.prefix ".fill." index)) v)
        (engine.set-element-grow (. record.ids (.. record.prefix ".rest." index)) (- 1 v))))))

(fn change [record index value callbacks]
  (let [item (. record.items index)
        steps (math.floor (+ 0.5 (/ (- value item.min) item.step)))
        bounded (math.max item.min (math.min item.max (+ item.min (* steps item.step))))]
    (when (not= bounded item.value)
      (set item.value bounded)
      (write-value record index)
      (call callbacks item bounded))))

(fn choose [record index step callbacks]
  (let [item (. record.items index)
        count (length item.choices)]
    (set item.choice (+ 1 (% (+ (- item.choice 1) step count) count)))
    (write-value record index)
    (call callbacks item item.choice (. item.choices item.choice))))

(fn activate [record index callbacks]
  (let [item (. record.items index)]
    (if (not= item.choices nil) (choose record index 1 callbacks)
        (not= item.checked nil) (do (set item.checked (not item.checked))
                                    (write-value record index)
                                    (call callbacks item item.checked))
        (not= item.value nil) nil
        (call callbacks item))))

(fn nudge [record index direction callbacks]
  (let [item (. record.items index)]
    (if (not= item.value nil) (change record index (+ item.value (* direction item.step)) callbacks)
        (not= item.choices nil) (choose record index direction callbacks))))

(fn move [record direction]
  "Wählt den nächsten wählbaren Eintrag in dieser Richtung; am Ende geht es am anderen Ende weiter."
  (let [count (if record.selected (length record.items) 0)]
    (var index record.selected)
    (var tries count)
    (when (> count 0)
      (set index (+ 1 (% (+ (- index 1) direction count) count)))
      (while (and (> tries 0) (not (selectable? (. record.items index))))
        (set index (+ 1 (% (+ (- index 1) direction count) count)))
        (set tries (- tries 1)))
      (set record.selected index)
      (focus-row record))))

(fn escape [record callbacks]
  "Escape/Ost: der Eintrag mit :back, sonst zurück."
  (var marked nil)
  (each [index item (ipairs record.items)]
    (when item.back (set marked index)))
  (if marked (activate record marked callbacks) (back)))

(fn slide-to [record index x callbacks]
  (let [item (. record.items index)
        (tx _ tw) (engine.element-rect (. record.ids (.. record.prefix ".track." index)))]
    (change record index (+ item.min (* (math.max 0 (math.min 1 (/ (- x tx) (math.max tw 1))))
                                        (- item.max item.min)))
            callbacks)))

(fn on-track? [record index x]
  (let [track (. record.ids (.. record.prefix ".track." index))]
    (when track
      (let [(tx _ tw) (engine.element-rect track)]
        (and (>= x tx) (<= x (+ tx tw)))))))

(fn still-top? [record]
  (= (top) record.name))

(fn watch [entry callbacks]
  "Wächter je Schritt für die Wurzel eines Spielmenüs (ui.step): liest die Ereignisse seiner Zeilen."
  (let [record (. (store) :by-root entry.root)]
    (when (and record (still-top? record))
      (fit-text-scale record)
      (let [(mx my) (pointer-units.pointer-in-units)
            moved (or (not= mx record.mouse-x) (not= my record.mouse-y))]
        (set record.mouse-x mx)
        (set record.mouse-y my)
        (for [i 1 (engine.ui-event-count) &until (not (still-top? record))]
          (let [(kind target _related button x _y _dx _dy _wx _wy key _mods) (engine.ui-event i)
                index (. record.parts target)]
            (when (and (= target record.panel) (= kind :key) (= key ESCAPE))
              (escape record callbacks))
            (when index
              (let [item (. record.items index)
                    on (selectable? item)]
                (if (= kind :focus) (mark record index)
                    (and (= kind :pointer-enter) moved on (not record.sliding))
                    (do (set record.selected index) (focus-row record))
                    (and (= kind :press) (= button 1) (not= item.value nil) (on-track? record index x))
                    (do (set record.sliding index) (slide-to record index x callbacks))
                    (and (= kind :hold) (= record.sliding index)) (slide-to record index x callbacks)
                    (or (= kind :release) (= kind :cancel)) (set record.sliding nil)
                    (and (= kind :click) (= button 1) on) (activate record index callbacks)
                    (= kind :key)
                    (if (. UP key) (move record -1)
                        (. DOWN key) (move record 1)
                        (. LEFT key) (nudge record index -1 callbacks)
                        (. RIGHT key) (nudge record index 1 callbacks)
                        (and (. ACCEPT key) on) (activate record index callbacks)
                        (= key ESCAPE) (escape record callbacks)))))))))))

(widgets.set-watch WATCH watch)

{:define define :open open :back back :close close :open? open? :top top :remove remove}
