;; Transportleiste und Wiedergabe der Zeitleiste (ui_widgets_timeline.fnl). Eine Leiste (Rolle :toolbar,
;; Höhe :toolbar-height) über dem Lineal mit flachen Werkzeugknöpfen aus dem Symbolsatz: Zum Anfang, Abspielen/Pause
;; (ein Knopf, das Symbol wechselt), Stopp, Zum Ende und abgesetzt der Umschalter Schleife (gewählt = an). Das Widget
;; spielt selbst ab: Die Marke läuft je Schritt der Spiellogik um 1/60 s (Echtzeit) im Wiedergabebereich
;; (model.play-range). Mit Schleife springt sie am Ende des Schleifenbereichs (Bereich mit :kind :loop; ohne einen: des
;; Wiedergabebereichs) an dessen Anfang, sonst hält sie am Ende des Wiedergabebereichs. Rückmeldungen (Namen aus der
;; Tabelle des Schritts, alle mit (eintrag daten)):
;;   :on-play  {:time :frame}            Abspielen beginnt (am Ende oder vor dem Bereich erst an dessen Anfang)
;;   :on-pause {:time :frame :reason}    :user (Knopf, Leertaste, Befehl) oder :end (Ende ohne Schleife)
;;   :on-stop  {:time :frame}            Stopp: Halt und zurück an den Anfang des Wiedergabebereichs
;;   :on-loop  {:loop :range}            Schleife umgeschaltet; :range die Kennung des Schleifenbereichs (oder nil)
;;   :on-scrub {:time :frame :phase :play :wrapped :range} je Schritt beim Abspielen (beim Sprung der Schleife trägt
;;                                       :range die Kennung des Schleifenbereichs); Sprünge (Anfang, Ende, Stopp) als :jump
;; Mit :frame-buttons stehen Bild zurück und Bild vor neben Abspielen (Unity); sie halten die Wiedergabe an.
;; Leertaste: Abspielen/Pause beim Loslassen, wenn sie nicht zum Verschieben (Leertaste+Ziehen) gedient hat.
;; Uhr des Aufrufers (Angabe :clock :caller): Die Leiste meldet ihre Befehle wie sonst, rückt die Marke aber
;; nicht selbst vor (step-play tut dann nichts) und führt den Zustand des Abspielknopfs nur nach (set-playing); der
;; Aufrufer setzt die Marke (ui_widgets_timeline.set-playhead). So gibt es in der Vorschau des Editors genau eine Uhr.
(local engine (require :engine))
(local basic (require :ui_widgets_basic))
(local ui (require :ui))
(local window-bar (require :ui_widgets_window_bar))
(local metrics (require :ui_metrics))
(local model (require :ui_timeline_model))
(local {: t} (require :lang))

(local TICK (/ 1 60))

(fn call [record name data callbacks]
  (let [callbacks (or callbacks record.callbacks)
        callback (and callbacks (. record name) (. callbacks (. record name)))]
    (when callback (callback record data))))

(fn moved [record]
  (set record.dirty-head true)
  (set record.dirty-over true))

(fn now [record]
  (let [m record.model]
    {:time m.playhead :frame (model.frame-of m m.playhead)}))

(fn jump [record time callbacks]
  "Marke an eine Zeit (Anfang, Ende, Stopp); meldet :on-scrub mit :jump."
  (let [m record.model]
    (model.set-playhead m time false)
    (moved record)
    (call record :on-scrub {:time m.playhead :frame (model.frame-of m m.playhead) :phase :jump} callbacks)))

(fn show-playing [record]
  (when record.play-button
    (basic.set-symbol record.play-button (if record.playing "pause" "play"))
    (basic.set-selected record.play-button record.playing)))

(fn play [record callbacks]
  (when (not record.playing)
    (let [m record.model
          start (model.play-start m record.loop)]
      (when (not= start m.playhead) (jump record start callbacks))
      (set record.playing true)
      (set record.play-step (engine.raw.engine_step_number))
      (show-playing record)
      (call record :on-play (now record) callbacks)))
  record)

(fn pause [record callbacks reason]
  (when record.playing
    (set record.playing false)
    (show-playing record)
    (let [data (now record)]
      (set data.reason (or reason :user))
      (call record :on-pause data callbacks)))
  record)

(fn toggle-play [record callbacks]
  (if record.playing (pause record callbacks :user) (play record callbacks)))

(fn set-playing [record playing]
  "Zustand des Abspielknopfs von außen nachführen (Uhr des Aufrufers), ohne Rückruf und ohne Marke: Der
  Aufrufer hat die Wiedergabe beendet (etwa das Ende der Laufzeit)."
  (when (not= (= playing true) record.playing)
    (set record.playing (= playing true))
    (show-playing record)
    (when (not record.playing) (set record.play-step nil)))
  record)

(fn stop [record callbacks]
  "Halt und zurück an den Anfang des Wiedergabebereichs (wie Unreal); meldet :on-stop, nicht zusätzlich :on-pause."
  (set record.playing false)
  (show-playing record)
  (jump record (model.play-range record.model) callbacks)
  (call record :on-stop (now record) callbacks)
  record)

(fn set-loop [record on callbacks]
  (when (not= (= on true) record.loop)
    (set record.loop (= on true))
    (when record.loop-button (basic.set-selected record.loop-button record.loop))
    ;; Der Schleifenbereich wird gedämpft oder kräftig gezeichnet (Band und Spurfläche).
    (set record.dirty-ruler true)
    (set record.dirty-body true)
    (let [(_ _ id) (model.loop-range record.model)]
      (call record :on-loop {:loop record.loop :range id} callbacks)))
  record)

(fn step-frame [record direction callbacks]
  "Ein Bild zurück (-1) oder vor (1), eingerastet auf Bilder; hält eine laufende Wiedergabe an (Unity, Unreal)."
  (let [m record.model]
    (pause record callbacks :user)
    (jump record (model.snap m (+ m.playhead (/ direction m.fps))) callbacks))
  record)

(fn to-start [record callbacks]
  (jump record (model.play-range record.model) callbacks)
  record)

(fn to-end [record callbacks]
  (let [(_ high) (model.play-range record.model)]
    (jump record high callbacks))
  record)

;; --- Je Schritt ---

(fn step-play [record callbacks step]
  "Rückt die Marke beim Abspielen vor: je vergangenen Schritt 1/60 s, mal dem Tempo der Wiedergabe (record.rate).
  Während die Marke gezogen wird, steht sie. Mit einer Uhr des Aufrufers (:clock :caller) rückt hier nichts: Die
  Marke kommt von außen (set-playhead), der Aufrufer führt die Laufzeit."
  (when (and record.playing (not= record.clock :caller))
    (let [steps (- step (or record.play-step step))]
      (set record.play-step step)
      (when (and (> steps 0) (not= record.mode :scrub))
        (let [m record.model
              (time event) (model.play-step m (* steps TICK (or record.rate 1)) record.loop)]
          (moved record)
          (call record :on-scrub {: time :frame (model.frame-of m time) :phase :play :wrapped (= event :wrap)
                                  :range (and (= event :wrap) (select 3 (model.active-loop m record.loop)))}
                callbacks)
          (when (= event :end) (pause record callbacks :end)))))))

(fn space-pressed [record]
  "Leertaste am Fokusziel: erst beim Loslassen entscheiden (Leertaste+Ziehen verschiebt)."
  (set record.space {:used (not= nil record.mode)}))

(fn space-used [record]
  (when record.space (set record.space.used true)))

(fn step-space [record callbacks]
  (let [space record.space]
    (when space
      (when record.mode (set space.used true))
      (when (not (engine.key-down? :space))
        (set record.space nil)
        (when (not space.used) (toggle-play record callbacks))))))

;; --- Bau ---

(local BUTTONS
  ;; Name, Symbol, Hinweis
  [[:start "skip-back" :w.timeline.to_start]
   [:play "play" :w.timeline.play]
   [:stop "stop" :w.timeline.stop]
   [:end "skip-forward" :w.timeline.to_end]
   [:loop "loop" :w.timeline.loop]])

;; Mit :frame-buttons: dazu Bild zurück und Bild vor neben Abspielen, wie die Leiste des Animation-Fensters in Unity
;; (erstes Bild, voriges, Abspielen, nächstes, letztes).
(local FRAME-BUTTONS
  [[:start "skip-back" :w.timeline.to_start]
   [:back "chevron-left" :w.timeline.frame_back]
   [:play "play" :w.timeline.play]
   [:forward "chevron-right" :w.timeline.frame_forward]
   [:stop "stop" :w.timeline.stop]
   [:end "skip-forward" :w.timeline.to_end]
   [:loop "loop" :w.timeline.loop]])

(fn buttons-of [record] (if record.frame-buttons FRAME-BUTTONS BUTTONS))

(fn extras-of [record] (or record.extra []))

(fn bar-height [] (metrics.get :toolbar-height))

(fn button-rects [record x y]
  "Lagen der Knöpfe: links :padding, dazwischen :gap, vor dem Umschalter Schleife ein doppelter Abstand (Werkzeuge und
  Schalter getrennt). Hinter der Schleife, wieder mit doppeltem Abstand, die fremden Knöpfe des Aufrufers
  (`:extra`, etwa Aufnahme). Flache Symbolknöpfe quadratisch in :toolbar-button-width (18), senkrecht mittig in der
  Leiste."
  (let [size (metrics.get :toolbar-button-width)
        gap (metrics.get :gap)
        top (+ y (math.floor (/ (- (bar-height) size) 2)))
        out []]
    (var left (+ x (metrics.get :padding)))
    (each [_ [name] (ipairs (buttons-of record))]
      (when (= name :loop) (set left (+ left gap)))
      (table.insert out [left top size size])
      (set left (+ left size gap)))
    (each [_ _spec (ipairs (extras-of record))]
      (set left (+ left gap))
      (table.insert out [left top size size])
      (set left (+ left size gap)))
    out))

(fn bridge-name [record name] (.. record.prefix ".transport." (tostring name)))

(fn create [record parent x y]
  "Knöpfe der Leiste unter parent; die Fläche der Leiste baut das Widget selbst (Teil bar)."
  (let [rects (button-rects record x y)]
    (set record.transport-buttons {})
    (set record.extra-state {})
    (each [index [name symbol hint] (ipairs (buttons-of record))]
      (let [options {:parent parent :rect (. rects index) :symbol symbol}
            button (window-bar.flat-style
                    (if (= name :loop)
                        (basic.toggle (doto options
                                        (tset :selected record.loop)
                                        (tset :on-change (bridge-name record name))))
                        (basic.button (doto options (tset :on-click (bridge-name record name))))))]
        ;; Die Knöpfe nehmen keinen Fokus (wie Blender, Unity und Unreal): Tasten bleiben bei der Zeitleiste.
        (engine.set-element-focus button.root {:focusable false})
        (basic.hint button (t hint))
        (tset record.transport-buttons name button)
        (table.insert record.bridges (bridge-name record name))))
    (set record.play-button record.transport-buttons.play)
    (set record.loop-button record.transport-buttons.loop)
    ;; Fremde Knöpfe des Aufrufers (etwa Aufnahme), mit eigenem Rückrufnamen aus `:extra`. `:enabled` gilt
    ;; schon beim Bau: Der erste Abgleich schreibt nur bei Änderung und sperrte einen anfangs gesperrten
    ;; Knopf sonst nie.
    (let [extras (extras-of record)
          at (fn [index] (let [r (. rects index)] [(. r 1) (. r 2) (. r 3) (. r 4)]))]
      (each [index spec (ipairs extras)]
        (let [button (window-bar.flat-style
                      (if spec.toggle
                          (basic.toggle {:parent parent :rect (at (+ (length (buttons-of record)) index))
                                         :symbol (or spec.symbol "") :selected (= spec.selected true)
                                         :enabled (not= spec.enabled false) :on-change spec.callback})
                          (basic.button {:parent parent :rect (at (+ (length (buttons-of record)) index))
                                         :symbol (or spec.symbol "") :enabled (not= spec.enabled false)
                                         :on-click spec.callback})))]
          (engine.set-element-focus button.root {:focusable false})
          (when spec.hint (basic.hint button (t spec.hint)))
          ;; Name für Drehbücher: „timeline.transport.record“ (der Aufrufer sucht ihn mit @).
          (ui.note-name button.root (.. "timeline.transport." (tostring spec.name)))
          (tset record.transport-buttons spec.name button)
          (set (. record.extra-state spec.name) {:selected (= spec.selected true)
                                                 :enabled (not= spec.enabled false)})))))
  record)

(fn place [record x y]
  (when record.transport-buttons
    (let [rects (button-rects record x y)]
      (each [index [name] (ipairs (buttons-of record))]
        (basic.set-rect (. record.transport-buttons name) (table.unpack (. rects index))))
      (each [index spec (ipairs (extras-of record))]
        (basic.set-rect (. record.transport-buttons spec.name)
                        (table.unpack (. rects (+ (length (buttons-of record)) index))))))))

(fn set-extra-state [record name want]
  "Zustand eines fremden Knopfs nachführen (Aufnahme an/aus, gesperrt ohne Vorschau). Geschrieben wird nur bei
  Änderung."
  (let [state* (and record.extra-state (. record.extra-state name))
        button (and record.transport-buttons (. record.transport-buttons name))]
    (when (and state* button)
      (when (and (not= nil want.selected) (not= (= want.selected true) state*.selected))
        (set state*.selected (= want.selected true))
        ;; Auch den Zustand des Widgets setzen: Der nächste Klick liest ihn (sonst schaltete er vom alten Stand).
        (when (and button.state) (set button.state.selected state*.selected))
        (engine.set-element-selected button.root state*.selected))
      (when (and (not= nil want.enabled) (not= (= want.enabled true) state*.enabled))
        (set state*.enabled (= want.enabled true))
        (basic.set-enabled button state*.enabled)))))

(fn ensure-bridges [record callbacks]
  "Brücken der Knöpfe in der Tabelle des Schritts (einmal je Tabelle, F5)."
  (when (and record.transport-buttons (not (. callbacks (bridge-name record :play))))
    (tset callbacks (bridge-name record :start) (fn [_] (to-start record callbacks)))
    (tset callbacks (bridge-name record :play) (fn [_] (toggle-play record callbacks)))
    (tset callbacks (bridge-name record :stop) (fn [_] (stop record callbacks)))
    (tset callbacks (bridge-name record :end) (fn [_] (to-end record callbacks)))
    (tset callbacks (bridge-name record :back) (fn [_] (step-frame record -1 callbacks)))
    (tset callbacks (bridge-name record :forward) (fn [_] (step-frame record 1 callbacks)))
    (tset callbacks (bridge-name record :loop) (fn [button _] (set-loop record button.state.selected callbacks)))))

{: bar-height : create : place : ensure-bridges : step-play : space-pressed : space-used : step-space
 : play : pause : toggle-play : stop : set-loop : set-playing : set-extra-state : to-start : to-end : step-frame}
