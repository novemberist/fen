;; Abfolgen aus Stimme und Untertitel: Briefing, Zwischensequenz, Funkspruch. Eine Abfolge ist eine Liste von
;; Schritten; jeder zeigt einen Untertitel (umbrochen, ui_caption.fnl), spielt nach Wunsch eine Stimme dazu
;; und dauert, bis die Stimme verklungen ist, sonst eine Zeit nach der Länge des Texts. Der Spieler kann zum
;; nächsten Schritt springen oder das Ganze überspringen.
;;
;;   (local {: sequence : step-sequences : playing? : advance : skip : bind-defaults} (require :sequences))
;;   (bind-defaults)                       ; Leertaste/Eingabe/Süd: weiter, Escape/Ost: überspringen
;;   (set state.briefing
;;        (sequence [{:speaker "Zentrale" :text "Die Brücke wird um Mitternacht gesprengt." :voice "assets/sounds/b1.ogg"}
;;                   {:seconds 0.8}                                    ; Pause ohne Text
;;                   {:text "Viel Glück." :on-start (fn [] (set-camera ...))}]
;;                  {:on-done (fn [skipped] (start-mission))}))
;;   (step-sequences dt)                   ; in update
;;   (playing? state.briefing)             ; läuft sie noch?
;;
;; Ein Schritt: text, speaker (steht mit Doppelpunkt davor), voice (Klang als Pfad oder Nummer aus engine.sound),
;; volume (Vorgabe 1), seconds (Dauer; ohne die Angabe so lange wie die Stimme, ohne Stimme nach der Länge des
;; Texts: 1,5 s und 0,06 s je Zeichen), pause (Sekunden nach dem Ende der Stimme, Vorgabe 0.3), on-start (Funktion,
;; die beim Beginn des Schritts läuft).
;; Einstellungen der Abfolge: width (Breite des Umbruchs, Vorgabe 800), size (Schriftgröße, 26), anchor (:bottom), x,
;; y (Abstand vom Rand, y Vorgabe 70), color, font (eine Schrift aus engine.font; sonst die des Spielthemas,
;; ui_game_theme), panel (eine Fläche hinter dem Text: Farbe [r g b a] oder true für die des Spielthemas), padding (wie
;; weit die Fläche über den Text hinausragt, Vorgabe 10), on-done (Funktion, die am Ende läuft; ihr Wert sagt, ob
;; übersprungen wurde), skippable (false: weiter und überspringen gelten nicht).
;; Ein Schritt kann für seinen Untertitel dieselben Angaben selbst machen (anchor, x, y, width, size, color, font,
;; panel, padding); was er nicht nennt, gilt wie in der Abfolge. panel false nimmt einem Schritt die Fläche der
;; Abfolge:
;;   (sequence [{:text "Funkspruch." :anchor :top-left :x 40 :y 30 :width 360 :panel [0 0 0 0.6]}
;;              {:text "Wieder unten, wie die Abfolge es sagt."}]
;;             {:panel true :padding 14})
;;
;; Mehrere Abfolgen können zugleich laufen (ein Funkspruch über einem Text am oberen Rand); weiter und überspringen
;; gelten dann für alle, die es zulassen. Die Stimme ist nicht räumlich.
;; Grenzen: Die Fläche ist bei umbrochenem Text so breit wie der Umbruch, nicht wie die längste Zeile; keine Auswahl
;; zwischen Antworten, keine Lippen.
(import-macros {: generic : method : mutable-struct} :types-macros)
(local engine (require :engine))
(local captions (require :ui_caption))
(local {: bind : pressed?} (require :actions))

;; steps: die Schritte; at: der laufende (über der Zahl der Schritte: zu Ende); left: seine restliche Zeit, wenn sie
;; feststeht (sonst nil: bis die Stimme endet); voice: die laufende Stimme; rest: die Pause nach ihr; caption: die
;; Anzeige des laufenden Schritts; options: die Einstellungen; done: zu Ende; skipped: übersprungen.
;; home: die Anzeige nach den Einstellungen der Abfolge, für Schritte ohne eigene Angaben.
(mutable-struct Sequence [steps at left voice rest caption options done skipped home])

(generic playing? [sequence])
(generic advance [sequence])
(generic skip [sequence])

;; Laufende Abfolgen und die Anzeigen, die sie sich teilen (die Engine gibt Beschriftungen nicht zurück); überlebt F5.
(local shared (or (rawget _G :__engine-sequences)
                  (let [fresh {:running [] :captions {} :bound false}]
                    (rawset _G :__engine-sequences fresh)
                    fresh)))
(engine.on-clear :sequences (fn [] (set shared.running []) (set shared.captions {})))

(fn bind-defaults []
  "Belegt die Aktionen der Abfolgen: Leertaste, Eingabe oder Süd für weiter, Escape oder Ost für überspringen."
  (bind :sequence-next [:key :space] [:key :return] [:pad :south])
  (bind :sequence-skip [:key :escape] [:pad :east])
  (set shared.bound true))

(fn color-key [color]
  "Eine Farbe als Teil eines Schlüssels: ihre Zahlen, true für die des Themas, sonst ein Strich."
  (if (= (type color) :table) (table.concat color ",")
      color "theme"
      "-"))

(fn caption-for [o]
  "Die Anzeige für diese Einstellungen: Abfolgen und Schritte mit denselben teilen sich eine, nacheinander."
  (let [key (.. (tostring (or o.anchor :bottom)) ":" (or o.size 26) ":" (or o.width 800) ":" (or o.x 0) ":" (or o.y 70)
                ":" (color-key o.color) ":" (or o.font "-") ":" (color-key o.panel)
                ;; Der Rand zählt nur mit Fläche.
                ":" (if o.panel (or o.padding 10) "-"))
        found (. shared.captions key)]
    (or found
        (let [fresh (captions.caption {:anchor o.anchor :x o.x :y o.y :size o.size :width o.width :color o.color
                                       :font o.font :panel (or o.panel nil) :padding o.padding})]
          (tset shared.captions key fresh)
          fresh))))

;; Was ein Schritt für seinen Untertitel selbst sagen kann.
(local caption-keys [:anchor :x :y :width :size :color :font :panel :padding])

(fn caption-of [it step]
  "Die Anzeige für diesen Schritt: die der Abfolge, solange er nichts Eigenes nennt; sonst eine für seine Angaben,
  ergänzt um die der Abfolge."
  (var own false)
  (each [_ key (ipairs caption-keys)]
    (when (not= (. step key) nil) (set own true)))
  (if own
      (let [merged {}]
        (each [_ key (ipairs caption-keys)]
          (let [value (. step key)]
            (tset merged key (if (= value nil) (. it.options key) value))))
        (caption-for merged))
      it.home))

(fn begin [it]
  "Beginnt den Schritt it.at: Text zeigen, Stimme spielen, Dauer bestimmen; oder, hinter dem letzten, beenden."
  (let [step (. it.steps it.at)]
    (when it.voice
      (engine.stop-sound it.voice)
      (set it.voice nil))
    (if (not step)
        (do
          (set it.done true)
          (captions.show it.caption false)
          (when it.options.on-done (it.options.on-done it.skipped)))
        (let [text (if (and step.speaker step.text) (.. step.speaker ": " step.text) (or step.text ""))
              caption (caption-of it step)]
          ;; Ein Schritt mit eigenem Ort oder eigener Fläche hat seine eigene Anzeige; die vorige geht aus.
          (when (not= caption it.caption)
            (captions.show it.caption false)
            (set it.caption caption))
          (captions.set-text it.caption text)
          (captions.show it.caption (not= text ""))
          (set it.rest (or step.pause 0.3))
          (when step.voice
            (let [id (if (= (type step.voice) :number) step.voice (engine.sound step.voice))]
              (set it.voice (engine.play-sound id (or step.volume 1) false))))
          ;; Ohne Angabe: so lange wie die Stimme (left bleibt leer), ohne Stimme nach der Länge des Texts.
          (set it.left (or step.seconds
                           (when (not it.voice) (+ 1.5 (* 0.06 (length text))))))
          (when step.on-start (step.on-start it))))))

(fn prepare-sequence [steps options]
  "Legt eine Abfolge bereit, ohne sie zu starten. start-sequence beginnt sie einmal."
  (let [o (or options {})
        home (caption-for o)]
    (Sequence steps 0 nil nil 0 home o false false home)))

(fn start-sequence [it]
  "Startet eine bereitgelegte Abfolge genau einmal."
  (when (and (= it.at 0) (not it.done))
    (set it.at 1)
    (table.insert shared.running it)
    (begin it))
  it)

(fn sequence [steps options]
  "Startet eine Abfolge aus diesen Schritten und liefert sie; Schritte und Einstellungen stehen im Kopf der Datei."
  (start-sequence (prepare-sequence steps options)))

(method playing? [(it Sequence)] (not it.done))
(method playing? [nothing] false)

(method advance [(it Sequence)]
  "Springt zum nächsten Schritt (die Stimme des laufenden bricht ab)."
  (when (not it.done)
    (set it.at (+ it.at 1))
    (begin it)))

(method skip [(it Sequence)]
  "Beendet die Abfolge sofort; on-done erfährt, dass übersprungen wurde."
  (when (not it.done)
    (set it.skipped true)
    (set it.at (+ (length it.steps) 1))
    (begin it)))

(fn tick [it dt]
  "Ein Schritt der Zeit für eine Abfolge."
  (if it.left
      (do
        (set it.left (- it.left dt))
        (when (<= it.left 0) (advance it)))
      ;; Bis die Stimme verklungen ist, dann noch die Pause.
      (when (not (and it.voice (engine.sound-playing? it.voice)))
        (set it.rest (- it.rest dt))
        (when (<= it.rest 0) (advance it)))))

(fn running-index [it]
  "Die Stelle von it in den laufenden Abfolgen; nil, wenn clear-world es schon entfernt hat."
  (var found nil)
  (for [index 1 (length shared.running)]
    (when (= (. shared.running index) it) (set found index)))
  found)

;; Der Abzug liegt immer in derselben Tafel: Der Durchgang läuft in jedem Schritt und legt nichts neu an.
(local pass [])

(fn fill-pass []
  "Ein Abzug der laufenden Abfolgen: on-done darf die Liste während des Durchgangs leeren und neu füllen."
  (let [count (length shared.running)]
    (for [index 1 count]
      (tset pass index (. shared.running index)))
    count))

(fn step-sequences [dt]
  "Je Schritt: weiter und überspringen aus den Aktionen (nach bind-defaults), dann die Zeit aller Abfolgen. Hält
  dazu alle Untertitel an ihrem Rand, wenn sich die Fläche geändert hat."
  (captions.follow)
  (when (> (length shared.running) 0)
    (let [next? (and shared.bound (pressed? :sequence-next))
          skip? (and shared.bound (pressed? :sequence-skip))]
      ;; on-done darf clear-world rufen und sofort eine neue Abfolge starten. Deshalb läuft die Schleife über einen
      ;; Abzug, nicht über die veränderte Liste, und entfernt wird nach Identität statt nach Stelle: table.remove an
      ;; der alten Stelle nähme sonst die neue Abfolge mit, und sie würde nie weitergeschaltet.
      (for [slot 1 (fill-pass)]
        (let [it (. pass slot)]
          (tset pass slot nil)
          ;; clear-world in einem früheren on-done hat it schon aus der Liste genommen: dann nicht mehr anfassen.
          (when (running-index it)
            (when (and (not it.done) (not= it.options.skippable false))
              (if skip? (skip it)
                  next? (advance it)))
            (when (not it.done) (tick it dt))
            (when it.done
              (let [index (running-index it)]
                (when index (table.remove shared.running index))))))))))

{: Sequence : sequence : step-sequences : playing? : advance : skip : bind-defaults}
