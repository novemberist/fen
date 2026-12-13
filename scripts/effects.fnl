;; Wetter und Effekte aus Partikeln, fertig eingestellt: Regen, Schnee, Feuer, Rauch, Explosion.
;;
;;   (local {: rain : snow : fire : smoke : explode} (require :effects))
;;   (local {: release} (require :scenes))
;;   (set state.rain (rain 0.7))                 ; Stärke von 0 bis 1; fällt überall, wo die Kamera ist
;;   (set state.snow (snow 0.5))
;;   (set state.fire (fire x y z 1.0))           ; Flammen mit Rauch und flackerndem Licht; Größe als vierte Zahl
;;   (fire x y z 1.0 {:light false})             ; dasselbe ohne Licht
;;   (set state.smoke (smoke x y z))
;;   (flicker state.fire time)                   ; in update: lässt das Licht des Feuers flackern
;;   (place-effect state.fire x y z)             ; versetzt Feuer oder Rauch (Quellen und Licht)
;;   (explode x y z)                             ; einmalig: Blitz, Funken, Rauchwolke
;;   (release state.rain)                        ; beendet einen Effekt; was schon fliegt, lebt zu Ende
;;
;; Jeder Effekt ist eine Liste von Quellen (engine.emitter); wer etwas Eigenes braucht, stellt eine Quelle mit
;; `source` selbst zusammen (die Einstellungen stehen dort) oder ändert eine fertige mit den Funktionen der Engine.
;; Regen und Schnee schlagen auf der obersten Fläche über ihrem Ort auf (Dächer, Boden) und fallen nicht durch
;; Dächer; Regen schlägt dabei Ringe und spritzt. Funken einer Explosion springen vom Boden und von Wänden ab.
;; Eigene Quellen stellen das mit collide, bounce, splash und shape ein.
(import-macros {: generic : method : struct} :types-macros)
(local engine (require :engine))
(local {: release} (require :scenes))

;; Ein laufender Effekt: seine Quellen und, bei Feuer, sein Licht; offsets nennt je Quelle (und für das Licht) den
;; Versatz zum Ort des Effekts, damit place-effect ihn versetzen kann (nil bei Regen und Schnee: Sie folgen der Kamera).
(struct Effect [emitters light offsets]
  "Legt einen laufenden Effekt aus Quellen, Licht und Versätzen an. Gewöhnlich legen rain, snow, smoke und fire ihn
  an.")

(generic flicker [effect & rest])

(fn source [o]
  "Legt eine Quelle an. Einstellungen (alle freiwillig): position, box (halbe Kanten), follow, rate, velocity,
  spread, life, variation, gravity, drag, wind (Anteil des Winds bei der Entstehung), size (Anfang, Ende), color und fade (rot grün blau Deckkraft am Anfang
  und am Ende), additive, glow, stretch. Aufschlagen: collide (:cover: an der obersten Fläche über dem Ort, für
  Wetter; :solid: an allem Unbeweglichen, für Funken und Hülsen), bounce (Anteil des Tempos, mit dem das Partikel
  abspringt; ohne vergeht es), splash (eine zweite Quelle, die am Ort des Aufschlags ausstößt) und splash-count (wie
  viele je Aufschlag, Vorgabe 1; 0.3: bei knapp jedem dritten). shape: :flat liegt flach auf dem Boden, :ring flach
  als Ring."
  (let [id (engine.emitter)
        position (or o.position [0 0 0])
        box (or o.box [0 0 0])
        velocity (or o.velocity [0 0 0])
        size (or o.size [0.1 0.1])
        color (or o.color [1 1 1 1])
        fade (or o.fade color)]
    (when id
      (engine.set-emitter-position id (. position 1) (. position 2) (. position 3))
      (engine.set-emitter-box id (. box 1) (. box 2) (. box 3))
      (engine.set-emitter-follow id (= o.follow true))
      (engine.set-emitter-velocity id (. velocity 1) (. velocity 2) (. velocity 3) (or o.spread 0))
      (engine.set-emitter-life id (or o.life 1) (or o.variation 0.3))
      (engine.set-emitter-forces id (or o.gravity 0) (or o.drag 0))
      (engine.set-emitter-wind id (or o.wind 0))
      (engine.set-emitter-size id (. size 1) (. size 2))
      (engine.set-emitter-color id 0 (. color 1) (. color 2) (. color 3) (. color 4))
      (engine.set-emitter-color id 1 (. fade 1) (. fade 2) (. fade 3) (. fade 4))
      (engine.set-emitter-look id (= o.additive true) (or o.glow 0) (or o.stretch 0))
      (when o.shape (engine.set-emitter-shape id (if (= o.shape :ring) 2 (= o.shape :flat) 1 0)))
      ;; image: ein Bild statt des Scheibchens. middle und middle-at: Farbe und Deckkraft zum Anteil middle-at des
      ;; Lebens (Vorgabe 0.3), zwischen color am Anfang und fade am Ende.
      (when o.image (engine.set-emitter-image id o.image))
      (when o.middle
        (engine.set-emitter-middle id (or o.middle-at 0.3) (. o.middle 1) (. o.middle 2) (. o.middle 3)
                                   (or (. o.middle 4) 1)))
      (when (or o.collide o.splash)
        (engine.set-emitter-collision id (if (= o.collide :solid) 2 1) (or o.bounce 0) (or o.splash -1)
                                      (or o.splash-count 1)))
      (engine.set-emitter-rate id (or o.rate 0)))
    id))

;; Raten von Regen und Schnee je Stärke 1, an genau dieser Stelle (rain, snow, set-rain-amount, set-snow-amount):
;; Regen fällt aus zwei Quellen, die erste schlägt Ringe, die zweite spritzt.
(local RAIN-RINGS 4500)
(local RAIN-SPLASHES 2500)
(local SNOW-RATE 1800)

(fn rain [amount]
  "Regen, wo die Kamera ist: schnelle, zu Strichen gezogene Tropfen. amount von 0 bis 1."
  (let [amount (or amount 0.6)
        ;; Wo ein Tropfen aufschlägt: ein Ring, der sich auf dem nassen Boden ausbreitet und vergeht, oder ein paar
        ;; Spritzer, die kurz hochspringen. Beide stoßen nur beim Aufschlag aus.
        rings (source {:life 0.4 :variation 0.3 :size [0.03 0.34] :shape :ring
                       :color [0.5 0.55 0.65 0.22] :fade [0.5 0.55 0.65 0] :additive true :glow 0.15})
        drops (source {:velocity [0 1.3 0] :spread 0.7 :life 0.28 :variation 0.4 :gravity 1
                       :size [0.022 0.012] :color [0.5 0.55 0.65 0.3] :fade [0.5 0.55 0.65 0] :additive true
                       :glow 0.15})
        ;; Die Tropfen kommen zum Bild dazu, statt es zu verdecken: Tausende halb deckender Striche legten sonst
        ;; einen grauen Schleier über alles, bei Nacht am deutlichsten.
        falling {:follow true :position [0 9 0] :box [13 0.5 13] :velocity [0 -17 0] :spread 0.5 :life 1.6
                 :variation 0.2 :wind 1 :size [0.03 0.03] :stretch 0.03 :color [0.4 0.45 0.55 0.2] :additive true
                 :glow 0.12 :collide :cover}]
    ;; Zwei Quellen für denselben Regen, damit ein Teil Ringe schlägt und ein Teil spritzt.
    (set falling.rate (* RAIN-RINGS amount))
    (set falling.splash rings)
    (set falling.splash-count 0.6)
    (let [first (source falling)]
      (set falling.rate (* RAIN-SPLASHES amount))
      (set falling.splash drops)
      (set falling.splash-count 1.6)
      (Effect [first (source falling) rings drops] nil nil))))

(fn snow [amount]
  "Schnee, wo die Kamera ist: langsame Flocken, die im Wind treiben. amount von 0 bis 1."
  (let [amount (or amount 0.6)]
    (Effect [(source {:follow true :position [0 7 0] :box [15 1 15] :rate (* SNOW-RATE amount)
                      :velocity [0 -1.5 0] :spread 0.45 :life 8 :variation 0.2 :wind 1 :collide :cover
                      :size [0.06 0.06] :color [1 1 1 0.9] :glow 0.3})]
            nil nil)))

(fn set-rate-of [effect index rate]
  (let [id (. effect.emitters index)]
    (when (and id (>= id 0)) (engine.set-emitter-rate id rate))))

(fn set-rain-amount [effect amount]
  "Stellt die Stärke eines laufenden Regens (aus rain) auf amount, wie (rain amount) sie angelegt hätte."
  (set-rate-of effect 1 (* RAIN-RINGS amount))
  (set-rate-of effect 2 (* RAIN-SPLASHES amount)))

(fn set-snow-amount [effect amount]
  "Stellt die Stärke eines laufenden Schnees (aus snow) auf amount, wie (snow amount) sie angelegt hätte."
  (set-rate-of effect 1 (* SNOW-RATE amount)))

(fn smoke [x y z size]
  "Rauch, der aufsteigt, sich ausbreitet und vergeht."
  (let [s (or size 1)]
    (Effect [(source {:position [x y z] :box [(* 0.15 s) 0.05 (* 0.15 s)] :rate 14
                      :velocity [0.25 1.3 0.1] :spread 0.25 :life 5 :gravity -0.03 :drag 0.25
                      :size [(* 0.5 s) (* 2.6 s)] :color [0.22 0.22 0.22 0.55] :fade [0.4 0.4 0.4 0]})]
            nil {:emitters [[0 0 0]]})))

(fn fire [x y z size options]
  "Feuer: Flammen, Funken, Rauch darüber und ein warmes Licht. flicker lässt das Licht flackern. options (freiwillig):
  {:light false} legt kein Licht an."
  (let [s (or size 1)
        light (when (not= (and options options.light) false) (engine.light x (+ y (* 0.6 s)) z (* 9 s)))]
    (when light (engine.set-light-color light (* 9 s) (* 4.2 s) (* 1.2 s)))
    (Effect [(source {:position [x y z] :box [(* 0.22 s) 0.05 (* 0.22 s)] :rate 70
                      :velocity [0 (* 1.7 s) 0] :spread (* 0.3 s) :life 0.85 :gravity -0.15
                      :size [(* 0.55 s) (* 0.1 s)] :color [7 2.6 0.5 1] :fade [1.5 0.1 0 0]
                      :additive true :glow 1})
             (source {:position [x (+ y (* 0.3 s)) z] :box [(* 0.2 s) 0.1 (* 0.2 s)] :rate 9
                      :velocity [0 (* 2.6 s) 0] :spread (* 0.9 s) :life 1.3 :gravity 0.25
                      :size [0.035 0.02] :stretch 0.04 :color [9 4 0.8 1] :fade [3 0.6 0 0]
                      :additive true :glow 1})
             (source {:position [x (+ y (* 1.1 s)) z] :box [(* 0.2 s) 0.1 (* 0.2 s)] :rate 8
                      :velocity [0.2 1.4 0.1] :spread 0.25 :life 4.5 :gravity -0.03 :drag 0.25
                      :size [(* 0.5 s) (* 2.4 s)] :color [0.12 0.11 0.1 0.5] :fade [0.3 0.3 0.3 0]})]
            (when light {:id light :strength s})
            {:emitters [[0 0 0] [0 (* 0.3 s) 0] [0 (* 1.1 s) 0]] :light [0 (* 0.6 s) 0]})))

(fn place-effect [effect x y z]
  "Versetzt Feuer oder Rauch an einen neuen Ort; was schon fliegt, bleibt, wo es ist. Regen und Schnee folgen der
  Kamera, für sie tut place-effect nichts."
  (when effect.offsets
    (each [index id (ipairs effect.emitters)]
      (let [offset (. effect.offsets.emitters index)]
        (engine.set-emitter-position id (+ x (. offset 1)) (+ y (. offset 2)) (+ z (. offset 3)))))
    (when effect.light
      (let [offset effect.offsets.light]
        (engine.set-light-position effect.light.id (+ x (. offset 1)) (+ y (. offset 2)) (+ z (. offset 3)))))))

(method flicker [(effect Effect) time]
  "Lässt das Licht eines Feuers flackern; in update mit der laufenden Zeit aufzurufen."
  (when effect.light
    (let [s effect.light.strength
          wobble (+ 1 (* 0.16 (math.sin (* 13 time))) (* 0.1 (math.sin (* 31 time))))]
      (engine.set-light-color effect.light.id (* 9 s wobble) (* 4.2 s wobble) (* 1.2 s wobble)))))

;; Die Quellen für Explosionen werden einmal angelegt und für jede Explosion wiederverwendet.
(local shared (or (rawget _G :__engine-effects)
                  (let [fresh {}]
                    (rawset _G :__engine-effects fresh)
                    fresh)))

(engine.on-clear :effects (fn [] (engine.empty-table shared)))

(fn explode [x y z size]
  "Eine Explosion an diesem Ort: heller Blitz, Funken, die fallen, und eine Rauchwolke."
  (let [s (or size 1)]
    (when (not shared.blast)
      (set shared.blast (source {:life 0.45 :spread 5 :drag 3 :size [1.2 3.2] :color [14 7 1.5 1] :fade [2 0.3 0 0]
                                 :additive true :glow 1}))
      (set shared.sparks (source {:life 1.4 :spread 9 :gravity 1 :drag 0.6 :size [0.05 0.02] :stretch 0.03
                                  :collide :solid :bounce 0.45
                                  :color [12 6 1 1] :fade [3 0.5 0 0] :additive true :glow 1}))
      (set shared.cloud (source {:life 4 :spread 1.6 :gravity -0.04 :drag 0.9 :size [1.2 4.5]
                                 :color [0.1 0.1 0.1 0.7] :fade [0.3 0.3 0.3 0]})))
    (each [_ part (ipairs [[shared.blast 40] [shared.sparks 120] [shared.cloud 30]])]
      (engine.set-emitter-position (. part 1) x y z)
      (engine.set-emitter-box (. part 1) (* 0.3 s) (* 0.3 s) (* 0.3 s))
      (engine.burst (. part 1) (math.floor (* s (. part 2)))))))

(method release [(effect Effect)]
  "Beendet den Effekt: Seine Quellen verschwinden, was schon fliegt, lebt zu Ende; ein Licht erlischt."
  ;; Bis zur höchsten Stelle, nicht mit ipairs: Kam eine Quelle nicht (Vorrat voll), hat die Liste eine Lücke, und
  ;; ipairs hörte dort auf; die Quellen dahinter blieben bis zum Weltleeren liegen.
  (for [index 1 (table.maxn effect.emitters)]
    (let [id (. effect.emitters index)]
      (when (and id (>= id 0)) (engine.remove-emitter id))))
  (when effect.light (engine.remove-light effect.light.id)))

;;; Vorrat der Partikelquellen: eine Stelle für Effekte, die mehrere Quellen brauchen (Komponente effect, Niederschlag).
;;; Ganz oder gar nicht; nach dem ersten Mangel im Lauf fragt whole vorher nach freien Quellen (emitter-room), weil die
;;; Engine je abgewiesener Quelle eine Zeile schreibt. Wer auf Quellen wartet, merkt sich mit reserve vor (der
;;; Niederschlag seine vier): Andere bekommen sie dann nicht. short: der Vorrat war in diesem Lauf schon erschöpft
;;; (überlebt F5 und Weltleeren); reserved: Name → Zahl.
(local pool (or (rawget _G :__engine-effect-pool)
                (let [fresh {:short false :reserved {}}]
                  (rawset _G :__engine-effect-pool fresh)
                  fresh)))

(fn source-limit []
  "Grenze der Partikelquellen (MAX_EMITTERS in src/scene/effects.f90) laut Abzug der Engine (particles-report:
  „Quellen n von m“), oder nil. Der Abzug kostet bei vollem Vorrat einige Millisekunden: nur für Meldungen."
  (tonumber (string.match (engine.particles-report) "Quellen %d+ von (%d+)")))

(fn reserve [name count]
  "Merkt count Quellen für name vor (nil oder 0 gibt sie frei): whole anderer lässt sie frei."
  (tset pool.reserved name (when (and count (> count 0)) count)))

(fn room-for [name]
  "Freie Quellen für name: frei laut Engine, ohne die Vormerkungen der anderen."
  (var free (engine.emitter-room))
  (each [other count (pairs pool.reserved)]
    (when (not= other name) (set free (- free count))))
  free)

(fn whole [name needed build]
  "Legt einen Effekt aus needed Quellen an (build liefert ihn), ganz oder gar nicht: Fehlt eine Quelle, nimmt es die
  angelegten samt Licht fort. Liefert den Effekt, oder nil und true, wenn der Vorrat eben erst ausging (der Aufrufer
  meldet das einmal), nil und false, wenn er schon vorher nicht reichte."
  (if (and (or pool.short (next pool.reserved)) (< (room-for name) needed))
      (values nil false)
      (let [effect (build)]
        (if (faccumulate [ok true index 1 needed] (and ok (not= nil (. effect.emitters index))))
            effect
            (do
              (release effect)
              (set pool.short true)
              (values nil true))))))

{: Effect : source : rain : snow : set-rain-amount : set-snow-amount : smoke : fire : flicker : place-effect : explode
 : whole : reserve : room-for : source-limit}
