;; Zufall aus festen Folgen: Jedes Ding, das würfelt, führt seine eigene Folge, und ihr Stand ist eine schlichte Zahl
;; in seinem Feld seed. So verläuft eine Szene jedes Mal gleich, in jedem Profil und mit jeder Zahl von Threads, und
;; der Stand lässt sich mit saves.fnl speichern wie jede andere Zahl.
;;
;;   (local {: roll : chance : seed-for} (require :dice))
;;   (local die {:seed (seed-for 3)})      ; oder ein Struct mit dem Feld seed (ein Mind, ein Npc, eine Waffe)
;;   (seed-for 3 2)                        ; Ding 3, zweite Folge: verrührt, für mehrere Folgen je Ding
;;   (roll die 6)                          ; ganze Zahl von 0 bis 5
;;   (chance die)                          ; 0 bis 0,999 in Tausendsteln
;;   (roll-wide die 250000)                ; ganze Zahl von 0 bis 249.999, aus zwei Schritten der Folge
;;   (next-seed 7)                         ; der nächste Stand, für Dinge mit dem Stand in einem anderen Feld
;;
;; Setzt nichts voraus und läuft unter LuaJIT allein. Kein math.random: Dessen Folge teilen
;; sich alle, und wer zuerst fragt, verschiebt sie für die anderen.
;;
;; Die Folge ist die des bekannten Generators Stand * 1103515245 + 12345 modulo 2^31, genau gerechnet: Jeder Stand von
;; 0 bis 2^31 - 1 kommt genau einmal vor, bevor sie sich wiederholt (volle Länge 2^31; der Zuwachs ist ungerade und
;; der Faktor minus 1 durch 4 teilbar). Das Produkt aus Stand und Faktor braucht bis zu 61 Bit, eine Lua-Zahl trägt
;; 53: next-seed zerlegt den Stand deshalb in obere 15 und untere 16 Bit, sodass kein Zwischenwert 2^47 erreicht.
;; Diese Rechnung steht nur hier; npcs.fnl und die Spiele rufen sie von hier. Ungeteilt gerechnet ließe das Runden nur
;; einen Kreis von 10.466 Ständen übrig, einige Startwerte (9, 37, seed-for 90) endeten in Kreisen von wenigen hundert.
;; Die unteren Bits dieses Generators sind schwach (das unterste wechselt nur ab, die unteren k wiederholen sich nach
;; 2^k Schritten): Gewürfelt wird deshalb immer aus den oberen Bits, nie mit dem Rest des Stands selbst.
;; Ein Schritt der Folge trägt 15 Bit (0 bis 32.767). roll nimmt davon den Rest beim Teilen durch limit: Kleine
;; Ergebnisse sind um bis zu limit/32.768 häufiger als große (bei 1.000: 3 %). Wo es darauf ankommt oder limit über
;; 32.768 liegt, nimmt roll-wide zwei Schritte (30 Bit).

;; Anfangswerte. (seed-for nummer) ist 7919 mal die Nummer: Aufeinanderfolgende Nummern beginnen dann mit Würfen, die
;; geradlinig zusammenhängen (jede Nummer verschiebt den ersten Wurf um denselben Betrag). (seed-for nummer folge) mit
;; einer Nummer der Folge ab 1 verrührt beides (stir): Nachbarn in Nummer oder Folge haben nichts mehr miteinander zu
;; tun. Wer einem Ding mehrere Folgen gibt (eine fürs Schießen, eine fürs Wählen, eine fürs Schlendern) oder viele
;; Dinge zugleich zum ersten Mal würfeln lässt, nimmt diese Form.

(local bit (require :bit))
(local multiplier 1103515245)
(local increment 12345)
(local modulus 2147483648)
;; So viele verschiedene Werte liefert ein Schritt.
(local narrow 32768)
;; Größter Bereich, den zwei Schritte abdecken.
(local widest (* narrow narrow))

(fn next-seed [seed]
  "Der Stand der Folge nach einem Schritt: (seed * 1103515245 + 12345) modulo 2^31, genau. seed ist eine ganze Zahl
  von 0 bis 2^31 - 1. Für Dinge, deren Stand nicht im Feld seed liegt oder die den Stand selbst auswerten."
  (let [high (math.floor (/ seed 65536))
        low (- seed (* high 65536))]
    ;; seed * Faktor = high * 65536 * Faktor + low * Faktor. Vom ersten Teil zählen modulo 2^31 nur die unteren
    ;; 15 Bit von high * Faktor; so bleibt jeder Zwischenwert unter 2^47.
    (% (+ (* (% (* high multiplier) 32768) 65536) (* low multiplier) increment) modulus)))

(fn roll-wide [holder limit]
  "Ganze Zahl von 0 bis limit - 1 (limit höchstens 1.073.741.824) aus zwei Schritten der Folge in holder.seed."
  (let [first (next-seed holder.seed)
        second (next-seed first)]
    (set holder.seed second)
    (% (+ (* (math.floor (/ first 65536)) narrow) (math.floor (/ second 65536))) limit)))

(fn roll [holder limit]
  "Ganze Zahl von 0 bis limit - 1 aus der festen Folge in holder.seed; schreibt die Folge um einen Schritt fort.
  Über 32.768 reicht ein Schritt nicht; dann würfelt roll-wide mit zweien."
  (if (> limit narrow)
      (roll-wide holder limit)
      (do
        (set holder.seed (next-seed holder.seed))
        (% (math.floor (/ holder.seed 65536)) limit))))

(fn chance [holder]
  "Eine Zahl von 0 bis 0,999 in Tausendsteln aus der festen Folge in holder.seed; ein Schritt."
  (set holder.seed (next-seed holder.seed))
  (/ (% (math.floor (/ holder.seed 65536)) 1000) 1000))

(fn stir [seed]
  "Verrührt die Bits eines Stands von 0 bis 2^31 - 1 (zweimal: obere Bits in die unteren falten, dann ein Schritt der
  Folge; am Ende noch einmal falten). Jeder Stand hat genau ein Ergebnis und umgekehrt."
  (let [first (next-seed (bit.bxor seed (bit.rshift seed 15)))
        second (next-seed (bit.bxor first (bit.rshift first 13)))]
    (bit.bxor second (bit.rshift second 16))))

(fn seed-for [number stream]
  "Der Anfangswert der Folge für das Ding mit dieser laufenden Nummer (1, 2, 3 …): verschiedene Nummern, verschiedene
  Folgen. Mit stream (einer ganzen Zahl ab 1: die wievielte Folge dieses
  Dings) ein verrührter Anfangswert: je Ding und Folge ein anderer, ohne Zusammenhang zwischen Nachbarn."
  (when (or (not= (type number) :number) (not= number (math.floor number)) (< number 0))
    (error (.. "seed-for erwartet eine ganze Zahl ab 0, bekommen: " (tostring number)) 2))
  (if (= stream nil)
      (% (* 7919 number) modulus)
      (do
        (when (or (not= (type stream) :number) (not= stream (math.floor stream)) (< stream 1))
          (error (.. "seed-for erwartet als Folge eine ganze Zahl ab 1, bekommen: " (tostring stream)) 2))
        (stir (% (+ (stir (% number modulus)) stream) modulus)))))

{: roll : chance : roll-wide : next-seed : seed-for : widest : modulus}
