;; Prüfskript für dice.fnl. Läuft ohne Engine: (cd build/scripts && luajit test_dice.lua). Geprüft werden die Werte
;; gegen eine Rechnung mit genauen ganzen Zahlen (64 Bit über ffi, dazu vorab in Python gerechnete Stände nach bis zu
;; drei Millionen Schritten), die Länge der Folge (kein Kreis unter drei Millionen, auch nicht für die Startwerte, die
;; mit einer gerundeten Formel in kurzen Kreisen endeten), Wiederholbarkeit (auch über einen Spielstand
;; hinweg), Bereich und Verteilung, die Folge aus zwei Schritten, und dass ein Wurf nichts anlegt. Am Ende steht eine
;; Zeile mit dem Ergebnis.
(import-macros {: mutable-struct} :types-macros)
(local {: roll : chance : roll-wide : next-seed : seed-for : widest : modulus} (require :dice))
(local ffi (require :ffi))
(local saves (require :saves))

(var failures 0)
(var checks 0)

(fn check [label condition]
  (set checks (+ checks 1))
  (when (not condition)
    (set failures (+ failures 1))
    (print (.. "FEHLER: " label))))

(fn fails-with [text action]
  "Ob action einen Fehler wirft, dessen Meldung text enthält."
  (let [(ok message) (pcall action)]
    (and (not ok) (not= nil (string.find (tostring message) text 1 true)))))

;; Die Gegenrechnung: derselbe Generator mit ganzen Zahlen von 64 Bit, in die das Produkt (bis 61 Bit) passt.
(local wide (ffi.typeof :uint64_t))
(local wide-multiplier (wide 1103515245))
(fn exact-step [seed]
  (tonumber (% (+ (* (wide seed) wide-multiplier) 12345) 2147483648)))
(fn exact-chance [holder]
  (set holder.seed (exact-step holder.seed))
  (/ (% (math.floor (/ holder.seed 65536)) 1000) 1000))
(fn exact-roll [holder limit]
  (set holder.seed (exact-step holder.seed))
  (% (math.floor (/ holder.seed 65536)) limit))

;; Von Hand: Startwert 1 ergibt 1 * 1103515245 + 12345 = 1103527590 (unter 2^31, bleibt), geteilt durch 65536 und
;; abgerundet 16838. Also Wurf mit 6: 16838 mod 6 = 2; Chance: 838 Tausendstel.
(let [die {:seed 1}]
  (check "erster Wurf von Hand: 2" (= (roll die 6) 2))
  (check "der Stand danach ist 1103527590" (= die.seed 1103527590)))
(check "erste Chance von Hand: 0,838" (= (chance {:seed 1}) 0.838))
(check "Bereich 1 ergibt immer 0" (let [die {:seed 5}] (and (= (roll die 1) 0) (= (roll die 1) 0))))
(check "der Bereich der Stände ist 2^31" (= modulus 2147483648))

;; Genau gerechnet: Stände am Rand (das größte Produkt hat 61 Bit) und 200.000 Schritte aus zwei Startwerten gegen die
;; Rechnung mit 64 Bit. Eine gerundete Formel träfe von 1.000 Schritten einen.
(let [edges [0 1 2 65535 65536 65537 32767 32768 1073741823 1073741824 2147418112 2147483646 2147483647]]
  (var same true)
  (each [_ seed (ipairs edges)]
    (when (not= (next-seed seed) (exact-step seed)) (set same false)))
  (check "next-seed an den Rändern gleich der Rechnung mit 64 Bit" same)
  (check "der größte Stand: 2147483647 ergibt 1043980748" (= (next-seed 2147483647) 1043980748))
  (check "der Stand 0 ergibt den Zuwachs 12345" (= (next-seed 0) 12345)))
(each [_ start (ipairs [1 20261009])]
  (var seed start)
  (var same true)
  (var whole true)
  (for [_ 1 100000]
    (let [wanted (exact-step seed)]
      (set seed (next-seed seed))
      (when (not= seed wanted) (set same false))
      (when (or (not= seed (math.floor seed)) (< seed 0) (>= seed modulus)) (set whole false))))
  (check (.. "100.000 Schritte ab " start " gleich der Rechnung mit 64 Bit") same)
  (check (.. "und jeder Stand ab " start " ist eine ganze Zahl von 0 bis 2^31 - 1") whole))

;; Länge der Folge. Der genaue Generator durchläuft alle 2^31 Stände, bevor er sich wiederholt; jeder Stand hat genau
;; einen Vorgänger, also kann eine Folge nur zu ihrem Startwert zurückkehren. Geprüft je Startwert über drei Millionen
;; Schritte: Der Startwert kommt nicht wieder, und die Stände nach einer und nach drei Millionen Schritten sind die
;; vorab in Python mit ganzen Zahlen gerechneten. 9, 37 und 712710 (seed-for 90) endeten mit der gerundeten Formel in
;; einem Kreis von 220 Ständen. Dazu das Kennzeichen der vollen Länge an den unteren Bits: Die unteren k Bits
;; wiederholen sich nach genau 2^k Schritten, nach 2^(k-1) ist das Bit k-1 gekippt und alles darunter gleich.
(let [known [[0 615502528 368293952] [1 345801665 1843186497] [9 335678409 757424969] [37 1373988837 1252226917]
             [7919 1600598191 2026279983] [712710 1227282630 1410665030] [20261009 731724881 1009034193]
             [2147483647 885203391 1040885055]]]
  (check "seed-for 90 ist 712710" (= (seed-for 90) 712710))
  (each [_ [start million three-million] (ipairs known)]
    (var seed start)
    (var returned false)
    (var at-million nil)
    (var at-half nil)
    (var at-full nil)
    (for [n 1 3000000]
      (set seed (next-seed seed))
      (when (= seed start) (set returned true))
      (when (= n 1000000) (set at-million seed))
      (when (= n 1048576) (set at-half seed))
      (when (= n 2097152) (set at-full seed)))
    (check (.. "ab " start ": kein Kreis in drei Millionen Schritten") (not returned))
    (check (.. "ab " start ": die Stände nach einer und drei Millionen Schritten wie vorab gerechnet")
           (and (= at-million million) (= seed three-million)))
    (check (.. "ab " start ": die unteren 21 Bit wiederholen sich nach 2^21 Schritten, nicht nach 2^20")
           (and (= (% at-full 2097152) (% start 2097152))
                (= (% at-half 2097152) (% (+ start 1048576) 2097152))))))

;; Die ersten 1.000 Werte gleich der Gegenrechnung, Wert und Stand.
(let [new {:seed (seed-for 1)}
      old {:seed 7919}]
  (var same true)
  (for [_ 1 1000]
    (when (or (not= (chance new) (exact-chance old)) (not= new.seed old.seed))
      (set same false)))
  (check "1.000 Werte von chance gleich der Rechnung mit 64 Bit" same))
(each [_ limit (ipairs [2 6 21 100 2000 32768])]
  (let [new {:seed 3}
        old {:seed 3}]
    (var same true)
    (for [_ 1 1000]
      (when (or (not= (roll new limit) (exact-roll old limit)) (not= new.seed old.seed))
        (set same false)))
    (check (.. "1.000 Werte von roll mit " limit " gleich der Rechnung mit 64 Bit") same)))

;; Wiederholbar und je Ding eine eigene Folge.
(mutable-struct DiceTestDie [name seed])
(let [a (DiceTestDie "a" (seed-for 4))
      b {:seed (seed-for 4)}
      other {:seed (seed-for 5)}]
  (var same true)
  (var different 0)
  (for [_ 1 200]
    (let [x (roll a 100)]
      (when (not= x (roll b 100)) (set same false))
      (when (not= x (roll other 100)) (set different (+ different 1)))))
  (check "gleicher Startwert, gleiche Folge; ein Struct mit Feld seed würfelt wie eine Tabelle" same)
  (check "anderer Startwert, andere Folge" (> different 150))
  ;; Wer dazwischen würfelt, verschiebt nur seine eigene Folge.
  (let [alone {:seed 77}
        beside {:seed 77}
        noisy {:seed 78}]
    (var untouched true)
    (for [_ 1 100]
      (roll noisy 6)
      (chance noisy)
      (when (not= (roll alone 50) (roll beside 50)) (set untouched false)))
    (check "die Würfe eines anderen Dings verschieben die eigene Folge nicht" untouched)))

;; Startwerte.
(check "seed-for: Nummer 1 ergibt 7919" (= (seed-for 1) 7919))
(check "seed-for: Nummer 40 ergibt 316760" (= (seed-for 40) 316760))
(check "seed-for bleibt unter 2^31" (let [seed (seed-for 1000000)] (and (>= seed 0) (< seed 2147483648))))
(check "seed-for ohne ganze Zahl ist ein Fehler" (and (fails-with "ganze Zahl" #(seed-for 1.5))
                                                      (fails-with "ganze Zahl" #(seed-for nil))
                                                      (fails-with "ganze Zahl" #(seed-for -1))))

;; Bereich und Verteilung: 12.000 Würfe mit 6. Erwartet sind je 2.000; die Folge ist fest, also sind es die Zahlen
;; auch (nachgezählt mit der Gegenrechnung in diesem Skript; vorab in Python: 2002 1996 2030 1965 2041 1966).
(let [die {:seed (seed-for 1)}
      old {:seed 7919}
      counted [0 0 0 0 0 0]
      expected [0 0 0 0 0 0]]
  (var in-range true)
  (for [_ 1 12000]
    (let [x (roll die 6)
          y (exact-roll old 6)]
      (when (or (< x 0) (> x 5) (not= x (math.floor x))) (set in-range false))
      (tset counted (+ x 1) (+ 1 (. counted (+ x 1))))
      (tset expected (+ y 1) (+ 1 (. expected (+ y 1))))))
  (check "roll bleibt im Bereich und ganz" in-range)
  (var exact true)
  (var even true)
  (for [i 1 6]
    (when (not= (. counted i) (. expected i)) (set exact false))
    (when (> (math.abs (- (. counted i) 2000)) 100) (set even false)))
  (check "12.000 Würfe mit 6: genau die Zahlen der Rechnung mit 64 Bit" exact)
  (check (.. "und jede Augenzahl 2.000 mal, auf 5 % genau (" (table.concat counted " ") ")")
         (and even (= (. counted 1) 2002) (= (. counted 6) 1966))))
;; Anteile 10 : 30 : 60 über 10.000 Würfe, mit roll über 100 und mit chance. Vorab in Python mit ganzen Zahlen
;; gerechnet: 958, 2988, 6054 und 1020, 2946, 6034. (Die gerundete Formel lag auf Dauer bis 1,5 Punkte daneben.)
(let [die {:seed (seed-for 1)}
      by-roll [0 0 0]
      by-chance [0 0 0]]
  (for [_ 1 10000]
    (let [x (roll die 100)
          slot (if (< x 10) 1 (< x 40) 2 3)]
      (tset by-roll slot (+ 1 (. by-roll slot)))))
  (set die.seed (seed-for 1))
  (for [_ 1 10000]
    (let [x (chance die)
          slot (if (< x 0.1) 1 (< x 0.4) 2 3)]
      (tset by-chance slot (+ 1 (. by-chance slot)))))
  (fn close? [counted]
    (and (< (math.abs (- (. counted 1) 1000)) 100) (< (math.abs (- (. counted 2) 3000)) 100)
         (< (math.abs (- (. counted 3) 6000)) 100)))
  (check (.. "10.000 Würfe mit roll: Anteile 10 : 30 : 60 auf einen Punkt genau (" (table.concat by-roll " ") ")")
         (close? by-roll))
  (check "und genau die vorab gerechneten Zahlen 958, 2988, 6054"
         (and (= (. by-roll 1) 958) (= (. by-roll 2) 2988) (= (. by-roll 3) 6054)))
  (check (.. "10.000 Würfe mit chance: Anteile 10 : 30 : 60 auf einen Punkt genau (" (table.concat by-chance " ") ")")
         (close? by-chance))
  (check "und genau die vorab gerechneten Zahlen 1020, 2946, 6034"
         (and (= (. by-chance 1) 1020) (= (. by-chance 2) 2946) (= (. by-chance 3) 6034))))
(let [die {:seed (seed-for 2)}]
  (var sum 0)
  (var in-range true)
  (for [_ 1 10000]
    (let [x (chance die)]
      (when (or (< x 0) (> x 0.999)) (set in-range false))
      (set sum (+ sum x))))
  (check "chance bleibt von 0 bis 0,999" in-range)
  (check "10.000 mal chance: Mittel 0,5 auf 0,01 genau" (< (math.abs (- (/ sum 10000) 0.4995)) 0.01)))

;; Zwei Schritte für große Bereiche.
(let [die {:seed 9001}
      first (exact-step 9001)
      second (exact-step first)
      value (roll-wide die 1000000)]
  (check "roll-wide geht zwei Schritte weiter" (= die.seed second))
  (check "und setzt beide zu 30 Bit zusammen"
         (= value (% (+ (* (math.floor (/ first 65536)) 32768) (math.floor (/ second 65536))) 1000000))))
(check "der größte Bereich ist 2^30" (= widest 1073741824))
(let [a {:seed 12}
      b {:seed 12}]
  (check "roll über 32.768 ist roll-wide" (and (= (roll a 40000) (roll-wide b 40000)) (= a.seed b.seed))))
(let [die {:seed (seed-for 3)}
      tenths [0 0 0 0 0 0 0 0 0 0]]
  (var in-range true)
  (var top 0)
  (for [_ 1 5000]
    (let [x (roll-wide die 1000000)
          slot (+ 1 (math.floor (/ x 100000)))]
      (when (or (< x 0) (> x 999999)) (set in-range false))
      (set top (math.max top x))
      (tset tenths slot (+ 1 (. tenths slot)))))
  (var even true)
  (each [_ n (ipairs tenths)]
    (when (> (math.abs (- n 500)) 75) (set even false)))
  (check "roll-wide bleibt im Bereich" in-range)
  (check "und erreicht, was ein Schritt nicht erreicht (über 32.767)" (> top 990000))
  (check "5.000 Würfe über eine Million: jedes Zehntel 500 mal, auf 15 % genau" even))

;; Der Stand ist eine schlichte Zahl: speichern, zurücklesen, weiterwürfeln wie ohne Speichern.
(let [die {:seed (seed-for 7) :name "Würfel"}
      twin {:seed (seed-for 7)}]
  (for [_ 1 137]
    (roll die 20)
    (roll twin 20))
  (let [(back version) (saves.decode (saves.encode die 4))]
    (check "der Würfel kommt aus dem Spielstand zurück" (and back (= version 4) (= back.seed twin.seed)))
    (var same true)
    (for [_ 1 500]
      (when (not= (roll back 1000) (roll twin 1000)) (set same false)))
    (check "nach dem Zurücklesen läuft die Folge weiter wie ohne Speichern" same)))
(let [die (DiceTestDie "Struct" (seed-for 8))
      twin {:seed (seed-for 8)}]
  (for [_ 1 50]
    (chance die)
    (chance twin))
  (let [back (saves.decode (saves.encode {:die die} 1))]
    (var same true)
    (for [_ 1 200]
      (when (not= (chance back.die) (chance twin)) (set same false)))
    (check "ein Struct mit Folge geht genauso durch den Spielstand" same)))

;; --- Verrührte Anfangswerte: (seed-for nummer folge) ---
;; Schlichte und mit 7919 vervielfachte Nummern beginnen mit Würfen, die geradlinig zusammenhängen: Von Nummer zu
;; Nummer verschiebt sich der erste Wurf immer um denselben Betrag (bis auf einen Übertrag). Verrührt nicht.
(fn first-throws [start]
  "Wie viele verschiedene Abstände die ersten Würfe (0 bis 999) von 2.000 aufeinanderfolgenden Nummern haben."
  (let [gaps {}]
    (var kinds 0)
    (var before nil)
    (for [number 1 2000]
      (let [thrown (roll {:seed (start number)} 1000)]
        (when before
          (let [gap (% (- thrown before) 1000)]
            (when (not (. gaps gap))
              (tset gaps gap true)
              (set kinds (+ kinds 1)))))
        (set before thrown)))
    kinds))
(check "schlichte Nummern: die ersten Würfe hängen geradlinig zusammen" (<= (first-throws (fn [n] n)) 4))
(check "7919 mal Nummer ebenso" (<= (first-throws (fn [n] (seed-for n))) 4))
(check "verrührt: kein fester Abstand mehr" (> (first-throws (fn [n] (seed-for n 1))) 800))
(check "auch nicht von Folge zu Folge desselben Dings" (> (first-throws (fn [n] (seed-for 7 n))) 800))
(let [seen {}]
  (var twice 0)
  (var outside 0)
  (for [number 0 20000]
    (for [stream 1 3]
      (let [seed (seed-for number stream)]
        (when (. seen seed) (set twice (+ twice 1)))
        (tset seen seed true)
        (when (or (< seed 0) (>= seed modulus) (not= seed (math.floor seed))) (set outside (+ outside 1))))))
  (check "60.000 Anfangswerte aus Nummer und Folge: keiner doppelt" (= twice 0))
  (check "alle sind ganze Zahlen von 0 bis 2^31 - 1" (= outside 0)))
;; Vorab mit ganzen Zahlen beliebiger Länge gerechnet (Python).
(check "seed-for 1 1, 1 2, 2 1, 40 3 an gerechneten Werten"
       (and (= (seed-for 1 1) 1261130117) (= (seed-for 1 2) 906034250) (= (seed-for 2 1) 1265496504)
            (= (seed-for 40 3) 866395442)))
(check "ohne Folge bleibt seed-for, was es war" (and (= (seed-for 3) 23757) (= (seed-for 90) 712710)))
(let [fair [0 0 0 0 0 0 0 0 0 0]]
  (for [number 1 10000]
    (let [thrown (roll {:seed (seed-for number 2)} 10)]
      (tset fair (+ thrown 1) (+ 1 (. fair (+ thrown 1))))))
  (var worst 0)
  (each [_ count (ipairs fair)] (set worst (math.max worst (math.abs (- count 1000)))))
  (check (.. "die ersten Würfe von 10.000 Dingen verteilen sich gleichmäßig (größte Abweichung " worst " von 1.000)")
         (< worst 100)))
(check "seed-for weist eine Folge unter 1 zurück" (not (pcall seed-for 3 0)))

;; Ein Wurf legt nichts an: Mit angehaltenem Collector wächst der Heap über 300.000 Würfe nicht. Dieselbe Funktion
;; läuft vorher warm; was LuaJIT danach noch an übersetzten Spuren anlegt, sind wenige KB (ohne JIT: 0). Eine einzige
;; kleine Tabelle je Wurf wären über 3.000 KB.
(let [die {:seed (seed-for 9)}]
  (fn throw [times]
    (var sum 0)
    (for [_ 1 times]
      (set sum (+ sum (roll die 6) (chance die) (roll-wide die 100000) (next-seed die.seed))))
    sum)
  (throw 20000)
  ;; test_heap.fnl: Collector angehalten, JIT-Übersetzer aus (seine Spuren lägen im selben Heap).
  (let [grown ((. (require :test_heap) :grown-over) throw 100000)]
    (check (.. "300.000 Würfe und 100.000 Schritte legen nichts an (Zuwachs " grown " KB)") (< grown 1))))

(if (= failures 0)
    (print (.. "dice_check: alle " checks " Prüfungen bestanden"))
    (do
      (print (.. "dice_check: " failures " von " checks " Prüfungen fehlgeschlagen"))
      (os.exit 1)))
