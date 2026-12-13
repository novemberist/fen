;; Signale (signals.fnl, auch Regel :frames) und Countdown-Listen (countdowns.fnl, auch Vorbereiten) ohne Engine:
;; (cd build/scripts && luajit test_signals_alone.lua), auch mit -joff. Die Fälle stehen in test_signals_cases.fnl;
;; dazu, dass Zustellen und Schritte im Leerlauf nichts anlegen. Alle Namen und Zahlen erfunden.
(local {: run-cases} (require :test_signals_cases))
(local signals (require :signals))
(local cd (require :countdowns))
(local {: grown-over} (require :test_heap))

(var checks 0)
(var failures 0)
(fn check [label good]
  (set checks (+ checks 1))
  (when (not good)
    (set failures (+ failures 1))
    (print (.. "FEHLER: " label))))

(run-cases check)

;; Leerlauf: Zustellen (auch verschachtelt) und Schritte mit Ablauf und Neuanlegen legen nichts an.
(local hub (signals.signal-hub))
(local door {})
(var heard 0)
(fn on-door [_ _ value]
  (set heard (+ heard 1))
  (when (= value 1) (signals.emit hub 31 door 2 false)))
(signals.listen hub on-door 31 door)
(signals.listen hub on-door 31 signals.any 2)
(fn emits [count]
  (for [_ 1 count] (signals.emit hub 31 door 1 false)))
(emits 1000)
(let [(grown _) (grown-over emits 20000)]
  (check "20.000 verschachtelte Zustellungen ohne Heap-Zuwachs" (< grown 1)))

(var list nil)
(fn again [key] (cd.countdown list key 0.05 nil (and (= key :b) 1)))
(set list (cd.countdown-list again))
(cd.countdown list :a 0.05)
(cd.countdown list :b 0.05 nil 1)
(fn steps [count]
  (for [_ 1 count] (cd.step-countdowns list (/ 1 60) 0.01)))
(steps 1000)
(let [(grown _) (grown-over steps 20000)]
  (check "20.000 Schritte mit Ablauf und Neuanlegen ohne Heap-Zuwachs" (< grown 1)))

(if (= failures 0)
    (print (.. "signals_alone_check: alle " checks " Prüfungen bestanden"))
    (print (.. "signals_alone_check: " failures " Fehler")))
