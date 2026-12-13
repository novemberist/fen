;; Hilfe der Prüfskripte unter LuaJIT allein: Legt ein Stück Skript je Durchlauf etwas an?
;;   (local {: grown-over} (require :test_heap))
;;   (grown-over live 20000)      Zuwachs des Lua-Heaps in KB, während (live 20000) läuft
;;
;; Gemessen wird bei angehaltenem Collector und ausgeschaltetem JIT-Übersetzer (jit.off, jit.flush): Seine Spuren
;; lägen im selben Heap und wüchsen, ohne dass das Skript etwas anlegt. Aufgeräumt wird aus 500 verschachtelten
;; Aufrufen heraus, damit der Stapel der Lua-Aufrufe groß und in Gebrauch ist und nicht als Zuwachs mitzählt.
(local (has-jit jit) (pcall require :jit))

(var held nil)
(var jit-was-on false)
(local depth 500)

(fn settle [level]
  "Räumt aus level verschachtelten Aufrufen heraus zweimal ganz auf und hält den Collector an."
  (if (> level 0)
      ;; Kein Endaufruf: Jede Ebene behält ihren Rahmen auf dem Stapel.
      (let [done (settle (- level 1))]
        done)
      (do
        (collectgarbage :collect)
        (collectgarbage :collect)
        (collectgarbage :stop)
        true)))

(fn hold []
  (set jit-was-on (and has-jit (jit.status)))
  (when jit-was-on
    (jit.off)
    (jit.flush))
  (settle depth)
  (set held (collectgarbage :count)))

(fn grown []
  (let [kilobytes (- (collectgarbage :count) held)]
    (when jit-was-on (jit.on))
    (collectgarbage :restart)
    (set held nil)
    kilobytes))

(fn grown-over [action count]
  "Zuwachs des Heaps in KB, während (action count) läuft; zweiter Wert: was action geliefert hat."
  (hold)
  (let [result (action count)]
    (values (grown) result)))

{: grown-over}
