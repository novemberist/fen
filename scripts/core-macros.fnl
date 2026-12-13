;; Kleine Makros, die Fennel nicht mitbringt und die in Skripten immer wieder gebraucht werden.
;;
;;   (import-macros {: when-let : if-let} :core-macros)
;;   (when-let [layer (engine.scatter-layer path 60)]        ; nur wenn die Schicht entstand
;;     (engine.set-scatter-band layer 0 10 0))
;;   (if-let [ground (engine.nav-height x y z)]
;;     (+ ground 1)
;;     y)
;;
;; Mehrere Bindungen hintereinander gelten nur, wenn jede einen Wert hat (nicht nil, nicht false); eine spätere darf
;; eine frühere benutzen. Passt gut dazu, dass in der Engine alles, was nicht da ist, nil ist.

(fn nest [bindings on-all on-none]
  "Verschachtelt die Bindungen paarweise: Jede gilt nur, wenn die davor einen Wert hatten."
  (assert-compile (and (sequence? bindings) (> (length bindings) 0) (= 0 (% (length bindings) 2)))
                  "erwartet Bindungen in eckigen Klammern: [name ausdruck ...]" bindings)
  (var form on-all)
  (for [i (- (length bindings) 1) 1 -2]
    (let [name (. bindings i)
          value (. bindings (+ i 1))]
      (set form `(let [,name ,value]
                   (if ,name ,form ,on-none)))))
  form)

(fn when-let [bindings ...]
  "(when-let [name ausdruck ...] rumpf ...): der Rumpf läuft nur, wenn alle Ausdrücke einen Wert liefern."
  (nest bindings `(do ,...) nil))

(fn if-let [bindings then else]
  "(if-let [name ausdruck ...] dann sonst): dann, wenn alle Ausdrücke einen Wert liefern, andernfalls sonst."
  (nest bindings then else))

{: when-let : if-let}
