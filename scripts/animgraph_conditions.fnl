;; Bedingungen der Übergänge eines Animationsgraphen (`when="…"`), ohne Engine: übersetzen und auswerten.
;;
;;   speed > 0.4                    Vergleich eines Parameters mit einer Zahl
;;   speed > run-gate               … mit einem anderen Parameter (ohne Rechnen)
;;   climbing                       Wahrheitswert oder Auslöser beim Namen
;;   stance == crouch and aiming    Wort einer Auswahl, mehrere Teile mit and
;;
;; Vergleiche: > >= < <= == !=. Es gibt kein or, kein not und keine Klammern (kein visuelles Programmieren;
;; Alternativen sind mehrere Übergänge). Übersetzt wird einmal beim Prüfen in eine flache Liste von Teilen
;; {:param :op :value | :other}; evaluate läuft je Schritt ohne Tabellen anzulegen.
(local ops {">" true ">=" true "<" true "<=" true "==" true "!=" true})
(local op-bytes {60 true 62 true 61 true 33 true})

(fn tokens [text]
  "Zerlegt text in Wörter und Vergleichszeichen; liefert die Liste oder nil und den Schlüssel des Fehlers mit Argumenten."
  (let [found []]
    (var pos 1)
    (var problem nil)
    (let [size (length text)]
      (while (and (<= pos size) (not problem))
        (let [b (text:byte pos)]
          (if (or (= b 32) (= b 9)) (set pos (+ pos 1))
              (. op-bytes b)
              (let [two (text:sub pos (+ pos 1))
                    one (text:sub pos pos)]
                (if (. ops two) (do (table.insert found {:op two}) (set pos (+ pos 2)))
                    (. ops one) (do (table.insert found {:op one}) (set pos (+ pos 1)))
                    (set problem [:cond_operator {:op (if (= one "=") "=" two)}])))
              (do
                (var stop pos)
                (while (let [c (text:byte stop)] (and c (not= c 32) (not= c 9) (not (. op-bytes c))))
                  (set stop (+ stop 1)))
                (table.insert found {:word (text:sub pos (- stop 1))})
                (set pos stop))))))
    (if problem (values nil (. problem 1) (. problem 2)) found)))

(fn operand [word]
  (let [number (tonumber word)]
    (if (and number (word:find "^[-+]?[%d.]")) {:value number}
        (= word "true") {:value true}
        (= word "false") {:value false}
        {:name word})))

(fn parse [text]
  "Übersetzt eine Bedingung in Teile {:param :op :right}; :right ist {:value} oder {:name}. Ohne Vergleich ist :op nil
  (Name allein). Liefert die Liste oder nil, Schlüssel des Fehlers (animgraph.<key>) und Argumente. Ob die Namen
  Parameter sind, prüft check."
  (let [(list key args) (tokens (or text ""))]
    (if (not list) (values nil key args)
        (= (length list) 0) (values nil :cond_empty {})
        (do
          (var at 1)
          (var problem nil)
          (let [clauses []]
            (while (and (<= at (length list)) (not problem))
              (let [first (. list at)
                    second (. list (+ at 1))]
                (if (not first.word) (set problem [:cond_left {:op first.op}])
                    (= first.word "and") (set problem [:cond_and {}])
                    (and second second.op)
                    (let [third (. list (+ at 2))]
                      (if (or (not third) (not third.word) (= third.word "and"))
                          (set problem [:cond_right {:op second.op}])
                          (do (table.insert clauses {:param first.word :op second.op :right (operand third.word)})
                              (set at (+ at 3)))))
                    (do (table.insert clauses {:param first.word})
                        (set at (+ at 1))))
                (when (not problem)
                  (let [next (. list at)]
                    (if (not next) nil
                        (= next.word "and")
                        (if (. list (+ at 1)) (set at (+ at 1)) (set problem [:cond_and {}]))
                        (set problem [:cond_and_missing {:word (or next.word next.op)}]))))))
            (if problem (values nil (. problem 1) (. problem 2)) clauses))))))

(fn check-clauses [clauses parameters]
  "Prüft die Teile gegen die Parameter {name {:type :words}}: liefert nil oder Schlüssel und Argumente des ersten
  Fehlers. Zahlen vergleichen mit allem, Wahrheitswerte und Auswahlen nur mit == und !=, Auslöser nur beim Namen."
  (var problem nil)
  (each [_ clause (ipairs clauses) &until problem]
    (let [p (. parameters clause.param)
          right clause.right
          other (and right right.name (. parameters right.name))]
      (if (not p) (set problem [:cond_unknown {:name clause.param}])
          (not clause.op)
          (when (and (not= p.type "boolean") (not= p.type "trigger"))
            (set problem [:cond_bare {:name clause.param :type p.type}]))
          (= p.type "trigger") (set problem [:cond_trigger {:name clause.param}])
          (= p.type "number")
          (if right.name
              (if (not other) (set problem [:cond_unknown {:name right.name}])
                  (not= other.type "number") (set problem [:cond_mixed {:left clause.param :right right.name}]))
              (when (not= (type right.value) :number) (set problem [:cond_number {:name clause.param}])))
          (and (not= clause.op "==") (not= clause.op "!="))
          (set problem [:cond_equal_only {:name clause.param :type p.type}])
          (= p.type "boolean")
          (if right.name
              (if (not other) (set problem [:cond_unknown {:name right.name}])
                  (not= other.type "boolean") (set problem [:cond_mixed {:left clause.param :right right.name}]))
              (when (not= (type right.value) :boolean) (set problem [:cond_boolean {:name clause.param}])))
          (= p.type "choice")
          (let [word (or right.name (and (= (type right.value) :number) (tostring right.value)))]
            (if (and other (= other.type "choice")) (set clause.right {:name right.name})
                (not (accumulate [found false _ w (ipairs (or p.words [])) &until found] (= w word)))
                (set problem [:cond_choice {:name clause.param :word (tostring (or word right.value))}])
                (set clause.right {:value word}))))))
  (when problem (values (. problem 1) (. problem 2))))

(fn compare [left op right]
  (if (= op "==") (= left right)
      (= op "!=") (not= left right)
      (or (not= (type left) :number) (not= (type right) :number)) false
      (= op ">") (> left right)
      (= op ">=") (>= left right)
      (= op "<") (< left right)
      (<= left right)))

(fn evaluate [clauses current]
  "Ob alle Teile gelten; values ist {Parametername Wert} (Auslöser: true, solange gesetzt)."
  (var good true)
  ;; Ohne let im Ausdruck: Fennel machte daraus eine Funktion je Aufruf, und jeder Schritt legte sie neu an.
  (each [_ clause (ipairs clauses) &until (not good)]
    (let [left (. current clause.param)
          right clause.right
          other (when right (if right.name (. current right.name) right.value))]
      (set good (if (not clause.op) (= left true) (compare left clause.op other)))))
  good)

(fn triggers [clauses parameters]
  "Die Auslöser, die eine Bedingung beim Namen nennt (ein Übergang, der gilt, verbraucht sie)."
  (icollect [_ clause (ipairs clauses)]
    (let [p (. parameters clause.param)]
      (when (and p (= p.type "trigger")) clause.param))))

{: parse : check-clauses : evaluate : triggers}
