;; Fokusangaben beim Datenbau; Kürzel benutzen die vorhandene Umbelegemaschine von actions.
(local engine (require :engine))
(local actions (require :actions))
(local {: sorted-keys} (require :keys))
(local known {:focusable true :focus-scope true :takes-arrows true :key-events true :function-keys true :takes-tab true
              :focus-left true :focus-right true :focus-up true :focus-down true :shortcuts true})
(local neighbor-props [:focus-left :focus-right :focus-up :focus-down])
(local directions [:left :right :up :down])

(fn validate [props]
  (each [_ key (ipairs [:focusable :focus-scope :takes-arrows :key-events :function-keys :takes-tab])]
    (when (not= (. props key) nil)
      (assert (= (type (. props key)) :boolean) "ui: Fokuseigenschaft braucht Wahrheitswert")))
  (each [_ key (ipairs neighbor-props)]
    (when (not= (. props key) nil)
      (assert (= (type (. props key)) :string) "ui: Fokusnachbar braucht eine id")))
  (when props.shortcuts
    (assert (= (type props.shortcuts) :table) "ui: shortcuts braucht Aktion → Rückrufname")
    (each [action callback (pairs props.shortcuts)]
      (assert (and (= (type action) :string) (= (type callback) :string))
              "ui: Kürzelaktion und Rückruf müssen Namen sein"))))

(fn apply [id props routes deferred]
  (when (or (not= props.focusable nil) (not= props.focus-scope nil) (not= props.takes-arrows nil)
          (not= props.key-events nil) (not= props.function-keys nil) (not= props.takes-tab nil))
    (engine.set-element-focus id {:focusable (= props.focusable true) :focus-scope (= props.focus-scope true)
                                  :takes-arrows (= props.takes-arrows true)
                                  :key-events (= props.key-events true)
                                  :function-keys (= props.function-keys true)
                                  :takes-tab (= props.takes-tab true)}))
  (each [i key (ipairs neighbor-props)]
    (when (. props key) (table.insert deferred [id (. directions i) (. props key)])))
  (when props.shortcuts
    (let [entries []]
      (each [_ action (ipairs (sorted-keys props.shortcuts))]
        (assert (not (actions.axis? action)) "ui: Kürzel braucht eine Tastenaktion")
        (table.insert entries [action (. props.shortcuts action)]))
      (tset routes.shortcuts id entries))))

(fn finish [deferred ids]
  (each [_ entry (ipairs deferred)]
    (let [neighbor (assert (. ids (. entry 3)) "ui: unbekannte id eines Fokusnachbarn")]
      (engine.set-element-focus-neighbor (. entry 1) (. entry 2) neighbor))))

;; Nur der innerste passende Bereich gewinnt. Sortierung beim Bau, keine Tabellen/Closures je Schritt.
;; Vor dem Lesen von Spielaktionen aufrufen, damit die Verbrauchsmaske schon vollständig ist.
;;
;; Ein Kürzel je Schritt über alle Wurzeln: Löst eine Wurzel ein Kürzel aus, ist der Schritt für alle verbraucht.
;; Sonst löste dasselbe Kürzel in Leiste und Panel doppelt aus, wenn ein Rückruf den Fokus im selben Schritt
;; zurückgibt. Den Stand hält engine.state (F5); ui.step läuft die Wurzelliste von hinten nach vorn,
;; der zuletzt geöffnete, innerste Bereich kommt also zuerst an die Reihe.
(fn shortcut-state []
  (when (not engine.state.ui-shortcuts)
    (set engine.state.ui-shortcuts {:step -1}))
  engine.state.ui-shortcuts)

(fn shortcuts [root routes]
  (let [step (engine.raw.engine_step_number)
        state (shortcut-state)]
    (when (and (not= routes.shortcut-step step) (not= state.step step))
      (set routes.shortcut-step step)
      (var scope (engine.ui-focus-scope))
      (var belongs false)
      (var ancestor scope)
      (for [_ 1 (engine.element-count) &until (or belongs (not ancestor))]
        (if (= ancestor root) (set belongs true) (set ancestor (engine.element-parent ancestor))))
      (when belongs
        (var taken false)
        (while (and scope (not taken))
          (let [entries (and routes.shortcuts (. routes.shortcuts scope))]
            (when entries
              (for [i 1 (length entries) &until taken]
                ;; :text: Der eigene Tastaturverbrauch schluckt das Bereichskürzel nicht, ein getipptes Zeichen in
                ;; einem Feld aber schon (Einzeltasten wie Entf).
                (when (actions.pressed? (. entries i 1) :text)
                  (engine.ui-shortcut scope i (actions.modifiers))
                  (set state.step step)
                  (set taken true)))))
          (set scope (engine.ui-focus-scope scope)))))))

{: known : validate : apply : finish : shortcuts}
