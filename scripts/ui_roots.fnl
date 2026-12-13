;; Wurzelliste der ui-Oberflächen und ihre Schrittfunktion. ui.step bedient je Wurzel die angemeldeten Wächter und
;; leitet die Ereignisse des Schritts über ui an die Rückrufe weiter; so gibt es für Spiele und Anwendungen genau einen
;; Aufruf je Schritt. Die Liste liegt in engine.state (F5); dieses Modul hält nichts Lebendes selbst.
;;
;; Angemeldet wird über scripts/ui_widgets.fnl (add-root, ensure-root, set-watch); ui bindet dieses Modul ein und ruft
;; run in step. Damit hängt ui nicht von der Widgetschicht ab und die Widgetschicht nicht von ihr.
;;
;; Eine Wurzel mit `:fill true` füllt die Zeichenfläche ihrer Ebene und ihres Fensters. Ändern sich
;; Fenstergröße oder Seitenverhältnis, setzt run ihr Rechteck neu, und das native Layout ordnet den Baum (Anker,
;; Zeilen, Balken) von selbst neu an. Je Schritt kostet das eine Abfrage und einen Vergleich je solcher Wurzel.
(local ENGINE-STATE-KEY :ui-widgets)
(local SWEEP-INTERVAL 120)
(local engine (require :engine))

;; Wächter je Wurzelart (etwa :popup): Name → Funktion (Eintrag, callbacks). Keine Closures je Schritt.
(local watch {})
;; Nachläufer je Wurzelart: laufen nach der Weiterleitung derselben Wurzel. ui_text.step setzt Getipptes erst dort
;; ein; wer den Feldtext im selben Schritt sehen will (Platzhalter des Suchmenüs), gehört hierher.
(local watch-after {})

(fn store []
  "Gemeinsamer Zustand von Wurzelliste und Widgets (engine.state, übersteht F5)."
  (when (not (. engine.state ENGINE-STATE-KEY))
    (tset engine.state ENGINE-STATE-KEY {:roots [] :instances {} :counter 0 :step -1}))
  (. engine.state ENGINE-STATE-KEY))

(fn set-watch [name handler]
  "Meldet einen Wächter für Einträge dieser Art an (etwa :popup)."
  (tset watch name handler))

(fn set-watch-after [name handler]
  "Meldet einen Nachläufer für Einträge dieser Art an: Er läuft nach der Weiterleitung derselben Wurzel, also nach
  ui_text.step und den Rückrufen (etwa um den Feldtext im selben Schritt zu sehen). Höchstens einer je Art."
  (tset watch-after name handler))

(fn fill-surface [entry]
  "Setzt das Rechteck einer Wurzel mit :fill auf die Fläche der Oberfläche, wenn diese sich seit dem letzten Mal
  geändert hat. Liefert nichts; legt nichts an."
  (let [(width height) (engine.ui-root-surface entry.root)]
    (when (and width (or (not= entry.filled-width width) (not= entry.filled-height height)))
      (set entry.filled-width width)
      (set entry.filled-height height)
      (engine.set-element-rect entry.root 0 0 width height))))

(fn root-of [name]
  "Eintrag der Wurzelliste oder nil."
  (let [roots (. (store) :roots)]
    (var found nil)
    (for [i 1 (length roots) &until found]
      (when (= (. roots i :name) name) (set found (. roots i))))
    found))

(fn entry-of-root [root]
  "Eintrag der Wurzelliste zu einer Wurzelkennung oder nil."
  (let [roots (. (store) :roots)]
    (var found nil)
    (for [i 1 (length roots) &until found]
      (when (= (. roots i :root) root) (set found (. roots i))))
    found))

(fn watch-at? [entry watch-name]
  "Ob der Wächter watch-name schon an der Wurzel steht (:watch und :watches)."
  (var found (= entry.watch watch-name))
  (when (not found)
    (each [_ other (ipairs (or entry.watches [])) &until found]
      (when (= other watch-name) (set found true))))
  found)

(fn add-watch [name watch-name]
  "Ergänzt einen weiteren Wächter an einer Wurzel der Liste (etwa :menu-bar neben :basic). Liefert den Eintrag oder
  nil; derselbe Wächter steht höchstens einmal daran (:watch zählt mit)."
  (let [entry (root-of name)]
    (when entry
      (when (not (watch-at? entry watch-name))
        ;; Eigene Liste, damit die Liste des Aufrufers von add-root unverändert bleibt.
        (let [watches []]
          (each [_ other (ipairs (or entry.watches []))] (table.insert watches other))
          (table.insert watches watch-name)
          (set entry.watches watches))))
    entry))

(fn add-root [name root routes options]
  "Nimmt eine Wurzel in die Wurzelliste. options: :watch (Name eines Wächters) und :watches (Liste mehrerer Wächter;
  beide Formen dürfen nebeneinander stehen), :fill (true: die Wurzel füllt die Fläche der Oberfläche und folgt ihr bei
  jeder Größenänderung). ui.step leitet je Wurzel einmal je Schritt weiter; eine tote Wurzel fällt aus der Liste.
  Dieselbe Wurzel unter demselben Namen ist keine Doppelanmeldung: Nach F5 meldet das neu geladene Skript sie mit
  neuen Routen wieder an; dann ersetzen die Routen die alten und fehlende Wächter kommen dazu. Eine andere Wurzel unter
  demselben Namen bleibt ein Fehler."
  (let [state (store)
        roots state.roots
        existing (root-of name)
        watches (and options options.watches)]
    (assert (engine.element? root) "ui: Wurzel fehlt")
    (when watches
      (assert (= (type watches) :table) "ui: watches als Liste")
      (each [_ watch-name (ipairs watches)]
        (assert (= (type watch-name) :string) "ui: Wächtername als Text")))
    (if existing
        (do
          (assert (= existing.root root) (.. "ui: Wurzel doppelt: " (tostring name)))
          (set existing.routes routes)
          (when (and options options.watch) (set existing.watch options.watch))
          (when (and options (= options.fill true)) (set existing.fill true) (fill-surface existing))
          (each [_ watch-name (ipairs (or watches []))] (add-watch name watch-name))
          root)
        (do
          (let [entry {:name name :root root :routes routes :watch (and options options.watch)
                       :watches (and options options.watches) :fill (and options (= options.fill true))}]
            (table.insert roots entry)
            (when entry.fill (fill-surface entry)))
          root))))

(fn ensure-root [name root routes options]
  "Nimmt die Wurzel auf, falls sie noch nicht in der Liste steht; sonst ergänzt sie die genannten Wächter. So können
  mehrere Widgetarten (Grundelemente, Menüs, Popups) dieselbe Wurzel bedienen."
  (if (root-of name)
      (let [opts (or options {})]
        (when opts.watch (add-watch name opts.watch))
        (each [_ watch-name (ipairs (or opts.watches []))] (add-watch name watch-name))
        (root-of name))
      (add-root name root routes options)))

(fn remove-root [name]
  "Nimmt eine Wurzel aus der Liste (die Elemente bleiben, bis der Aufrufer sie entfernt). Liefert den Eintrag oder nil."
  (let [roots (. (store) :roots)
        removed (root-of name)]
    (when removed
      (for [i (length roots) 1 -1]
        (when (= (. roots i :name) name) (table.remove roots i))))
    removed))

(fn sweep-routes [routes]
  "Nimmt Routen, Textfelder und Kürzel entfernter Elemente aus der Routentabelle einer Wurzel (Schlüssel sind
  Elementkennungen; ein Neubau legt neue an, die alten blieben sonst stehen). Nur Löschen beim Durchlauf."
  (when routes
    (each [key _ (pairs routes)]
      (when (and (= (type key) :number) (not (engine.element? key))) (tset routes key nil)))
    (each [_ name (ipairs [:edits :shortcuts])]
      (let [inner (. routes name)]
        (when (= (type inner) :table)
          (each [key _ (pairs inner)]
            (when (and (= (type key) :number) (not (engine.element? key))) (tset inner key nil))))))))

(fn sweep [state]
  "Alle SWEEP-INTERVAL Schritte: Instanzen entfernter Widgets und tote Routen der Wurzeln austragen."
  (each [prefix instance (pairs state.instances)]
    (when (not (engine.element? instance.root)) (tset state.instances prefix nil)))
  (each [_ entry (ipairs state.roots)]
    (sweep-routes entry.routes)))

(fn after-root [entry callbacks]
  "Nachläufer der Wächter einer Wurzel; läuft nach der Weiterleitung (dispatch), also nach ui_text.step."
  (when entry.watch
    (let [handler (. watch-after entry.watch)]
      (when handler (handler entry callbacks))))
  (when entry.watches
    (each [_ watch-name (ipairs entry.watches)]
      (let [handler (. watch-after watch-name)]
        (when handler (handler entry callbacks))))))

(fn run [callbacks dispatch]
  "Bedient die Wurzelliste einmal je Schritt: je Wurzel erst die Wächter, dann dispatch. Tote Wurzeln fallen aus der
  Liste; ein zweiter Aufruf im selben Schritt tut nichts. dispatch kommt von ui (kein Abhängigkeitskreis)."
  (let [state (store)
        step-number (engine.raw.engine_step_number)]
    (when (not= state.step step-number)
      (set state.step step-number)
      (when (= 0 (% step-number SWEEP-INTERVAL)) (sweep state))
      (let [roots state.roots]
        ;; Rückwärts, weil ein Wächter (Popup) seinen Eintrag entfernen darf.
        (for [i (length roots) 1 -1]
          (let [entry (. roots i)]
            ;; Ein Wächter darf mehrere Einträge entfernen (etwa ein Popup samt Untermenüs); dann ist i schon leer.
            ;; Entfernt er Einträge vor i, rückt ein schon bedienter auf diesen Platz nach: die Schrittnummer am
            ;; Eintrag verhindert, dass er ein zweites Mal weitergeleitet wird.
            (if (= entry nil) nil
                (= entry.dispatched step-number) nil
                (not (engine.element? entry.root))
                (table.remove roots i)
                (do
                  (set entry.dispatched step-number)
                  (when entry.fill (fill-surface entry))
                  (when entry.watch
                    (let [handler (. watch entry.watch)]
                      (when handler (handler entry callbacks))))
                  (when entry.watches
                    (each [_ watch-name (ipairs entry.watches)]
                      (let [handler (. watch watch-name)]
                        (when handler (handler entry callbacks)))))
                  (when (engine.element? entry.root)
                    (dispatch entry.root entry.routes callbacks)
                    ;; Nachläufer erst nach dispatch: Dort setzt ui_text.step Getipptes ein.
                    (after-root entry callbacks))))))))))

{:store store :set-watch set-watch :set-watch-after set-watch-after :add-root add-root :add-watch add-watch :ensure-root ensure-root
 :remove-root remove-root :root-of root-of :entry-of-root entry-of-root :run run}
