;; Punkt am Reiter „Konsole“, solange neue Fehler (oder Warnungen) da sind, die niemand gesehen hat. Gesehen heißt: Der
;; untere Bereich ist offen und zeigt den Reiter Konsole. Ein Punkt in der Fehlerfarbe bei ungesehenen Fehlern, sonst
;; in der Warnfarbe bei ungesehenen Warnungen (wie Godot am Reiter „Ausgabe“); Meldungen setzen keinen Punkt (jedes
;; Öffnen einer Datei schreibt eine, der Punkt stünde immer).
;;
;;   (local marks (require :editor_console_marks))
;;   (marks.note f kind)        ; je Zeile der Konsole (editor_app_state.log), kind aus console-log.kind-of
;;   (marks.step f)             ; je Schritt: gezeigte Konsole löscht die Marke; true, wenn die Reiter neu zu legen sind
;;   (marks.badge f)            ; :error, :warning oder nil
;;   (marks.place f tabs x y w h) ; Punkt in den Reiter legen (aus place-bottom-tabs)
;;
;; Zustand in f.console-marks (engine.state, übersteht F5). Ohne Fehler und Warnungen entsteht kein Element.
(local engine (require :engine))
(local theme (require :ui_theme))
(local metrics (require :ui_metrics))

(local DOT 6)

(fn marks [f]
  (when (not f.console-marks)
    (set f.console-marks {:error 0 :warning 0 :dirty false :shown nil}))
  f.console-marks)

(fn console-visible? [f]
  "Ob die Konsole gerade zu sehen ist: unterer Bereich offen (auch nicht im ablenkungsfreien Modus fort) und der
  Reiter Konsole vorn."
  (and (not= false (. f.settings.panes :bottom)) (= f.settings.bottom-tab :console)))

(fn badge [f]
  (let [m (marks f)]
    (if (> m.error 0) :error
        (> m.warning 0) :warning
        nil)))

(fn hidden? [f kind]
  "Ob die Konsole die Art ausblendet (Umschalter aus): Solche Zeilen setzen keinen Punkt, sonst stünde er ohne
  sichtbaren Fehler."
  (var found false)
  (each [_ name (ipairs (or f.settings.console-hidden [])) &until found]
    (when (= name kind) (set found true)))
  found)

(fn note [f kind]
  "Zählt eine neue Zeile der Art kind, wenn die Konsole verdeckt ist und die Art nicht ausblendet."
  (when (and (or (= kind :error) (= kind :warning)) (not (console-visible? f)) (not (hidden? f kind)))
    (let [m (marks f)
          before (badge f)]
      (tset m kind (+ (. m kind) 1))
      (when (not= before (badge f)) (set m.dirty true)))))

(fn step [f]
  "Gezeigte Konsole: Marke löschen. Liefert true, wenn sich die Marke geändert hat (Reiter neu legen)."
  (let [m (marks f)]
    (when (and (console-visible? f) (or (> m.error 0) (> m.warning 0)))
      (set m.error 0)
      (set m.warning 0)
      (set m.dirty true))
    (let [dirty m.dirty]
      (set m.dirty false)
      dirty)))

(fn place [f tabs x y w h]
  "Legt den Punkt rechts neben die Beschriftung des Reiters Konsole (Rechteck x y w h des Reiters); ohne Marke
  verborgen. Der Reiter behält seine Breite (die Kopfzeile des Projektbrowsers rechnet mit ihr): Die Beschriftung
  rückt um die halbe Breite von Punkt und Abstand nach links, der Punkt steht im rechten Innenabstand."
  (let [kind (badge f)
        record tabs.console
        space (metrics.get :gap)
        extra (if kind (+ DOT space) 0)]
    (when (and kind (not (and tabs.dot (engine.element? tabs.dot))))
      (let [id (engine.element :box (engine.element-parent record.root))]
        (engine.set-element-pointer id {:ignore true})
        (set tabs.dot-kind nil)
        (set tabs.dot id)))
    ;; Die Beschriftung rückt über den Innenabstand des Reiters (Rolle :tab) nach links; ohne Punkt gilt wieder der
    ;; Innenabstand der Rolle. Erst nach dem ersten Punkt angefasst, sonst bleibt jedes Bild wie zuvor.
    (when (and tabs.dot (engine.element? record.root))
      (let [[l top r bottom] (or (theme.value-of :tab 0 5) [(metrics.get :padding) 0 (metrics.get :padding) 0])
            half (/ extra 2)]
        (engine.set-element-padding record.root (- l half) top (+ r half) bottom)))
    (when (and tabs.dot (engine.element? tabs.dot))
      (if kind
          (let [[_ _ r] (or (theme.value-of :tab 0 5) [(metrics.get :padding) 0 (metrics.get :padding) 0])
                dx (+ x (- w r) (- (/ extra 2)) space)]
            (when (not= kind tabs.dot-kind)
              (set tabs.dot-kind kind)
              (engine.set-element-style tabs.dot (theme.role-of (if (= kind :error) :badge-error :badge-warning))))
            (engine.set-element-rect tabs.dot dx (+ y (math.floor (/ (- h DOT) 2))) DOT DOT)
            (engine.set-element-hidden tabs.dot false))
          (engine.set-element-hidden tabs.dot true)))
    (tset (marks f) :shown kind)
    kind))

{: note : step : badge : place : console-visible? :marks marks}
