;; Skripteditor, Marken im senkrechten Rollbalken: Suchtreffer und Fehlerzeilen als schmale Striche auf der Bahn,
;; wie VS Code sie in seinem Lineal am Rand zeigt (Godot zeigt Suchtreffer ebenso im Balken). Ein Strich steht an der
;; Stelle, die die Zeile im ganzen Text hat; mehrere Zeilen auf demselben Bildpunkt teilen sich einen Strich. Die Striche
;; liegen über Bahn und Griff und nehmen keine Treffer (Ziehen und Klick in die Bahn bleiben unberührt). Ohne sichtbaren
;; Balken (der Text passt in die Fläche) gibt es keine Marken. Ausgelagert neben ui_widgets_code_view; bindet
;; ui_widgets_code nicht ein.
;;
;;   (local marks (require :ui_widgets_code_marks))
;;   (marks.update editor)      ; je Schritt, rechnet nur bei Änderung
;;   (marks.rows editor)        ; für Drehbücher: {:match [y …] :error [y …]} der sichtbaren Striche
(local engine (require :engine))
(local ui (require :ui))
(local model (require :ui_widgets_code_model))

;; Höhe der Striche in dp: Treffer 2, Fehler 3 (VS Code: Treffer und Fehler je eine Spur; hier liegt der Fehler über
;; dem Treffer, weil die Bahn nur 10 dp breit ist).
(local MATCH-HEIGHT 2)
(local ERROR-HEIGHT 3)

(fn error-line [editor]
  "Zeile, in der ein Text beginnt, der bis zum Dateiende offen bleibt (model.open-text-line), sonst nil."
  (model.open-text-line (and editor.tokens editor.tokens.lines)))

(fn pixel-rows [editor ranges height total]
  "Bildpunktzeilen (relativ zur Bahn, ganze dp) der Treffer: je Bereich die Zeile seines Anfangs, auf die Bahn
  abgebildet; Treffer auf demselben Bildpunkt fallen zusammen (höchstens so viele Striche wie die Bahn hoch ist).
  Sortiert."
  (let [seen {}
        rows []]
    (each [_ range (ipairs ranges)]
      (let [line (model.line-of editor.starts (. range 1))
            y (math.floor (* height (/ (- line 1) total)))]
        (when (not (. seen y))
          (tset seen y true)
          (table.insert rows y))))
    (table.sort rows)
    rows))

(fn remove-all [editor]
  "Entfernt alle Strich-Elemente des Editors und vergisst den Stand (ein neuer Balken braucht einen neuen Vorrat)."
  (let [state editor.scroll-marks]
    (when state
      (each [_ element (ipairs state.elements)]
        (when (engine.element? element) (engine.remove-element element)))
      (set editor.scroll-marks nil))))

(fn state-of [editor]
  "Stand der Striche; ein neuer Balken (rebuild legt ihn neu an) zieht einen neuen Vorrat nach sich, sonst läge er
  über den Strichen."
  (let [state editor.scroll-marks]
    (when (and state (not= state.bar editor.vbar))
      (remove-all editor)))
  (when (not editor.scroll-marks)
    (set editor.scroll-marks {:bar editor.vbar :elements [] :rows {:match [] :error []}}))
  editor.scroll-marks)

(fn ensure-pool [editor state count]
  "Mindestens count Strich-Elemente unter der Wurzel des Editors, nach den Leisten angelegt (sie liegen darüber)."
  (while (< (length state.elements) count)
    (let [ids {}
          id (.. "code-mark-" (length state.elements))]
      (ui.build-under [:box {:id id :rect [0 0 1 1] :style :scroll-mark-match :pointer {:ignore true}}]
                      {:parent editor.root :ids ids})
      (table.insert state.elements (. ids id))))
  state)

(fn update [editor]
  "Führt die Striche nach. Je Schritt nur Vergleiche von Feldern (Balken, Text, Treffer, Rechteck der Bahn); gerechnet
  und gesetzt wird nur bei Änderung, die Fehlerzeile nur bei geändertem Text."
  (let [bar editor.vbar
        visible (and bar bar.visible bar.track-rect editor.root (engine.element? editor.root) true)]
    (when (or visible editor.scroll-marks)
      (let [state (state-of editor)
            rect (or (and visible bar.track-rect) [0 0 1 1])
            [x y w h] rect
            total (math.max 1 (length (or editor.lines [])))]
        (when (not (and (= state.visible (= visible true)) (= state.text editor.text) (= state.matches editor.matches)
                        (= state.total total) (= state.x x) (= state.y y) (= state.w w) (= state.h h)))
          (when (not= state.text editor.text)
            (set state.bad (error-line editor)))
          (set state.visible (= visible true))
          (set state.text editor.text)
          (set state.matches editor.matches)
          (set state.total total)
          (set state.x x) (set state.y y) (set state.w w) (set state.h h)
          (let [match-rows (if (and visible editor.matches (> (length editor.matches) 0))
                               (pixel-rows editor editor.matches h total)
                               [])
                error-rows (if (and visible state.bad) [(math.floor (* h (/ (- state.bad 1) total)))] [])
                needed (+ (length match-rows) (length error-rows))
                match-role (engine.style-role "scroll-mark-match")
                error-role (engine.style-role "scroll-mark-error")
                place (fn [index row role tall]
                        (let [element (. state.elements index)
                              top (math.min (+ y row) (- (+ y h) tall))]
                          (engine.set-element-style element role)
                          (engine.set-element-rect element (+ x 1) top (math.max 1 (- w 2)) tall)
                          (engine.set-element-hidden element false)))]
            (ensure-pool editor state needed)
            (each [index row (ipairs match-rows)]
              (place index row match-role MATCH-HEIGHT))
            (each [index row (ipairs error-rows)]
              (place (+ (length match-rows) index) row error-role ERROR-HEIGHT))
            (for [index (+ needed 1) (length state.elements)]
              (engine.set-element-hidden (. state.elements index) true))
            (set state.rows {:match match-rows :error error-rows}))))))
  editor)

(fn rows [editor]
  "Bildpunktzeilen (relativ zur Bahn) der gezeigten Striche je Art, für Drehbücher."
  (let [state editor.scroll-marks]
    (if state state.rows {:match [] :error []})))

{: update : rows : remove-all : error-line}
