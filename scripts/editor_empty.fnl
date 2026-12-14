;; Leere Zustände der Bereiche: Der Platzhalter eines Bereichs („Keine
;; Auswahl.“, „Keine Szene geöffnet.“, „Kein Projekt geöffnet.“) steht gedämpft in der Mitte der Fläche statt als
;; Zeile oben links, darunter auf Wunsch ein Hinweis mit dem Weg weiter (Kürzel), wie die leeren Bereiche von Godot
;; und VS Code. Ein leerer Platzhalter (Text "") füllt weiter die ganze Fläche: Er hält Fokus und Treffer des Bereichs.
;;
;;   (local empty (require :editor_empty))
;;   (empty.show f :inspector "Keine Auswahl.")   ; Text setzen, zeigen, mittig legen
;;   (empty.set-hint f :view "Strg+O öffnet")   ; zweite, gedämpfte Zeile darunter (nil nimmt sie weg)
;;   (empty.place f :view)                      ; nach jeder neuen Aufteilung
;;
;; Wer den Text eines Platzhalters ändert, geht über show (sonst bleibt er an der alten Breite). Der Hinweis ist ein
;; Kind des Platzhalters: Verbirgt ein Modul den Platzhalter, verschwindet der Hinweis mit.
(local engine (require :engine))
(local ui (require :ui))
(local metrics (require :ui_metrics))
(local frame (require :editor_frame))
(local areas (require :editor_areas))
(local basic (require :ui_widgets_basic))
(local {: t} (require :lang))

(fn body-rect [f name]
  "Fläche unter dem Kopf eines Bereichs (im Ansichtsbereich unter der Reiterleiste der Dokumente)."
  (let [(x y w h) (areas.pane-rect f name)
        inset frame.PANE-INSET
        offset (if (= name :view) (or f.doc-band 0) frame.PANE-HEAD)]
    (values (+ x inset) (+ y offset) (math.max 1 (- w (* 2 inset)))
            (math.max 1 (- h offset frame.PANE-PADDING)))))

(fn text-width [f text]
  (var widest 0)
  (each [line (string.gmatch (.. (or text "") "\n") "([^\n]*)\n")]
    (set widest (math.max widest (engine.text-width line (metrics.get :font-body) (or (. f.fonts :body) 0)))))
  widest)

(fn centered [f text bx bw]
  "x, Breite und Zeilenzahl eines mittig gesetzten Texts in einer Spalte (bricht um, wenn er nicht passt)."
  (let [tw (+ 2 (text-width f text))
        w (math.min tw bw)
        lines (accumulate [n 0 _ (string.gmatch (.. text "\n") "([^\n]*)\n")] (+ n 1))
        lines (if (> tw bw) (+ lines (math.ceil (/ tw bw))) lines)]
    (values (+ bx (math.floor (/ (- bw w) 2))) w lines)))

(fn visible-actions [f name]
  "Knöpfe unter Platzhalter und Hinweis (`set-actions`), die gerade sichtbar sind."
  (icollect [_ button (ipairs (or (. (or f.empty-actions {}) name) []))]
    (when (and button.root (engine.element? button.root) (not (engine.element-hidden? button.root)))
      button)))

(fn action-width [f button]
  (+ (* 2 (metrics.get :padding)) 2
     (engine.text-width (or (engine.element-text (or button.label button.root)) "") (metrics.get :font-body)
                        (or (. f.fonts :body) 0))))

(fn place [f name]
  (let [id (. f.ids (.. name ".text"))
        hint (. (or f.empty-hints {}) name)]
    (when (and id (engine.element? id))
      (let [(bx by bw bh) (body-rect f name)
            text (or (engine.element-text id) "")
            line (metrics.get :row-height)
            gap (metrics.get :gap)
            actions (visible-actions f name)
            ;; Die Hauptaktion trägt die Höhe der Dialogknöpfe (Messgruppe editor_ui_lint), der Nachbar ebenso.
            button-h (metrics.get :dialog-button-height)]
        (if (= text "")
            (engine.set-element-rect id bx by bw bh)
            (let [(x w lines) (centered f text bx bw)
                  hint-text (and hint (engine.element-text hint))
                  (hx hw hlines) (if (and hint-text (not= hint-text "")) (centered f hint-text bx bw) (values bx 0 0))
                  text-block (+ (* lines line) (if (> hlines 0) (+ gap (* hlines line)) 0))
                  block (+ text-block (if (> (length actions) 0) (+ (* 3 gap) button-h) 0))
                  ;; Etwas über der Mitte, wie die leeren Bereiche von VS Code; nie über der Oberkante der Fläche.
                  y (+ by (math.max 0 (math.floor (* 0.42 (- bh block)))))]
              (engine.set-element-rect id x y w (* lines line))
              (when hint
                (engine.set-element-rect hint hx (+ y (* lines line) gap) (math.max 1 hw)
                                         (math.max 1 (* hlines line))))
              ;; Die Knöpfe nebeneinander mittig unter dem Text, jeder so breit wie seine Beschriftung.
              (when (> (length actions) 0)
                (let [widths (icollect [_ button (ipairs actions)] (action-width f button))
                      total (+ (accumulate [sum 0 _ width (ipairs widths)] (+ sum width))
                               (* gap (- (length actions) 1)))
                      scale (if (> total bw) (/ bw total) 1)]
                  (var cx (+ bx (math.floor (/ (- bw (* total scale)) 2))))
                  (each [index button (ipairs actions)]
                    (let [width (math.max 1 (math.floor (* scale (. widths index))))]
                      (basic.set-rect button cx (+ y text-block (* 3 gap)) width button-h)
                      (set cx (+ cx width gap))))))))))))

(fn set-actions [f name buttons]
  "Knöpfe unter Platzhalter und Hinweis eines Bereichs („Szene öffnen …“ und „Neue Szene …“ mittig in
  der Ansicht wie die Wege der leeren Startansicht von VS Code). Die Knöpfe legt der Aufrufer als Kinder des
  Platzhalters an: Verbirgt ein Modul den Platzhalter, verschwinden sie mit; ein verborgener Knopf zählt nicht."
  (when (not f.empty-actions) (set f.empty-actions {}))
  (tset f.empty-actions name buttons)
  (place f name))

(fn set-hint [f name text]
  "Zweite, gedämpfte Zeile unter dem Platzhalter (etwa der Weg weiter mit Kürzel); nil oder \"\" nimmt sie weg."
  (let [id (. f.ids (.. name ".text"))]
    (when (not f.empty-hints) (set f.empty-hints {}))
    (when id
      (var hint (. f.empty-hints name))
      (when (and hint (not (engine.element? hint))) (set hint nil))
      (when (and (not hint) text (not= text ""))
        (set hint (ui.build-under [:text {:text "" :style :dim :size (metrics.get :font-body) :wrap true
                                          :pointer {:ignore true}}]
                                  {:parent id}))
        (tset f.empty-hints name hint))
      (when hint
        (engine.set-element-text hint (or text ""))
        (engine.set-element-hidden hint (or (= text nil) (= text ""))))
      (place f name))))

(fn show [f name text]
  "Setzt den Text des Platzhalters, zeigt ihn und legt ihn mittig."
  (let [id (. f.ids (.. name ".text"))]
    (when id
      (engine.set-element-text id (or text ""))
      (engine.set-element-hidden id false)
      ;; Der leere Inspektor nennt den Weg zu einer Auswahl (wie die Hinweise leerer Bereiche in VS Code).
      (if (= name :inspector)
          (set-hint f name (when (= text (t :app.scene.no_selection)) (t :app.scene.no_selection_hint)))
          (place f name)))))

(fn show-view [f]
  "Leerer Ansichtsbereich mit Projekt: „Keine Szene geöffnet“ und darunter der Weg zu einer Szene (f.view-hint-text,
  gesetzt vom Rahmen). Nach einem gelösten Dokument stand dort sonst dessen Hinweis weiter."
  (show f :view (t :app.frame.view_project))
  (set-hint f :view f.view-hint-text))

{: body-rect : place : show : set-hint : show-view : set-actions}
