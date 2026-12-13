;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen): Griffe und Ziehen. Engine-Seite
;; src/engine/api_gizmo.f90.
;;
;; Ein Griff gehört zum Ansichtsfenster (set-viewport): Das Skript setzt Art, Raum, Drehpunkt, Achsen, Größe, Raster
;; und die Ziele (Entities mit ihrer Bezugsmatrix); die Engine zeichnet die Teile, trifft sie im Bildraum und rechnet
;; den Zug. Die Ergebnisse je Ziel liegen in Puffern mit fester Adresse: keine Tabelle und kein neues Zeigerobjekt je
;; Schritt. Wer den Zug in ein Dokument schreibt, nimmt scripts/gizmo.fnl.
(local c (require :engine_c))
(local fixed-result (require :engine_buffers))

(local read-locals (fixed-result :gizmo_locals "void (*)(void)" c.engine_gizmo_locals))
(local read-changed (fixed-result :gizmo_changed "void (*)(void)" c.engine_gizmo_changed))

;; Nummern der Teile (wie gizmo_math und api_gizmo).
(local parts {:center 1 :x 2 :y 3 :z 4 :plane-yz 5 :plane-xz 6 :plane-xy 7})
(local modes {:translate 0 :rotate 1 :scale 2})
(local spaces {:world 0 :local 1})

(fn code-of [table value name]
  (or (. table value) (and (= (type value) :number) value)
      (error (.. "engine: unbekannte " name " " (tostring value)))))

(fn gizmo-part [part]
  "Die Nummer eines Teils (:center, :x, :y, :z, :plane-yz, :plane-xz, :plane-xy) oder eine Zahl; 0 ist nichts."
  (if (= part nil) 0 (code-of parts part "Teil des Griffs")))

(fn gizmo-show [visible]
  "Zeigt die Griffe am Ansichtsfenster oder nimmt sie weg. Unsichtbar entsteht keine Zeichnung und kein Bild ändert
  sich."
  (c.engine_gizmo_show (not= visible false)))

(fn gizmo-visible? [] (c.engine_gizmo_visible))

(fn set-gizmo-mode [mode]
  "Art des Griffs: :translate (Vorgabe), :rotate, :scale; 0, 1, 2 gehen auch."
  (c.engine_gizmo_set_mode (code-of modes mode "Art des Griffs")))

(fn gizmo-mode [] (c.engine_gizmo_mode))

(fn set-gizmo-space [space]
  "Raum für Raster und Anzeige: :world (Vorgabe) oder :local."
  (c.engine_gizmo_set_space (code-of spaces space "Raum des Griffs")))

(fn set-gizmo-pivot [x y z]
  "Drehpunkt des Griffs in der Welt."
  (c.engine_gizmo_set_pivot x y z))

(fn set-gizmo-axes [ax ay az bx by bz cx cy cz]
  "Die drei Achsen des Griffs in der Welt, je ein Einheitsvektor."
  (c.engine_gizmo_set_axes ax ay az bx by bz cx cy cz))

(fn set-gizmo-size [pixels]
  "Größe des Griffs in Bildpunkten (8 bis 512, Vorgabe 96)."
  (c.engine_gizmo_set_size pixels))

(fn set-gizmo-snap [enabled move-step angle-degrees scale-step]
  "Raster des Zugs: an oder aus und die Schrittweiten (Meter, Grad, Faktor). Für ein rechteckiges Raster
  ist die Verschiebeweite eine Tabelle mit den drei Schrittweiten entlang der Griffachsen."
  (c.engine_gizmo_set_snap (not= enabled false) (if (= (type move-step) :table) (. move-step 1) (or move-step 0.5))
                           (or angle-degrees 15) (or scale-step 0.1))
  (when (= (type move-step) :table)
    (c.engine_gizmo_set_move_grid (. move-step 1) (. move-step 2) (. move-step 3))))

(fn set-gizmo-viewport-element [element]
  "Welches Element der Oberfläche das Ansichtsfenster ist (0: keins); seine Kinder haben Vorrang vor dem Griff."
  (c.engine_gizmo_set_viewport_element (or element 0)))

(fn clear-gizmo-targets []
  "Nimmt alle Ziele des Griffs weg und beendet einen Zug."
  (c.engine_gizmo_clear_targets))

(fn add-gizmo-target [entity reference]
  "Ein Ziel mit seiner Bezugsmatrix (zwölf Zahlen spaltenweise: drei Spalten und der Ort; nil: die Einheitsmatrix).
  Liefert wahr, wenn noch Platz ist (höchstens 64 Ziele)."
  (if reference
      (c.engine_gizmo_add_target entity
                                 (. reference 1) (. reference 2) (. reference 3) (. reference 4) (. reference 5)
                                 (. reference 6) (. reference 7) (. reference 8) (. reference 9) (. reference 10)
                                 (. reference 11) (. reference 12))
      (c.engine_gizmo_add_target entity 1 0 0 0 1 0 0 0 1 0 0 0)))

(fn gizmo-target-count [] (c.engine_gizmo_target_count))

(fn gizmo-hit [x y]
  "Der Teil des Griffs unter einem Punkt der Zeichenfläche (720 hoch); Nummern wie gizmo-part. 0 ist nichts."
  (c.engine_gizmo_hit x y))

(fn gizmo-hover []
  "Der Teil des Griffs unter dem Zeiger im laufenden Schritt (während eines Zugs der gezogene Teil)."
  (c.engine_gizmo_hover))

(fn gizmo-dragging? [] (c.engine_gizmo_dragging))

(fn gizmo-drag-part [] (c.engine_gizmo_drag_part))

(fn gizmo-begin []
  "Beginnt einen Zug auf dem Teil unter dem Zeiger; falsch, wenn keiner getroffen ist."
  (c.engine_gizmo_begin))

(fn gizmo-move [invert-snap]
  "Ein Schritt des Zugs: setzt die Laufzeit der Ziele und liefert die Zahl der geänderten lokalen Lagen. Die Werte
  stehen in gizmo-local, das Änderungsbit je Ziel in gizmo-changed."
  (c.engine_gizmo_move (not= invert-snap false)))

(fn gizmo-end []
  "Beendet den Zug; die Laufzeit bleibt, wie sie ist."
  (c.engine_gizmo_end))

(fn gizmo-cancel []
  "Bricht den Zug ab und stellt die Anfangslage der Ziele wieder her."
  (c.engine_gizmo_cancel))

(fn target-index? [i]
  "Ob i ein Ziel des Griffs nennt (ganzzahlig, 1 bis gizmo-target-count): sonst läsen die Leser vor den Puffer (i = 0)
  oder Werte hinter den Zielen."
  (and (= (type i) :number) (= i (math.floor i)) (>= i 1) (<= i (c.engine_gizmo_target_count))))

(fn gizmo-local [i]
  "Die lokale Lage des Ziels i (ab 1) nach dem letzten gizmo-move: Ort x, y, z, Drehung x, y, z in Grad, Größe x, y, z.
  Außerhalb der Ziele nil."
  (when (target-index? i)
   (let [numbers (read-locals)
        at (* 9 (- i 1))]
    (values (. numbers at) (. numbers (+ at 1)) (. numbers (+ at 2)) (. numbers (+ at 3)) (. numbers (+ at 4))
            (. numbers (+ at 5)) (. numbers (+ at 6)) (. numbers (+ at 7)) (. numbers (+ at 8))))))

(fn gizmo-changed? [i]
  "Ob gizmo-move die lokale Lage des Ziels i (ab 1) geändert hat; außerhalb der Ziele falsch."
  (and (target-index? i) (= (. (read-changed) (- i 1)) 1)))

{: gizmo-part
 : gizmo-show
 :gizmo-visible? gizmo-visible?
 : set-gizmo-mode
 : gizmo-mode
 : set-gizmo-space
 : set-gizmo-pivot
 : set-gizmo-axes
 : set-gizmo-size
 : set-gizmo-snap
 : set-gizmo-viewport-element
 : clear-gizmo-targets
 : add-gizmo-target
 : gizmo-target-count
 : gizmo-hit
 : gizmo-hover
 :gizmo-dragging? gizmo-dragging?
 : gizmo-drag-part
 : gizmo-begin
 : gizmo-move
 : gizmo-end
 : gizmo-cancel
 : gizmo-local
 :gizmo-changed? gizmo-changed?
 :gizmo-locals read-locals
 :gizmo-changed read-changed
 :gizmo-parts parts
 :gizmo-modes modes
 :gizmo-spaces spaces}
