;; Schachbrett unter dem Bild der Vorschau im Fenster des Materialknotens (wie Godot, Blender, Unreal und
;; Substance). Die Bühne zeichnet ihren Grund durchsichtig; durch Glas und Durchsichtiges scheint das Muster, die Kante
;; der Kugel bleibt erkennbar. Ein deckender Körper verdeckt es ganz, sein Bild bleibt also gleich.
;;
;;   (local checker (require :editor_material_checker))
;;   (checker.themed)                                   ; Farben des geladenen Themas oder nil
;;   (checker.draw drawing colors x y w h cx cy cw ch)  ; Bild (x y w h), sichtbarer Teil (cx cy cw ch) in dp
;;
;; Gedämpft: zwei Töne der Knotenfläche (Fläche des Knotens und sein Kopf; im dunklen Thema benachbarte Stufen S4/S5 der
;; Grauleiter). Im hellen Thema liegen Knoten (S1) und Kopf (S3) zwei Stufen auseinander und wirkten doppelt so kräftig
;; (Streuung 8,4 gegen 4,4); dort deckt der Wechselton nur zur Hälfte (LIGHT-SHARE), etwa eine Stufe. Zellen von CELL
;; dp, verankert an der linken oberen Ecke des Bilds, damit das Muster mit dem Knoten wandert. Gezeichnet wird der
;; Grundton als ein Rechteck und darüber die Maske `TILE-IMAGE` (16 × 16 Zellen) im Wechselton getönt, gekachelt in TILE
;; dp, Bildpunkt für Bildpunkt gelesen: Ein Fenster von 3840 × 2160 dp braucht so rund 500 Rechtecke statt 65.000
;; Zellen. Nur der sichtbare Teil wird aufgenommen. Kein Schalter; im Kleinbild kein Schachbrett.
(local engine (require :engine))
(local widgets-theme (require :ui_widgets_theme))

(local CELL 8)
(local TILE (* 16 CELL))
(local TILE-IMAGE "assets/editor/textures/preview_checker.png")
;; Anteil des Wechseltons über dem Grundton im hellen Thema (Grundton heller als 0,5 linear).
(local LIGHT-SHARE 0.5)
;; Ohne geladenes Thema (und nie zuvor gesehenes): dunkle Stufen 4 und 5 der Grauleiter, linear.
(local FALLBACK {:node [0.032 0.027 0.024 1] :title [0.042 0.038 0.035 1]})

(fn themed []
  "Farben der Knotenfläche des geladenen Themas (eine neue Tabelle je Thema) oder nil."
  (widgets-theme.graph-colors))

(fn pen [d color]
  (engine.set-drawing-color d (. color 1) (. color 2) (. color 3) 1))

(fn draw [d colors x y w h cx cy cw ch]
  "Nimmt das Schachbrett für das Bild (x y w h) neu auf, beschränkt auf seinen sichtbaren Teil (cx cy cw ch); liefert
  die Zahl der Rechtecke."
  (let [left (math.max x cx)
        top (math.max y cy)
        right (math.min (+ x w) (+ cx cw))
        bottom (math.min (+ y h) (+ cy ch))
        c (or colors FALLBACK)]
    (var count 0)
    (engine.begin-drawing d)
    (when (and (> right left) (> bottom top))
      (engine.set-drawing-clip d left top (- right left) (- bottom top))
      (pen d (or c.node FALLBACK.node))
      (engine.drawing-rect d left top (- right left) (- bottom top))
      (set count 1)
      (let [base (or c.node FALLBACK.node)
            other (or c.title FALLBACK.title)]
        (engine.set-drawing-color d (. other 1) (. other 2) (. other 3) (if (> (. base 2) 0.5) LIGHT-SHARE 1)))
      (engine.set-drawing-image d TILE-IMAGE)
      (engine.set-drawing-filter d :pixel)
      (engine.set-drawing-region d 0 0 TILE TILE)
      (for [row (math.floor (/ (- top y) TILE)) (- (math.ceil (/ (- bottom y) TILE)) 1)]
        (for [col (math.floor (/ (- left x) TILE)) (- (math.ceil (/ (- right x) TILE)) 1)]
          (engine.drawing-rect d (+ x (* col TILE)) (+ y (* row TILE)) TILE TILE)
          (set count (+ count 1))))
      (engine.set-drawing-image d nil))
    (engine.end-drawing d)
    count))

{: draw : themed : CELL : TILE}
