;; Teil des Moduls engine: Bänder (Engine-Seite src/engine/api_ribbons.f90). Ein Band ist eine Strecke von a nach b mit Breite in Welteinheiten, Farbe und Deckkraft, um die eigene
;; Längsachse zur Kamera gedreht, unbeleuchtet und vom Davorstehenden verdeckt: Ziellinien, Leuchtspuren, Laser.
(local c (require :engine_c))
(local {: made} (require :engine_base))

(fn ribbon [ax ay az bx by bz width red green blue alpha]
  "Legt ein Band von (ax ay az) nach (bx by bz) an und liefert seine Kennung oder nil (kein Platz). width in
  Welteinheiten (Vorgabe 0.1), Farbe linear (weiß), alpha 0 bis 1 (1)."
  (made (c.engine_ribbon_create ax ay az bx by bz (or width 0.1) (or red 1) (or green 1) (or blue 1) (or alpha 1))))

(fn set-ribbon-color [id red green blue alpha]
  "Farbe (linear) und Deckkraft (Vorgabe 1)."
  (c.engine_ribbon_set_color id red green blue (or alpha 1)))

{: ribbon
 :remove-ribbon c.engine_ribbon_remove
 :set-ribbon-ends c.engine_ribbon_set_ends
 :set-ribbon-width c.engine_ribbon_set_width
 : set-ribbon-color
 :set-ribbon-visible c.engine_ribbon_set_visible
 :ribbon-count c.engine_ribbon_count}
