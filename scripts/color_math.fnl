;; Rechnen mit Farben als Zahl 0xRRGGBB: Teile, Mischen, RGB und HSV, Hex-Schreibweise.
;; Rein und ohne Engine. Farbton, Sättigung und Wert liegen zwischen 0 und 1.
;; Kein Aufruf legt eine Tabelle oder Closure an; die Funktionen dürfen jeden Frame laufen.
(local bit (require :bit))

(fn clamp [x]
  "x auf 0 bis 1 begrenzen."
  (math.max 0 (math.min 1 x)))

(fn rgb [color]
  "(values r g b), je 0 bis 1."
  (values (/ (bit.band (bit.rshift color 16) 255) 255)
          (/ (bit.band (bit.rshift color 8) 255) 255)
          (/ (bit.band color 255) 255)))

(fn byte-of [x]
  (math.floor (+ 0.5 (* 255 (clamp x)))))

(fn color [r g b]
  "Farbzahl aus r, g, b zwischen 0 und 1 (gerundet, begrenzt)."
  (+ (* (byte-of r) 65536) (* (byte-of g) 256) (byte-of b)))

(fn hsv [r g b]
  "(values h s v) zu r, g, b zwischen 0 und 1; bei Grau ist h 0."
  (let [highest (math.max r g b)
        lowest (math.min r g b)
        delta (- highest lowest)]
    (var hue 0)
    (when (> delta 0)
      (set hue (if (= highest r) (/ (% (/ (- g b) delta) 6) 6)
                   (= highest g) (/ (+ (/ (- b r) delta) 2) 6)
                   (/ (+ (/ (- r g) delta) 4) 6))))
    (values hue (if (> highest 0) (/ delta highest) 0) highest)))

(fn hsv-components [h s v]
  "(values r g b) zu h, s, v; h läuft im Kreis (1 ist wieder 0)."
  (let [sector (* (% h 1) 6)
        index (math.floor sector)
        part (- sector index)
        p (* v (- 1 s))
        q (* v (- 1 (* part s)))
        t (* v (- 1 (* (- 1 part) s)))]
    (if (= index 0) (values v t p)
        (= index 1) (values q v p)
        (= index 2) (values p v t)
        (= index 3) (values p q v)
        (= index 4) (values t p v)
        (values v p q))))

(fn from-hsv [h s v]
  "Farbzahl aus h, s, v."
  (let [(r g b) (hsv-components h s v)]
    (color r g b)))

(fn mix [a b t]
  "Farbzahl zwischen a (t = 0) und b (t = 1), je Kanal gerundet."
  (let [u (clamp t)
        (ar ag ab) (rgb a)
        (br bg bb) (rgb b)]
    (color (+ ar (* (- br ar) u)) (+ ag (* (- bg ag) u)) (+ ab (* (- bb ab) u)))))

(fn luma [c]
  "Helligkeit 0 bis 1 nach den Rec.-709-Gewichten (für die Wahl heller oder dunkler Schrift)."
  (let [(r g b) (rgb c)]
    (+ (* 0.2126 r) (* 0.7152 g) (* 0.0722 b))))

(fn hex-text [c]
  "\"RRGGBB\" in Großbuchstaben."
  (string.format "%06X" (bit.band c 0xffffff)))

(fn parse-hex [text]
  "Farbzahl aus \"RRGGBB\", \"#RRGGBB\", \"RGB\" oder \"#RGB\" (Groß-/Kleinschreibung gleich); sonst nil."
  (let [digits (string.match text "^%s*#?(%x+)%s*$")
        size (and digits (length digits))]
    (if (= size 6) (tonumber digits 16)
        (= size 3) (let [r (tonumber (digits:sub 1 1) 16)
                         g (tonumber (digits:sub 2 2) 16)
                         b (tonumber (digits:sub 3 3) 16)]
                     (+ (* r 17 65536) (* g 17 256) (* b 17)))
        nil)))

{:color-clamp clamp
 :rgb-components rgb
 :rgb-color color
 :rgb-to-hsv hsv
 : hsv-components
 :hsv-color from-hsv
 :mix-colors mix
 :color-luma luma
 : hex-text
 : parse-hex}
