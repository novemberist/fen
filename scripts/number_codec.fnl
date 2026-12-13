;; Zahlenformate für Regler und Zahlenfelder: Wert zu Text und Text zu Wert, rein und ohne Engine. Jede Art ist ein
;; Struct unter NumberCodec, bedient über `print-number` und `parse-number`; Letzteres liefert nil, wenn der Text keine
;; Zahl im Format ist.
;;
;;   (local {: scalar-codec : print-number : parse-number} (require :number_codec))
;;   (print-number (scalar-codec "%.1f" " ms") 12.5)        ; => "12.5 ms"
;;   (parse-number (scalar-codec "%.1f" " ms" 0.5) "12.3ms") ; => 12.5 (aufs Raster 0.5 gerundet)
;;
;; Eine eigene Kennlinie entsteht über Stützstellen: `lookup-codec` mit der Art der Zwischenwerte (:linear oder
;; :geometric).
(import-macros {: abstract : struct : generic : method} :types-macros)

(abstract NumberCodec)
(struct ScalarCodec NumberCodec [pattern suffix quantum])
(struct IntegerCodec NumberCodec [])
(struct RangeCodec NumberCodec [source low high input-low input-high scaling])
(struct GainCodec NumberCodec [reference pattern suffix])
(struct PanCodec NumberCodec [range])
(struct NumberSample [value label display])
(struct LookupCodec NumberCodec [samples pattern suffix interpolation])

(generic print-number [codec & rest])
(generic parse-number [codec & rest])

(fn finite? [x]
  (and (= (type x) :number) (= x x) (< (math.abs x) math.huge)))

(fn trim [text]
  (let [trimmed (string.match text "^%s*(.-)%s*$")]
    trimmed))

(fn read-number [text]
  "Zahl aus Text; Komma gilt als Dezimalpunkt; nur endliche Zahlen. Eine Hexzahl („0x10“) ist keine Zahl des Felds
  (wie in Godot und Unity), und „-0“ wird zu 0; die Obergrenze eines Felds prüft das Feld."
  (let [plain (string.gsub (or text "") "," ".")]
    (when (not (string.match plain "^%s*[%+%-]?0[xX]"))
      (let [value (tonumber plain)]
        (when (finite? value)
          (if (= value 0) 0 value))))))

(fn parse-text [text]
  "Zahl aus freiem Text, ohne eigenes Format (Feld ohne Codec): dieselbe strenge Deutung wie read-number."
  (read-number text))

(fn split-number [text]
  "(values zahl rest) für \"-12.5 dB\"; nil, wenn der Text nicht mit einer Zahl beginnt."
  (let [(number rest) (string.match text "^%s*([%+%-]?[%d%.,]+)%s*(.-)%s*$")]
    (if number (values (read-number number) rest) (values nil ""))))

(fn ends-with-ignoring-case? [text suffix]
  (and (> (length suffix) 0) (>= (length text) (length suffix))
       (= (string.lower (text:sub (- (length suffix)))) (suffix:lower))))

;; --- Skalar: ein printf-Muster, eine Einheit, optional auf Vielfache gerastet ---

(fn split-pattern [pattern]
  "(values muster rest): ein printf-Muster wie \"%.0f Hz\" in den Teil bis zur Umwandlung und den Text danach."
  (let [(head tail) (string.match pattern "^(.-%%[%d%.%-+ #]*[a-zA-Z])(.*)$")]
    (if head
        (let [literal (string.gsub tail "%%%%" "%%")]
          (values head literal))
        (values pattern ""))))

(fn scalar-codec [pattern suffix quantum]
  "Format mit printf-Muster (Vorgabe \"%g\"), Einheit hinter dem Wert und Raster (0: keins). Ohne suffix gilt der
  Text hinter der Umwandlung im Muster als Einheit (\"%.0f Hz\" ist \"%.0f\" mit \" Hz\"), damit parse-number sie
  abschneiden kann."
  (if suffix
      (ScalarCodec (or pattern "%g") suffix (or quantum 0))
      (let [(head tail) (split-pattern (or pattern "%g"))]
        (ScalarCodec head tail (or quantum 0)))))

(method print-number [(codec ScalarCodec) value]
  (.. (string.format codec.pattern value) codec.suffix))

(method parse-number [(codec ScalarCodec) text]
  (let [trimmed (trim text)
        suffix (trim codec.suffix)
        raw (if (ends-with-ignoring-case? trimmed suffix) (trim (trimmed:sub 1 (- (length trimmed) (length suffix)))) trimmed)
        value (read-number raw)]
    (when value
      (if (> codec.quantum 0) (* codec.quantum (math.floor (+ (/ value codec.quantum) 0.5))) value))))

;; --- Ganzzahl ---

(local integer-codec (IntegerCodec))

(method print-number [(codec IntegerCodec) value]
  (string.format "%.0f" (math.floor (+ value 0.5))))

(method parse-number [(codec IntegerCodec) text]
  (let [value (read-number text)]
    (when value (math.floor (+ value 0.5)))))

;; --- Bereich: ein Reglerweg (input-low bis input-high) wird auf low bis high abgebildet, optional verformt ---

(fn shaped [unit scaling inverse]
  "Verformung von 0 bis 1: :linear, :sqrt (steigt erst steil), :square, :root4, :power4; inverse kehrt um."
  (let [u (math.max 0 (math.min 1 unit))]
    (if inverse
        (if (= scaling :root4) (^ u 4)
            (= scaling :sqrt) (* u u)
            (= scaling :square) (math.sqrt u)
            (= scaling :power4) (^ u 0.25)
            u)
        (if (= scaling :root4) (^ u 0.25)
            (= scaling :sqrt) (math.sqrt u)
            (= scaling :square) (* u u)
            (= scaling :power4) (^ u 4)
            u))))

(fn range-codec [source low high input-low input-high scaling]
  "Bereichsformat. source: ein NumberCodec oder ein printf-Muster für den Wert zwischen low und high; der Wert, den
  print-number bekommt, liegt zwischen input-low und input-high (Vorgabe 0 bis 1)."
  (RangeCodec (if (= (type source) :string) (scalar-codec source) source)
              low high (or input-low 0) (or input-high 1) (or scaling :linear)))

(method print-number [(codec RangeCodec) value]
  (let [span (- codec.input-high codec.input-low)
        unit (if (= span 0) 0 (/ (- value codec.input-low) span))
        raw (+ codec.low (* (shaped unit codec.scaling false) (- codec.high codec.low)))]
    (print-number codec.source raw)))

(method parse-number [(codec RangeCodec) text]
  (let [raw (parse-number codec.source text)
        span (- codec.high codec.low)]
    (when (and raw (not= span 0))
      (+ codec.input-low (* (shaped (/ (- raw codec.low) span) codec.scaling true) (- codec.input-high codec.input-low))))))

;; --- Pegel in Dezibel gegen einen Bezugswert (Verstärkung 1 = 0 dB) ---

(fn gain-codec [reference pattern suffix]
  "Dezibel zu einem Faktor: Bezug (Vorgabe 1), Muster (Vorgabe \"%.1f\"), Einheit (Vorgabe \" dB\")."
  (GainCodec (or reference 1) (or pattern "%.1f") (or suffix " dB")))

(method print-number [(codec GainCodec) value]
  (if (<= value 0) (.. "-INF" codec.suffix)
      (.. (string.format codec.pattern (/ (* 20 (math.log (/ value codec.reference))) (math.log 10))) codec.suffix)))

(method parse-number [(codec GainCodec) text]
  (let [trimmed (trim text)
        lowered (trimmed:lower)]
    (if (or (= lowered "-inf") (= lowered (.. "-inf" (codec.suffix:lower)))) 0
        (let [(number rest) (split-number trimmed)]
          (when (and number (or (= rest "") (ends-with-ignoring-case? rest (trim codec.suffix))))
            (* codec.reference (^ 10 (/ number 20))))))))

;; --- Stereolage: -range (ganz links) bis range (ganz rechts), 0 ist Mitte ---

(fn pan-codec [range]
  "Anzeige \"Center\", \"12 L\", \"37 R\" für Werte von -range bis range (Vorgabe 50)."
  (PanCodec (or range 50)))

(method print-number [(codec PanCodec) value]
  (let [side (if (< value 0) "L" "R")]
    (if (< (math.abs value) 0.5) "Center"
        (string.format "%d %s" (math.floor (+ 0.5 (math.abs value))) side))))

(method parse-number [(codec PanCodec) text]
  (let [trimmed (trim text)]
    (if (= (trimmed:lower) "center") 0
        (let [(number rest) (split-number trimmed)
              side (rest:upper)
              signed (and number (if (= side "L") (- number) (or (= side "R") (= side "")) number nil))]
          (when signed (math.max (- codec.range) (math.min codec.range signed)))))))

;; --- Stützstellen: Text zu bestimmten Werten, dazwischen Zahlen nach einer Art der Zwischenwerte ---

(fn sample [value label display]
  "Stützstelle: ein Wert, sein Text (immer genau dieser Wert, etwa \"Off\") und die angezeigte Zahl (nil: nur Text)."
  (NumberSample value label display))

(fn lookup-codec [samples pattern suffix interpolation]
  "Format aus Stützstellen in aufsteigender Folge des Werts. Zwischen zwei Stützstellen mit Anzeige rechnet
  interpolation :linear (Vorgabe) oder :geometric (Anzeige und Wert wachsen so, dass gleiche Wertschritte gleiche
  Verhältnisse geben, etwa Frequenzen; nur für Anzeigen über 0); Stützstellen ohne Anzeige zeigen den Text der
  näheren."
  (LookupCodec samples (or pattern "%g") (or suffix "") (or interpolation :linear)))

(fn interpolate-display [codec left right value]
  (let [fraction (/ (- value left.value) (- right.value left.value))]
    (if (and (= codec.interpolation :geometric) (> left.display 0) (> right.display 0))
        (* left.display (^ (/ right.display left.display) fraction))
        (+ left.display (* (- right.display left.display) fraction)))))

(method print-number [(codec LookupCodec) value]
  (var left nil)
  (var right nil)
  (var exact nil)
  (each [_ item (ipairs codec.samples)]
    (when (< (math.abs (- value item.value)) 0.00000001) (set exact item.label))
    (when (<= item.value value) (set left item))
    (when (and (not right) (>= item.value value)) (set right item)))
  (set left (or left right))
  (set right (or right left))
  (if exact exact
      (not left) (tostring value)
      (and left.display right.display)
      (let [shown (if (= left.value right.value) left.display (interpolate-display codec left right value))]
        (.. (string.format codec.pattern shown) codec.suffix))
      (if (< (math.abs (- value left.value)) (math.abs (- right.value value))) left.label right.label)))

(fn invert-display [codec left right number]
  (let [fraction (if (and (= codec.interpolation :geometric) (> left.display 0) (> right.display 0) (> number 0)
                          (not= left.display right.display))
                     (/ (math.log (/ number left.display)) (math.log (/ right.display left.display)))
                     (/ (- number left.display) (- right.display left.display)))]
    (+ left.value (* (- right.value left.value) fraction))))

(method parse-number [(codec LookupCodec) text]
  (var exact nil)
  (let [trimmed (trim text)
        lowered (trimmed:lower)]
    (each [_ item (ipairs codec.samples)]
      (when (= lowered (item.label:lower)) (set exact item.value)))
    (if exact exact
        (let [(number rest) (split-number trimmed)
              expected (trim codec.suffix)]
          (when (and number (or (= rest "") (ends-with-ignoring-case? rest expected)))
            (var result nil)
            (var previous nil)
            (var first-shown nil)
            (each [_ item (ipairs codec.samples)]
              (when item.display
                (when (not first-shown) (set first-shown item))
                (when (and previous (not result) (not= previous.display item.display)
                           (>= number (math.min previous.display item.display))
                           (<= number (math.max previous.display item.display)))
                  (set result (invert-display codec previous item number)))
                (set previous item)))
            ;; Außerhalb der Stützstellen: an das Ende klemmen, dessen Anzeige näher liegt.
            (or result
                (when (and first-shown previous)
                  (let [low-end (if (< first-shown.display previous.display) first-shown previous)
                        high-end (if (< first-shown.display previous.display) previous first-shown)]
                    (if (< number low-end.display) low-end.value
                        (> number high-end.display) high-end.value
                        nil)))))))))

{: NumberCodec : ScalarCodec : IntegerCodec : RangeCodec : GainCodec : PanCodec : NumberSample : LookupCodec
 : print-number : parse-number : parse-text
 : scalar-codec : integer-codec : range-codec : gain-codec : pan-codec : sample : lookup-codec}
