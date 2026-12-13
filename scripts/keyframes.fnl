;; Werte einer Spur von Schlüsseln über die Zeit (Zeitleisten der Szene).
;; Rein, ohne Engine: Die Laufzeit (timelines.fnl) und die Ansicht im Editor rechnen mit derselben Datei, damit Bild
;; und Spiel gleich rechnen.
;;
;;   (local keyframes (require :keyframes))
;;   (local track (keyframes.prepare [{:at 0 :value 0} {:at 2 :value 90 :ease :linear}] 1))
;;   (keyframes.sample track 1)                 ; 45
;;   (keyframes.sample vector-track 1 out)     ; schreibt drei Zahlen in out, liefert out
;;
;; Ein Schlüssel {:at Sekunden :value Wert :ease :step|:linear|:smooth} bestimmt den Abschnitt bis zum nächsten.
;; Werte: eine Zahl, eine Liste von Zahlen (Vektor, Farbe, Euler-Grad je Achse; jede Achse für sich, ohne Umbruch bei
;; 360) oder etwas anderes (Wahrheitswert, Wort): Das hält immer bis zum nächsten Schlüssel (step). smooth ist eine
;; Hermite-Kurve mit Steigungen nach Fritsch und Butland: an jedem Schlüssel genau dessen Wert, zwischen zwei Schlüsseln
;; kein Überschwingen, an einem Höchst- oder Tiefpunkt und an beiden Enden waagerecht. Vor dem ersten Schlüssel gilt
;; sein Wert, nach dem letzten der letzte.
;;
;; Tangenten (Kurvenfenster): Ein Schlüssel darf seine Steigungen festlegen, sonst gelten die automatischen von
;; oben (auto). :tangent :flat (beide Seiten 0), :free mit :slope (eine Steigung für beide Seiten, Griffe in einer Linie)
;; oder :broken mit :in und :out (jede Seite für sich). Steigungen in Werteinheiten je Sekunde, bei Vektoren je Anteil
;; (eine Zahl gilt für alle). Sie wirken nur in Abschnitten mit smooth: :in im Abschnitt davor, :out im Abschnitt danach.

(local eases {:step true :linear true :smooth true})
(local tangents {:auto true :flat true :free true :broken true})

(fn slope [h0 h1 d0 d1]
  "Steigung an einem inneren Schlüssel aus den Steigungen davor (d0 über h0) und danach (d1 über h1): 0 bei Wechsel der
  Richtung oder Stillstand, sonst das gewichtete harmonische Mittel (Fritsch–Butland; nie mehr als das Dreifache der
  kleineren, deshalb ohne Überschwingen)."
  (if (<= (* d0 d1) 0) 0
      (/ (* 3 (+ h0 h1)) (+ (/ (+ (* 2 h1) h0) d0) (/ (+ h1 (* 2 h0)) d1)))))

(fn numeric? [value]
  (or (= (type value) :number)
      (and (= (type value) :table) (= (type (. value 1)) :number))))

(fn component [value index]
  (if (= (type value) :number) value (. value index)))

(fn spread [given width]
  "Steigungen einer Tangente als Liste der Breite width: eine Zahl gilt für alle Anteile; nil, wenn sie nicht passt."
  (if (= (type given) :number) (let [out []] (for [c 1 width] (tset out c given)) out)
      (and (= (type given) :table) (= (length given) width))
      (let [out []]
        (for [c 1 width] (tset out c (. given c)))
        (when (accumulate [good true _ v (ipairs out)] (and good (= (type v) :number))) out))
      nil))

(fn fix-tangent [key width]
  "Legt :ins und :outs (Steigungen je Anteil links und rechts) aus :tangent fest; ohne oder bei auto keine."
  (case key.tangent
    :flat (let [zero (spread 0 width)] (set key.ins zero) (set key.outs zero))
    :free (let [both (spread key.slope width)] (set key.ins both) (set key.outs both))
    :broken (do (set key.ins (spread key.in width)) (set key.outs (spread key.out width)))
    _ nil))

(fn prepare [keys width]
  "Eine Spur aus der Liste keys (nach at geordnet; die Tabelle wird übernommen). width: Zahl der Anteile eines Werts (1
  für Zahlen, 3 für Vektoren; nil oder 0: Werte ohne Rechnung, immer step). Rechnet die Steigungen für smooth einmal,
  dazu die festgelegten Tangenten (:ins, :outs). Liefert {:keys :width :count}."
  (let [count (length keys)
        numbers (and width (> width 0))]
    (each [index key (ipairs keys)]
      (when (or (not numbers) (not (numeric? key.value)) (not (. eases key.ease)))
        (set key.ease (if numbers (or (and (. eases key.ease) key.ease) :smooth) :step)))
      (when numbers
        (let [slopes []]
          (for [c 1 width]
            (tset slopes c
                  (if (or (= index 1) (= index count)) 0
                      (let [before (. keys (- index 1))
                            after (. keys (+ index 1))
                            h0 (- key.at before.at)
                            h1 (- after.at key.at)]
                        (if (or (<= h0 0) (<= h1 0)) 0
                            (slope h0 h1
                                   (/ (- (component key.value c) (component before.value c)) h0)
                                   (/ (- (component after.value c) (component key.value c)) h1)))))))
          (set key.slopes slopes)
          (set key.ins nil)
          (set key.outs nil)
          (fix-tangent key width))))
    {: keys :width (if numbers width 0) : count}))

(fn find [keys count t]
  "Die Stelle des letzten Schlüssels mit at <= t (0, wenn t vor dem ersten liegt); Binärsuche."
  (var low 0)
  (var high count)
  (while (< low high)
    (let [middle (math.ceil (/ (+ low high) 2))]
      (if (<= (. keys middle :at) t) (set low middle) (set high (- middle 1)))))
  low)

(fn between [a b ease s h ma mb]
  "Wert eines Anteils im Abschnitt von a nach b beim Anteil s (0..1) der Länge h."
  (case ease
    :step a
    :linear (+ a (* (- b a) s))
    _ (let [s2 (* s s)
            s3 (* s2 s)]
        (+ (* (+ (* 2 s3) (* -3 s2) 1) a)
           (* (+ s3 (* -2 s2) s) h ma)
           (* (+ (* -2 s3) (* 3 s2)) b)
           (* (- s3 s2) h mb)))))

(fn out-slope [key c]
  "Steigung rechts des Schlüssels (Abschnitt danach): festgelegt oder automatisch."
  (let [outs key.outs] (if outs (. outs c) (. key.slopes c))))

(fn in-slope [key c]
  "Steigung links des Schlüssels (Abschnitt davor): festgelegt oder automatisch."
  (let [ins key.ins] (if ins (. ins c) (. key.slopes c))))

(fn sample [track t out]
  "Der Wert der Spur zur Zeit t: eine Zahl, bei Vektoren die Liste out (vom Aufrufer einmal angelegt, sonst neu) mit den
  Anteilen, bei Werten ohne Rechnung der Wert des geltenden Schlüssels. nil ohne Schlüssel."
  (let [keys track.keys
        count track.count
        width track.width]
    (if (= count 0) nil
        (let [at (find keys count t)
              key (. keys (math.max at 1))
              next-key (. keys (+ at 1))]
          (if (or (= width 0) (= at 0) (not next-key) (= key.ease :step))
              (if (and (> width 1) (= (type key.value) :table))
                  (let [result (or out [])]
                    (for [c 1 width] (tset result c (. key.value c)))
                    result)
                  key.value)
              (let [h (- next-key.at key.at)
                    s (if (> h 0) (math.min 1 (math.max 0 (/ (- t key.at) h))) 1)]
                (if (= width 1)
                    (between (component key.value 1) (component next-key.value 1) key.ease s h
                             (out-slope key 1) (in-slope next-key 1))
                    (let [result (or out [])]
                      (for [c 1 width]
                        (tset result c (between (component key.value c) (component next-key.value c) key.ease s h
                                                (out-slope key c) (in-slope next-key c))))
                      result))))))))

(fn crossed [list from to inclusive-start]
  "Die Stellen der Einträge (nach at geordnet) mit from < at <= to (mit inclusive-start auch at = from) als Bereich
  first, last; first > last, wenn keiner. Für Marken und Schnitte eines Schritts, ohne Tabelle."
  (let [count (length list)]
    (var first (+ (find list count from) 1))
    (while (and inclusive-start (> first 1) (= (. list (- first 1) :at) from))
      (set first (- first 1)))
    (values first (find list count to))))

{: prepare : sample : find : crossed : eases : tangents : spread : in-slope : out-slope}
