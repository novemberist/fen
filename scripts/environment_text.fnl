;; Umgebungsdateien `.environment`: das Schema aller Werte einer Umgebung, Lesen, Prüfen und Schreiben. Ohne Engine
;; (setzt nur text_lines voraus); die Laufzeit steht in environments.fnl.
;;
;; Format: erste Zeile außer Kommentaren und Leerzeilen `environment 1`, danach je Eintrag eine Zeile
;; `<eintrag> feld=wert …` (jeder Eintrag höchstens einmal). `#` am Anfang eines Worts beginnt einen Kommentar.
;; Wahrheitswerte true/false, Wörter für Auswahlen, Farben und Vektoren als drei Zahlen mit Komma (0.4,0.8,0.5).
;; Eine Datei beschreibt die ganze Umgebung: Was sie nicht nennt, hat seine Vorgabe.
(local {: format-number : finite? : as-float} (require :text_lines))

(local MAX-BYTES (* 1024 1024))

;; Je Eintrag die Felder in fester Folge. Art: number (min, max, above = echt größer als), color und vector (drei
;; Zahlen, min/max je Zahl), pair (zwei Zahlen, min/max je Zahl), path (Pfad wie bei Assets, leer = keiner), boolean,
;; enum (choices). Die Vorgaben sind die der Engine (light_setup in renderer.f90, color_settings, view_border_settings,
;; clear_color in engine_world.f90, exposure_settings); wer dort eine Vorgabe ändert, ändert sie hier.
(local entries
  [{:name "background" :group :sky :description "Hintergrund, wo kein Himmel steht."
    :fields [{:name "color" :kind :color :default [0.004 0.01 0.03] :min 0 :description "Farbe (linear)."}]}
   {:name "ambient" :group :light :description "Umgebungslicht, das alle Flächen gleichmäßig trifft."
    :fields [{:name "color" :kind :color :default [0.25 0.25 0.25] :min 0 :description "Farbe mit Stärke (linear)."}]}
   {:name "sun" :group :light :description "Die Sonne: eine je Welt, mit Licht, Schatten und Reichweite."
    :fields [{:name "direction" :kind :vector :default [0.4 0.8 0.5]
              :description "Richtung zur Sonne; eine Länge null gilt nicht (dann die Vorgabe)."}
             {:name "color" :kind :color :default [0.75 0.75 0.75] :min 0
              :description "Licht der Sonne mit Stärke (linear)."}
             {:name "shadows" :kind :boolean :default true :description "Schatten der Sonne an oder aus."}
             {:name "shadow-reach" :kind :number :default 100 :above 0 :unit "m"
              :description "Entfernung vor der Kamera, bis zu der Schatten reichen."}
             {:name "shadow-strength" :kind :number :default 1 :min 0 :max 1 :description "0 keine bis 1 volle Schatten."}
             {:name "shadow-softness" :kind :number :default 0 :min 0 :max 1
              :description "Rand der Schatten: 0 scharf bis 1 breit verwaschen."}]}
   {:name "sky" :group :sky :description "Prozeduraler Himmel mit Farbverlauf und Sonnenscheibe."
    :fields [{:name "on" :kind :boolean :default false :description "Himmel statt der Hintergrundfarbe."}
             {:name "zenith" :kind :color :default [0.1 0.26 0.7] :min 0 :description "Farbe senkrecht oben."}
             {:name "horizon" :kind :color :default [0.55 0.7 0.88] :min 0 :description "Farbe am Horizont."}
             {:name "ground" :kind :color :default [0.16 0.14 0.12] :min 0 :description "Farbe unter dem Horizont."}
             {:name "sun-size" :kind :number :default 2.5783100780887 :min 0.1 :max 60 :unit "Grad"
              :description "Durchmesser der Sonnenscheibe."}]}
   {:name "clouds" :group :weather :description "Wolken: eine Schicht in fester Höhe."
    :fields [{:name "cover" :kind :number :default 0 :min 0 :max 1
              :description "Bedeckung: 0 keine, 0.4 Schönwetterwolken, 1 geschlossen."}
             {:name "height" :kind :number :default 1500 :above 0 :unit "m" :description "Höhe der Schicht."}
             {:name "size" :kind :number :default 900 :above 0 :unit "m" :description "Größe der Wolken."}
             {:name "shadow" :kind :number :default 0.6 :min 0 :max 1
              :description "Stärke ihrer Schatten am Boden."}
             {:name "follow-wind" :kind :boolean :default true
              :description "Ziehen mit dem Vierfachen des Winds am Boden; false nimmt drift."}
             {:name "drift" :kind :pair :default [12 4] :unit "m/s"
              :description "Eigener Wolkenwind (x, z), gilt bei follow-wind false."}]}
   {:name "wind" :group :weather :description "Wind über der Welt: bewegt Wolken, Bewuchs, Partikel und leichte Körper."
    :fields [{:name "flow" :kind :pair :default [3 1] :unit "m/s" :description "Grundströmung entlang x und z."}
             {:name "gusts" :kind :number :default 0.5 :min 0 :max 1
              :description "Böen: 0 gleichmäßig bis 1 stark."}]}
   {:name "weather" :group :weather :description "Wetterlage als Faktoren auf Sonne, Himmel und Schatten; das Wettermodul setzt sie."
    :fields [{:name "sun" :kind :number :default 1 :min 0 :max 1 :description "Anteil der Sonne, der durchkommt."}
             {:name "shadow" :kind :number :default 1 :min 0 :max 1 :description "Anteil der Schattenstärke."}
             {:name "grey" :kind :number :default 0 :min 0 :max 1
              :description "Wie grau der Himmel ist; macht auch die Schatten weicher."}
             {:name "haze" :kind :number :default 0 :min 0
              :description "Dunst: Kehrwert der Sichtweite in Metern (0: die Nebelweite der Umgebung gilt)."}
             {:name "wet" :kind :number :default 0 :min 0 :max 1 :description "Nässe des Bodens."}
             {:name "flash" :kind :number :default 0 :min 0 :max 1
              :description "Blitz: hellt Himmel und Licht kurz auf."}]}
   {:name "fog" :group :fog :description "Dunst in die Farbe des Horizonts (ohne Himmel des Hintergrunds), auf Wunsch in eine eigene Farbe."
    :fields [{:name "distance" :kind :number :default 0 :min 0 :unit "m"
              :description "In dieser Entfernung ist fast nichts mehr zu sehen; 0 aus."}
             {:name "start" :kind :number :default 0 :min 0 :unit "m"
              :description "Linearer Nebel: bis hier klar (hat Vorrang vor distance, solange end größer ist)."}
             {:name "end" :kind :number :default 0 :min 0 :unit "m"
              :description "Linearer Nebel: ab hier nichts mehr zu sehen; nicht größer als start schaltet ab."}
             {:name "color" :kind :color :default [-1 -1 -1] :min -1 :unset true
              :description "Eigene Farbe des Dunsts (linear), auch mit Himmel; -1,-1,-1 (Vorgabe): Horizont, ohne Himmel der Hintergrund. Ohne Wirkung mit Atmosphäre earth."}]}
   {:name "volumetric-fog" :group :fog :description "Volumetrischer Nebel, der Licht sichtbar macht (halbe Auflösung)."
    :fields [{:name "density" :kind :number :default 0 :min 0 :description "Dichte je Meter; 0 aus, 0.02 leichter Dunst."}
             {:name "reach" :kind :number :default 80 :above 0 :unit "m" :description "Bis hierhin gerechnet."}
             {:name "forward" :kind :number :default 0.6 :above 0 :max 0.9
              :description "Wie stark der Dunst zur Sonne hin streut."}]}
   {:name "reflections" :group :light :description "Spiegelungen im Bildraum auf glatten Flächen."
    :fields [{:name "strength" :kind :number :default 0 :min 0 :max 2 :description "0 aus; Reflexionsproben wirken auch dann."}
             {:name "reach" :kind :number :default 40 :above 0 :unit "m"
              :description "Entfernung, bis zu der ein Spiegelstrahl sucht."}
             {:name "refine" :kind :boolean :default false
              :description "Fünf Halbierungen nach dem Treffer: schärfere Trefferlage."}]}
   {:name "atmosphere" :group :sky :description "Erdatmosphäre als Himmel statt des prozeduralen Verlaufs."
    :fields [{:name "mode" :kind :enum :default "off" :choices ["off" "earth"]
              :description "off: prozeduraler Himmel; earth: gestreutes Himmelslicht."}
             {:name "aerosol" :kind :number :default 1 :min 0 :max 10 :description "Anteil der Aerosole."}]}
   {:name "bloom" :group :exposure :description "Leuchten heller Stellen."
    :fields [{:name "strength" :kind :number :default 0.6 :min 0 :description "Stärke; 0 aus."}
             {:name "threshold" :kind :number :default 1 :above 0
              :description "Ab dieser Helligkeit nach der Belichtung (ohne die anpassende)."}]}
   {:name "tone-mapping" :group :exposure :description "Tonwertkurve."
    :fields [{:name "curve" :kind :enum :default "neutral" :choices ["none" "neutral" "filmic" "agx"]
              :description "none schneidet bei 1 ab, neutral rollt Helles weich aus, filmic wie Film, agx nach Weiß."}
             {:name "look" :kind :enum :default "none" :choices ["none" "punchy" "base-contrast"]
              :description "Nur bei agx."}]}
   {:name "exposure" :group :exposure :description "Belichtung vor der Tonwertkurve."
    :fields [{:name "factor" :kind :number :default 1 :min 0 :description "Faktor auf alle Helligkeiten."}
             {:name "compensation" :kind :number :default 0 :min -16 :max 16 :unit "EV"
              :description "Zusätzlicher Faktor 2^EV auf Szene und Leuchten."}
             {:name "auto" :kind :boolean :default false
              :description "Anpassende Belichtung wie beim Auge; factor wirkt dann als Korrektur."}
             {:name "least" :kind :number :default 0.3 :above 0 :description "Kleinster Faktor der anpassenden Belichtung."}
             {:name "most" :kind :number :default 8 :above 0
              :description "Größter Faktor; nicht kleiner als least (sonst gilt least)."}
             {:name "adapt" :kind :boolean :default false
              :description "Zweiter Weg der Automatik: getrennte Hell-/Dunkelzeiten, Messart und EV-Grenzen."}
             {:name "brighten" :kind :number :default 0.5 :min 0 :max 60 :unit "s"
              :description "Zeit, in der sich das Auge an mehr Licht gewöhnt."}
             {:name "darken" :kind :number :default 3 :min 0 :max 60 :unit "s"
              :description "Zeit, in der sich das Auge an weniger Licht gewöhnt."}
             {:name "min-ev" :kind :number :default -12 :min -24 :max 24 :unit "EV"
              :description "Kleinste Korrektur der Adaption."}
             {:name "max-ev" :kind :number :default 20 :min -24 :max 24 :unit "EV"
              :description "Größte Korrektur der Adaption."}
             {:name "metering" :kind :enum :default "percentile" :choices ["percentile" "mean"]
              :description "percentile: mittlere Helligkeit zwischen low und high; mean: alle Felder."}
             {:name "low" :kind :number :default 0.3 :min 0 :max 1 :description "Unterer Anteil der Messfelder."}
             {:name "high" :kind :number :default 0.9 :min 0 :max 1 :description "Oberer Anteil der Messfelder."}]}
   {:name "color" :group :color :description "Farbkorrektur nach der Tonwertkurve."
    :fields [{:name "temperature" :kind :number :default 6500 :min 2000 :max 12000 :unit "K"
              :description "Angenommener Weißpunkt; 6500 neutral."}
             {:name "tint" :kind :number :default 0 :min -1 :max 1 :description "Tönung grün/magenta."}
             {:name "contrast" :kind :number :default 1 :min 0 :max 2 :description "Kontrast um 0,18; 1 neutral."}
             {:name "saturation" :kind :number :default 1 :min 0 :max 2 :description "Sättigung; 1 neutral."}
             {:name "lift" :kind :vector :default [0 0 0] :min -1 :max 1 :description "Lift je Kanal."}
             {:name "gamma" :kind :vector :default [1 1 1] :min 0.1 :max 4 :description "Gamma je Kanal."}
             {:name "gain" :kind :vector :default [1 1 1] :min 0 :max 4 :description "Gain je Kanal."}
             {:name "lut" :kind :path :default ""
              :description "SDR-Look als .cube- oder PNG-Streifen (Pfad wie bei Assets); leer: keiner."}
             {:name "lut-strength" :kind :number :default 1 :min 0 :max 1 :description "Wie stark der Look wirkt."}]}
   {:name "lens" :group :lens :description "Linseneffekte des Hauptbilds."
    :fields [{:name "dirt" :kind :path :default ""
              :description "Maske des Linsendrecks (Bild, Pfad wie bei Assets); leer: keiner."}
             {:name "dirt-strength" :kind :number :default 0 :min 0 :max 2
              :description "Wie stark der Dreck das Leuchten färbt; wirkt nur mit Leuchten."}
             {:name "glare" :kind :number :default 0 :min 0 :max 1
              :description "Dauerblendung: Schleier um sichtbare Lichtquellen."}]}
   {:name "vignette" :group :lens :description "Dunkler oder farbiger Bildrand."
    :fields [{:name "strength" :kind :number :default 0 :min 0 :max 1 :description "0 aus."}
             {:name "inner" :kind :number :default 0.5 :min 0 :max 2 :description "Radius, ab dem der Rand beginnt (Ecke 1)."}
             {:name "outer" :kind :number :default 1 :min 0 :max 2 :description "Radius der vollen Randfarbe; größer als inner."}
             {:name "color" :kind :color :default [0 0 0] :min 0 :max 1 :description "Randfarbe (linear)."}]}
   {:name "film-grain" :group :lens :description "Filmkorn im Hauptbild."
    :fields [{:name "strength" :kind :number :default 0 :min 0 :max 1 :description "0 aus."}
             {:name "size" :kind :number :default 1 :min 1 :max 4 :unit "Bildpunkte" :description "Korngröße."}
             {:name "color" :kind :number :default 0 :min 0 :max 1 :description "Anteil farbigen Rauschens."}]}
   {:name "chromatic-aberration" :group :lens :description "Radialer Farbversatz im Hauptbild."
    :fields [{:name "strength" :kind :number :default 0 :min 0 :max 1 :description "0 aus."}]}])

;; Gruppen für Oberflächen (Editorreiter): je Gruppe die Einträge in der Folge, in der ein Inspektor
;; sie zeigt; jeder Eintrag nennt seine Gruppe (:group). Die Datei schreibt weiter in der Folge von entries. Die
;; Namen für Menschen stehen in den Sprachdateien (env.group.<gruppe>, env.<eintrag>, env.<eintrag>.<feld>).
(local groups
  [{:name "light" :entries ["sun" "ambient" "reflections"]}
   {:name "sky" :entries ["sky" "atmosphere" "background"]}
   {:name "weather" :entries ["clouds" "wind" "weather"]}
   {:name "fog" :entries ["fog" "volumetric-fog"]}
   {:name "exposure" :entries ["exposure" "tone-mapping" "bloom"]}
   {:name "color" :entries ["color"]}
   {:name "lens" :entries ["lens" "vignette" "film-grain" "chromatic-aberration"]}])

(local by-name {})
(each [_ entry (ipairs entries)]
  (tset by-name entry.name entry)
  (set entry.by-name {})
  (each [_ field (ipairs entry.fields)]
    (tset entry.by-name field.name field)))

(fn field-of [entry-name field-name]
  "Das Feld des Schemas oder nil."
  (let [entry (. by-name entry-name)]
    (and entry (. entry.by-name field-name))))

(fn width [field]
  "Wie viele Zahlen der Wert hat: 3 für Farben und Vektoren, 2 für Paare, sonst 1."
  (if (or (= field.kind :color) (= field.kind :vector)) 3
      (= field.kind :pair) 2
      1))

(fn number-problem [field x]
  "Grund, warum x kein Wert des Felds ist, oder nil. Verglichen wird wie in der Engine: nach Rundung auf float,
  sonst gälte ein Wert hier als gültig, den der native Setzer nach der Umwandlung ablehnt."
  (if (not (finite? x)) "keine endliche Zahl"
      (let [v (as-float x)]
        (if (and field.min (< v (as-float field.min))) (.. "kleiner als " field.min)
            (and field.above (<= v (as-float field.above))) (.. "nicht größer als " field.above)
            (and field.max (> v (as-float field.max))) (.. "größer als " field.max)))))

(fn value-problem [field a b c]
  "Grund, warum a (bei drei Zahlen a b c) kein Wert des Felds ist, oder nil."
  (case field.kind
    :boolean (when (not= (type a) :boolean) "kein Wahrheitswert")
    :enum (if (not= (type a) :string) "kein Wort"
              (do (var known false)
                  (each [_ choice (ipairs field.choices)] (when (= choice a) (set known true)))
                  (when (not known) (.. "keins von " (table.concat field.choices ", ")))))
    :path (if (not= (type a) :string) "kein Pfad"
              (a:find "%s") "Pfad mit Leerzeichen")
    :number (number-problem field a)
    :pair (or (number-problem field a) (number-problem field b))
    _ (or (number-problem field a) (number-problem field b) (number-problem field c))))

(fn entry-problem [entry record]
  "Was über die Felder hinweg nicht stimmt, oder nil (record: Feld -> Wert des Eintrags). Verglichen wird wie der
  native Setzer: nach Rundung auf float (0.99999999 und 1 sind dort beide 1)."
  (case entry.name
    ;; Die Farbe des Dunsts ist entweder ganz -1 (keine eigene) oder jede Zahl mindestens 0.
    "fog" (let [c record.color a (as-float (. c 1)) b (as-float (. c 2)) d (as-float (. c 3))]
            (when (and (or (< a 0) (< b 0) (< d 0)) (not (and (= a -1) (= b -1) (= d -1))))
              "color: entweder -1,-1,-1 (keine eigene Farbe) oder drei Zahlen ab 0"))
    "vignette" (when (>= (as-float record.inner) (as-float record.outer)) "outer muss größer als inner sein")
    "exposure" (or (when (> (as-float (. record "min-ev")) (as-float (. record "max-ev")))
                     "min-ev darf nicht größer als max-ev sein")
                   (when (< (- (as-float record.high) (as-float record.low)) (as-float 0.01))
                     "high muss mindestens 0.01 über low liegen"))))

(fn copy-value [v]
  (if (= (type v) :table)
      (let [out []]
        (each [_ x (ipairs v)] (table.insert out x))
        out)
      v))

(fn defaults []
  "Alle Werte der Vorgabe: Eintrag -> Feld -> Wert (Vektoren als neue Listen)."
  (let [all {}]
    (each [_ entry (ipairs entries)]
      (let [record {}]
        (each [_ field (ipairs entry.fields)]
          (tset record field.name (copy-value field.default)))
        (tset all entry.name record)))
    all))

(fn copy [all]
  "Eine tiefe Kopie aller Werte."
  (let [out {}]
    (each [name record (pairs all)]
      (let [r {}]
        (each [field v (pairs record)] (tset r field (copy-value v)))
        (tset out name r)))
    out))

(fn settle [entry record]
  "Bringt einen Eintrag in die Form, die die Engine hält: linearer Nebel mit end <= start ist aus, most nicht kleiner
  als least, eine Sonnenrichtung der Länge null wird die Vorgabe (die Engine ließe sie liegen und behielte die
  vorige). So stimmt das, was die Schicht sich merkt, mit dem, was die Engine daraus macht."
  (case entry.name
    "fog" (when (<= (as-float record.end) (as-float record.start)) (set record.start 0) (set record.end 0))
    "exposure" (when (< (as-float record.most) (as-float record.least)) (set record.most record.least))
    "sun" (let [d record.direction]
            (when (= 0 (+ (* (. d 1) (. d 1)) (* (. d 2) (. d 2)) (* (. d 3) (. d 3))))
              (let [fallback (. by-name "sun" :by-name "direction" :default)]
                (for [i 1 3] (tset d i (. fallback i))))))))

(fn parse-value [field text]
  "Den Text eines Werts in den Wert des Felds (nil und Grund bei Fehler)."
  (case field.kind
    :boolean (if (= text "true") true (= text "false") false (values nil "kein Wahrheitswert (true oder false)"))
    :enum text
    :path text
    :number (let [x (tonumber text)] (if x x (values nil "keine Zahl")))
    :pair (let [(a b rest) (text:match "^([^,]+),([^,]+)(.*)$")]
            (if (or (not a) (not= rest "")) (values nil "keine zwei Zahlen mit Komma")
                (let [x (tonumber a) y (tonumber b)]
                  (if (and x y) [x y] (values nil "keine zwei Zahlen mit Komma")))))
    _ (let [(a b c rest) (text:match "^([^,]+),([^,]+),([^,]+)(.*)$")]
        (if (or (not a) (not= rest "")) (values nil "keine drei Zahlen mit Komma")
            (let [x (tonumber a) y (tonumber b) z (tonumber c)]
              (if (and x y z) [x y z] (values nil "keine drei Zahlen mit Komma")))))))

(fn check-field [field value]
  (if (= (type value) :table)
      (value-problem field (. value 1) (. value 2) (. value 3))
      (value-problem field value)))

(fn words-of [line]
  "Die Wörter einer Zeile ohne Kommentar."
  (let [words []]
    (each [word (line:gmatch "%S+") &until (= (word:sub 1 1) "#")]
      (table.insert words word))
    words))

(fn read-environment [text source]
  "Liest den Text einer Umgebungsdatei. Liefert die vollständigen Werte (Eintrag -> Feld -> Wert, Ungenanntes mit
  Vorgabe) und die Tabelle der genannten Felder (Eintrag -> Feld -> true), oder nil und „quelle:zeile: Grund“."
  (let [name (or source "Umgebung")
        result (defaults)
        named {}]
    (var problem nil)
    (var header false)
    (var number 0)
    (fn fail [why] (when (not problem) (set problem (.. name ":" number ": " why))))
    (if (> (length text) MAX-BYTES)
        (values nil (.. name ": größer als " MAX-BYTES " Bytes"))
        (do
          (each [line (: (.. text "\n") :gmatch "([^\n]*)\n") &until problem]
            (set number (+ number 1))
            (let [words (words-of (line:gsub "\r$" ""))]
              (when (> (length words) 0)
                (if (not header)
                    (if (and (= (. words 1) "environment") (= (. words 2) "1") (= (length words) 2))
                        (set header true)
                        (fail "erste Zeile muss „environment 1“ sein"))
                    (let [entry (. by-name (. words 1))]
                      (if (not entry) (fail (.. "unbekannter Eintrag " (. words 1)))
                          (. named entry.name) (fail (.. "Eintrag " entry.name " zweimal"))
                          (let [record (. result entry.name)
                                seen {}]
                            (tset named entry.name seen)
                            (for [i 2 (length words) &until problem]
                              (let [(key raw) (: (. words i) :match "^([^=]+)=(.+)$")
                                    field (and key (. entry.by-name key))]
                                (if (not key) (fail (.. "„" (. words i) "“ ist kein feld=wert"))
                                    (not field) (fail (.. entry.name ": unbekanntes Feld " key))
                                    (. seen key) (fail (.. entry.name "." key " zweimal"))
                                    (let [(value why) (parse-value field raw)
                                          why (or why (check-field field value))]
                                      (if why (fail (.. entry.name "." key ": " why))
                                          (do (tset seen key true) (tset record key value)))))))
                            (when (not problem)
                              (let [why (entry-problem entry record)]
                                (if why (fail (.. entry.name ": " why)) (settle entry record)))))))))))
          (when (and (not problem) (not header))
            (set number 1)
            (fail "erste Zeile muss „environment 1“ sein"))
          (if problem (values nil problem) (values result named))))))

(fn same-value? [a b]
  (if (= (type a) :table)
      (and (= (. a 1) (. b 1)) (= (. a 2) (. b 2)) (= (. a 3) (. b 3)))
      (= a b)))

(fn write-value [field value]
  (case field.kind
    :boolean (if value "true" "false")
    :enum value
    :path value
    :number (format-number value)
    :pair (.. (format-number (. value 1)) "," (format-number (. value 2)))
    _ (.. (format-number (. value 1)) "," (format-number (. value 2)) "," (format-number (. value 3)))))

(fn write-environment [all]
  "Text einer Umgebungsdatei, die genau die Werte all ergibt: je Eintrag in Schemafolge eine Zeile mit den Feldern, die von
  der Vorgabe abweichen; Einträge ganz in der Vorgabe fehlen."
  (let [lines ["environment 1"]]
    (each [_ entry (ipairs entries)]
      (let [record (. all entry.name)
            words [entry.name]]
        (when record
          (each [_ field (ipairs entry.fields)]
            (let [v (. record field.name)]
              (when (and (not= v nil) (not (same-value? v field.default)))
                (table.insert words (.. field.name "=" (write-value field v)))))))
        (when (> (length words) 1) (table.insert lines (table.concat words " ")))))
    (.. (table.concat lines "\n") "\n")))

(fn read-file [path source]
  "Liest und prüft eine Umgebungsdatei (wie read-environment; source nennt die Datei in Meldungen)."
  (let [file (io.open path :rb)]
    (if (not file)
        (values nil (.. (or source path) ": nicht lesbar"))
        (let [text (file:read (+ MAX-BYTES 1))]
          (file:close)
          (read-environment (or text "") (or source path))))))

{: entries : groups : by-name : field-of : width : value-problem : check-field : entry-problem : settle : defaults : copy
 : same-value? : read-environment : write-environment : read-file :value-text write-value :parse-value parse-value
 :max-bytes MAX-BYTES}
