;; Nachbesserungen an Abläufen als Text: <Quelle>.clips neben der Datei, die die Abläufe enthält (walker.glb →
;; walker.clips, mensch.glb → mensch.clips), ohne Engine. Wie die Animation-Reiter der Import-Einstellungen in Unity
;; oder die Slices in Godot, aber nur mit den Abweichungen vom Original der glb; ohne Datei gilt das Original.
;; Gefunden ohne Angabe (clip_files.fnl), gilt für jedes Modell, das die Datei nutzt, angewandt einmal an der Quelle vor
;; der Zuordnung (src/scene/clip_edits.f90).
;;
;;   clips 1
;;   clip Gehen
;;     trim start=0.04 end=1.04          # Sekunden im Original; davor und danach fällt weg
;;     root node=Becken motion=xz        # der Weg des Beckens in x und z kommt aus der Pose (läuft am Ort)
;;     pace natural=1.4                  # für dieses Tempo in m/s gemacht (ohne Zeile aus der Wegspur)
;;     loop seam=0.08                    # die letzten 0,08 s blenden auf den Anfang über
;;     speed factor=1.1                  # 1,1-mal so schnell
;;     event Schritt at=0.25             # ein neues Ereignis
;;     event Schritt#2 at=0.77           # das zweite Ereignis „Schritt“ der glb, verschoben
;;     event Kratzen#1 off=true          # ein Ereignis der glb abgeschaltet
;;   clip "Gehen Schleife" source=Gehen  # abgeleiteter Ablauf: neuer Name, Felder erben von Gehen samt Nachbesserung
;;     trim start=0.30 end=1.04
;;   clip "Gehen gespiegelt" source=Gehen
;;     mirror axis=x                     # gespiegelt an x = 0 (nur abgeleitet; erbt nicht)
;;   mirror-names .L=.R Links=Rechts " L = R "   # Namensregeln der Datei (ersetzen die eingebauten), einmal
;;   clip Gehen
;;     offset Kopf rotation=0,0,-3       # Versatz über den ganzen Ablauf (Grad x,y,z wie transform.rotation)
;;     key Rumpf at=0.5 rotation=0,6,0   # Schlüssel eines Versatzes (dazwischen Slerp, außen gehalten)
;;     curve weight at=0.25 value=1      # Schlüssel einer Wertkurve (dazwischen linear, außen gehalten)
;;
;; Zeilenstil wie .model und .scene (text_lines.fnl): `#` beginnt einen Kommentar am Wortanfang (in Schritt#2 nicht),
;; Unverändertes schreibt write-text bytegleich zurück. Zeiten von loop und event gelten in Sekunden des geschnittenen
;; Ablaufs bei Tempo 1. Bauart ist ein Fehler (nil und „datei:zeile: Grund“): Kopf, eine Zeile oder ein Ereignis Name#n
;; zweimal im selben Ablauf, ein Ablauf zweimal, Verweise im Kreis. Unbekannte Zeilen und Felder und falsche Werte sind
;; Meldungen (document.problems), sie wirken nicht, der Text bleibt stehen. Alle Änderungen über das Journal.
(local {:put jput :insert jinsert :remove jremove} (require :journal))
(local {: finite? : format-number : skip-space : lex : bare-word : plain-text : control? : encode : bare? : quoted}
       (require :text_lines))

(local version 1)
(local limits {:bytes (* 256 1024) :line 4096 :lines 4096 :problems 100})
;; Zwei Werte gelten als gleich (settle: keine Abweichung vom Original), wenn sie sich um weniger unterscheiden.
(local SAME 1e-4)
;; Die Engine führt Zeiten von Wertkurven als real(c_float) (animation.f90, API api_models.f90). Zwei Zeiten, die der
;; Leser auseinanderhält (>= SAME), die aber auf dieselbe c_float fallen, verlören in der Engine still einen der
;; Schlüssel (4096 und 4096.0002 sind beide 4096,0f). Solche Paare lehnt der Leser mit Meldung ab; die Genauigkeit der
;; Engine bleibt damit Bit für Bit erhalten (nicht c_double: eine feinere Rechnung änderte die Bilder bestehender
;; Animationen).
(local ffi (require :ffi))

(fn single [x]
  "Eine Zahl, wie die Engine sie als real(c_float) liest."
  (tonumber (ffi.cast :float x)))

(fn same-engine-time? [a b]
  "Ob zwei verschiedene Zeiten des Lesers für die Engine dieselbe Zeit sind."
  (= (single a) (single b)))

;; Zwei Zeiten, die der Kern als dieselbe gilt (real(c_float), END_TOLERANCE wie clip_edits.f90), gelten auch hier als
;; dieselbe, wenn sie aus verschiedenen Schichten kommen (geerbt gegen eigen): Der Kern legt sie zusammen (set_curves).
;; Innerhalb einer Schicht trennt der Leser die Zeiten in doppelter Genauigkeit (SAME; der Kern wirft dort nichts weg).
;; Dieselbe schichtbezogene Regel gilt im Kurvenfenster des Editors und im Kern, damit Fenster und Laufzeit dieselbe
;; Folge zeigen.
(local END-TOLERANCE 1e-4)

(fn same-inherited-time? [a b]
  "Ob der Kern zwei Zeiten über eine Schichtgrenze hinweg für dieselbe hält: abs(a - b) < END_TOLERANCE wie in
  set_curves, Zeiten, Differenz und Schwelle in real(c_float). Die Schwelle als Double (1e-4) hielte 0 und
  0.0001 für dieselbe Zeit, der Kern (1e-4 als c_float, strenges <) nicht."
  (< (single (math.abs (- (single a) (single b)))) (single END-TOLERANCE)))

;; Zähler für die Prüfung des Aufwands (recheck-curves: Nachschlagen je Zeile, nicht Paare).
(local stats {:recheck-lookups 0})

;; Die Zeilen eines Ablaufs in fester Folge (auch die, in der ein Befehl sie einfügt) mit ihren Feldern.
(local ITEMS
  [{:name "trim"
    :fields [{:name "start" :type :number :min 0 :step 0.01 :unit "s"}
             {:name "end" :type :number :min 0 :step 0.01 :unit "s"}]}
   ;; Wurzelbewegung. node ist Pflicht (ein Knoten im Gerüst der Quelle; prüft die Engine), motion die Achsen, deren
   ;; Weg aus der Pose kommt, turn=y die Gier um die Hochachse; ohne motion und turn nur die Wegspur für Abfragen.
   {:name "root"
    :fields [{:name "node" :type :string}
             {:name "motion" :type :choice :words ["none" "x" "z" "xz" "y" "xyz"]}
             {:name "turn" :type :choice :words ["none" "y"]}]}
   ;; Spiegeln an x = 0, nur in abgeleiteten Abläufen (source=); erbt nicht (gespiegelt aus gespiegelt wäre das
   ;; Original). Andere Achsen gibt es nicht.
   {:name "mirror"
    :fields [{:name "axis" :type :choice :words ["x"]}]}
   {:name "pace"
    :fields [{:name "natural" :type :number :min 0.01 :max 100 :step 0.01 :unit "m/s"}]}
   ;; Versatz eines Knotens (Wort nach offset/key: der Knoten). Drehung in Grad um x, y, z wie transform.rotation
   ;; (Ry · Rx · Rz, im eigenen Raum des Knotens), Ort in Metern (Raum des Elternknotens), beides zum Ablauf dazu.
   {:name "offset" :named true
    :fields [{:name "rotation" :type :triple :min -180 :max 180 :unit "°"}
             {:name "position" :type :triple :min -100 :max 100 :unit "m"}]}
   {:name "key" :named true
    :fields [{:name "at" :type :number :min 0 :step 0.01 :unit "s"}
             {:name "rotation" :type :triple :min -180 :max 180 :unit "°"}
             {:name "position" :type :triple :min -100 :max 100 :unit "m"}]}
   ;; Schlüssel einer Wertkurve (Wort nach curve: der Name, wie ein Parameter des Animationsgraphen: ohne
   ;; Leerraum und ohne . = | , " # *, nicht mit Ziffer oder - vorn). Zeit wie event, Wert eine Zahl.
   ;; tangent= braucht slope= (free) oder in= und out= (broken); ohne Angabe bleibt der Abschnitt
   ;; linear. Steigungen in Werteinheiten je Sekunde, wie die Tangenten einer .timeline.
   {:name "curve" :named true
    :fields [{:name "at" :type :number :min 0 :step 0.01 :unit "s"}
             {:name "value" :type :number :min -1000000 :max 1000000 :step 0.01}
             {:name "tangent" :type :choice :words ["auto" "flat" "free" "broken"]}
             {:name "slope" :type :number :min -1000000 :max 1000000 :step 0.01}
             {:name "in" :type :number :min -1000000 :max 1000000 :step 0.01}
             {:name "out" :type :number :min -1000000 :max 1000000 :step 0.01}]}
   {:name "loop"
    :fields [{:name "seam" :type :number :min 0.001 :max 60 :step 0.01 :unit "s"}]}
   {:name "speed"
    :fields [{:name "factor" :type :number :min 0.01 :max 100 :step 0.01}]}
   {:name "event" :named true
    :fields [{:name "at" :type :number :min 0 :step 0.01 :unit "s"}
             {:name "off" :type :boolean}]}])

(local by-item {})
(each [rank spec (ipairs ITEMS)]
  (set spec.rank rank)
  (tset by-item spec.name spec)
  (set spec.by-field {})
  (each [_ field (ipairs spec.fields)] (tset spec.by-field field.name field)))

(local SOURCE-FIELD {:name "source" :type :string})

;;; Werte

(fn typed [field text]
  "Der Wert eines Felds aus seinem Text oder nil und der Grund."
  (case field.type
    :boolean (if (= text "true") true (= text "false") false (values nil "erwartet true oder false"))
    :string (if (= text "") (values nil "erwartet einen Namen") text)
    :choice (if (accumulate [found false _ word (ipairs field.words)] (or found (= word text))) text
                (values nil (.. "erwartet " (table.concat field.words ", "))))
    ;; Drei Zahlen durch Komma (0,0,-3), je in den Grenzen des Felds.
    :triple (let [parts (icollect [piece (string.gmatch (.. text ",") "([^,]*),")] piece)
                  numbers (icollect [_ piece (ipairs parts)] (tonumber piece))]
              (if (or (not= (length parts) 3) (not= (length numbers) 3)
                      (not (accumulate [ok true _ n (ipairs numbers)] (and ok (finite? n)))))
                  (values nil "erwartet drei Zahlen x,y,z")
                  (and field.min (accumulate [low false _ n (ipairs numbers)] (or low (< n field.min))))
                  (values nil (.. "kleiner als " field.min))
                  (and field.max (accumulate [high false _ n (ipairs numbers)] (or high (> n field.max))))
                  (values nil (.. "größer als " field.max))
                  numbers))
    _ (let [number (tonumber text)]
        (if (not (and number (finite? number))) (values nil "erwartet eine Zahl")
            (and field.min (< number field.min)) (values nil (.. "kleiner als " field.min))
            (and field.max (> number field.max)) (values nil (.. "größer als " field.max))
            number))))

(fn triple-text [value]
  "Drei Zahlen als x,y,z (kürzeste Schreibweise, die dieselben Zahlen zurückliest), sonst nil."
  (when (and (= (type value) :table) (= (length value) 3))
    ;; Ein Wert, der keine endliche Zahl ist, gibt nil (Ablehnung), keinen Fehler.
    (let [texts (icollect [_ n (ipairs value)] (when (= (type n) :number) (format-number n)))]
      (when (and (= (length texts) 3) (= (length value) 3)) (table.concat texts ",")))))

(fn value-text [field value]
  (let [text (case (type value)
               :boolean (if value "true" "false")
               :number (format-number value)
               :string value
               :table (when (= field.type :triple) (triple-text value))
               _ nil)]
    (if (not text) (values nil (.. "Wert dieser Art gibt es nicht: " (tostring value)))
        (let [(ok reason) (typed field text)]
          (if (= ok nil) (values nil (.. field.name ": " reason)) text)))))

(fn split-event [text]
  "Name und Nummer eines Ereignisses: Schritt#2 → Schritt, 2; ohne Nummer 0 (ein neues Ereignis). Endet das Wort auf
  #Ziffern, ohne ein Ereignis der glb zu nennen (Schritt#0, #3), kommt als dritter Wert true: kein gültiger Name."
  (let [(name number) (text:match "^(.-)#(%d+)$")]
    (if (and name (not= name "") (> (tonumber number) 0)) (values name (tonumber number))
        name (values text 0 true)
        (values text 0))))

(fn curve-name? [text]
  "Ob text als Name einer Wertkurve taugt: dieselbe Regel wie für Parameter des Animationsgraphen
  (animgraph_text.name?), damit jede Kurve einen Parameter gleichen Namens treiben kann: nicht leer, kein Leerraum, keins
  von . = | , \" # * und kein Steuerzeichen, kein Anfang mit Ziffer oder -. Umlaute sind erlaubt. Auch
  kein @ (es trennt in den Einheiten des Inspektors Name und Zeit: curve Name@Zeit)."
  (and (= (type text) :string) (not= text "")
       (= nil (text:find "[%s%.=|,\"#%*%c@]"))
       (= nil (text:find "^[%d%-]"))))

(fn event-word [name ordinal]
  (if (and ordinal (> ordinal 0)) (.. name "#" ordinal) name))

(fn tangent-problem [tangent slope in out]
  "Grund, warum die Tangentenfelder einer Zeile curve nicht zusammenpassen, sonst nil. Wie die Prüfregeln der .timeline:
  auto und flat ohne Steigungen, free nur slope, broken in und out; ohne tangent= keine."
  (if (and (not tangent) (or slope in out)) "slope, in und out brauchen tangent="
      (and (or (= tangent "auto") (= tangent "flat")) (or slope in out))
      (.. "tangent=" tangent " nimmt kein slope, in oder out")
      (and (= tangent "free") (or (not slope) in out)) "tangent=free braucht slope und kein in oder out"
      (and (= tangent "broken") (or slope (not in) (not out))) "tangent=broken braucht in und out und kein slope"))

;;; Lesen

(fn fail [reading reason]
  (error {:clips-error (.. reading.name ":" reading.number ": " reason)}))

(fn note-problem [reading reason]
  (let [document reading.document]
    (set document.problem-count (+ document.problem-count 1))
    (when (<= document.problem-count reading.limits.problems)
      (table.insert document.problems (.. reading.name ":" reading.number ": " reason)))))

(fn split-field [token]
  (let [raw token.raw
        equals (raw:find "=" 1 true)]
    (when (and equals (> equals 1) (not= (raw:byte 1) 34))
      (values (raw:sub 1 (- equals 1)) (or token.quoted (raw:sub (+ equals 1)))))))

(fn parts-of [tokens]
  (icollect [_ token (ipairs tokens)]
    (let [(key value) (split-field token)]
      (if key {:sep token.sep :raw token.raw : key : value}
          {:sep token.sep :raw token.raw :value (plain-text token)}))))

(fn field-of [line key]
  (var found nil)
  (each [_ part (ipairs line.parts) &until found]
    (when (= part.key key) (set found part)))
  found)

(fn bad-tangent-field? [line]
  "Ob eines der Tangentenfelder einer Zeile curve einen falschen Wert trägt (schon gemeldet); dann wirkt die Zeile
  nicht, wie bei einem falschen at oder value."
  (accumulate [bad false _ field (ipairs ["tangent" "slope" "in" "out"]) &until bad]
    (let [part (field-of line field)] (and part part.bad))))

(fn check-fields [reading line spec first label]
  "Prüft die Felder ab dem Wort first: bekannt, einmal, Wert passend; ein falscher Wert wird markiert (wirkt nicht)."
  (let [seen {}]
    (each [index part (ipairs line.parts)]
      (when (>= index first)
        (if (not part.key) (note-problem reading (.. label ": Wort " part.raw " ohne Feld"))
            (do
              (when (. seen part.key) (fail reading (.. "Feld " part.key " steht zweimal in der Zeile")))
              (tset seen part.key true)
              (let [field (. spec.by-field part.key)]
                (if (not field)
                    (do (set part.bad true) (note-problem reading (.. label ": Feld " part.key " gibt es nicht")))
                    (let [(value reason) (typed field part.value)]
                      (when (= value nil)
                        (set part.bad true)
                        (note-problem reading (.. label "." part.key ": " reason))))))))))))

(fn written [line key]
  "Der gelesene Wert eines Felds der Zeile oder nil (fehlt oder falsch)."
  (let [part (and line (field-of line key))
        spec (and line (if (= line.kind :clip) {:by-field {:source SOURCE-FIELD}} (. by-item line.name)))
        field (and part spec (. spec.by-field key))]
    (when (and part field (not part.bad)) (pick-values 1 (typed field part.value)))))

(fn curve-line-problem [line]
  "Grund, warum eine Zeile curve nach ihrem jetzigen Stand nicht wirkt, nach denselben Regeln, nach denen der Leser sie
  beurteilt: Name, zusammenpassende Tangentenfelder, lesbare Zahl in jedem Feld, at und value. nil, wenn sie wirkt;
  :silent für ein Feld, das check-fields schon gemeldet hat. Leser und Befehle (recheck-curves) teilen diese Prüfung;
  ein Befehl wie set-tangent, der eine Zeile repariert, nimmt ihr damit das alte bad (sonst ließe sich tangent=free ohne
  slope mit dem gültigen Befehl nicht richten)."
  (let [problem (tangent-problem (written line "tangent") (written line "slope") (written line "in")
                                 (written line "out"))]
    (if (not (curve-name? line.curve))
        (.. "curve " (tostring line.curve) ": Name mit Leerraum oder einem von . = | , \" # * @ oder mit Ziffer vorn; die Zeile wirkt nicht")
        problem (.. "curve " (tostring line.curve) ": " problem "; die Zeile wirkt nicht")
        (bad-tangent-field? line) :silent
        (or (= nil (written line "at")) (= nil (written line "value")))
        (.. "curve " (tostring line.curve) ": ein Schlüssel braucht at und value; die Zeile wirkt nicht"))))

(fn curve-line-bad? [line]
  "Ob eine Zeile curve nicht wirkt (curve-line-problem)."
  (when (curve-line-problem line) true))

(fn tangent-of [line]
  "Art und Steigungen einer Zeile curve, wie der Leser sie annimmt ({:tangent :slope :in :out}),
  oder nil ohne Tangentenfelder oder wenn sie nicht zusammenpassen."
  (let [tangent (written line "tangent")
        slope (written line "slope")
        in (written line "in")
        out (written line "out")]
    (if (tangent-problem tangent slope in out) nil
        (= tangent "auto") {:tangent "auto"}
        (= tangent "flat") {:tangent "flat"}
        (= tangent "free") {:tangent "free" :slope slope}
        (= tangent "broken") {:tangent "broken" :in in :out out}
        nil)))

(fn read-clip [reading line]
  (let [document reading.document
        name-part (. line.parts 2)
        name (and name-part (not name-part.key) name-part.value)]
    (when (not name) (fail reading "erwartet clip <Name>"))
    (when (. document.clip-lines name) (fail reading (.. "Ablauf " name " steht zweimal")))
    (set line.kind :clip)
    (set line.clip name)
    (tset document.clip-lines name line)
    (set reading.clip line)
    (set reading.seen {})
    (check-fields reading line {:by-field {:source SOURCE-FIELD}} 3 (.. "clip " name))
    (let [source (written line "source")]
      (when (= source name) (fail reading (.. "Ablauf " name " nennt sich selbst als source"))))))

(fn read-item [reading line word]
  (let [spec (. by-item word)
        owner reading.clip]
    (if (not owner)
        (do (set line.kind :unknown)
            (note-problem reading (.. word ": steht vor der ersten Zeile clip; wirkt nicht")))
        (not spec)
        (do (set line.kind :unknown)
            (note-problem reading (.. "Zeile " word " kennt der Leser nicht; der Text bleibt stehen")))
        (or (= word "offset") (= word "key"))
        (let [name-part (. line.parts 2)
              node (and name-part (not name-part.key) name-part.value)]
          (when (not node) (fail reading (.. "erwartet " word " <Knoten>")))
          (set line.kind :item)
          (set line.name word)
          (set line.node node)
          (set line.clip owner.clip)
          (check-fields reading line spec 3 (.. word " " node))
          (if (= word "offset")
              (let [seen-key (.. "offset " node)]
                (when (. reading.seen seen-key) (fail reading (.. "Zeile offset " node " steht zweimal in " owner.clip)))
                (tset reading.seen seen-key true)
                (when (and (= (field-of line "rotation") nil) (= (field-of line "position") nil))
                  (note-problem reading (.. "offset " node ": ohne rotation oder position ändert die Zeile nichts"))))
              (let [at (written line "at")
                    seen-key (.. "key " node)
                    times (or (. reading.seen seen-key) [])]
                (if (= at nil)
                    (do (set line.bad true)
                        (note-problem reading (.. "key " node ": ein Schlüssel braucht at; die Zeile wirkt nicht")))
                    (do (each [_ other (ipairs times)]
                          (when (< (math.abs (- other at)) SAME)
                            (fail reading (.. "Schlüssel " node " bei " (format-number at) " steht zweimal in " owner.clip))))
                        (table.insert times at)
                        (tset reading.seen seen-key times))))))
        (= word "curve")
        (let [name-part (. line.parts 2)
              name (and name-part (not name-part.key) name-part.value)]
          (when (not name) (fail reading "erwartet curve <Name>"))
          (set line.kind :item)
          (set line.name word)
          (set line.curve name)
          (set line.clip owner.clip)
          (check-fields reading line spec 3 (.. "curve " name))
          (let [problem (curve-line-problem line)
                at (written line "at")
                seen-key (.. "curve " name)
                times (or (. reading.seen seen-key) [])
                ;; Zwei verschiedene Zeiten (>= SAME), die der Engine (real(c_float)) als dieselbe
                ;; gelten, verlören dort still einen Schlüssel: die spätere Zeile wirkt nicht, mit Meldung.
                ;; Nachgeschlagen unter der c_float wie in recheck-curves, nicht über alle Paare.
                singles (or (. reading.seen (.. "curve-single " name)) {})
                other (and at (. singles (single at)))
                near (and other (>= (math.abs (- other at)) SAME) other)]
            (if problem
                (do (set line.bad true)
                    (when (not= problem :silent) (note-problem reading problem)))
                near
                (do (set line.bad true)
                    (note-problem reading (.. "curve " name ": die Zeiten " (format-number near) " und " (format-number at)
                                              " gelten der Engine als dieselbe (einfache Genauigkeit); die Zeile wirkt nicht")))
                (do (each [_ other (ipairs times)]
                      (when (< (math.abs (- other at)) SAME)
                        (fail reading (.. "Schlüssel der Kurve " name " bei " (format-number at) " steht zweimal in " owner.clip))))
                    (table.insert times at)
                    (when (= other nil) (tset singles (single at) at))
                    (tset reading.seen (.. "curve-single " name) singles)
                    (tset reading.seen seen-key times)))))
        (= word "event")
        (let [name-part (. line.parts 2)
              text (and name-part (not name-part.key) name-part.value)]
          (when (not text) (fail reading "erwartet event <Name>"))
          (let [(name ordinal malformed) (split-event text)]
            (set line.kind :item)
            (set line.name word)
            (set line.event name)
            (set line.ordinal ordinal)
            (set line.clip owner.clip)
            (check-fields reading line spec 3 (.. "event " text))
            (when (> ordinal 0)
              (let [key (.. "event " text)]
                (when (. reading.seen key) (fail reading (.. "Ereignis " text " steht zweimal in " owner.clip)))
                (tset reading.seen key true)))
            (if malformed
                (do (set line.bad true)
                    (note-problem reading (.. "event " text ": Nummern zählen ab #1, ein neues Ereignis endet nicht auf #Ziffern; wirkt nicht")))
                (and (= ordinal 0) (= (written line "at") nil))
                (do (set line.bad true) (note-problem reading (.. "event " text ": ein neues Ereignis braucht at")))
                (and (= ordinal 0) (written line "off"))
                (do (set line.bad true) (note-problem reading (.. "event " text ": off gilt nur für Ereignisse der glb (Name#n)")))
                (and (> ordinal 0) (= (written line "at") nil) (not= (written line "off") true))
                (note-problem reading (.. "event " text ": ohne at oder off=true ändert die Zeile nichts")))))
        (do
          (when (. reading.seen word) (fail reading (.. "Zeile " word " steht zweimal in " owner.clip)))
          (tset reading.seen word true)
          (set line.kind :item)
          (set line.name word)
          (set line.clip owner.clip)
          (check-fields reading line spec 2 word)
          (when (= word "trim")
            (let [start (written line "start") finish (written line "end")]
              (when (and start finish (>= start finish))
                (set line.bad true)
                (note-problem reading "trim: start muss vor end liegen; die Zeile wirkt nicht"))))
          (when (and (= word "mirror") (not line.bad))
            (if (= (written owner "source") nil)
                (do (set line.bad true)
                    (note-problem reading "mirror gilt nur in einem abgeleiteten Ablauf (clip <Name> source=<Ablauf>); die Zeile wirkt nicht"))
                (= (written line "axis") nil)
                (do (set line.bad true) (note-problem reading "mirror: axis=x fehlt; die Zeile wirkt nicht"))))
          ;; Ein abgeleiteter Ablauf erbt den Knoten seiner Quelle (Feld für Feld wie trim).
          (when (and (= word "root") (= (written line "node") nil) (= (written owner "source") nil))
            (set line.bad true)
            (note-problem reading "root: node fehlt (der Knoten, dessen Weg aus der Pose kommt); die Zeile wirkt nicht"))))))

(fn names-pair [part]
  "Ein Paar der Zeile mirror-names aus einem Wort: a=b, a=\"b c\" oder \" L = R \" (am ersten = geteilt); sonst nil."
  (let [(a b) (if part.key (values part.key part.value)
                  (let [text (or part.value "")
                        cut (text:find "=" 1 true)]
                    (when cut (values (text:sub 1 (- cut 1)) (text:sub (+ cut 1))))))]
    (when (and a b (not= a "") (not= b "") (not= a b)) [a b])))

(fn read-mirror-names [reading line]
  "Zeile mirror-names a=b … auf Dateiebene (einmal): Namensregeln, die die eingebauten ersetzen."
  (let [document reading.document]
    (when document.mirror-line (fail reading "Zeile mirror-names steht zweimal"))
    (set line.kind :names)
    (set document.mirror-line line)
    (set reading.clip nil)
    (each [index part (ipairs line.parts)]
      (when (and (> index 1) (not (names-pair part)))
        (note-problem reading (.. "mirror-names: " part.raw " ist kein Paar links=rechts; wirkt nicht"))))))

(fn read-line [reading text ending]
  (let [document reading.document]
    (when (> (length text) reading.limits.line) (fail reading (.. "Zeile länger als " reading.limits.line " Bytes")))
    (when (control? text) (fail reading "Steuerzeichen in der Zeile"))
    (when (>= (length document.lines) reading.limits.lines) (fail reading (.. "mehr als " reading.limits.lines " Zeilen")))
    (let [head (text:byte (skip-space text 1))
          line {: text : ending :number reading.number}]
      (if (not head) (set line.kind :blank)
          (= head 35) (set line.kind :comment)
          (let [(indent tokens tail) (lex text)]
            (when (not indent) (fail reading tokens))
            (set line.indent indent)
            (set line.tail tail)
            (set line.parts (parts-of tokens))
            (let [word (bare-word (. tokens 1))]
              (if (not document.version)
                  (let [given (and (. tokens 2) (bare-word (. tokens 2)))
                        number (and given (given:find "^%d+$") (tonumber given))]
                    (when (not= word "clips") (fail reading "erwartet als erste Zeile clips 1"))
                    (when (not number) (fail reading "erwartet clips <Fassung>"))
                    (when (or (< number 1) (> number version))
                      (fail reading (.. "Fassung " given " kennt dieser Leser nicht (bis " version ")")))
                    (when (. tokens 3) (fail reading "hinter clips 1 steht nichts"))
                    (set document.version number)
                    (set line.kind :head))
                  (not word) (fail reading "erwartet einen Namen am Anfang der Zeile")
                  (= indent "")
                  (if (= word "clip") (read-clip reading line)
                      (= word "mirror-names") (read-mirror-names reading line)
                      (do (set line.kind :unknown)
                          (set reading.clip nil)
                          (note-problem reading (.. "Zeile " word " kennt der Leser nicht; der Text bleibt stehen"))))
                  (read-item reading line word)))))
      (table.insert document.lines line))))

(fn check-sources [document reading]
  "Verweise source= im Kreis sind ein Fehler; ein Verweis auf einen Ablauf, den die Datei nicht nennt, meint die glb."
  (each [_ line (ipairs document.lines)]
    (let [name line.clip
          seen {}]
      (when name (tset seen name true))
      (var at (and name (written line "source")))
      (while (and at (. document.clip-lines at))
        (when (. seen at)
          (set reading.number line.number)
          (fail reading (.. "source im Kreis: " name " → " (written line "source"))))
        (tset seen at true)
        (set at (written (. document.clip-lines at) "source"))))))

(fn mirrored? [document name]
  "Ob der Block des Ablaufs eine wirksame Zeile mirror nennt."
  (accumulate [found false _ line (ipairs document.lines) &until found]
    (and (= line.kind :item) (= line.clip name) (= line.name "mirror") (not line.bad))))

(fn check-mirrors [document reading]
  "mirror erbt nicht. Ein abgeleiteter Ablauf aus einer gespiegelten Quelle ohne eigene Zeile mirror ist
  ungespiegelt; die Meldung sagt es (eine eigene Zeile mirror axis=x spiegelt ihn wie die Quelle)."
  (each [_ line (ipairs document.lines)]
    (when (= line.kind :clip)
      (let [source (written line "source")]
        (when (and source (. document.clip-lines source) (mirrored? document source) (not (mirrored? document line.clip)))
          (set reading.number line.number)
          (note-problem reading (.. "clip " line.clip ": Quelle " source " ist gespiegelt, mirror erbt nicht; ohne eigene Zeile mirror axis=x bleibt er ungespiegelt (deren eigene offset/key meinen dann die gespiegelten Knochen und gelten hier ungespiegelt)")))))))

(fn parse [text name chosen]
  (let [document {: name :bom "" :lines [] :problems [] :problem-count 0 :ending "\n" :clip-lines {}}
        reading {: document : name :limits chosen :number 0}
        size (length text)]
    (when (> size chosen.bytes) (error {:clips-error (.. name ": größer als " chosen.bytes " Bytes")}))
    (var pos 1)
    (when (= (text:sub 1 3) "\239\187\191")
      (set document.bom "\239\187\191")
      (set pos 4))
    (while (<= pos size)
      (let [newline (text:find "\n" pos true)
            stop (or newline (+ size 1))
            crlf (and newline (> stop pos) (= (text:byte (- stop 1)) 13))
            finish (if crlf (- stop 2) (- stop 1))
            ending (if crlf "\r\n" newline "\n" "")]
        (set reading.number (+ reading.number 1))
        (when (and (= reading.number 1) (not= ending "")) (set document.ending ending))
        (read-line reading (text:sub pos finish) ending)
        (set pos (+ stop 1))))
    (when (not document.version) (error {:clips-error (.. name ": keine Kopfzeile (clips 1)")}))
    (check-sources document reading)
    (check-mirrors document reading)
    document))

(fn read-text [text name options]
  "Liest den Text einer Datei mit Nachbesserungen. Liefert das Dokument oder nil und „name:zeile: Grund“."
  (let [label (or name "clips")
        chosen {}]
    (each [key value (pairs limits)] (tset chosen key value))
    (each [key value (pairs (or (and options options.limits) {}))] (tset chosen key value))
    (if (not= (type text) :string) (values nil (.. label ": kein Text"))
        (let [(ok result) (pcall parse text label chosen)]
          (if ok result
              (and (= (type result) :table) result.clips-error) (values nil result.clips-error)
              (error result 0))))))

(fn write-text [document]
  (let [out [document.bom]]
    (each [_ line (ipairs document.lines)]
      (table.insert out line.text)
      (table.insert out line.ending))
    (table.concat out)))

(fn new-document [name]
  "Ein Dokument ohne Angabe: nur die Kopfzeile."
  (read-text "clips 1\n" name))

(fn empty? [document]
  "Ob das Dokument nichts trägt außer der Kopfzeile: Dann steht keine Datei (Speichern entfernt sie)."
  (var found false)
  (each [_ line (ipairs document.lines) &until found]
    (when (or (= line.kind :clip) (= line.kind :item) (= line.kind :unknown) (= line.kind :comment) (= line.kind :names)
              (and (= line.kind :head) line.tail (line.tail:find "#" 1 true)))
      (set found true)))
  (not found))

;;; Abfragen

(fn clip-line [document name] (. document.clip-lines name))

(fn position-of [document line]
  (accumulate [found nil index other (ipairs document.lines) &until found]
    (when (= other line) index)))

(fn block-range [document name]
  "Erste und letzte Stelle des Blocks eines Ablaufs (Zeile clip bis vor die nächste Zeile ohne Einrückung)."
  (let [line (clip-line document name)
        first (and line (position-of document line))]
    (when first
      (var last first)
      (var done false)
      (for [index (+ first 1) (length document.lines) &until done]
        (let [other (. document.lines index)]
          (if (or (= other.kind :clip) (= other.kind :names) (and (= other.kind :unknown) (= other.indent "")))
              (set done true)
              (set last index))))
      (values first last))))

(fn items-of [document name]
  "Die Zeilen eines Ablaufs (trim, loop, speed, event) in Dateifolge."
  (let [(first last) (block-range document name)
        out []]
    (when first
      (for [index (+ first 1) last]
        (let [line (. document.lines index)]
          (when (= line.kind :item) (table.insert out line)))))
    out))

(fn item-of [document name item]
  (accumulate [found nil _ line (ipairs (items-of document name)) &until found]
    (when (and (= line.name item) (not (. by-item item :named))) line)))

(fn offset-line [document name node]
  "Die Zeile offset <node> im Block des Ablaufs, sonst nil."
  (accumulate [found nil _ line (ipairs (items-of document name)) &until found]
    (when (and (= line.name "offset") (= line.node node)) line)))

(fn key-line [document name node at]
  "Die Zeile key <node> mit at (Toleranz SAME) im Block des Ablaufs, sonst nil."
  (accumulate [found nil _ line (ipairs (items-of document name)) &until found]
    (let [given (written line "at")]
      (when (and (= line.name "key") (= line.node node) given (= (type at) :number) (< (math.abs (- given at)) SAME))
        line))))

(fn curve-line [document name curve at]
  "Die Zeile curve <curve> mit at (Toleranz SAME) im Block des Ablaufs, sonst nil; eine wirksame vor einer
  wirkungslosen."
  (var weak nil)
  (var found nil)
  (each [_ line (ipairs (items-of document name)) &until found]
    (let [given (written line "at")]
      (when (and (= line.name "curve") (= line.curve curve) given (= (type at) :number) (< (math.abs (- given at)) SAME))
        (if line.bad (when (not weak) (set weak line)) (set found line)))))
  (or found weak))

(fn curve-time-collision [document clip curve at ignore]
  "Die Zeit einer anderen wirksamen Zeile curve derselben Kurve im Block clip, die der Engine
  (real(c_float)) als dieselbe gilt wie at, obwohl der Leser sie auseinanderhält (>= SAME); sonst nil. ignore: die Zeile,
  die gerade selbst verschoben wird. So lehnt ein Befehl ab, was der Leser beim nächsten Einlesen als wirkungslos
  meldete (4096 und 4096.0002 sind beide 4096,0f)."
  (accumulate [found nil _ line (ipairs (items-of document clip)) &until found]
    (let [other (and (not= line ignore) (= line.name "curve") (= line.curve curve) (not line.bad)
                     (written line "at"))]
      (when (and other (>= (math.abs (- other at)) SAME) (same-engine-time? other at)) other))))

(fn event-of [document name event ordinal]
  (accumulate [found nil _ line (ipairs (items-of document name)) &until found]
    (when (and (= line.name "event") (= line.event event) (= line.ordinal ordinal)) line)))

(fn new-event-of [document name event at]
  (accumulate [found nil _ line (ipairs (items-of document name)) &until found]
    (let [given (written line "at")]
      (when (and (= line.name "event") (= line.event event) (= line.ordinal 0) given (< (math.abs (- given at)) SAME))
        line))))

(fn clip-names [document]
  "Die Abläufe der Datei in Dateifolge: {:name :source} (source nil, wenn der Ablauf einer der glb ist)."
  (icollect [_ line (ipairs document.lines)]
    (when (= line.kind :clip) {:name line.clip :source (written line "source")})))

(fn source-of [document name]
  (let [line (clip-line document name)]
    (and line (written line "source"))))

(fn value-at [document name item field]
  "Der Wert, den der Block des Ablaufs selbst für ein Feld nennt, sonst nil (auch bei einer falschen Zeile)."
  (let [line (item-of document name item)]
    (when (and line (not line.bad)) (written line field))))

(fn effective [document name item field]
  "Der Wert, der für den Ablauf gilt: seiner, sonst der seines Quellablaufs (samt dessen Nachbesserung), sonst nil
  (das Original der glb)."
  (var at name)
  (var result nil)
  (var steps 0)
  (while (and at (= result nil) (< steps 64))
    (set result (value-at document at item field))
    (set at (source-of document at))
    (set steps (+ steps 1)))
  result)

(fn field-state [document name item field]
  "Erbe je Feld: :overridden, wenn der Block des Ablaufs das Feld nennt, sonst :inherited (vom Original der glb oder,
  bei einem abgeleiteten Ablauf, vom Quellablauf samt dessen Nachbesserung)."
  (if (not= (value-at document name item field) nil) :overridden :inherited))

(fn event-state [document name event ordinal]
  "Erbe eines Ereignisses der glb (ordinal ≥ 1): :overridden mit eigener Zeile, sonst :inherited."
  (let [line (event-of document name event ordinal)]
    (if (and line (not line.bad)) :overridden :inherited)))

(fn event-ops [document name]
  "Die Ereigniszeilen eines Blocks als Angaben: Ereignisse der glb nach Name#n, neue in Zeilenfolge."
  (let [out []]
    (each [_ line (ipairs (items-of document name))]
      (when (and (= line.name "event") (not line.bad))
        (let [at (written line "at")
              off (written line "off")]
          (when (or at off (= line.ordinal 0))
            (table.insert out {:name line.event :ordinal line.ordinal :at at :off (= off true)})))))
    out))

(fn own-offsets [document name]
  "Die Zeilen offset und key eines Blocks als Angaben {:node :at :rotation :position} (at nil bei offset), in
  Dateifolge; Zeilen ohne Wirkung fehlen. Ein fehlendes oder falsches Feld ist nil (geerbt oder 0)."
  (icollect [_ line (ipairs (items-of document name))]
    (when (and (or (= line.name "offset") (= line.name "key")) (not line.bad)
               ;; Ein offset ohne wirksames Feld ändert nichts (ein key ohne Feld ist ein Null-Schlüssel).
               (or (= line.name "key") (not= (written line "rotation") nil) (not= (written line "position") nil)))
      {:node line.node :at (when (= line.name "key") (written line "at"))
       :rotation (written line "rotation") :position (written line "position")})))

(fn copy-entry [entry]
  {:node entry.node :at entry.at :rotation entry.rotation :position entry.position})

(fn merge-offsets [inherited own]
  "Erbe der Versätze: offset je Knoten Feld für Feld (eigenes Feld vor geerbtem), key je Knoten und Zeit (ein
  eigener ersetzt den geerbten zur selben Zeit, sonst kommt er dazu)."
  (let [out (icollect [_ entry (ipairs inherited)] (copy-entry entry))]
    (each [_ entry (ipairs own)]
      (let [same (accumulate [found nil _ other (ipairs out) &until found]
                   (when (and (= other.node entry.node)
                              (if entry.at (and other.at (< (math.abs (- other.at entry.at)) SAME)) (= other.at nil)))
                     other))]
        (if (and same entry.at)
            (do (set same.rotation entry.rotation) (set same.position entry.position))
            same
            (do (when (not= entry.rotation nil) (set same.rotation entry.rotation))
                (when (not= entry.position nil) (set same.position entry.position)))
            (table.insert out (copy-entry entry)))))
    out))

(fn offset-layers [document name parent]
  "Versätze eines Ablaufs in zwei Schichten: vor dem Spiegeln (geerbt in einem gespiegelten Ablauf: Sie bessern
  die Quelle nach und werden mitgespiegelt) und danach (die eigenen; ohne Spiegeln samt Erbe Feld für Feld)."
  (let [own (own-offsets document name)
        before (if parent (icollect [_ entry (ipairs parent.offsets-before)] (copy-entry entry)) [])]
    ;; Nur wenn der Ablauf gespiegelt ist und seine Quelle nicht, wandert die Schicht danach der
    ;; Quelle (Knoten der Quelle) nach vorn. Ist die Quelle selbst gespiegelt (gespiegelt aus gespiegelt), steht ihre Schicht
    ;; danach schon in den Knoten, die man sieht, und erbt Feld für Feld weiter. Beliebig lange Ketten: je Glied dieselbe
    ;; Regel, die Schichten wandern nur am Übergang ungespiegelt → gespiegelt.
    (if (and parent (mirrored? document name) (not (mirrored? document (source-of document name))))
        (do (each [_ entry (ipairs parent.offsets-after)] (table.insert before (copy-entry entry)))
            (values before (merge-offsets [] own)))
        (values before (merge-offsets (if parent parent.offsets-after []) own)))))

(fn copy-curve [k inherited]
  "Eine Kopie eines Wertkurvenschlüssels samt Tangente; inherited setzt das Erbe."
  {:name k.name :at k.at :value k.value :inherited inherited
   :tangent k.tangent :slope k.slope :in k.in :out k.out})

(fn own-curves [document name]
  "Die wirksamen Zeilen curve eines Blocks als Schlüssel {:name :at :value} in Dateifolge; dazu
  {:tangent :slope :in :out}, wenn die Zeile eine Tangente nennt."
  (icollect [_ line (ipairs (items-of document name))]
    (when (and (= line.name "curve") (not line.bad))
      (let [t (tangent-of line)]
        {:name line.curve :at (written line "at") :value (written line "value")
         :tangent (and t t.tangent) :slope (and t t.slope) :in (and t t.in) :out (and t t.out)}))))

(fn merge-curves [inherited own]
  "Erbe der Wertkurven je Name und Zeit: ein eigener Schlüssel ersetzt den geerbten derselben Kurve zur selben Zeit,
  sonst kommt er dazu (wie key). „Dieselbe Zeit“ über die Schichtgrenze ist die Regel des Kerns (same-inherited-time?).
  Verglichen wird nur geerbt gegen eigen; eigene Schlüssel bleiben alle (512.000031 und 512.000132 fielen sonst
  zusammen, der Leser trennt sie). Wie im Kern (set_curves) entfällt jeder geerbte, der einem eigenen nahe liegt; der
  erste nimmt dessen Platz in der Folge. Geerbte tragen :inherited (die Meldung „hinter dem Ende“ zählt sie nicht). Die
  Tangente des eigenen Schlüssels ersetzt die des geerbten ganz (auch wenn er keine nennt: der Abschnitt wird dann
  linear)."
  (let [out (icollect [_ k (ipairs inherited)] (copy-curve k true))
        gone {}]
    (each [_ k (ipairs own)]
      (var placed false)
      (each [_ other (ipairs out)]
        (when (and other.inherited (not (. gone other)) (= other.name k.name) (same-inherited-time? other.at k.at))
          (if placed
              (tset gone other true)
              (do (set placed true)
                  (set other.value k.value) (set other.at k.at) (set other.inherited nil)
                  (set other.tangent k.tangent) (set other.slope k.slope) (set other.in k.in) (set other.out k.out)))))
      (when (not placed) (table.insert out (copy-curve k nil))))
    (icollect [_ k (ipairs out)] (when (not (. gone k)) k))))

(fn curve-layers [document name parent]
  "Wertkurven in zwei Schichten wie die Versätze (offset-layers): geerbt in einem gespiegelten Ablauf aus einer
  ungespiegelten Quelle (vor: die Engine spiegelt ihre Namen mit den Namensregeln, die Werte bleiben) und die eigenen
  samt Erbe je Name und Zeit (danach: Namen, wie man sie sieht). Ein eigener Schlüssel ersetzt einen geerbten
  derselben Kurve und Zeit, im gespiegelten Ablauf nach dem Spiegeln des geerbten Namens (das tut der Kern)."
  ;; Kurven sind vom Ausschnitt verschoben: Schlüssel der Quelle gelten in deren geschnittener Zeit; mit einem
  ;; anderen Anfang des Ausschnitts rücken sie um den Unterschied, damit die Kurve an derselben Pose bleibt.
  (let [own (own-curves document name)
        source (source-of document name)
        shift (if parent (- (or (effective document source "trim" "start") 0) (or (effective document name "trim" "start") 0)) 0)
        ;; Auf Nanosekunden gerundet: 0.5 + (0.1 − 0.3) gibt sonst 0.30000000000000004.
        moved (fn [k] (let [copy (copy-curve k true)]
                        (set copy.at (if (= shift 0) k.at (/ (math.floor (+ (* (+ k.at shift) 1e9) 0.5)) 1e9)))
                        copy))
        before (if parent (icollect [_ k (ipairs parent.curves-before)] (moved k)) [])]
    (if (and parent (mirrored? document name) (not (mirrored? document source)))
        (do (each [_ k (ipairs parent.curves-after)] (table.insert before (moved k)))
            (values before (merge-curves [] own)))
        (values before (merge-curves (if parent (icollect [_ k (ipairs parent.curves-after)] (moved k)) []) own)))))

(fn resolved [document name depth]
  "Die Felder, die für einen Ablauf gelten, mit denen seines Quellablaufs zusammengelegt (Feld für Feld; Ereignisse der
  glb nach Name#n, neue hintereinander) und der Ablauf der glb, aus dem er entsteht."
  (let [source (source-of document name)
        parent (when (and source (clip-line document source) (< depth 64)) (resolved document source (+ depth 1)))
        fields {}
        events []
        keyed {}]
    (when parent
      ;; mirror erbt nicht (gespiegelt aus gespiegelt wäre das Original).
      (each [key value (pairs parent.fields)] (when (not= key "mirror.axis") (tset fields key value)))
      (each [_ op (ipairs parent.events)]
        (let [copy {:name op.name :ordinal op.ordinal :at op.at :off op.off}]
          (table.insert events copy)
          (when (> op.ordinal 0) (tset keyed (.. op.name "#" op.ordinal) copy)))))
    (each [_ spec (ipairs ITEMS)]
      (when (not spec.named)
        (each [_ field (ipairs spec.fields)]
          (let [value (value-at document name spec.name field.name)]
            (when (not= value nil) (tset fields (.. spec.name "." field.name) value))))))
    (each [_ op (ipairs (event-ops document name))]
      (let [key (.. op.name "#" op.ordinal)
            known (and (> op.ordinal 0) (. keyed key))]
        (if known
            (do (set known.at op.at) (set known.off op.off))
            (table.insert events op))))
    (let [(before after) (offset-layers document name parent)
          (curves-before curves-after) (curve-layers document name parent)]
      {:base (if parent parent.base (or source name)) :derived (not= source nil) : fields : events
       :offsets-before before :offsets-after after : curves-before : curves-after})))

(fn mirror-names [document]
  "Die Paare der Zeile mirror-names [[links rechts] …] oder nil (keine Zeile oder kein gültiges Paar: die
  eingebauten Regeln gelten)."
  (let [line document.mirror-line
        pairs (when line
                (icollect [index part (ipairs line.parts)]
                  (when (> index 1) (names-pair part))))]
    (when (and pairs (> (length pairs) 0)) pairs)))

;; Die eingebauten Namensregeln, dieselben und in derselben Folge wie builtin_mirror_rules in
;; src/scene/clip_mirror.f90 (die Engine spiegelt; hier nur für Anzeigen wie die Namen der Ereignisse im Editor).
(local BUILTIN-RULES [[".L" ".R"] ["_L" "_R"] ["-L" "-R"] [".l" ".r"] ["_l" "_r"] ["-l" "-r"] ["Left" "Right"]
                      ["left" "right"] ["links" "rechts"] ["Links" "Rechts"] [" L " " R "] ["L_" "R_"] ["l_" "r_"]
                      ["L " "R "] [" L" " R"]])

(fn separator? [c] (or (= c " ") (= c ".") (= c "_") (= c "-") (= c ":")))

(fn fits? [name at piece]
  "Wie fits in clip_mirror.f90: das Stück als ganzer Wortteil (Trenner, Anfang, Ende, klein → groß wie LeftArm)."
  (let [last (+ at (length piece) -1)
        first-char (piece:sub 1 1)
        last-char (piece:sub -1)
        before (when (> at 1) (name:sub (- at 1) (- at 1)))
        after (when (< last (length name)) (name:sub (+ last 1) (+ last 1)))]
    (and (or (separator? first-char) (not before) (separator? before)
             (and (first-char:match "%u") (before:match "[%l%d]")))
         (or (separator? last-char) (not after) (separator? after)
             (and (last-char:match "%a") (after:match "[%u%d]"))))))

(fn mirror-name [name rules]
  "Der Name der anderen Seite nach den Regeln ([[links rechts] …], ohne Angabe die eingebauten): die erste passende
  Stelle der ersten passenden Regel, je Regel erst links → rechts, dann zurück; ohne Treffer der Name selbst."
  (var out nil)
  (each [_ [a b] (ipairs (or rules BUILTIN-RULES)) &until out]
    (each [_ [from to] (ipairs [[a b] [b a]]) &until out]
      (var start 1)
      (while (and (not out) start)
        (let [at (name:find from start true)]
          (if (not at) (set start nil)
              (fits? name at from) (set out (.. (name:sub 1 (- at 1)) to (name:sub (+ at (length from)))))
              (set start (+ at 1)))))))
  (or out name))

(fn pair-word [[a b]]
  "Ein Paar als Wort der Zeile mirror-names: a=b, wo es geht, sonst in Anführungszeichen."
  (if (and (bare? a) (bare? b) (not (a:find "=" 1 true))) (.. a "=" b) (encode (.. a "=" b))))

(fn mirror-names-text [document]
  "Die Paare der Zeile mirror-names als Text für den Inspektor (wie in der Datei), nil ohne Zeile."
  (let [pairs (mirror-names document)]
    (when pairs (table.concat (icollect [_ pair (ipairs pairs)] (pair-word pair)) " "))))

(fn edits [document]
  "Die Nachbesserungen für die Engine (model_rules.clip-edits) in Dateifolge: je Ablauf Name, Ablauf der glb, ob
  abgeleitet, Ausschnitt, Naht, Tempo und Ereignisse; Felder abgeleiteter Abläufe schon mit denen der Quelle
  zusammengelegt. Ein Block ohne wirksame Angabe fehlt."
  (let [out []]
    (each [_ entry (ipairs (clip-names document))]
      (let [r (resolved document entry.name 0)
            f r.fields
            start (. f "trim.start")
            finish (. f "trim.end")
            edit {:name entry.name :base r.base :derived r.derived
                  :has-trim (or (not= start nil) (not= finish nil))
                  :trim-start (or start 0) :trim-end (or finish -1)
                  :seam (or (. f "loop.seam") 0) :speed (or (. f "speed.factor") 1)
                  :events r.events
                  ;; Wurzel und Tempo des Gehens (Feld für Feld geerbt wie trim).
                  :root-node (. f "root.node") :motion (or (. f "root.motion") "none") :turn (or (. f "root.turn") "none")
                  :pace (. f "pace.natural")
                  ;; Spiegeln (nur abgeleitet, der Leser prüft es).
                  :mirror (and r.derived (= (. f "mirror.axis") "x"))
                  ;; Versatz je Knoten, vor dem Spiegeln (geerbt in einem gespiegelten Ablauf) und danach.
                  :offsets (let [out []]
                             (each [_ [list before] (ipairs [[r.offsets-before true] [r.offsets-after false]])]
                               (each [_ entry (ipairs list)]
                                 (table.insert out {:node entry.node :at entry.at :before before
                                                    :rotation (or entry.rotation [0 0 0])
                                                    :position (or entry.position [0 0 0])})))
                             out)
                  ;; Schlüssel der Wertkurven, geerbte eines gespiegelten Ablaufs zuerst (before).
                  :curves (let [out []]
                            (each [_ [list before] (ipairs [[r.curves-before true] [r.curves-after false]])]
                              (each [_ k (ipairs list)]
                                (table.insert out {:name k.name :at k.at :value k.value :before before
                                                   :inherited (= k.inherited true)
                                                   ;; Art und Steigungen (nil: linear).
                                                   :tangent k.tangent :slope k.slope :in k.in :out k.out})))
                            out)}]
        (when (or edit.derived edit.has-trim (> edit.seam 0) (not= edit.speed 1) (> (length edit.events) 0)
                  edit.root-node edit.pace edit.mirror (> (length edit.offsets) 0) (> (length edit.curves) 0))
          (table.insert out edit))))
    ;; Namensregeln der Datei als Feld der Folge (ipairs sieht es nicht); nil ohne Zeile.
    (set out.mirror-names (mirror-names document))
    out))

;;; Ändern

(fn rebuild [line]
  (let [out [line.indent]]
    (each [_ part (ipairs line.parts)]
      (table.insert out part.sep)
      (table.insert out part.raw))
    (table.insert out line.tail)
    (jput line :text (table.concat out))))

(fn insert-at [document at line]
  "Fügt line hinter der Stelle at ein; die Zeile davor bekommt einen Zeilenwechsel, wenn sie keinen hatte."
  (let [previous (. document.lines at)]
    (set line.ending document.ending)
    (when (= previous.ending "")
      (jput previous :ending document.ending)
      (set line.ending "")))
  (jinsert document.lines (+ at 1) line)
  line)

(fn remove-line [document line]
  (let [at (position-of document line)]
    (when (and (= at (length document.lines)) (= line.ending "") (> at 1))
      (jput (. document.lines (- at 1)) :ending ""))
    (jremove document.lines at)))

(fn comment-of [line]
  (and line.tail (line.tail:match "#.*$")))

(fn insert-clip [document name source]
  "Hängt einen Block clip ans Ende der Datei."
  (let [word (encode name)
        parts [{:sep "" :raw "clip" :value "clip"} {:sep " " :raw word :value name}]]
    (when source
      (table.insert parts {:sep " " :raw (.. "source=" (encode source)) :key "source" :value source}))
    (let [line {:indent "" :tail "" :kind :clip :clip name : parts}]
      (set line.text (.. "clip " word (if source (.. " source=" (encode source)) "")))
      (insert-at document (length document.lines) line)
      (jput document.clip-lines name line)
      line)))

(fn name-word [text]
  "Ein Name als Wort der Datei; mit = in Anführungszeichen (sonst läse der Leser ihn als Feld)."
  (if (text:find "=" 1 true) (quoted text) (encode text)))

(fn insert-item [document name item event ordinal]
  "Eine neue Zeile im Block: hinter die letzte Zeile, die in der festen Folge nicht nach ihr kommt."
  (let [rank (. by-item item :rank)
        (first last) (block-range document name)
        indent (accumulate [found "  " _ line (ipairs (items-of document name)) &until (not= found "  ")]
                 (if (and line.indent (not= line.indent "")) line.indent found))
        parts [{:sep "" :raw item :value item}]]
    (var at first)
    (for [index (+ first 1) last]
      (let [other (. document.lines index)]
        (when (and (= other.kind :item) (<= (. by-item other.name :rank) rank)) (set at index))))
    (when event
      (table.insert parts {:sep " " :raw (name-word (event-word event ordinal)) :value (event-word event ordinal)}))
    (let [node? (or (= item "offset") (= item "key"))
          curve? (= item "curve")
          line {: indent :tail "" :kind :item :name item :clip name : parts
                :event (when (not (or node? curve?)) event)
                :ordinal (when (not (or node? curve?)) ordinal) :node (when node? event) :curve (when curve? event)}]
      (set line.text (.. indent (table.concat (icollect [_ part (ipairs parts)] (.. part.sep part.raw)))))
      (insert-at document at line))))

(fn set-part [line key text]
  (let [part (field-of line key)]
    (if part
        (do (jput part :raw (.. key "=" (encode text))) (jput part :value text) (jput part :bad nil))
        (let [spec (. by-item line.name)
              order (accumulate [found 99 index field (ipairs spec.fields)] (if (= field.name key) index found))]
          (var at (+ (length line.parts) 1))
          (each [index other (ipairs line.parts) &until (<= at index)]
            (when (and other.key (> (accumulate [found 99 rank f (ipairs spec.fields)]
                                      (if (= f.name other.key) rank found))
                                    order))
              (set at index)))
          (jinsert line.parts at {:sep " " :raw (.. key "=" (encode text)) : key :value text})))
    (jput line :bad nil)
    (rebuild line)))

(fn remove-part [line part]
  (let [at (accumulate [found nil index other (ipairs line.parts) &until found] (when (= other part) index))]
    (jremove line.parts at)
    (rebuild line)))

(fn field-count [line]
  (accumulate [count 0 _ part (ipairs line.parts)] (if part.key (+ count 1) count)))

(fn cleanup [document name]
  "Nimmt leere Zeilen eines Ablaufs heraus (ohne Feld und ohne Kommentar) und den Block eines Ablaufs der glb, der
  danach nichts mehr nennt; ein abgeleiteter Ablauf bleibt (er ist ein eigener Eintrag), Kommentare bleiben immer."
  (each [_ line (ipairs (items-of document name))]
    (when (and (= (field-count line) 0) (not (comment-of line))) (remove-line document line)))
  (let [line (clip-line document name)]
    (when (and line (not (written line "source")) (not (comment-of line))
               (= (length (items-of document name)) 0))
      (let [(first last) (block-range document name)]
        ;; Nur der Block selbst; Kommentarzeilen darin bleiben stehen.
        (when (= first last)
          (remove-line document line)
          (jput document.clip-lines name nil))))))

(fn recheck-trim [line]
  "Ob eine Zeile trim nach einer Änderung wirkt, wie der Leser es bestimmt (start vor end)."
  (when (= line.name "trim")
    (let [start (written line "start") finish (written line "end")]
      (jput line :bad (when (and start finish (>= start finish)) true)))))

(fn valid-node? [node]
  "Ein Knotenname, den die Datei verlustfrei schreibt und zurückliest (nicht leer, ohne Steuerzeichen)."
  (and (= (type node) :string) (not= node "") (not (control? node)) (not (node:find "[\n\r\t]"))))

(fn command-set-field [document command]
  "set-field: :clip :item (trim, root, pace, loop, speed) :field :value. Fehlen Block oder Zeile, entstehen sie. Bei
  root ohne Knoten nennt :node ihn."
  (let [name command.clip
        spec (. by-item (tostring command.item))
        field (and spec (not= command.item "event") (not= command.item "key") (not= command.item "curve")
                   (. spec.by-field (tostring command.field)))
        offset? (= command.item "offset")]
    (if (not name) (values nil "clip fehlt")
        (not field) (values nil (.. (tostring command.item) "." (tostring command.field) " gibt es nicht"))
        (and offset? (not (valid-node? command.node)))
        (values nil "offset braucht :node (einen Knotennamen ohne Steuerzeichen)")
        (let [(text reason) (value-text field command.value)
              other (and text (= command.item "trim")
                         (effective document name "trim" (if (= command.field "start") "end" "start")))
              start (if (= command.field "start") command.value other)
              finish (if (= command.field "end") command.value other)]
          (if (not text) (values nil reason)
              (and (= command.item "mirror") (not (source-of document name)))
              (values nil (.. "mirror gilt nur in einem abgeleiteten Ablauf; " name " hat keine Quelle (source=)"))
              ;; Ein umgekehrter Ausschnitt wirkt nicht (Leser: line.bad), die Zeitleiste zeigte ihn aber; die
              ;; Prüfung gilt über die Kette (eigener oder geerbter Rand).
              (and (= (type start) :number) (= (type finish) :number) (>= start finish))
              (values nil (.. "trim: start (" (format-number start) ") muss vor end (" (format-number finish) ") liegen"))
              (do
                (when (not (clip-line document name)) (insert-clip document name nil))
                (let [line (if offset?
                               (or (offset-line document name command.node)
                                   (insert-item document name "offset" command.node))
                               (or (item-of document name command.item) (insert-item document name command.item)))]
                  (set command.old (written line command.field))
                  (set-part line command.field text)
                  (recheck-trim line)
                  ;; Wer Weg oder Drehung einer Zeile root ohne Knoten setzt, nennt mit :node den Knoten (der
                  ;; Editor: die Wurzel der Bewegung); ein abgeleiteter Ablauf erbt ihn, wenn seine Quelle einen nennt.
                  (when (and (= command.item "root") (not= command.field "node") (= (type command.node) :string)
                             (not= command.node "") (= (written line "node") nil)
                             ;; Auch ein abgeleiteter Ablauf, dessen Quelle keinen Knoten nennt.
                             (= (effective document name "root" "node") nil))
                    (set-part line "node" command.node))
                  ;; Eine Zeile root ohne Knoten (weder eigen noch geerbt) liest der Leser als wirkungslos; abgelehnt,
                  ;; statt eine Datei zu schreiben, die anders zurückliest.
                  (if (and (= command.item "root") (= (written line "node") nil)
                           (= (effective document name "root" "node") nil))
                      (values nil "root braucht node (den Knoten, dessen Weg aus der Pose kommt)")
                      [name]))))))))

(fn command-reset-field [document command]
  "reset-field: nimmt ein Feld heraus; eine leere Zeile und ein leerer Block eines Ablaufs der glb gehen mit."
  (let [name command.clip
        line (and name (if (= command.item "offset") (offset-line document name command.node)
                           (item-of document name (tostring command.item))))
        part (and line (field-of line (tostring command.field)))]
    (if (not part) (values nil (.. (tostring name) " " (tostring command.item) "." (tostring command.field)
                                   " steht nicht in der Datei"))
        (do
          (set command.old part.value)
          (remove-part line part)
          (recheck-trim line)
          (cleanup document name)
          ;; Bleibt eine Zeile root ohne Knoten stehen, läse sie sich als wirkungslos: abgelehnt.
          (if (and (= command.item "root") (= command.field "node") (> (field-count line) 0)
                   (= (effective document name "root" "node") nil))
              (values nil "root ohne node wirkt nicht; erst motion und turn zurücksetzen")
              [name])))))

(fn command-settle [document command]
  "settle: :clip :item :field :original. Gleicht der geschriebene Wert dem Original (oder dem geerbten Wert eines
  abgeleiteten Ablaufs), ist er keine Abweichung und fällt heraus wie bei reset-field; sonst geschieht nichts."
  (let [name command.clip
        value (and name (if (= command.item "offset")
                            (let [line (offset-line document name command.node)]
                              (and line (not line.bad) (written line (tostring command.field))))
                            (value-at document name (tostring command.item) (tostring command.field))))]
    (when (or (and (= (type value) :number) (= (type command.original) :number)
                   (< (math.abs (- value command.original)) SAME))
              ;; Drei Zahlen (Versatz) gleich dem geerbten Wert.
              (and (= (type value) :table) (= (type command.original) :table)
                   (accumulate [same true i v (ipairs value)]
                     (and same (= (type (. command.original i)) :number) (< (math.abs (- v (. command.original i))) SAME)))))
      (command-reset-field document command))
    [name]))

(fn event-line [document command]
  (let [ordinal (tonumber command.ordinal)]
    (when (and command.clip command.event ordinal (>= ordinal 1) (= ordinal (math.floor ordinal)))
      (values (event-of document command.clip command.event ordinal) ordinal))))

(fn command-set-event [document command]
  "set-event: :clip :event :ordinal (≥ 1, das n-te gleichnamige Ereignis der glb) und :at (Sekunden) oder :off true."
  (let [ordinal (tonumber command.ordinal)
        at command.at]
    (if (not (and command.clip command.event ordinal (>= ordinal 1) (= ordinal (math.floor ordinal))))
        (values nil "set-event braucht clip, event und ordinal ≥ 1")
        (and (= at nil) (not= command.off true)) (values nil "set-event braucht at oder off=true")
        (let [(text reason) (if (not= at nil) (value-text (. by-item.event.by-field "at") at) "true")]
          (if (not text) (values nil reason)
              (do
                (when (not (clip-line document command.clip)) (insert-clip document command.clip nil))
                (let [line (or (event-of document command.clip command.event ordinal)
                               (insert-item document command.clip "event" command.event ordinal))]
                  (set command.old (or (written line "at") (written line "off")))
                  (if (not= at nil)
                      (do (let [off (field-of line "off")] (when off (remove-part line off)))
                          (set-part line "at" text))
                      (do (let [old (field-of line "at")] (when old (remove-part line old)))
                          (set-part line "off" "true")))
                  [command.clip])))))))

(fn command-reset-event [document command]
  "reset-event: :clip :event :ordinal; das Ereignis der glb gilt wieder unverändert."
  (let [line (event-line document command)]
    (if (not line) (values nil (.. "Ereignis " (tostring command.event) "#" (tostring command.ordinal)
                                   " steht nicht in der Datei"))
        (do (set command.old (or (written line "at") (written line "off")))
            (remove-line document line)
            (cleanup document command.clip)
            [command.clip]))))

(fn command-add-event [document command]
  "add-event: :clip :event :at; ein neues Ereignis (ohne Nummer)."
  (let [(text reason) (value-text (. by-item.event.by-field "at") command.at)]
    (if (not (and command.clip command.event)) (values nil "add-event braucht clip und event")
        (not text) (values nil reason)
        (new-event-of document command.clip command.event command.at)
        (values nil (.. "Ereignis " command.event " bei " text " steht schon in der Datei"))
        (do
          (when (not (clip-line document command.clip)) (insert-clip document command.clip nil))
          (let [line (insert-item document command.clip "event" command.event 0)]
            (set-part line "at" text)
            [command.clip])))))

(fn command-remove-event [document command]
  "remove-event: :clip :event :at; nimmt ein neues Ereignis heraus."
  (let [line (and command.clip command.event (= (type command.at) :number)
                  (new-event-of document command.clip command.event command.at))]
    (if (not line) (values nil (.. "neues Ereignis " (tostring command.event) " steht nicht in der Datei"))
        (do (remove-line document line) (cleanup document command.clip) [command.clip]))))

(fn command-move-event [document command]
  "move-event: :clip :event :at :to; verschiebt ein neues Ereignis (ohne Nummer) an die Zeit :to (Ziehen der Marke)."
  (let [line (and command.clip command.event (= (type command.at) :number)
                  (new-event-of document command.clip command.event command.at))
        (text reason) (value-text (. by-item.event.by-field "at") command.to)]
    (if (not line) (values nil (.. "neues Ereignis " (tostring command.event) " steht nicht in der Datei"))
        (not text) (values nil reason)
        (and (>= (math.abs (- command.to command.at)) SAME)
             (new-event-of document command.clip command.event command.to))
        (values nil (.. "Ereignis " command.event " bei " text " steht schon in der Datei"))
        (do (set-part line "at" text) [command.clip]))))

(fn command-rename-event [document command]
  "rename-event: :clip :event :at :name; benennt ein neues Ereignis um (Text der Marke). Ein Name auf #Ziffern wäre
  ein Ereignis der glb und wird abgelehnt."
  (let [line (and command.clip command.event (= (type command.at) :number)
                  (new-event-of document command.clip command.event command.at))
        name command.name]
    (if (not line) (values nil (.. "neues Ereignis " (tostring command.event) " steht nicht in der Datei"))
        (not (and (= (type name) :string) (not= name ""))) (values nil "rename-event braucht einen Namen")
        (let [(_ ordinal malformed) (split-event name)] (or malformed (> ordinal 0)))
        (values nil (.. name ": ein neues Ereignis endet nicht auf #Ziffern"))
        (new-event-of document command.clip name command.at)
        (values nil (.. "Ereignis " name " steht dort schon in der Datei"))
        (let [part (. line.parts 2)
              word (encode name)]
          (jput part :raw word)
          (jput part :value name)
          (jput line :event name)
          (rebuild line)
          [command.clip]))))

(fn chain-reaches? [document start name]
  "Ob die Kette source= ab dem Ablauf start über die Blöcke der Datei den Ablauf name erreicht (wie check-sources beim
  Lesen; ein Kreis ohne name bricht nach so vielen Schritten ab, wie es Blöcke gibt)."
  (var at start)
  (var found false)
  (var steps 0)
  (let [limit (length document.lines)]
    (while (and at (not found) (<= steps limit))
      (if (= at name) (set found true)
          (set at (source-of document at)))
      (set steps (+ steps 1))))
  found)

(fn command-add-clip [document command]
  "add-clip: :name :source; ein abgeleiteter Ablauf (Felder erben vom Quellablauf samt Nachbesserung)."
  (let [name command.name
        source command.source]
    (if (not (and (= (type name) :string) (not= name ""))) (values nil "add-clip braucht einen Namen")
        (not (and (= (type source) :string) (not= source ""))) (values nil "add-clip braucht source")
        (= name source) (values nil "ein Ablauf kann nicht von sich selbst abgeleitet sein")
        (clip-line document name) (values nil (.. "Ablauf " name " steht schon in der Datei"))
        (chain-reaches? document source name)
        (values nil (.. "source im Kreis: " name " → " source " führt zurück zu " name))
        (do (insert-clip document name source) [name]))))

(fn command-remove-clip [document command]
  "remove-clip: :name; nimmt den Block samt seinen Zeilen heraus (Kommentarzeilen bleiben)."
  (let [name command.name
        line (and name (clip-line document name))]
    (if (not line) (values nil (.. "Ablauf " (tostring name) " steht nicht in der Datei"))
        (do
          (each [_ item (ipairs (items-of document name))] (remove-line document item))
          (remove-line document line)
          (jput document.clip-lines name nil)
          [name]))))

(fn command-derive-mirrored [document command]
  "derive-mirrored :source [:name]: ein abgeleiteter Ablauf aus source mit mirror axis=x, ein Schritt (Unity
  „Mirror“, Blender „Paste Flipped“). Ohne :name „<source> gespiegelt“ (mit Zahl, wenn es ihn schon gibt)."
  (let [source command.source]
    (if (not (and (= (type source) :string) (not= source ""))) (values nil "derive-mirrored braucht source")
        ;; Das Spiegelbild einer gespiegelten Animation ist ihre Quelle; keine stille Kopie.
        (mirrored? document source)
        (values nil (.. source " ist schon gespiegelt; ihr Spiegelbild ist " (or (source-of document source) "ihre Quelle")))
        (let [base (if (and (= (type command.name) :string) (not= command.name "")) command.name (.. source " gespiegelt"))]
          (var name base)
          (var number 1)
          (while (clip-line document name)
            (set number (+ number 1))
            (set name (.. base " " number)))
          (set command.name name)
          (if (= name source) (values nil "ein Ablauf kann nicht von sich selbst abgeleitet sein")
              (do (insert-clip document name source)
                  (let [line (insert-item document name "mirror")]
                    (set-part line "axis" "x"))
                  [name]))))))

(fn head-position [document]
  (accumulate [found nil index line (ipairs document.lines) &until found]
    (when (= line.kind :head) index)))

(fn command-reset-mirror-names [document command]
  "reset-mirror-names: nimmt die Zeile mirror-names heraus; die eingebauten Regeln gelten wieder."
  (let [line document.mirror-line]
    (if (not line) (values nil "mirror-names steht nicht in der Datei")
        (do (set command.old (mirror-names-text document))
            (remove-line document line)
            (jput document :mirror-line nil)
            [""]))))

(fn command-set-mirror-names [document command]
  "set-mirror-names :value (Text wie in der Datei: .L=.R Links=Rechts, ein Paar mit Leerzeichen in
  Anführungszeichen): die Zeile mirror-names hinter dem Kopf mit diesen Paaren; sie ersetzen die eingebauten Regeln.
  Leerer Text nimmt sie heraus wie reset-mirror-names."
  (let [text command.value]
    (if (not= (type text) :string) (values nil "set-mirror-names braucht einen Text")
        (let [(indent tokens) (lex text)]
          (if (not indent) (values nil (.. "mirror-names: " (tostring tokens)))
              (let [parts (parts-of tokens)
                    pairs (icollect [_ part (ipairs parts)] (names-pair part))]
                (if (not= (length pairs) (length parts))
                    (values nil "mirror-names: jedes Wort ist ein Paar links=rechts (zwei verschiedene, nicht leere Stücke)")
                    (= (length pairs) 0) (if document.mirror-line (command-reset-mirror-names document command) [""])
                    (let [words (icollect [_ pair (ipairs pairs)] (pair-word pair))
                          line-parts [{:sep "" :raw "mirror-names" :value "mirror-names"}]]
                      (each [_ word (ipairs words)]
                        (let [(_ toks) (lex word)]
                          (each [_ part (ipairs (parts-of toks))]
                            (set part.sep " ")
                            (table.insert line-parts part))))
                      (set command.old (mirror-names-text document))
                      (if document.mirror-line
                          (let [line document.mirror-line]
                            (jput line :parts line-parts)
                            (rebuild line))
                          (let [line {:indent "" :tail "" :kind :names :parts line-parts}]
                            (set line.text (.. "mirror-names " (table.concat words " ")))
                            (insert-at document (head-position document) line)
                            (jput document :mirror-line line)))
                      [""]))))))))

(fn key-fields [command]
  "Die Felder eines Schlüssels aus dem Befehl als Texte (rotation, position), oder nil und der Grund."
  (var reason nil)
  (let [out []]
    (each [_ name (ipairs ["rotation" "position"]) &until reason]
      (let [value (. command name)]
        (when (not= value nil)
          (let [(text why) (value-text (. by-item.key.by-field name) value)]
            (if text (table.insert out [name text]) (set reason why))))))
    (if reason (values nil reason) out)))

(fn recheck-curves [document clip]
  "Alle Zeilen curve eines Blocks in Dateifolge neu beurteilen, wie der Leser sie liest: eine Zeile mit einem
  Feldproblem wirkt nicht, und von zwei Zeiten derselben Kurve, die der Engine (real(c_float)) als dieselbe gelten (>=
  SAME getrennt, same-engine-time?), wirkt die spätere nicht. Nötig nach Löschen oder Verschieben eines Schlüssels:
  Sonst bliebe vom Paar 4096/4096.0002 die zweite Zeile bad. Die gesehenen Zeiten stehen je Kurve unter ihrer c_float
  (ein Nachschlagen je Zeile statt aller Paare: 4000 Schlüssel kosteten 8 Mio. Vergleiche), und nur ein geänderter
  Status geht über jput (ins Rückgängig)."
  (let [seen {}]
    (each [_ line (ipairs (items-of document clip))]
      (when (= line.name "curve")
        (let [problem (curve-line-problem line)
              at (written line "at")
              index (or (. seen line.curve) {})
              other (and at (. index (single at)))
              near (and other (>= (math.abs (- other at)) SAME))
              bad (when (or problem near) true)]
          (set stats.recheck-lookups (+ stats.recheck-lookups 1))
          (when (not= bad line.bad) (jput line :bad bad))
          (when (and (not problem) (not near) at (= other nil))
            (tset index (single at) at)
            (tset seen line.curve index)))))))

(fn command-set-curve-key [document command]
  "set-key :clip :curve :at [:value]: ein Schlüssel der Wertkurve curve; gibt es ihn zu dieser Zeit schon,
  bekommt er den Wert. Ein neuer Schlüssel ohne :value hat den Wert 0."
  (let [name command.clip
        (at-text at-reason) (value-text (. by-item.curve.by-field "at") command.at)
        (value-word value-reason) (if (= command.value nil) (values nil nil)
                                       (value-text (. by-item.curve.by-field "value") command.value))
        ;; Eine neue Zeile, deren Zeit der Engine als dieselbe gilt wie ein vorhandener Schlüssel
        ;; (>= SAME entfernt), verlöre diesen still: abgelehnt mit Meldung.
        collision (and name (curve-name? command.curve) (= (type command.at) :number)
                       (not (curve-line document name command.curve command.at))
                       (curve-time-collision document name command.curve command.at nil))]
    (if (not name) (values nil "clip fehlt")
        (not (curve-name? command.curve))
        (values nil "set-key: :curve braucht einen Namen ohne Leerraum und ohne . = | , \" # * @, nicht mit Ziffer oder - vorn")
        (not= (type command.at) :number) (values nil "set-key: :at ist keine Zahl")
        (not at-text) (values nil (.. "set-key: " (tostring at-reason)))
        collision
        (values nil (.. "set-key: die Zeit " at-text " gilt der Engine als dieselbe wie der Schlüssel bei "
                        (format-number collision) " (einfache Genauigkeit)"))
        (and (not= command.value nil) (not= (type command.value) :number)) (values nil "set-key: :value ist keine Zahl")
        (and (not= command.value nil) (not value-word)) (values nil (.. "set-key: " (tostring value-reason)))
        ;; Ohne :value an einem vorhandenen Schlüssel ändert der Befehl nichts (kein leerer Schritt).
        (and (= command.value nil) (curve-line document name command.curve command.at))
        (values nil (.. "set-key: der Schlüssel der Kurve " command.curve " bei " at-text " steht schon da; :value fehlt"))
        (do
          (when (not (clip-line document name)) (insert-clip document name nil))
          (let [line (or (curve-line document name command.curve command.at)
                         (let [made (insert-item document name "curve" command.curve)]
                           (set-part made "at" at-text)
                           (set-part made "value" "0")
                           made))]
            (set command.old (written line "value"))
            (when value-word (set-part line "value" value-word))
            ;; Die ganze Folge des Blocks, wie der Leser sie liest.
            (recheck-curves document name)
            [name])))))

(fn command-set-tangent [document command]
  "set-tangent :clip :curve :at :tangent; bei free :slope, bei broken :in und :out. auto schreibt
  die Art ausdrücklich (Hermite mit Fritsch–Butland), none nimmt alle vier Felder heraus (der Abschnitt wird wieder
  linear). Abgelehnt, was der Leser nicht annähme (fehlende oder fremde Felder, keine Zahl)."
  (let [name command.clip
        line (and name (= (type command.at) :number) (curve-line document name command.curve command.at))
        tangent command.tangent
        known {:none true :auto true :flat true :free true :broken true}
        needed (case tangent
                 :free [["slope" command.slope]]
                 :broken [["in" command.in] ["out" command.out]]
                 _ [])
        extra (if (or (= tangent :none) (= tangent :auto) (= tangent :flat))
                  (or (not= command.slope nil) (not= command.in nil) (not= command.out nil))
                  (= tangent :free) (or (not= command.in nil) (not= command.out nil))
                  (= tangent :broken) (not= command.slope nil)
                  false)]
    (if (not line) (values nil (.. "Schlüssel der Kurve " (tostring command.curve) " bei " (tostring command.at)
                                  " steht nicht in der Datei"))
        (not (. known tangent)) (values nil (.. "set-tangent: " (tostring tangent) " ist keine Art (none, auto, flat, free, broken)"))
        extra (values nil (.. "set-tangent: tangent=" (tostring tangent) " nimmt nur die Felder seiner Art"))
        (let [parts []
              reason (accumulate [bad nil _ [field value] (ipairs needed) &until bad]
                       (let [(text why) (value-text (. by-item.curve.by-field field) value)]
                         (if text (do (table.insert parts [field text]) nil) why)))]
          (if reason (values nil (.. "set-tangent: " (tostring reason)))
              (do
                (set command.old (written line "tangent"))
                (each [_ field (ipairs ["tangent" "slope" "in" "out"])]
                  (let [part (field-of line field)] (when part (remove-part line part))))
                (when (not= tangent :none)
                  (set-part line "tangent" (tostring tangent))
                  (each [_ [field text] (ipairs parts)] (set-part line field text)))
                ;; Die vollständige Prüfung des Lesers, nicht nur die geänderten Felder: sonst bliebe das alte bad einer
                ;; Zeile stehen, deren Tangentenfelder der Befehl gerade gerichtet hat.
                (recheck-curves document name)
                [name]))))))

(fn command-move-curve-key [document command]
  "move-key :clip :curve :at :to; verschiebt einen Schlüssel der Wertkurve. Abgelehnt, wenn dort (Toleranz SAME)
  schon ein anderer derselben Kurve liegt, gleich wie kurz der Zug ist."
  (let [line (and command.clip (= (type command.at) :number) (curve-line document command.clip command.curve command.at))
        (text reason) (value-text (. by-item.curve.by-field "at") command.to)
        ;; Ein Ziel, das der Engine als dieselbe Zeit gilt wie ein anderer Schlüssel (>= SAME entfernt), verlöre diesen
        ;; still: abgelehnt mit Meldung.
        collision (and line (= (type command.to) :number)
                       (curve-time-collision document command.clip command.curve command.to line))]
    (if (not line) (values nil (.. "Schlüssel der Kurve " (tostring command.curve) " bei " (tostring command.at) " steht nicht in der Datei"))
        (not= (type command.to) :number) (values nil "move-key: :to ist keine Zahl")
        (not text) (values nil (.. "move-key: " (tostring reason)))
        (accumulate [hit false _ other (ipairs (items-of document command.clip)) &until hit]
          (let [given (written other "at")]
            ;; Auch eine wirkungslose Zeile mit lesbarem at zählt (ein späteres set-key machte sie
            ;; sonst wirksam, und der Leser fände zwei Schlüssel derselben Zeit).
            (and (not= other line) (= other.name "curve") (= other.curve command.curve) given
                 (< (math.abs (- given command.to)) SAME))))
        (values nil (.. "Schlüssel der Kurve " command.curve " bei " text " steht schon in der Datei"))
        collision
        (values nil (.. "move-key: die Zeit " text " gilt der Engine als dieselbe wie der Schlüssel bei "
                        (format-number collision) " (einfache Genauigkeit)"))
        (do (set-part line "at" text)
            ;; Nach dem Verschieben kann eine Zeile, die an der alten Stelle verlor, wieder wirken (das alte Paar
            ;; 4096/4096.0002); die ganze Folge neu beurteilen, Statusänderungen über jput.
            (recheck-curves document command.clip)
            [command.clip]))))

(fn command-remove-curve-key [document command]
  "remove-key :clip :curve :at; nimmt einen Schlüssel der Wertkurve heraus."
  (let [line (and command.clip (= (type command.at) :number) (curve-line document command.clip command.curve command.at))]
    (if (not line) (values nil (.. "Schlüssel der Kurve " (tostring command.curve) " bei " (tostring command.at) " steht nicht in der Datei"))
        (do (remove-line document line) (cleanup document command.clip)
            ;; Die Zeile, die an der gelöschten Zeit verlor, wirkt jetzt; der Leser muss das genauso sehen (sonst nahm
            ;; der Rundweg das Löschen zurück). Rückgängig stellt den Status mit her.
            (recheck-curves document command.clip)
            [command.clip]))))

(fn command-set-key [document command]
  "set-key :clip :node :at [:rotation [x y z]] [:position [x y z]]: ein Schlüssel des Versatzes (Grad, Meter); gibt
  es ihn zu dieser Zeit schon, bekommt er die genannten Felder. Ohne Felder ein neuer Null-Schlüssel."
  (let [name command.clip
        (at-text at-reason) (value-text (. by-item.key.by-field "at") command.at)
        (fields reason) (key-fields command)]
    (if (not name) (values nil "clip fehlt")
        (not (valid-node? command.node)) (values nil "set-key braucht :node (einen Knotennamen ohne Steuerzeichen)")
        (not= (type command.at) :number) (values nil "set-key: :at ist keine Zahl")
        (not at-text) (values nil (.. "set-key: " (tostring at-reason)))
        (not fields) (values nil reason)
        (do
          (when (not (clip-line document name)) (insert-clip document name nil))
          (let [line (or (key-line document name command.node command.at)
                         (let [made (insert-item document name "key" command.node)]
                           (set-part made "at" at-text)
                           made))]
            (set command.old (written line "rotation"))
            (each [_ [field text] (ipairs fields)] (set-part line field text))
            [name])))))

(fn command-move-key [document command]
  "move-key :clip :node :at :to; verschiebt einen Schlüssel (Ziehen der Raute). Abgelehnt, wenn dort schon einer
  desselben Knotens liegt."
  (let [line (and command.clip (= (type command.at) :number) (key-line document command.clip command.node command.at))
        (text reason) (value-text (. by-item.key.by-field "at") command.to)]
    (if (not line) (values nil (.. "Schlüssel " (tostring command.node) " bei " (tostring command.at) " steht nicht in der Datei"))
        ;; Nur Zahlen, wie bei den drei Zahlen (ein Text "2" ist keine Zeit).
        (not= (type command.to) :number) (values nil "move-key: :to ist keine Zahl")
        (not text) (values nil (.. "move-key: " (tostring reason)))
        ;; Jede andere Zeile desselben Knotens nahe der neuen Zeit, gleich wie weit der Zug ist
        ;; (sonst schrieb ein kurzer Zug zwei Schlüssel derselben Zeit, und der Leser lehnte die ganze Datei ab).
        (accumulate [hit false _ other (ipairs (items-of document command.clip)) &until hit]
          (let [given (written other "at")]
            (and (not= other line) (= other.name "key") (= other.node command.node) (not other.bad) given
                 (< (math.abs (- given command.to)) SAME))))
        (values nil (.. "Schlüssel " command.node " bei " text " steht schon in der Datei"))
        (do (set-part line "at" text) [command.clip]))))

(fn command-remove-key [document command]
  "remove-key :clip :node :at; nimmt einen Schlüssel heraus."
  (let [line (and command.clip (= (type command.at) :number) (key-line document command.clip command.node command.at))]
    (if (not line) (values nil (.. "Schlüssel " (tostring command.node) " bei " (tostring command.at) " steht nicht in der Datei"))
        (do (remove-line document line) (cleanup document command.clip) [command.clip]))))

(fn command-rename-curve [document command]
  "rename-curve :clip :curve :name: benennt alle eigenen Schlüssel der Wertkurve um (Feld „Name“ im Inspektor).
  Abgelehnt: ungültiger Name, keine eigene Zeile, ein Schlüssel der neuen Kurve zur selben Zeit (die Datei bliebe sonst
  unlesbar)."
  (let [name command.name
        lines (if command.clip
                  (icollect [_ line (ipairs (items-of document command.clip))]
                    (when (and (= line.name "curve") (= line.curve command.curve)) line))
                  [])]
    (if (= (length lines) 0) (values nil (.. "Kurve " (tostring command.curve) " steht nicht in der Datei"))
        (not (curve-name? name))
        (values nil "rename-curve: der Name braucht einen ohne Leerraum und ohne . = | , \" # * @, nicht mit Ziffer oder - vorn")
        (= name command.curve) (values nil "rename-curve: derselbe Name")
        (accumulate [hit false _ line (ipairs lines) &until hit]
          (let [at (written line "at")]
            (and at (curve-line document command.clip name at))))
        (values nil (.. "rename-curve: die Kurve " name " hat schon einen Schlüssel zu einer dieser Zeiten"))
        (do (each [_ line (ipairs lines)]
              (let [part (. line.parts 2)]
                (jput part :raw (encode name))
                (jput part :value name)
                (jput line :curve name)
                (rebuild line)))
            ;; Die ganze Folge neu beurteilen, nicht nur die umbenannten Zeilen.
            (recheck-curves document command.clip)
            [command.clip]))))

(fn by-target [document command for-node for-curve]
  "set-key, move-key und remove-key nennen :node (Versatz) oder :curve (Wertkurve), nicht beides."
  (if (and (not= command.node nil) (not= command.curve nil)) (values nil "Schlüssel: :node oder :curve, nicht beides")
      (not= command.curve nil) (for-curve document command)
      (for-node document command)))

(fn command-any-set-key [document command]
  (by-target document command command-set-key command-set-curve-key))
(fn command-any-move-key [document command]
  (by-target document command command-move-key command-move-curve-key))
(fn command-any-remove-key [document command]
  (by-target document command command-remove-key command-remove-curve-key))

(fn dump [value]
  "Inhalt einer Tabelle als Text mit sortierten Schlüsseln, Zahlen mit 17 Stellen (Vergleich zweier Stände)."
  (case (type value)
    :table (let [keys (icollect [k (pairs value)] k)]
             (table.sort keys (fn [a b] (< (tostring a) (tostring b))))
             (.. "{" (table.concat (icollect [_ k (ipairs keys)] (.. (tostring k) "=" (dump (. value k)))) ",") "}"))
    :number (string.format "%.17g" value)
    _ (tostring value)))

(fn readback-problem [document]
  "Text → Modell → Text → Modell gleich? Sonst der Grund (die Datei läse sich anders, als das Dokument sie meint)."
  (let [text (write-text document)
        (again why) (read-text text document.name)]
    (if (not again) why
        (not= (write-text again) text) "der Text änderte sich beim Lesen"
        (not= (dump (edits again)) (dump (edits document))) "sie wirkte anders als im Dokument")))

(fn guarded [run]
  "Jeder Befehl nennt einen gültigen Ablauf (Text ohne Steuerzeichen, kein Lua-Fehler bei einer
  Zahl), und was er annimmt, liest sich nach dem Schreiben genauso; sonst lehnt er ab (documents nimmt dann zurück).
  Nur wenn der Stand vor dem Befehl den Rundweg bestand; eine schon kaputte Datei (trim start=1 end=0)
  lässt sich weiter schrittweise richten."
  (fn [document command]
    (if (and (not= command.clip nil) (not (valid-node? command.clip)))
        (values nil "clip: erwartet einen Namen ohne Steuerzeichen")
        (let [text-before (write-text document)
              edits-before (dump (edits document))
              (units reason) (run document command)]
          (if (not units) (values nil reason)
              (let [problem (readback-problem document)
                    again (and problem (read-text text-before document.name))
                    sound-before (and again (= (dump (edits again)) edits-before))]
                (if (and problem sound-before)
                    (values nil (.. "abgelehnt: die Datei läse sich danach anders (" (tostring problem) ")"))
                    units)))))))

(local commands {:set-field command-set-field :reset-field command-reset-field :settle command-settle
                 :set-event command-set-event :reset-event command-reset-event
                 :add-event command-add-event :remove-event command-remove-event
                 :move-event command-move-event :rename-event command-rename-event
                 :add-clip command-add-clip :remove-clip command-remove-clip
                 :derive-mirrored command-derive-mirrored :set-mirror-names command-set-mirror-names
                 :reset-mirror-names command-reset-mirror-names
                 :set-key command-any-set-key :move-key command-any-move-key
                 :remove-key command-any-remove-key
                 :set-tangent command-set-tangent
                 :rename-curve command-rename-curve})
(each [name run (pairs commands)] (tset commands name (guarded run)))

(fn clips-path [file]
  "Die Datei der Nachbesserungen zu einer Datei mit Abläufen: assets/models/walker.glb → assets/models/walker.clips."
  (when (= (type file) :string)
    (let [plain (or (file:match "^(.-)#") file)]
      (.. (or (plain:match "^(.*)%.[^./]+$") plain) ".clips"))))

(fn offset-value [document name node field]
  "Der eigene Wert eines Felds der Zeile offset <node> ({x y z}), sonst nil."
  (let [line (offset-line document name node)]
    (when (and line (not line.bad)) (written line field))))

(fn inherited-offset [document name node field]
  "Der geerbte Wert eines Felds offset <node> über die Kette source= (ein gespiegelter Ablauf erbt seine
  Versätze nur in die Schicht vor dem Spiegeln, sein eigener Versatz beginnt bei 0), sonst nil (0)."
  (var at name)
  (var result nil)
  (var steps 0)
  ;; Dieselbe Regel wie offset-layers: Das Erbe Feld für Feld reißt am Übergang einer ungespiegelten Quelle zu einem
  ;; gespiegelten Ablauf ab (dort wandert es vor das Spiegeln).
  (while (and at (= result nil) (< steps 64))
    (let [source (and (clip-line document at) (source-of document at))
          cut (and source (mirrored? document at) (not (mirrored? document source)))]
      (set at (when (and source (not cut) (clip-line document source)) source))
      (when at (set result (offset-value document at node field)))
      (set steps (+ steps 1))))
  result)

(fn keys-of [document name]
  "Die eigenen Schlüssel eines Blocks: [{:node :at :rotation :position}] in Dateifolge (auch Null-Schlüssel)."
  (icollect [_ line (ipairs (items-of document name))]
    (when (and (= line.name "key") (not line.bad))
      {:node line.node :at (written line "at") :rotation (written line "rotation") :position (written line "position")})))

(fn curve-keys-of [document name]
  "Die eigenen Schlüssel der Wertkurven eines Blocks: [{:name :at :value}] in Dateifolge (wirksame Zeilen)."
  (own-curves document name))

(fn inherited-curve-keys [document name]
  "Die geerbten Schlüssel der Wertkurven eines abgeleiteten Ablaufs ({:name :at :value :mirrored}), Zeiten im
  eigenen Ausschnitt: in einem gespiegelten Ablauf alle der Schicht davor (:mirrored true: die Engine
  spiegelt ihre Namen), dazu die geerbten der Schicht danach, die kein eigener Schlüssel ersetzt."
  (let [source (source-of document name)
        parent (when (and source (clip-line document source)) (resolved document source 0))
        (before after) (if parent (curve-layers document name parent) (values [] []))
        out (icollect [_ k (ipairs before)]
              (let [copy (copy-curve k nil)] (set copy.mirrored true) copy))]
    (each [_ k (ipairs after)]
      (when k.inherited (table.insert out (copy-curve k nil))))
    out))

(fn event-ops-of [document name]
  "Die Ereigniszeilen eines Blocks wie gelesen: {:event :ordinal :at :off} (auch wirkungslose), für die Ansicht."
  (icollect [_ line (ipairs (items-of document name))]
    (when (and (= line.name "event") (not line.bad))
      {:event line.event :ordinal line.ordinal :at (written line "at") :off (= (written line "off") true)})))

{: version : limits :items ITEMS : by-item : read-text : write-text : new-document : empty? : clip-names : clip-line
 : items-of : value-at : effective : field-state : event-state : edits : commands : clips-path : split-event
 : source-of : event-ops-of : format-number : mirror-names : mirror-names-text : mirrored? : mirror-name
 : offset-value : inherited-offset : keys-of : key-line : offset-line : triple-text
 : curve-name? : curve-line : curve-keys-of : inherited-curve-keys : tangent-of : tangent-problem
 : same-engine-time? : same-inherited-time? : stats}
