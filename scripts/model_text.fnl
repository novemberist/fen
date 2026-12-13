;; Einstellungen je Modell als Text: <Modell>.model neben der Datei des Modells (kiste.glb → kiste.model), ohne Engine.
;; Wie .import in Godot oder .meta in Unity, aber nur mit den Abweichungen von der Vorgabe der Engine; ohne Datei gilt
;; die Vorgabe. Netzdaten bleiben in Blender.
;;
;;   model 1
;;   clips from=assets/models/walker.glb          # eine Zeile je Ablaufquelle, Reihenfolge = Vorrang
;;   clips from=assets/models/walker.glb positions=all
;;   detail auto=true tolerance=2 draw-distance=120
;;   derived strength=3 blur=1
;;   import full-materials=true skin-weights=raw
;;
;; Zeilenstil wie .material und .scene (text_lines.fnl): `#` beginnt einen Kommentar am Wortanfang, Wörter enden an
;; Leerraum; Unverändertes schreibt write-text bytegleich zurück. derived ist eine Regel: Steht die
;; Zeile, gilt sie als vollständiger Satz (was sie nicht nennt, mit der Vorgabe der Engine), off=true schaltet
;; ausdrücklich aus. detail und import nennen einzelne Werte; was fehlt, bleibt unberührt. clips darf als
;; einzige Zeile mehrfach stehen (je Quelle eine, dieselbe Quelle zweimal ist ein Fehler); positions=root (Vorgabe)
;; übernimmt nur die Lage der Wurzel, positions=all alle Orte. Bauart der Datei ist ein Fehler (nil und
;; „datei:zeile: Grund“), unbekannte Zeilen, Felder und falsche Werte sind Meldungen (document.problems), der Text
;; bleibt stehen. Alle Änderungen über das Journal.
(local {:put jput :insert jinsert :remove jremove} (require :journal))
(local {: finite? : format-number : skip-space : lex : bare-word : control? : encode} (require :text_lines))

;; Zeilen, die ein anderer Weg ersetzt hat: Sie lesen sich als Meldung mit dem neuen Weg.
;; wind: Das Wiegen im Wind steht je Teil im Material.
(local retired-lines {:wind "wind gibt es nicht mehr: Wind steht im Material (node w wind amount=…, wire w surface.offset)"})

(local version 1)
(local limits {:bytes (* 256 1024) :line 4096 :lines 1024 :problems 100})

;; Je Zeile die Felder in fester Folge: Art, Vorgabe der Engine, Grenzen. Die Vorgaben sind die der Setzer
;; (model_rules.fnl); der Inspektor zeigt sie als geerbten Wert. :rule: eine Zeile ist ein vollständiger Satz.
;; :repeat: die Zeile darf mehrfach stehen (nur clips, je Ablaufquelle eine).
(local LINES
  [{:name "clips" :repeat true
    :fields [{:name "from" :type :string :default "" :required true}
             {:name "positions" :type :enum :default "root" :choices ["root" "all"]}]}
   {:name "detail"
    :fields [{:name "auto" :type :boolean :default false}
             {:name "tolerance" :type :number :default 0 :min 0 :max 64 :step 0.5 :unit "px"}
             {:name "draw-distance" :type :number :default 0 :min 0 :step 1 :unit "m"}]}
   {:name "derived" :rule true
    :fields [{:name "normal" :type :boolean :default true}
             {:name "surface" :type :boolean :default true}
             {:name "wrap" :type :boolean :default true}
             {:name "strength" :type :number :default 2 :min 0 :max 128 :step 0.1}
             {:name "blur" :type :integer :default 0 :min 0 :max 32}
             {:name "highpass" :type :integer :default 0 :min 0 :max 32}
             {:name "invert-height" :type :boolean :default false}
             {:name "invert-roughness" :type :boolean :default false}
             {:name "rough-min" :type :number :default 0.35 :min 0 :max 1 :step 0.01}
             {:name "rough-max" :type :number :default 0.9 :min 0 :max 1 :step 0.01}
             {:name "contrast" :type :number :default 1 :min 0 :max 8 :step 0.05}
             {:name "variance" :type :number :default 0 :min 0 :max 8 :step 0.05}
             {:name "metal" :type :number :default 0 :min 0 :max 1 :step 0.01}
             {:name "metal-rule" :type :enum :default "fixed" :choices ["fixed" "threshold"]}
             {:name "threshold" :type :number :default 0.7 :min 0 :max 1 :step 0.01}
             {:name "lightmap-relief" :type :number :default 0 :min 0 :max 1 :step 0.01}
             {:name "lightmap-occlusion" :type :boolean :default false}]}
   {:name "import"
    :fields [{:name "full-materials" :type :boolean :default false}
             {:name "tangents" :type :enum :default "sign" :choices ["sign" "interpolated"]}
             {:name "skin-weights" :type :enum :default "normalized" :choices ["normalized" "raw"]}
             {:name "skin-normals" :type :enum :default "inverse" :choices ["inverse" "weighted"]}
             {:name "keep-nodes" :type :boolean :default false}
             {:name "source-normals" :type :boolean :default false}
             {:name "material-uvs" :type :boolean :default false}]}])

(local by-name {})
(each [_ spec (ipairs LINES)]
  (tset by-name spec.name spec)
  (set spec.by-field {})
  (each [_ field (ipairs spec.fields)] (tset spec.by-field field.name field)))

;; Das Feld „an“ einer Regelzeile ist keine Angabe der Datei: Es steht für die Zeile selbst (an, solange sie steht
;; und off=true fehlt). Vorgabe der Engine: aus.
(local ON {:name "on" :type :boolean :default false})

(fn field-spec [line-name field]
  (let [spec (. by-name line-name)]
    (when spec
      (if (and spec.rule (= field "on")) ON
          (and spec.rule (= field "off")) {:name "off" :type :boolean :default false}
          (. spec.by-field field)))))

;;; Werte

(fn typed [field text]
  "Der Wert eines Felds aus seinem Text oder nil und der Grund."
  (case field.type
    :boolean (if (= text "true") true (= text "false") false (values nil "erwartet true oder false"))
    :enum (let [found (accumulate [hit nil _ choice (ipairs field.choices) &until hit] (when (= choice text) choice))]
            (if found found (values nil (.. "erwartet " (table.concat field.choices ", ")))))
    :string (if (= text "") (values nil "erwartet einen Pfad") text)
    _ (let [number (tonumber text)]
        (if (not (and number (finite? number))) (values nil "erwartet eine Zahl")
            (and (= field.type :integer) (not= number (math.floor number))) (values nil "erwartet eine ganze Zahl")
            (and field.min (< number field.min)) (values nil (.. "kleiner als " field.min))
            (and field.max (> number field.max)) (values nil (.. "größer als " field.max))
            number))))

(fn value-text [field value]
  "Der Text eines Werts für die Datei oder nil und der Grund, wenn er nicht passt."
  (let [text (case (type value)
               :boolean (if value "true" "false")
               :number (format-number value)
               :string value
               _ nil)]
    (if (not text) (values nil (.. "Wert dieser Art gibt es nicht: " (tostring value)))
        (let [(ok reason) (typed field text)]
          (if (= ok nil) (values nil (.. field.name ": " reason)) text)))))

;;; Lesen

(fn fail [reading reason]
  (error {:model-error (.. reading.name ":" reading.number ": " reason)}))

(fn note-problem [reading reason]
  (let [document reading.document]
    (set document.problem-count (+ document.problem-count 1))
    (when (<= document.problem-count reading.limits.problems)
      (table.insert document.problems (.. reading.name ":" reading.number ": " reason)))))

(fn line-of [document name]
  "Die Zeile mit diesem Namen oder nil."
  (var found nil)
  (each [_ line (ipairs document.lines) &until found]
    (when (and (= line.kind :line) (= line.name name)) (set found line)))
  found)

(fn field-of [line key]
  (var found nil)
  (each [_ part (ipairs line.parts) &until found]
    (when (= part.key key) (set found part)))
  found)

(fn clips-lines [document]
  "Alle Zeilen clips in Dateifolge (je Ablaufquelle eine)."
  (icollect [_ line (ipairs document.lines)]
    (when (and (= line.kind :line) (= line.name "clips")) line)))

(fn clips-line-of [document from]
  "Die Zeile clips dieser Quelle oder nil."
  (var found nil)
  (each [_ line (ipairs (clips-lines document)) &until found]
    (let [part (field-of line "from")]
      (when (and part (not part.bad) (= part.value from)) (set found line))))
  found)

(fn clips-unit [from]
  "Der Name einer Quelle als Einheit des Inspektors: clips <Pfad>."
  (.. "clips " (tostring from)))

(fn split-field [token]
  (let [raw token.raw
        equals (raw:find "=" 1 true)]
    (when (and equals (> equals 1) (not= (raw:byte 1) 34))
      (values (raw:sub 1 (- equals 1)) (or token.quoted (raw:sub (+ equals 1)))))))

(fn parts-of [tokens]
  (icollect [_ token (ipairs tokens)]
    (let [(key value) (split-field token)]
      (if key {:sep token.sep :raw token.raw : key : value}
          {:sep token.sep :raw token.raw :value (or token.quoted token.raw)}))))

(fn check-line [reading line]
  (let [spec (. by-name line.name)]
    (if (not spec)
        (note-problem reading (or (. retired-lines line.name)
                                  (.. "Zeile " line.name " kennt der Leser nicht; der Text bleibt stehen")))
        (let [seen {}]
          (each [index part (ipairs line.parts)]
            (when (> index 1)
              (if (not part.key) (note-problem reading (.. line.name ": Wort " part.raw " ohne Feld"))
                  (do
                    (when (. seen part.key) (fail reading (.. "Feld " part.key " steht zweimal in der Zeile")))
                    (tset seen part.key true)
                    (let [field (field-spec line.name part.key)]
                      (if (or (not field) (= part.key "on"))
                          (note-problem reading (.. line.name ": Feld " part.key " gibt es nicht"))
                          (let [(value reason) (typed field part.value)]
                            (when (= value nil)
                              (set part.bad true)
                              (note-problem reading (.. line.name "." part.key ": " reason))))))))))
          ;; clips nennt Pflichtfeld from; dieselbe Quelle zweimal ist ein Fehler (je Quelle eine Zeile). Die
          ;; Reihenfolge der Zeilen ist der Vorrang der Quellen.
          (when (= line.name "clips")
            (let [from (field-of line "from")]
              (if (not from)
                  (note-problem reading "clips: Feld from fehlt; die Zeile wirkt nicht")
                  (when (not from.bad)
                    (each [_ other (ipairs reading.document.lines)]
                      (when (and (= other.kind :line) (= other.name "clips"))
                        (let [earlier (field-of other "from")]
                          (when (and earlier (not earlier.bad) (= earlier.value from.value))
                            (fail reading (.. "Quelle " from.value " steht zweimal"))))))))))))
    (when (not (and spec spec.repeat))
      (var twice false)
      (each [_ other (ipairs reading.document.lines)]
        (when (and (= other.kind :line) (= other.name line.name)) (set twice true)))
      (when twice (fail reading (.. "Zeile " line.name " steht zweimal"))))))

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
                    (when (not= word "model") (fail reading "erwartet als erste Zeile model 1"))
                    (when (not number) (fail reading "erwartet model <Fassung>"))
                    (when (or (< number 1) (> number version))
                      (fail reading (.. "Fassung " given " kennt dieser Leser nicht (bis " version ")")))
                    (when (. tokens 3) (fail reading "hinter model 1 steht nichts"))
                    (set document.version number)
                    (set line.kind :head))
                  (do
                    (when (not word) (fail reading "erwartet einen Namen am Anfang der Zeile"))
                    (set line.name word)
                    (set line.kind :line)
                    (check-line reading line))))))
      (table.insert document.lines line))))

(fn parse [text name chosen]
  (let [document {: name :bom "" :lines [] :problems [] :problem-count 0 :ending "\n"}
        reading {: document : name :limits chosen :number 0}
        size (length text)]
    (when (> size chosen.bytes) (error {:model-error (.. name ": größer als " chosen.bytes " Bytes")}))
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
    (when (not document.version) (error {:model-error (.. name ": keine Kopfzeile (model 1)")}))
    document))

(fn read-text [text name options]
  "Liest den Text einer Modelldatei. Liefert das Dokument oder nil und „name:zeile: Grund“."
  (let [label (or name "model")
        chosen {}]
    (each [key value (pairs limits)] (tset chosen key value))
    (each [key value (pairs (or (and options options.limits) {}))] (tset chosen key value))
    (if (not= (type text) :string) (values nil (.. label ": kein Text"))
        (let [(ok result) (pcall parse text label chosen)]
          (if ok result
              (and (= (type result) :table) result.model-error) (values nil result.model-error)
              (error result 0))))))

(fn write-text [document]
  (let [out [document.bom]]
    (each [_ line (ipairs document.lines)]
      (table.insert out line.text)
      (table.insert out line.ending))
    (table.concat out)))

(fn new-document [name]
  "Ein Dokument ohne Angabe: nur die Kopfzeile."
  (read-text "model 1\n" name))

(fn empty? [document]
  "Ob das Dokument nichts trägt außer der Kopfzeile (keine Zeile, kein Kommentar): Dann steht keine Datei."
  (var found false)
  (each [_ line (ipairs document.lines) &until found]
    (when (or (= line.kind :line) (= line.kind :comment)
              (and (= line.kind :head) line.tail (line.tail:find "#" 1 true)))
      (set found true)))
  (not found))

;;; Werte für das Anwenden und den Inspektor

(fn written [line key]
  "Der gelesene Wert eines Felds der Zeile oder nil (fehlt oder falsch)."
  (let [part (and line (field-of line key))
        field (and part (field-spec line.name key))]
    (when (and part field (not part.bad)) (pick-values 1 (typed field part.value)))))

(fn clips-value-at [document from field]
  "Der Wert eines Felds der Quelle: „on“ ist wahr, solange die Zeile steht; sonst der Wert der Datei oder nil."
  (let [line (clips-line-of document from)]
    (when line
      (if (= field "on") true (written line field)))))

(fn value-at [document name field]
  "Der Wert, den die Datei für ein Feld nennt, sonst nil. Bei einer Regelzeile ist „on“ die Zeile selbst."
  (let [line (line-of document name)
        spec (. by-name name)]
    (if (not line) nil
        (and spec spec.rule (= field "on")) (not= (written line "off") true)
        (written line field))))

(fn rule-options [line]
  "Der Satz einer Regelzeile: false bei off=true, sonst Feld → Wert (Schlüssel wie in model_rules.fnl)."
  (if (= (written line "off") true) false
      (let [result {}]
        (each [_ field (ipairs (. by-name line.name :fields))]
          (let [value (written line field.name)]
            (when (not= value nil)
              (tset result field.name
                    (if (= field.name "factor") (tonumber value)
                        (= field.type :enum) value
                        value)))))
        result)))

(fn settings [document]
  "Was die Datei sagt, je Zeile (fehlende Zeilen fehlen); clips ist die Folge der Ablaufquellen in Zeilenreihenfolge."
  (let [result {}]
    (each [_ spec (ipairs LINES)]
      (if spec.repeat
          (let [found (icollect [_ line (ipairs (clips-lines document))]
                        (let [from (written line "from")]
                          (when from {:from from :positions (or (written line "positions") "root")})))]
            (when (> (length found) 0) (tset result spec.name found)))
          (let [line (line-of document spec.name)]
            (when line
              (tset result spec.name
                    (if spec.rule (rule-options line)
                        (let [found {}]
                          (each [_ field (ipairs spec.fields)]
                            (tset found field.name (written line field.name)))
                          found)))))))
    result))

(fn clip-sources [document]
  "Die Ablaufquellen der Datei in Zeilenreihenfolge wie in settings.clips."
  (or (. (settings document) :clips) []))

;;; Ändern

(fn rebuild [line]
  (let [out [line.indent]]
    (each [_ part (ipairs line.parts)]
      (table.insert out part.sep)
      (table.insert out part.raw))
    (table.insert out line.tail)
    (jput line :text (table.concat out))))

(fn position-of [document line]
  (accumulate [found nil index other (ipairs document.lines) &until found]
    (when (= other line) index)))

(fn line-rank [name]
  (accumulate [found 99 index spec (ipairs LINES)] (if (= spec.name name) index found)))

(fn insert-line [document name]
  "Eine neue Zeile ohne Felder; sie kommt hinter die letzte Zeile, die im Schema vor ihr steht (sonst hinter den Kopf)."
  (let [line {:text name :ending document.ending :indent "" :tail "" :kind :line : name :made-here true
              :parts [{:sep "" :raw name :value name}]}
        rank (line-rank name)]
    (var at 1)
    (each [index other (ipairs document.lines)]
      (when (or (= other.kind :head) (and (= other.kind :line) (< (line-rank other.name) rank)))
        (set at index)))
    (let [previous (. document.lines at)]
      (when (= previous.ending "")
        (jput previous :ending document.ending)
        (set line.ending "")))
    (jinsert document.lines (+ at 1) line)
    line))

(fn remove-line [document line]
  (let [at (position-of document line)]
    (when (and (= at (length document.lines)) (= line.ending "") (> at 1))
      (jput (. document.lines (- at 1)) :ending ""))
    (jremove document.lines at)))

(fn comment-of [line]
  "Der Kommentar am Ende einer Zeile (ab #) oder nil."
  (and line.tail (line.tail:match "#.*$")))

(fn drop-line [document line]
  "Nimmt eine Zeile heraus; ein Kommentar am Zeilenende bleibt als Kommentarzeile an ihrer Stelle (Kommentare
  bleiben immer), Kommentarzeilen darüber ohnehin."
  (let [remark (comment-of line)]
    (if remark
        (do (jput line :kind :comment)
            (jput line :name nil)
            (jput line :text (.. (or line.indent "") remark)))
        (remove-line document line))))

(fn remove-part [line part]
  (let [at (accumulate [found nil index other (ipairs line.parts) &until found] (when (= other part) index))]
    (jremove line.parts at)
    (rebuild line)))

(fn field-count [line]
  (accumulate [count 0 _ part (ipairs line.parts)] (if part.key (+ count 1) count)))

(fn command-set-field [document command]
  "set-field: :line :field :value. Fehlt die Zeile, entsteht sie. „on“ einer Regelzeile: true legt die Zeile an (und
  nimmt off heraus), false nimmt sie heraus."
  (let [name command.line
        key command.field
        spec (. by-name (tostring name))
        field (field-spec name key)]
    (if (not spec) (values nil (.. "Zeile " (tostring name) " gibt es nicht"))
        (not field) (values nil (.. name ": Feld " (tostring key) " gibt es nicht"))
        (= key "on")
        (let [line (line-of document name)]
          (set command.old (value-at document name "on"))
          (if (= command.value true)
              (let [line (or line (insert-line document name))
                    off (field-of line "off")]
                (when off (remove-part line off))
                [name])
              (= command.value false)
              (do (when line (drop-line document line)) [name])
              (values nil "on: erwartet true oder false")))
        (let [(text reason) (value-text field command.value)]
          (if (not text) (values nil reason)
              (let [line (or (line-of document name) (insert-line document name))
                    part (field-of line key)]
                (set command.old (and part part.value))
                (if part
                    (do (jput part :raw (.. key "=" text)) (jput part :value text) (jput part :bad nil))
                    ;; Neue Felder in Schemafolge: vor das erste, das im Schema später steht.
                    (let [order (accumulate [found 99 index other (ipairs spec.fields)]
                                  (if (= other.name key) index found))]
                      (var at (+ (length line.parts) 1))
                      (each [index other (ipairs line.parts) &until (<= at index)]
                        (when (and other.key (> (accumulate [found 99 rank f (ipairs spec.fields)]
                                                  (if (= f.name other.key) rank found))
                                                order))
                          (set at index)))
                      (jinsert line.parts at {:sep " " :raw (.. key "=" text) : key :value text})))
                (rebuild line)
                [name]))))))

(fn command-reset-field [document command]
  "reset-field: nimmt ein Feld heraus. „on“ nimmt die Regelzeile heraus; eine andere Zeile ohne Feld geht mit, eine
  Regelzeile bleibt (sie ist dann an mit den Vorgaben)."
  (let [name command.line
        spec (. by-name (tostring name))
        line (and spec (line-of document name))]
    (if (not line) (values nil (.. (tostring name) " steht nicht in der Datei"))
        (and spec.rule (= command.field "on"))
        (do (set command.old true) (drop-line document line) [name])
        (let [part (field-of line command.field)]
          (if (not part) (values nil (.. name "." (tostring command.field) " steht nicht in der Datei"))
              (do
                (set command.old part.value)
                (remove-part line part)
                ;; Eine leere Wertzeile geht nur mit, wenn der Editor sie angelegt hat und kein Kommentar daran steht;
                ;; eine Zeile aus der Datei bleibt (wind ohne Feld ist gültig und ändert nichts).
                (when (and (not spec.rule) (= (field-count line) 0) line.made-here (not (comment-of line)))
                  (remove-line document line))
                [name]))))))

(fn command-remove-line [document command]
  (let [line (line-of document (tostring command.line))]
    (if (not line) (values nil (.. (tostring command.line) " steht nicht in der Datei"))
        (do (remove-line document line) [command.line]))))

;;; Ablaufquellen: die einzige Zeile, die mehrfach stehen darf. Je Quelle eine Zeile; ihre Reihenfolge ist der
;; Vorrang. Die Einheit des Inspektors heißt „clips <Pfad>“, damit jede Quelle eigene Felder hat.

(fn clip-line [from positions]
  "Eine neue Zeile clips; positions=root ist die Vorgabe und steht nicht in der Datei."
  ;; Der Pfad ist ein Wort der Datei: mit Leerzeichen in Anführungszeichen, sonst läse ihn die Datei nicht zurück.
  (let [word (.. "from=" (encode from))
        raw (.. "clips " word (if (= positions "all") " positions=all" ""))
        parts [{:sep "" :raw "clips" :value "clips"}
               {:sep " " :raw word :key "from" :value from}]]
    (when (= positions "all")
      (table.insert parts {:sep " " :raw "positions=all" :key "positions" :value "all"}))
    {:text raw :ending "" :indent "" :tail "" :kind :line :name "clips" :made-here true :parts parts}))

(fn insert-clips-line [document from positions]
  "Hängt eine Quelle hinter die letzte Quelle (sonst hinter den Kopf): Die Reihenfolge bleibt der Vorrang."
  (let [existing (clips-lines document)
        line (clip-line from positions)
        at (if (> (length existing) 0) (position-of document (. existing (length existing))) 1)
        previous (. document.lines at)]
    (set line.ending document.ending)
    (when (= previous.ending "")
      (jput previous :ending document.ending)
      (set line.ending ""))
    (jinsert document.lines (+ at 1) line)
    line))

(fn clips-field-value [field text]
  "Ein Wert der Quelle aus dem Text oder nil und der Grund."
  (let [spec (field-spec "clips" field)]
    (if (not spec) (values nil (.. "clips: Feld " (tostring field) " gibt es nicht"))
        (typed spec text))))

(fn command-add-clips [document command]
  "add-clips: :from (Pflicht) und :positions (root oder all, Vorgabe root); dieselbe Quelle zweimal ist ein Fehler."
  (let [(from reason) (clips-field-value "from" (tostring (or command.from "")))
        (positions position-reason) (clips-field-value "positions" (tostring (or command.positions "root")))]
    (if (not from) (values nil reason)
        (not positions) (values nil position-reason)
        (clips-line-of document from) (values nil (.. "Quelle " from " steht schon in der Datei"))
        (do (insert-clips-line document from positions) [command.from]))))

(fn command-remove-clips [document command]
  "remove-clips: nimmt die Zeile einer Quelle heraus (ein Kommentar am Zeilenende bleibt stehen)."
  (let [from (tostring command.from)
        line (clips-line-of document from)]
    (if (not line) (values nil (.. "Quelle " from " steht nicht in der Datei"))
        (do (set command.old (or (written line "positions") "root")) (drop-line document line) [command.from]))))

(fn command-set-clips-field [document command]
  "set-clips-field: :from nennt die Quelle, :field und :value; on false nimmt die Zeile heraus, on true legt sie an."
  (let [from (tostring command.from)
        line (clips-line-of document from)
        field (tostring command.field)]
    (if (= field "from") (values nil "from lässt sich nicht umbenennen; Quelle entfernen und neu hinzufügen")
        (= field "on")
        (if (= command.value true)
            (if line [command.from]
                (let [(positions reason) (clips-field-value "positions" (tostring (or command.positions "root")))]
                  (if (not positions) (values nil reason)
                      (do (insert-clips-line document from positions) [command.from]))))
            (= command.value false)
            (if line (do (set command.old true) (drop-line document line) [command.from])
                [command.from])
            (values nil "on: erwartet true oder false"))
        (not line) (values nil (.. "Quelle " from " steht nicht in der Datei"))
        (let [(text reason) (clips-field-value field (tostring command.value))]
          (if (not text) (values nil reason)
              (let [part (field-of line field)]
                (set command.old (and part part.value))
                (if part
                    (do (jput part :raw (.. field "=" text)) (jput part :value text) (jput part :bad nil))
                    (jinsert line.parts (+ (length line.parts) 1)
                             {:sep " " :raw (.. field "=" text) :key field :value text}))
                (rebuild line)
                [command.from]))))))

(fn command-reset-clips-field [document command]
  "reset-clips-field: „on“ nimmt die Zeile heraus, positions nimmt die Lage heraus (dann gilt root)."
  (let [from (tostring command.from)
        line (clips-line-of document from)
        field (tostring command.field)]
    (if (not line) (values nil (.. "Quelle " from " steht nicht in der Datei"))
        (= field "on") (do (set command.old true) (drop-line document line) [command.from])
        (= field "from") (values nil "from ist Pflicht und lässt sich nicht zurücksetzen")
        (let [part (field-of line field)]
          (if (not part) (values nil (.. "clips " from "." field " steht nicht in der Datei"))
              (do (set command.old part.value) (remove-part line part) [command.from]))))))

(local commands {:set-field command-set-field :reset-field command-reset-field :remove-line command-remove-line
                 :add-clips command-add-clips :remove-clips command-remove-clips
                 :set-clips-field command-set-clips-field :reset-clips-field command-reset-clips-field})

(fn settings-path [model]
  "Die Datei der Einstellungen zu einem Modell: assets/models/kiste.glb#Deckel → assets/models/kiste.model."
  (when (= (type model) :string)
    (let [file (or (model:match "^(.-)#") model)]
      (.. (or (file:match "^(.*)%.[^./]+$") file) ".model"))))

{: version : limits :lines LINES : by-name : field-spec : read-text : write-text : new-document : empty?
 : line-of : field-of : value-at : settings : clip-sources : clips-lines : clips-line-of : clips-unit : clips-value-at
 : commands : settings-path}
