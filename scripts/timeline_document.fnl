;; Zeitleisten als Dokumente: das Format :timeline für documents.fnl, mit Befehlen und Rückgängig über das Journal
;; (die Ansicht im Editor baut darauf). Ohne Engine lauffähig. Eine Einheit ist der Name einer Zeile
;; (timeline_text.units-of: „length“, „track tor transform.rotation“, „tor transform.rotation/key 2“, „marker 1“).
;;
;;   (require :timeline_document)
;;   (local doc (documents.open :timeline text "scenes/hof.timeline"))
;;   (documents.run doc {:do :add-track :id "tor" :target "transform.rotation"})
;;   (documents.run doc {:do :add-key :track "tor transform.rotation" :at 2 :value [0 90 0] :ease "linear"})
;;   (documents.undo doc)
;;
;; Ein Befehl prüft nur, was den Text unlesbar machte (Namen, doppelte
;; Spuren, gleiche Zeit zweier Schlüssel einer Spur); die Bedeutung prüft danach timeline_check (check doc).
(local tt (require :timeline_text))
(local check (require :timeline_check))
(local documents (require :documents))
(local {:put jput} (require :journal))
(local lang (require :lang))
(tt.set-translator lang.t)
(local say tt.say)

(fn refuse [key args] (values nil (say key args)))

(fn line-unit? [document unit]
  (not= nil (tt.line-of document unit)))

(fn track-end [document track]
  "Die Stelle der letzten Zeile der Spur (Kopf oder eingerückt)."
  (tt.last-content document (fn [line] (or (= line.track track) (and (= line.name "track") (= line.key track))))))

(fn top-end [document]
  "Die Stelle hinter der letzten Zeile mit Inhalt (oder dem Kopf)."
  (tt.last-content document (fn [_] true)))

(fn add-line [document at fields]
  (let [line (tt.new-line document fields)]
    (tt.insert-at document at line)
    line))

(fn fields-problem [fields]
  "Grund, warum eine Liste [[feld wert] …] keine Zeile ergibt (doppeltes oder ungültiges Feld, Wert ohne Textform),
  sonst nil; so entsteht nie Text, den der Leser ablehnt."
  (let [seen {}]
    (accumulate [problem nil _ pair (ipairs (or fields [])) &until problem]
      (let [[field value] pair]
        (if (not (and (= (type field) :string) (field:find "^[%l][%w-]*$"))) [:cmd_field_bad {:field (tostring field)}]
            (. seen field) [:cmd_field_bad {:field field}]
            (not (tt.value-text value)) [:cmd_value_bad {:value (tostring value)}]
            (do (tset seen field true) nil))))))

(fn time-text? [value]
  (and (= (type value) :number) (= value value) (>= value 0) (< value math.huge)))

;;; Befehle

(fn command-set-field [document command]
  "set-field: :line (Einheit), :field, :value. Setzt ein Feld feld=wert (legt es hinten an)."
  (let [line (and command.line (tt.line-of document command.line))
        text (tt.value-text command.value)]
    (if (not line) (refuse :cmd_no_line {:unit (tostring command.line)})
        (not (and (= (type command.field) :string) (command.field:find "^[%l][%w-]*$")))
        (refuse :cmd_field_bad {:field (tostring command.field)})
        (not text) (refuse :cmd_value_bad {:value (tostring command.value)})
        (or (= line.kind :head) (= line.name "scene") (= line.name "length") (= line.name "rate"))
        (refuse :cmd_field_line {:line (tostring line.name)})
        (and (= line.name "key") (= command.field "at")
             (accumulate [taken false _ other (ipairs (tt.track-lines-of document line.track)) &until taken]
               (and (not= other line) (= other.name "key") (= (tonumber (tt.field-value other :at)) (tonumber command.value)))))
        (refuse :key_twice {:at text})
        (do (set command.old (tt.set-part line command.field command.value))
            [command.line]))))

(fn command-reset-field [document command]
  "reset-field: nimmt ein Feld heraus (die Zeile bleibt)."
  (let [line (and command.line (tt.line-of document command.line))]
    (if (not line) (refuse :cmd_no_line {:unit (tostring command.line)})
        (not (tt.field-of line command.field)) (refuse :cmd_field_none {:field (tostring command.field)})
        (do (set command.old (tt.drop-part line command.field))
            [command.line]))))

(fn command-set-value [document command]
  "set-value: :line scene, length oder rate, :value. Setzt das Wort der Zeile oder legt die Zeile unter dem Kopf an;
  :value nil nimmt sie heraus."
  (let [name command.line
        line (tt.line-of document name)
        text (and (not= command.value nil) (tt.value-text command.value))]
    (if (not (or (= name "scene") (= name "length") (= name "rate"))) (refuse :cmd_no_line {:unit (tostring name)})
        (and (not= command.value nil) (or (not text) (and (not= name "scene") (not (> (or (tonumber text) 0) 0)))))
        (refuse :cmd_value_bad {:value (tostring command.value)})
        (= command.value nil)
        (if line (do (set command.old line.value) (tt.remove-line document line) [name])
            (refuse :cmd_no_line {:unit name}))
        line
        (do (set command.old line.value)
            (tt.set-word line 2 (tt.plain-value command.value))
            (jput line :value (tt.plain-value command.value))
            [name])
        ;; Neu: hinter dem Kopf und den Zeilen scene, length, rate.
        (let [at (tt.last-content document (fn [l] (or (= l.kind :head) (= l.name "scene") (= l.name "length")
                                                      (= l.name "rate"))))]
          (add-line document at {:words [name (tt.plain-value command.value)] :value (tt.plain-value command.value)})
          [name]))))

(fn command-add-track [document command]
  "add-track: :id, :target, :fields [[feld wert] …]. Hängt die Spur ans Ende der Datei."
  (let [unit (and (tt.id? command.id) (tt.id? command.target) (tt.track-unit command.id command.target))]
    (if (not unit) (refuse :cmd_track_bad {:id (tostring command.id) :target (tostring command.target)})
        (line-unit? document unit) (refuse :twice {:unit unit})
        (fields-problem command.fields) (refuse (unpack (fields-problem command.fields)))
        (do (add-line document (top-end document)
                      {:words ["track" command.id command.target] :fields command.fields :id command.id
                       :target command.target :key (.. command.id " " command.target)})
            [unit]))))

(fn command-remove-track [document command]
  "remove-track: :line (Einheit der Spur). Nimmt die Spur samt Schlüsseln und Streifen heraus."
  (let [head (tt.line-of document command.line)]
    (if (not (and head (= head.name "track"))) (refuse :cmd_no_line {:unit (tostring command.line)})
        (do (for [index (length document.lines) 1 -1]
              (let [line (. document.lines index)]
                (when (= line.track head.key) (tt.remove-line document line))))
            (tt.remove-line document head)
            [command.line]))))

(fn command-add-key [document command]
  "add-key: :track (Name „tor transform.rotation“), :at, :value, :ease. Fügt den Schlüssel in Zeitfolge ein (hinter den
  letzten mit kleinerer Zeit); eine Zeit, an der die Spur schon einen hat, lehnt er ab (dafür set-field value)."
  (let [head (tt.line-of document (.. "track " (tostring command.track)))
        text (tt.value-text command.value)
        lines (if head (tt.track-lines-of document head.key) [])
        indent (or (and (. lines 1) (. lines 1 :indent)) "  ")]
    (if (not (and head (= head.name "track"))) (refuse :cmd_no_line {:unit (tostring command.track)})
        (not (time-text? command.at)) (refuse :cmd_value_bad {:value (tostring command.at)})
        (not text) (refuse :cmd_value_bad {:value (tostring command.value)})
        (accumulate [taken false _ line (ipairs lines) &until taken]
          (and (= line.name "key") (= (tonumber (tt.field-value line :at)) command.at)))
        (refuse :key_twice {:at (tt.value-text command.at)})
        (let [before (accumulate [found nil _ line (ipairs lines)]
                       (if (and (= line.name "key") (< (or (tonumber (tt.field-value line :at)) 0) command.at)) line found))
              at (tt.position-of document (or before head))
              fields [["at" command.at] ["value" command.value]]]
          (when command.ease (table.insert fields ["ease" command.ease]))
          (add-line document at {: indent :words ["key"] : fields :track head.key})
          [(.. "track " head.key)]))))

(fn command-add-strip [document command]
  "add-strip: :track, :fields [[feld wert] …] (at und clip). Hinten an die Spur."
  (let [head (tt.line-of document (.. "track " (tostring command.track)))
        lines (if head (tt.track-lines-of document head.key) [])
        indent (or (and (. lines 1) (. lines 1 :indent)) "  ")]
    (if (not (and head (= head.name "track"))) (refuse :cmd_no_line {:unit (tostring command.track)})
        (fields-problem command.fields) (refuse (unpack (fields-problem command.fields)))
        (do (add-line document (track-end document head.key) {: indent :words ["strip"] :fields command.fields
                                                              :track head.key})
            [(.. "track " head.key)]))))

(fn command-add-top [document name command]
  (let [problem (fields-problem command.fields)]
    (if problem (refuse (unpack problem))
        (do (add-line document (top-end document) {:words [name] :fields command.fields})
            [name]))))

(fn command-add-marker [document command]
  "add-marker: :fields [[feld wert] …] (at, name). Hängt die Zeile ans Ende der Datei."
  (command-add-top document "marker" command))

(fn command-add-cut [document command]
  "add-cut: :fields [[feld wert] …] (at, camera). Hängt die Zeile ans Ende der Datei."
  (command-add-top document "cut" command))

(fn command-remove-line [document command]
  "remove-line: :line (Schlüssel, Streifen, Marke, Schnitt)."
  (let [line (tt.line-of document command.line)]
    (if (not (and line (or (= line.name "key") (= line.name "strip") (= line.name "marker") (= line.name "cut"))))
        (refuse :cmd_no_line {:unit (tostring command.line)})
        (do (tt.remove-line document line) [command.line]))))

(local tangent-parts ["tangent" "slope" "in" "out"])

(fn slope-ok? [value width]
  "Eine Steigung, die der Leser so annimmt: endliche Zahl oder Liste endlicher Zahlen der Breite 1 oder width."
  (let [finite (fn [v] (and (= (type v) :number) (= v v) (< (math.abs v) math.huge)))]
    (if (= (type value) :number) (finite value)
        (= (type value) :table)
        (and (or (= (length value) 1) (= (length value) width))
             (accumulate [good true _ v (ipairs value)] (and good (finite v))))
        false)))

(fn command-set-tangent [document command]
  "set-tangent: :line (Einheit eines Schlüssels), :tangent auto|flat|free|broken, bei free :slope, bei broken
  :in und :out (Zahl oder Liste je Anteil). Schreibt die Felder in fester Folge hinten an die Zeile und nimmt die übrigen
  heraus; auto nimmt alle heraus (die Kurve rechnet wieder automatisch)."
  (let [line (and command.line (tt.line-of document command.line))
        tangent command.tangent
        needed (case tangent :free [["slope" command.slope]] :broken [["in" command.in] ["out" command.out]] _ [])]
    (if (not (and line (= line.name "key"))) (refuse :cmd_no_line {:unit (tostring command.line)})
        (not (. {:auto true :flat true :free true :broken true} tangent))
        (refuse :tangent_bad {:tangent (tostring tangent)})
        ;; Nur Felder der Art, nur Steigungen, die der Leser annimmt, nur an Zahlen.
        (or (and (not= tangent :free) (not= command.slope nil))
            (and (not= tangent :broken) (or (not= command.in nil) (not= command.out nil)))
            (accumulate [missing false _ [_ value] (ipairs needed)] (or missing (= value nil))))
        (refuse :tangent_fields {:tangent tangent})
        (and (not= tangent :auto) (not (tt.numbers (or (tt.field-value line :value) ""))))
        (refuse :tangent_numbers)
        (accumulate [bad false _ [_ value] (ipairs needed)]
          (or bad (not (slope-ok? value (length (tt.numbers (tt.field-value line :value)))))))
        (refuse :tangent_width {:n (length (or (tt.numbers (or (tt.field-value line :value) "")) []))})
        (do (set command.old (tt.field-value line :tangent))
            (each [_ field (ipairs tangent-parts)]
              (when (tt.field-of line field) (tt.drop-part line field)))
            (when (not= tangent :auto)
              (tt.set-part line "tangent" tangent)
              (each [_ [field value] (ipairs needed)] (tt.set-part line field value)))
            [command.line]))))

(local commands {:set-tangent command-set-tangent :set-field command-set-field :reset-field command-reset-field :set-value command-set-value
                 :add-track command-add-track :remove-track command-remove-track :add-key command-add-key
                 :add-strip command-add-strip :add-marker command-add-marker :add-cut command-add-cut
                 :remove-line command-remove-line})

(fn describe [command]
  (.. (tostring command.do) " " (tostring (or command.line command.track command.id ""))
      (if command.field (.. "." command.field) "")
      (if (not= command.value nil) (.. "=" (or (tt.value-text command.value) (tostring command.value))) "")
      (if command.tangent (.. " tangent=" (tostring command.tangent)) "")
      (if (not= command.old nil) (.. " (vorher " (tostring command.old) ")") "")))

(fn slot [command]
  "Befehle, die einander in einer Gruppe ersetzen (Ziehen eines Schlüssels)."
  (case command.do
    :set-field (.. (tostring command.line) " " (tostring command.field))
    :set-tangent (.. (tostring command.line) " tangent")
    :set-value (tostring command.line)
    _ nil))

(fn value [document unit _component field]
  (let [line (tt.line-of document unit)]
    (if (not line) nil
        (or (= line.name "scene") (= line.name "length") (= line.name "rate")) line.value
        (tt.field-value line field))))

(fn affected-fields [_document command]
  (case command.do
    (where (or :set-field :reset-field)) [{:unit command.line :component command.line :field command.field}]
    :set-value [{:unit command.line :component command.line :field "value"}]
    :set-tangent (icollect [_ field (ipairs tangent-parts)] {:unit command.line :component command.line : field})
    _ []))

(fn read [text name]
  (let [(document reason) (tt.read-text text name)]
    (if (not document) (values nil reason)
        (do (check.attach document) document))))

(documents.register-format :timeline
  {: read :write tt.write-text : commands : describe : slot : value :affected-fields affected-fields})

(fn format-of [path]
  (when (and (= (type path) :string) (path:find "%.timeline$")) :timeline))

(fn check-document [doc]
  "Prüft den jetzigen Stand eines offenen Dokuments neu: Modell und Meldungen (auch in doc.data.problems). Der Vermerk
  data.model-revision sagt, zu welcher Revision das Modell gehört; die Vorschau des Editors baut daraus, ohne den Text
  ein zweites Mal zu lesen."
  (let [model (check.attach doc.data)]
    (set doc.data.model-revision doc.revision)
    (values model doc.data.issues)))

{: format-of : commands :check check-document}
