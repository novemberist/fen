;; Zeitleisten der Szene `<Name>.timeline` als Text, ohne Engine.
;;
;;   timeline 1
;;   scene scenes/hof.scene                 # Kennungen der Spuren gelten in dieser Szene
;;   length 12
;;   rate 30                                # Raster im Editor; Zeiten stehen in Sekunden
;;   track tor transform.rotation
;;     key at=0 value=0,0,0
;;     key at=2 value=0,95,0 ease=smooth
;;   track wache animation
;;     strip at=1 clip=Winken fade=0.2 loop=false
;;     strip at=4 clip=Winken slot=nachladen
;;   marker at=3 name=Knall
;;   cut at=6 camera=kamera2
;;
;; Zeilenstil wie .animgraph und .scene (`text_lines.fnl`). Zeilen ohne Einrückung: Kopf, scene, length, rate, track,
;; marker, cut; eingerückte Zeilen (key, strip) gehören zur Spur darüber. Das Dokument hält jede Zeile; write-text gibt
;; Unverändertes bytegleich aus. Bauart ist ein Fehler (nil und „datei:zeile: Grund“), alles Übrige prüft
;; timeline_check.fnl und meldet es (document.problems): Die Zeile wirkt dann nicht, der Text bleibt. Alle Änderungen
;; über das Journal.
(local {:put jput :insert jinsert :remove jremove} (require :journal))
(local {: finite? : format-number : skip-space : lex : bare-word : control? : encode} (require :text_lines))

(local version 1)
(local limits {:bytes (* 4 1024 1024) :line 4096 :lines 65536 :problems 100})

(local top-lines {:scene true :length true :rate true :track true :marker true :cut true})
(local track-lines {:key true :strip true})
;; Zeilen, die oben höchstens einmal stehen (ihr Wert ist das zweite Wort).
(local single-lines {:scene true :length true :rate true})

;; Übersetzer der Meldungen (Schlüssel timeline.<key>, assets/lang/*.lang); timeline_document.fnl setzt lang.t, die
;; Laufzeit (timelines.fnl) meldet Schlüssel und Werte, damit nicht jede Szene von assets/lang abhängt.
(var translate nil)

(fn set-translator [f] (set translate f))

(fn plain [key args]
  (let [names (icollect [name (pairs (or args {}))] name)]
    (table.sort names)
    (.. "timeline." key
        (table.concat (icollect [_ name (ipairs names)] (.. " " name "=" (tostring (. args name))))))))

(fn say [key args]
  (if translate (translate (.. "timeline." key) args) (plain key args)))

(fn id? [text]
  "Ob text als Kennung einer Spur taugt: wie in einer Szenendatei (Wort, @Knoten, Pfad mit / bei Vorlagen); kein
  Leerraum, kein = \" #."
  (and (= (type text) :string) (not= text "") (= nil (text:find "[%s=\"#%c]"))))

;;; Wörter

(fn split-field [token]
  (let [raw token.raw
        equals (raw:find "=" 1 true)]
    (when (and equals (> equals 1) (not= (raw:byte 1) 34))
      (values (raw:sub 1 (- equals 1)) (or token.quoted (raw:sub (+ equals 1)))))))

(fn parts-of [tokens]
  (icollect [_ token (ipairs tokens)]
    (let [(key value) (split-field token)]
      (if key
          {:sep token.sep :raw token.raw : key : value}
          {:sep token.sep :raw token.raw :value (or token.quoted token.raw) :quoted (not= token.quoted nil)}))))

(fn numbers [text]
  "Die Zahlen eines Werts mit Kommas oder nil."
  (let [list []]
    (var good (= (type text) :string))
    (when good
      (each [piece (string.gmatch (.. text ",") "([^,]*),")]
        (let [value (tonumber piece)]
          (if (and value (finite? value)) (table.insert list value) (set good false)))))
    (when good list)))

(fn field-of [line key]
  (var found nil)
  (each [_ part (ipairs (or line.parts [])) &until found]
    (when (= part.key key) (set found part)))
  found)

(fn field-value [line key]
  (let [part (field-of line key)] (and part part.value)))

;;; Einheiten

(fn track-unit [id target] (.. "track " (tostring id) " " (tostring target)))

(fn units-of [document]
  "Je Zeile mit Inhalt ihr Name: scene, length, rate, „track tor transform.rotation“, darunter „tor
  transform.rotation/key 2“ und „…/strip 1“ in Folge; Marken und Schnitte zählen: „marker 1“, „cut 2“. Liste [[name
  zeile] …] in Dateifolge."
  (let [result []
        counts {}]
    (each [_ line (ipairs document.lines)]
      (when (and (= line.kind :line) line.name)
        (let [unit (case line.name
                     :track (track-unit line.id line.target)
                     (where (or :key :strip :marker :cut))
                     (let [base (if line.track (.. line.track "/" line.name) line.name)
                           n (+ (or (. counts base) 0) 1)]
                       (tset counts base n)
                       (.. base " " n))
                     _ line.name)]
          (table.insert result [unit line]))))
    result))

(fn unit-of [document line]
  (accumulate [found nil _ [unit other] (ipairs (units-of document)) &until found]
    (when (= other line) unit)))

(fn line-of [document unit]
  (accumulate [found nil _ [name line] (ipairs (units-of document)) &until found]
    (when (= name unit) line)))

(fn track-lines-of [document track]
  "Die Zeilen einer Spur (Name „tor transform.rotation“) ohne Kopf, in Dateifolge."
  (icollect [_ line (ipairs document.lines)]
    (when (and (= line.kind :line) (= line.track track)) line)))

;;; Lesen

(fn fail [reading key args]
  (error {:timeline-error (.. reading.name ":" reading.number ": " (say key args))}))

(fn read-head [reading line tokens]
  (let [document reading.document
        word (bare-word (. tokens 1))
        given (and (. tokens 2) (bare-word (. tokens 2)))
        number (and given (given:find "^%d+$") (tonumber given))]
    (when (not= word "timeline") (fail reading :head_expected))
    (when (not number) (fail reading :head_version))
    (when (or (< number 1) (> number version)) (fail reading :head_unknown {:given given :max version}))
    (when (. tokens 3) (fail reading :head_extra))
    (set document.version number)
    (set line.kind :head)))

(fn read-top [reading line]
  (set reading.track nil)
  (if (not (. top-lines line.name)) (set line.unknown true)
      (case line.name
        :track (let [id (. line.parts 2)
                     target (. line.parts 3)]
                 (when (or (not id) id.key (not target) target.key) (fail reading :track_form))
                 (when (not (id? id.value)) (fail reading :id_bad {:id id.value}))
                 (when (not (id? target.value)) (fail reading :target_bad {:target target.value}))
                 (set line.id id.value)
                 (set line.target target.value)
                 (set line.key (.. id.value " " target.value))
                 (set reading.track line.key))
        (where (or :scene :length :rate))
        (let [word (. line.parts 2)]
          (when (or (not word) word.key (. line.parts 3)) (fail reading :single_form {:line line.name}))
          (set line.value word.value))
        _ nil)))

(fn read-line [reading text ending]
  (let [document reading.document]
    (when (> (length text) reading.limits.line) (fail reading :line_long {:n reading.limits.line}))
    (when (control? text) (fail reading :line_control))
    (when (>= (length document.lines) reading.limits.lines) (fail reading :lines_many {:n reading.limits.lines}))
    (let [first (skip-space text 1)
          head (text:byte first)
          line {: text : ending :number reading.number}]
      (if (not head) (set line.kind :blank)
          (= head 35) (set line.kind :comment)
          (let [(indent tokens tail) (lex text)]
            (when (not indent) (fail reading :lex {:reason tokens}))
            (set line.indent indent)
            (set line.tail tail)
            (set line.parts (parts-of tokens))
            (if (not document.version)
                (read-head reading line tokens)
                (let [name (bare-word (. tokens 1))]
                  (when (not name) (fail reading :name_first))
                  (set line.name name)
                  (set line.kind :line)
                  (let [seen {}]
                    (each [_ part (ipairs line.parts)]
                      (when part.key
                        (when (. seen part.key) (fail reading :field_twice {:field part.key}))
                        (tset seen part.key true))))
                  (if (= indent "")
                      (read-top reading line)
                      (if (not reading.track) (fail reading :outside_track)
                          (do (set line.track reading.track)
                              (when (not (. track-lines line.name)) (set line.unknown true)))))
                  (when (and (not line.unknown) (or (= name "track") (. single-lines name)))
                    (let [unit (if (= name "track") (track-unit line.id line.target) name)]
                      (when (. reading.units unit) (fail reading :twice {:unit unit}))
                      (tset reading.units unit true)))))))
      (table.insert document.lines line))))

(fn parse [text name chosen]
  (let [document {: name :bom "" :lines [] :problems [] :issues [] :problem-count 0 :ending "\n"}
        reading {: document : name :limits chosen :number 0 :units {}}
        size (length text)]
    (when (> size chosen.bytes) (error {:timeline-error (.. name ": " (say :file_big {:n chosen.bytes}))}))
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
    (when (not document.version)
      (error {:timeline-error (.. name ": " (say :no_head))}))
    document))

(fn read-text [text name options]
  "Liest den Text einer Zeitleiste (nur Bauart; Prüfung: timeline_check.fnl). Liefert das Dokument oder nil und
  „name:zeile: Grund“."
  (let [label (or name "timeline")
        chosen {}]
    (each [key value (pairs limits)] (tset chosen key value))
    (each [key value (pairs (or (and options options.limits) {}))] (tset chosen key value))
    (if (not= (type text) :string) (values nil (.. label ": " (say :no_text)))
        (let [(ok result) (pcall parse text label chosen)]
          (if ok result
              (and (= (type result) :table) result.timeline-error) (values nil result.timeline-error)
              (error result 0))))))

(fn write-text [document]
  (let [out [document.bom]]
    (each [_ line (ipairs document.lines)]
      (table.insert out line.text)
      (table.insert out line.ending))
    (table.concat out)))

;;; Ändern (alles über das Journal)

(fn value-text [value]
  (let [kind (type value)]
    (if (= kind :number) (format-number value)
        (= kind :boolean) (if value "true" "false")
        (= kind :table) (let [items (icollect [_ item (ipairs value)]
                                      (if (= (type item) :number) (format-number item) (tostring item)))]
                          (when (and (> (length value) 0) (= (length items) (length value)))
                            (table.concat items ",")))
        (= kind :string) (encode value)
        nil)))

(fn plain-value [value]
  (if (= (type value) :string) value (value-text value)))

(fn rebuild [line]
  (let [out [line.indent]]
    (each [_ part (ipairs line.parts)]
      (table.insert out part.sep)
      (table.insert out part.raw))
    (table.insert out line.tail)
    (jput line :text (table.concat out))))

(fn new-line [document fields]
  "Eine neue Zeile aus {:indent :words [Wörter ohne Feld] :fields [[feld wert] …]} und den Merkmalen in fields
  (:id :target :key :track :value)."
  (let [parts []]
    (each [index word (ipairs fields.words)]
      (table.insert parts {:sep (if (= index 1) "" " ") :raw (encode word) :value word}))
    (each [_ [key value] (ipairs (or fields.fields []))]
      (table.insert parts {:sep " " :raw (.. key "=" (value-text value)) : key :value (plain-value value)}))
    (let [line {:text "" :ending document.ending :indent (or fields.indent "") :tail "" : parts :kind :line
                :name (. fields.words 1) :id fields.id :target fields.target :key fields.key :track fields.track
                :value fields.value :number 0}]
      (set line.text (.. line.indent (table.concat (icollect [_ part (ipairs parts)] (.. part.sep part.raw)))))
      line)))

(fn position-of [document line]
  (accumulate [found nil index other (ipairs document.lines) &until found]
    (when (= other line) index)))

(fn last-content [document test]
  (var at nil)
  (each [index line (ipairs document.lines)]
    (when (and (or (= line.kind :line) (= line.kind :head)) (test line)) (set at index)))
  at)

(fn insert-at [document at line]
  "Hängt line hinter die Zeile at ein."
  (let [previous (. document.lines at)]
    (when (= previous.ending "")
      (jput previous :ending document.ending)
      (jput line :ending ""))
    (jinsert document.lines (+ at 1) line)))

(fn remove-line [document line]
  (let [at (position-of document line)
        last? (= at (length document.lines))]
    (when (and last? (= line.ending "") (> at 1))
      (jput (. document.lines (- at 1)) :ending ""))
    (jremove document.lines at)))

(fn set-part [line key value]
  "Setzt ein Feld der Zeile (legt es hinten an); liefert den alten Text des Werts."
  (let [part (field-of line key)
        text (value-text value)
        old (and part part.value)]
    (if part
        (do (jput part :raw (.. key "=" text)) (jput part :value (plain-value value)))
        (jinsert line.parts {:sep " " :raw (.. key "=" text) : key :value (plain-value value)}))
    (rebuild line)
    old))

(fn drop-part [line key]
  (let [at (accumulate [found nil index part (ipairs line.parts) &until found] (when (= part.key key) index))]
    (when at
      (let [old (. line.parts at :value)]
        (jremove line.parts at)
        (rebuild line)
        old))))

(fn set-word [line index value]
  (let [part (. line.parts index)]
    (if part
        (do (jput part :raw (encode value)) (jput part :value value))
        (jinsert line.parts index {:sep " " :raw (encode value) :value value}))
    (rebuild line)))

{: version : limits : say : set-translator : id? : numbers : field-of : field-value : track-unit : units-of : unit-of
 : line-of : track-lines-of : read-text : write-text : value-text : plain-value : rebuild : new-line : position-of
 : last-content : insert-at : remove-line : set-part : drop-part : set-word}
