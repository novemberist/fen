;; Animationsgraphen `<Figur>.animgraph` als Text, ohne Engine.
;;
;;   animgraph 1
;;   parameter speed number
;;   graph main                      # der erste Block graph ist die Figur
;;     node gang machine=Bewegung
;;     wire gang output
;;   machine Bewegung
;;     state Stehen clip=Stehen
;;     state Gehen clip=Gehen
;;     transition from=Stehen to=Gehen when="speed > 0.4" fade=0.18
;;
;; Zeilenstil wie .material und .scene (`text_lines.fnl`): `#` beginnt einen Kommentar am Wortanfang, Wörter enden an
;; Leerraum, Anführungszeichen für Namen mit Leerzeichen. Zeilen ohne Einrückung sind Kopf, `parameter`, `layout` und
;; die Köpfe der Blöcke `graph`/`machine`; eingerückte Zeilen gehören zum Block darüber. Das Dokument hält jede Zeile;
;; write-text gibt Unverändertes bytegleich aus (CRLF, BOM, fehlender Zeilenwechsel am Ende). Bauart ist ein Fehler
;; (nil und „datei:zeile: Grund“), alles Übrige prüft animgraph_check.fnl und meldet es (document.problems): Die Zeile
;; wirkt dann nicht, der Text bleibt stehen. Alle Änderungen über das Journal.
(local {:put jput :insert jinsert :remove jremove} (require :journal))
(local {: finite? : format-number : skip-space : lex : bare-word : control? : encode} (require :text_lines))

(local version 1)
;; Bytes je Datei und je Zeile, Zeilen, gesammelte Meldungen (gezählt werden alle).
(local limits {:bytes (* 1024 1024) :line 4096 :lines 4096 :problems 100})

;; Zeilen je Ort: oben (ohne Einrückung), in einem Block graph, in einem Block machine.
(local top-lines {:parameter true :graph true :machine true :layout true})
(local graph-lines {:node true :point true :wire true :value true :layout true})
(local machine-lines {:state true :transition true :layout true})

;; Übersetzer der Meldungen (Schlüssel animgraph.<key>, Tabellen assets/lang/*.lang). Den setzt animgraph_document.fnl
;; (Editor, Prüfung) mit lang.t; die Laufzeit (animation_graphs.fnl) lädt die Sprachtabellen nicht und meldet Schlüssel
;; und Werte wie „animgraph.state_unknown name=Gehen“ im Terminal, damit nicht jede Figur von assets/lang abhängt.
(var translate nil)

(fn set-translator [f]
  "Setzt die Funktion (key args) → Text für die Meldungen, etwa lang.t."
  (set translate f))

(fn plain [key args]
  "Meldung ohne Sprachtabelle: der Schlüssel, dahinter die Werte nach Namen sortiert."
  (let [names (icollect [name (pairs (or args {}))] name)]
    (table.sort names)
    (.. "animgraph." key
        (table.concat (icollect [_ name (ipairs names)] (.. " " name "=" (tostring (. args name))))))))

(fn say [key args]
  "Ein Text der Meldungen: übersetzt, wenn ein Übersetzer gesetzt ist, sonst Schlüssel und Werte."
  (if translate (translate (.. "animgraph." key) args) (plain key args)))

(fn name? [text]
  "Ob text als Name eines Blocks, Knotens, Zustands oder Parameters taugt: kein Leerraum, keins von . = | , \" # * und
  kein Anfang mit Ziffer oder -. Umlaute sind erlaubt (Zustände heißen wie im Spiel)."
  (and (= (type text) :string) (not= text "")
       (= nil (text:find "[%s%.=|,\"#%*%c]"))
       (= nil (text:find "^[%d%-]"))))

;;; Wörter

(fn split-field [token]
  "feld=wert eines Worts: Feld und Text des Werts, sonst nil."
  (let [raw token.raw
        equals (raw:find "=" 1 true)]
    (when (and equals (> equals 1) (not= (raw:byte 1) 34))
      (values (raw:sub 1 (- equals 1)) (or token.quoted (raw:sub (+ equals 1)))))))

(fn parts-of [tokens]
  "Die Teile einer Zeile aus den Wörtern: {:sep :raw :key :value}; Wörter ohne Feld tragen nur :value."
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
  "Der Teil des Felds key oder nil."
  (var found nil)
  (each [_ part (ipairs (or line.parts [])) &until found]
    (when (= part.key key) (set found part)))
  found)

(fn words-of [line]
  "Die Wörter einer Zeile ohne Feld hinter dem Namen der Zeile (Positionswörter)."
  (let [found []]
    (each [index part (ipairs (or line.parts []))]
      (when (and (> index 1) (not part.key)) (table.insert found part.value)))
    found))

;;; Einheiten: Name einer Zeile im Dokument

(fn target-key [text]
  "Ziel eines Kabels oder einer Wertzeile: `output` heißt output.in."
  (if (= text "output") "output.in" text))

(fn base-unit [line]
  "Name einer Zeile ohne Zählung: oben „parameter speed“, „graph main“, „layout“; im Block „main/node gang“."
  (let [head (case line.name
               :parameter (.. "parameter " (tostring line.key))
               (where (or :graph :machine)) (.. line.name " " (tostring line.key))
               :node (.. "node " (tostring line.key))
               :state (.. "state " (tostring line.key))
               :wire (.. "wire " (tostring line.key))
               :value (.. "value " (tostring line.key))
               _ line.name)]
    (if (and line.block (not= line.name "graph") (not= line.name "machine")) (.. line.block "/" head) head)))

(fn units-of [document]
  "Je Zeile mit Inhalt ihr Name: Übergänge und Punkte zählen in Folge („Bewegung/transition 2“, „Gang/point schritt 1“),
  weil sie keinen eigenen Namen haben. Liefert die Liste [[name zeile] …] in Dateifolge."
  (let [result []
        counts {}]
    (each [_ line (ipairs document.lines)]
      (when (and (= line.kind :line) line.name)
        (let [unit (case line.name
                     :transition (let [key (.. line.block "/transition")
                                       n (+ (or (. counts key) 0) 1)]
                                   (tset counts key n)
                                   (.. key " " n))
                     :point (let [key (.. line.block "/point " (tostring line.owner))
                                  n (+ (or (. counts key) 0) 1)]
                              (tset counts key n)
                              (.. key " " n))
                     _ (base-unit line))]
          (table.insert result [unit line]))))
    result))

(fn unit-of [document line]
  (accumulate [found nil _ [unit other] (ipairs (units-of document)) &until found]
    (when (= other line) unit)))

(fn line-of [document unit]
  "Die Zeile mit diesem Namen oder nil. Dateien sind klein; eine Tabelle müsste das Journal mitführen."
  (accumulate [found nil _ [name line] (ipairs (units-of document)) &until found]
    (when (= name unit) line)))

(fn block-lines [document block]
  "Die Zeilen eines Blocks (ohne Kopf) in Dateifolge."
  (icollect [_ line (ipairs document.lines)]
    (when (and (= line.kind :line) (= line.block block) (not= line.name "graph") (not= line.name "machine")) line)))

(fn block-head [document block]
  (accumulate [found nil _ line (ipairs document.lines) &until found]
    (when (and (= line.kind :line) (or (= line.name "graph") (= line.name "machine")) (= line.key block)) line)))

;;; Lesen

(fn fail [reading key args]
  (error {:animgraph-error (.. reading.name ":" reading.number ": " (say key args))}))

(fn read-head [reading line tokens]
  (let [document reading.document
        word (bare-word (. tokens 1))
        given (and (. tokens 2) (bare-word (. tokens 2)))
        file-version (and given (given:find "^%d+$") (tonumber given))]
    (when (not= word "animgraph") (fail reading :head_expected))
    (when (not file-version) (fail reading :head_version))
    (when (or (< file-version 1) (> file-version version)) (fail reading :head_unknown {:given given :max version}))
    (when (. tokens 3) (fail reading :head_extra))
    (set document.version file-version)
    (set line.kind :head)))

(fn take-name [reading line what]
  "Das zweite Wort einer Zeile als Name (node, state, parameter, graph, machine)."
  (let [word (. line.parts 2)]
    (when (or (not word) word.key) (fail reading :name_expected {:line line.name :what (say what)}))
    (when (not (name? word.value)) (fail reading :name_bad {:name word.value}))
    word.value))

(fn read-in-block [reading line]
  (let [block reading.block
        allowed (if (= block.kind :graph) graph-lines machine-lines)]
    (set line.block block.name)
    (if (not (. allowed line.name)) (set line.unknown true)
        (case line.name
          :node (do (set line.key (take-name reading line :what_node))
                    (when (= line.key "output") (fail reading :node_output))
                    (set reading.last-node line))
          :state (set line.key (take-name reading line :what_state))
          :point (let [owner reading.last-node]
                   (when (or (not owner) (<= (length line.indent) (length owner.indent))
                             (not (let [kind (. owner.parts 3)]
                                    (and kind (not kind.key) (or (= kind.value "blend1d") (= kind.value "blend2d"))))))
                     (fail reading :point_owner))
                   (set line.owner owner.key))
          (where (or :wire :value))
          (let [from (. line.parts 2)
                to (. line.parts 3)]
            (when (or (not from) from.key (not to) to.key (. line.parts 4))
              (fail reading (if (= line.name "wire") :wire_form :value_form)))
            (when (and (= line.name "value") (not (from.value:find "^[^.]+%.[^.]+$")))
              (fail reading :value_form))
            (if (= line.name "wire")
                (do (when (not (or (= to.value "output") (to.value:find "^[^.]+%.[^.]+$"))) (fail reading :wire_form))
                    (set line.from from.value)
                    (set line.key (target-key to.value)))
                (do (set line.key from.value)
                    (set line.parameter to.value))))
          _ nil))))

(fn read-top [reading line]
  ;; Jede Zeile ohne Einrückung beendet den Block darüber.
  (set reading.block nil)
  (if (not (. top-lines line.name)) (set line.unknown true)
      (case line.name
        :parameter (set line.key (take-name reading line :what_parameter))
        (where (or :graph :machine))
        (let [name (take-name reading line :what_block)]
          (when (. line.parts 3) (fail reading :block_extra {:line line.name}))
          (when (. reading.blocks name) (fail reading :twice {:unit (.. line.name " " name)}))
          (tset reading.blocks name true)
          (set line.key name)
          (set line.block name)
          (set reading.block {: name :kind (if (= line.name "graph") :graph :machine)})
          (set reading.last-node nil))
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
                      (if reading.block
                          (read-in-block reading line)
                          (fail reading :outside_block)))
                  (when (and (not line.unknown) (not= name "transition") (not= name "point"))
                    (let [unit (base-unit line)]
                      (when (. reading.units unit) (fail reading :twice {:unit unit}))
                      (tset reading.units unit true)))))))
      (table.insert document.lines line))))

(fn parse [text name chosen]
  (let [document {: name :bom "" :lines [] :problems [] :issues [] :problem-count 0 :ending "\n"}
        reading {: document : name :limits chosen :number 0 :units {} :blocks {}}
        size (length text)]
    (when (> size chosen.bytes) (error {:animgraph-error (.. name ": " (say :file_big {:n chosen.bytes}))}))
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
      (error {:animgraph-error (.. name ": " (say :no_head))}))
    document))

(fn read-text [text name options]
  "Liest den Text eines Animationsgraphen (nur Bauart; Prüfung: animgraph_check.fnl). Liefert das Dokument oder nil und
  „name:zeile: Grund“."
  (let [label (or name "animgraph")
        chosen {}]
    (each [key value (pairs limits)] (tset chosen key value))
    (each [key value (pairs (or (and options options.limits) {}))] (tset chosen key value))
    (if (not= (type text) :string) (values nil (.. label ": " (say :no_text)))
        (let [(ok result) (pcall parse text label chosen)]
          (if ok result
              (and (= (type result) :table) result.animgraph-error) (values nil result.animgraph-error)
              (error result 0))))))

(fn write-text [document]
  "Der Text des Dokuments; unverändert, wo nichts geändert wurde."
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
        (= kind :table) (table.concat (icollect [_ item (ipairs value)]
                                        (if (= (type item) :number) (format-number item) (tostring item))) ",")
        (= kind :string) (encode value)
        nil)))

(fn plain-value [value]
  "Der Wert eines Felds, wie der Leser ihn ablegt (ohne Anführungszeichen)."
  (if (= (type value) :string) value (value-text value)))

(fn rebuild [line]
  "Baut den Text einer Zeile aus ihren Teilen neu; Einrückung und Kommentar am Ende bleiben."
  (let [out [line.indent]]
    (each [_ part (ipairs line.parts)]
      (table.insert out part.sep)
      (table.insert out part.raw))
    (table.insert out line.tail)
    (jput line :text (table.concat out))))

(fn new-line [document fields]
  "Eine neue Zeile aus {:indent :words [Wörter ohne Feld] :fields [[feld wert] …]} und den Merkmalen in fields."
  (let [parts []]
    (each [index word (ipairs fields.words)]
      (table.insert parts {:sep (if (= index 1) "" " ") :raw (encode word) :value word}))
    (each [_ [key value] (ipairs (or fields.fields []))]
      (table.insert parts {:sep " " :raw (.. key "=" (value-text value)) : key :value (plain-value value)}))
    (let [line {:text "" :ending document.ending :indent (or fields.indent "") :tail "" : parts :kind :line
                :name (. fields.words 1) :key fields.key :block fields.block :owner fields.owner
                :from fields.from :parameter fields.parameter :number 0}]
      (set line.text (.. line.indent (table.concat (icollect [_ part (ipairs parts)] (.. part.sep part.raw)))))
      line)))

(fn position-of [document line]
  (accumulate [found nil index other (ipairs document.lines) &until found]
    (when (= other line) index)))

(fn last-content [document test]
  "Die Stelle der letzten Zeile mit Inhalt, für die test wahr ist, sonst nil."
  (var at nil)
  (each [index line (ipairs document.lines)]
    (when (and (or (= line.kind :line) (= line.kind :head)) (test line)) (set at index)))
  at)

(fn insert-at [document at line]
  "Hängt line hinter die Zeile at ein (at ist eine Stelle in document.lines)."
  (let [previous (. document.lines at)]
    ;; Die letzte Zeile ohne Zeilenwechsel: Der Wechsel kommt dazwischen, die neue endet ohne.
    (when (= previous.ending "")
      (jput previous :ending document.ending)
      ;; Über das Journal: Eine verschobene Zeile (move-transition) gehört schon dem Dokument, Rückgängig muss ihr
      ;; Ende zurückgeben.
      (jput line :ending ""))
    (jinsert document.lines (+ at 1) line)))

(fn remove-line [document line]
  (let [at (position-of document line)
        last? (= at (length document.lines))]
    (when (and last? (= line.ending "") (> at 1))
      (jput (. document.lines (- at 1)) :ending ""))
    (jremove document.lines at)))

(fn block-indent [document block]
  "Die Einrückung der Zeilen eines Blocks (die der ersten), sonst zwei Leerzeichen."
  (let [first (. (block-lines document block) 1)]
    (if (and first (not= first.name "point")) first.indent "  ")))

(fn set-part [line key value]
  "Setzt ein Feld der Zeile (legt es hinten an) und baut den Text neu; liefert den alten Text des Werts."
  (let [part (field-of line key)
        text (value-text value)
        old (and part part.value)]
    (if part
        (do (jput part :raw (.. key "=" text)) (jput part :value (plain-value value)))
        (jinsert line.parts {:sep " " :raw (.. key "=" text) : key :value (plain-value value)}))
    (rebuild line)
    old))

(fn drop-part [line key]
  "Nimmt ein Feld heraus; liefert den alten Text des Werts oder nil, wenn es nicht da war."
  (let [at (accumulate [found nil index part (ipairs line.parts) &until found] (when (= part.key key) index))]
    (when at
      (let [old (. line.parts at :value)]
        (jremove line.parts at)
        (rebuild line)
        old))))

(fn set-word [line index value]
  "Setzt das Positionswort index (1 ist der Name der Zeile) oder hängt es an."
  (let [part (. line.parts index)]
    (if part
        (do (jput part :raw (encode value)) (jput part :value value))
        (jinsert line.parts index {:sep " " :raw (encode value) :value value}))
    (rebuild line)))

{: version : limits : say : set-translator : name? : numbers : field-of : words-of : target-key : base-unit : units-of : unit-of
 : line-of : block-lines : block-head : read-text : write-text : value-text : plain-value : rebuild : new-line
 : position-of : last-content : insert-at : remove-line : block-indent : set-part : drop-part : set-word}
