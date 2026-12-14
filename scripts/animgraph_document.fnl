;; Animationsgraphen als Dokumente: das Format :animgraph für documents.fnl, mit Befehlen und Rückgängig über das
;; Journal. Ohne Engine lauffähig. Eine Einheit ist der Name einer Zeile (animgraph_text.units-of: „parameter speed“,
;; „main/node gang“, „Bewegung/transition 2“).
;;
;;   (require :animgraph_document)
;;   (local doc (documents.open :animgraph text "animations/wache.animgraph"))
;;   (documents.run doc {:do :add-node :block "main" :id "top" :kind "mask" :fields [["root" "Biped Spine"]]})
;;   (documents.run doc {:do :connect :block "main" :from "top" :to "output"})
;;   (documents.undo doc)                  ; der Text ist wieder der vorige, Byte für Byte
;;
;; Ein Befehl prüft nur, was den Text unlesbar machte (Namen,
;; doppelte Zeilen, fehlende Blöcke); was der Graph bedeutet, prüft danach animgraph_check (check doc.data).
(local at (require :animgraph_text))
(local check (require :animgraph_check))
(local conditions (require :animgraph_conditions))
(local documents (require :documents))
(local {:put jput :remove jremove} (require :journal))
(local lang (require :lang))
;; Editor und Prüfung zeigen die Meldungen in der gewählten Sprache (die Laufzeit nicht: animgraph_text.fnl).
(at.set-translator lang.t)
(local say at.say)

(fn refuse [key args] (values nil (say key args)))

(fn block-kind [document block]
  (let [head (at.block-head document block)]
    (when head (if (= head.name "graph") :graph :machine))))

(fn after-last [document block names]
  "Die Stelle hinter der letzten Zeile des Blocks, deren Name in names steht; sonst nil."
  (at.last-content document (fn [line] (and (= line.block block) (. names line.name)))))

(fn block-end [document block]
  (at.last-content document (fn [line] (= line.block block))))

(fn place [document block order]
  "Die erste Stelle aus order (Listen von Zeilennamen), hinter der eine Zeile steht; sonst hinter dem Kopf."
  (var found nil)
  (each [_ names (ipairs order) &until found]
    (set found (after-last document block names)))
  (or found (at.position-of document (at.block-head document block))))

(fn add-line [document at-index fields]
  (let [line (at.new-line document fields)]
    (at.insert-at document at-index line)
    line))

;;; Felder

(fn command-set-field [document command]
  "set-field: :line (Einheit), :field, :value. Setzt ein Feld feld=wert (legt es hinten an)."
  (let [line (and command.line (at.line-of document command.line))
        text (at.value-text command.value)]
    (if (not line) (refuse :cmd_no_line {:unit (tostring command.line)})
        (not (and (= (type command.field) :string) (command.field:find "^[%w_-]+$")))
        (refuse :cmd_field_bad {:field (tostring command.field)})
        (not text) (refuse :cmd_value_bad {:value (tostring command.value)})
        (or (= line.name "wire") (= line.name "value") (= line.name "parameter"))
        (refuse :cmd_field_line {:line line.name})
        (do (set command.old (at.set-part line command.field command.value))
            [command.line]))))

(fn command-set-condition [document command]
  "set-condition: :line (Übergang), :value (Bedingung). Wie set-field when, prüft aber vorher die Bedingung gegen die
  Parameter der Datei und lehnt mit dem Grund der Prüfung ab (für die sofortige Prüfung im Inspektor des Editors)."
  (let [line (and command.line (at.line-of document command.line))
        text (and (= (type command.value) :string) command.value)
        (clauses key args) (if text (conditions.parse text) (values nil :cmd_value_bad {:value (tostring command.value)}))
        model (and clauses (check.run document))
        (problem problem-args) (if clauses (conditions.check-clauses clauses model.parameters) (values nil nil))]
    (if (not (and line (= line.name "transition"))) (refuse :cmd_no_line {:unit (tostring command.line)})
        (not clauses) (refuse key args)
        problem (refuse problem problem-args)
        (do (set command.old (at.set-part line "when" text))
            [command.line]))))

(fn command-reset-field [document command]
  "reset-field: nimmt ein Feld heraus (die Zeile bleibt)."
  (let [line (and command.line (at.line-of document command.line))
        old (and line command.field (at.field-of line command.field))]
    (if (not old) (refuse :cmd_no_field {:unit (tostring command.line) :field (tostring command.field)})
        (do (set command.old (at.drop-part line command.field))
            [command.line]))))

;;; Parameter

(fn parameter-words [command]
  (let [words ["parameter" command.name command.type]]
    (when (= command.type "choice") (table.insert words (table.concat (or command.words []) ",")))
    (when (not= command.default nil) (table.insert words (at.plain-value command.default)))
    words))

(fn command-add-parameter [document command]
  "add-parameter: :name :type (number, boolean, choice, trigger), :words (bei choice), :default."
  (let [unit (.. "parameter " (tostring command.name))]
    (if (or (not (at.name? command.name)) (= command.name "nil")) (refuse :name_bad {:name (tostring command.name)})
        (at.line-of document unit) (refuse :twice {:unit unit})
        (let [spot (or (at.last-content document (fn [line] (= line.name "parameter")))
                       (at.last-content document (fn [line] (= line.kind :head))))]
          (add-line document spot {:words (parameter-words command) :key command.name})
          [unit]))))

(fn command-set-parameter [document command]
  "set-parameter: :name und die neuen :type, :words, :default; schreibt die Wörter der Zeile neu (Kommentar bleibt)."
  (let [unit (.. "parameter " (tostring command.name))
        line (at.line-of document unit)]
    (if (not line) (refuse :cmd_no_line {:unit unit})
        (let [old (at.words-of line)
              words (parameter-words {:name command.name :type (or command.type (. old 2))
                                      :words command.words :default command.default})]
          (var same (= (length old) (- (length words) 1)))
          (each [index word (ipairs words)]
            (when (and (> index 1) (not= (tostring word) (tostring (. old (- index 1))))) (set same false)))
          ;; Unverändert ist kein Schritt (sonst ein leerer Schritt und „ungespeichert“).
          (if same
              (refuse :cmd_unchanged {: unit})
              (do
          (set command.old (table.concat old " "))
          (while (> (length line.parts) (length words))
            (jremove line.parts (length line.parts)))
          (each [index word (ipairs words)] (when (> index 1) (at.set-word line index word)))
          (at.rebuild line)
          [unit]))))))

(fn command-remove [document command]
  "remove-line: nimmt die Zeile :line heraus (Parameter, Übergang, Punkt, Kabel, Wert, Lage)."
  (let [line (and command.line (at.line-of document command.line))]
    (if (not line) (refuse :cmd_no_line {:unit (tostring command.line)})
        (or (= line.name "graph") (= line.name "machine") (= line.name "node") (= line.name "state"))
        (refuse :cmd_remove_named {:line line.name})
        (do (at.remove-line document line) [command.line]))))

;; Felder, deren Wert ein Parameter sein kann (Zahl oder Name); input eines Mischraums 2D nennt zwei mit Komma.
(local parameter-fields {:weight true :rate true :lean true :pitch true :speed true :pace true :natural true :at true
                         :input true :trigger true})

(fn rename-condition [text from to parameters]
  "Benennt in einer Bedingung nur Parameter um: den Namen links jedes Teils und rechts einen Namen, der kein Wort der
  Auswahl links ist (sonst verlöre `stance == crouch` das Wort crouch, wenn ein Parameter crouch heißt).
  Leerraum und Schreibweise bleiben; liefert den Text oder nil, wenn nichts vorkam. Wörter wie conditions.tokens."
  (let [spans []]
    ;; Wörter mit Lage (Anfang, Ende); Vergleichszeichen trennen wie Leerraum.
    (var pos 1)
    (while (<= pos (length text))
      (let [b (text:byte pos)]
        (if (or (= b 32) (= b 9) (= b 60) (= b 62) (= b 61) (= b 33)) (set pos (+ pos 1))
            (let [start pos]
              (while (let [c (text:byte pos)] (and c (not= c 32) (not= c 9) (not= c 60) (not= c 62) (not= c 61) (not= c 33)))
                (set pos (+ pos 1)))
              (table.insert spans {:a start :z (- pos 1) :word (text:sub start (- pos 1))})))))
    ;; Teile: Wort [Vergleich Wort] (and …); rechts ein Wort der Auswahl des linken Parameters bleibt.
    (var hit false)
    (var left nil)
    (each [_ span (ipairs spans)]
      (if (= span.word "and") (set left nil)
          (not left) (do (set left span.word)
                         (when (= span.word from) (set span.new to) (set hit true)))
          (let [p (. parameters left)
                choice-word (and p p.words (accumulate [found false _ w (ipairs p.words)] (or found (= w from))))]
            (when (and (= span.word from) (not choice-word)) (set span.new to) (set hit true)))))
    (when hit
      (let [out []]
        (var at-pos 1)
        (each [_ span (ipairs spans)]
          (when span.new
            (table.insert out (text:sub at-pos (- span.a 1)))
            (table.insert out span.new)
            (set at-pos (+ span.z 1))))
        (table.insert out (text:sub at-pos))
        (table.concat out)))))

(fn command-rename-parameter [document command]
  "rename-parameter: :from :to; benennt den Parameter um, dazu jeden Verweis: Felder (weight, rate, at, input, trigger …),
  Zeilen value und Bedingungen when (nur Parameter, nicht Wörter einer Auswahl). `natural=input` ist das Schlüsselwort
  „Eigentempo des Eingangs“, kein Parameter, und bleibt."
  (let [line (at.line-of document (.. "parameter " (tostring command.from)))
        ;; Wörter der Auswahlen aus den Zeilen, nicht aus dem Modell: Ein fehlerhafter Parameter fehlt dort.
        parameters (collect [_ other (ipairs document.lines)]
                     (when (and (= other.kind :line) (= other.name "parameter") other.key)
                       (let [words (at.words-of other)]
                         (values other.key
                                 {:words (when (= (. words 2) "choice")
                                           (icollect [w (string.gmatch (.. (or (. words 3) "") ",") "([^,]*),")]
                                             (when (not= w "") w)))}))))]
    (if (not line) (refuse :cmd_no_line {:unit (.. "parameter " (tostring command.from))})
        ;; „nil“ ist kein Name (ein Zurücksetzen schriebe sonst tostring nil).
        (or (not (at.name? command.to)) (= command.to "nil")) (refuse :name_bad {:name (tostring command.to)})
        (at.line-of document (.. "parameter " command.to)) (refuse :twice {:unit (.. "parameter " command.to)})
        (let [units [(.. "parameter " command.to)]]
          (at.set-word line 2 command.to)
          (jput line :key command.to)
          (each [_ other (ipairs document.lines)]
            (when (and (= other.kind :line) (not= other line))
              (var touched false)
              (when (and (= other.name "value") (= other.parameter command.from))
                (at.set-word other 3 command.to)
                (jput other :parameter command.to)
                (set touched true))
              (each [_ part (ipairs (icollect [_ part (ipairs (or other.parts []))] part))]
                (when (and part.key (= (type part.value) :string))
                  (if (= part.key "when")
                      (let [renamed (rename-condition part.value command.from command.to parameters)]
                        (when renamed (at.set-part other "when" renamed) (set touched true)))
                      (and (= part.key "natural") (= part.value "input"))
                      nil
                      (. parameter-fields part.key)
                      ;; Ganze Glieder an „,“ vergleichen (input=x,y): Namen dürfen Zeichen wie + enthalten, ein
                      ;; Wortvergleich traf „a“ in „a+b“.
                      (let [members (icollect [w (string.gmatch (.. part.value ",") "([^,]*),")] w)]
                        (var hit false)
                        (each [i w (ipairs members)]
                          (when (= w command.from) (tset members i command.to) (set hit true)))
                        (when hit
                          (at.set-part other part.key (table.concat members ","))
                          (set touched true))))))
              (when touched (table.insert units (at.unit-of document other)))))
          units))))

;;; Blöcke

(fn command-add-block [document command]
  "add-block: :kind (graph oder machine) :name; ein neuer Block am Ende der Datei, davor eine Leerzeile."
  (let [kind command.kind
        unit (.. (tostring kind) " " (tostring command.name))]
    (if (and (not= kind "graph") (not= kind "machine")) (refuse :cmd_block_kind {:kind (tostring kind)})
        (not (at.name? command.name)) (refuse :name_bad {:name (tostring command.name)})
        (or (at.block-head document command.name)) (refuse :twice {:unit unit})
        (let [last (at.last-content document (fn [_] true))
              blank {:text "" :ending document.ending :kind :blank :number 0}]
          (at.insert-at document last blank)
          (add-line document (+ last 1) {:words [kind command.name] :key command.name :block command.name})
          [unit]))))

(fn command-remove-block [document command]
  "remove-block: :name; der Kopf und alle Zeilen des Blocks (Kommentare und Leerzeilen bleiben)."
  (let [head (at.block-head document command.name)]
    (if (not head) (refuse :cmd_no_block {:block (tostring command.name)})
        (do
          (each [_ line (ipairs (icollect [_ line (ipairs document.lines)]
                                  (when (and (= line.kind :line) (= line.block command.name)) line)))]
            (at.remove-line document line))
          [(.. head.name " " command.name)]))))

;;; Knoten, Kabel, Werte, Punkte

(fn command-add-node [document command]
  "add-node: :block :id :kind :fields ([[feld wert] …]); hinter den letzten Knoten des Blocks."
  (let [block command.block
        unit (.. (tostring block) "/node " (tostring command.id))]
    (if (not= (block-kind document block) :graph) (refuse :cmd_no_graph {:block (tostring block)})
        (or (not (at.name? command.id)) (= command.id "output")) (refuse :name_bad {:name (tostring command.id)})
        (not (. check.kinds command.kind)) (refuse :node_kind_unknown {:id command.id :kind (tostring command.kind)})
        (at.line-of document unit) (refuse :twice {:unit unit})
        (do
          (add-line document (place document block [{:node true :point true}])
                    {:indent (at.block-indent document block) :words ["node" command.id command.kind]
                     :fields command.fields :key command.id : block})
          [unit]))))

(fn wire-users [document block id]
  "Kabel, Werte und Punkte eines Blocks, die den Knoten id nennen."
  (icollect [_ line (ipairs (at.block-lines document block))]
    (when (or (and (= line.name "wire") (or (= line.from id) (= (line.key:match "^(.-)%.") id)))
              (and (= line.name "value") (= (line.key:match "^(.-)%.") id))
              (and (= line.name "point") (or (= line.owner id) (let [f (at.field-of line "node")] (and f (= f.value id))))))
      line)))

(fn command-remove-node [document command]
  "remove-node: :block :id; dazu seine Kabel, Werte, Punkte und seine Lage."
  (let [unit (.. (tostring command.block) "/node " (tostring command.id))
        line (at.line-of document unit)]
    (if (not line) (refuse :cmd_no_line {:unit unit})
        (let [gone [unit]]
          (each [_ other (ipairs (wire-users document command.block command.id))]
            (table.insert gone (at.unit-of document other))
            (at.remove-line document other))
          (at.remove-line document line)
          (let [layout (at.line-of document (.. command.block "/layout"))]
            (when (and layout (at.field-of layout command.id)) (at.drop-part layout command.id)))
          gone))))

(fn command-connect [document command]
  "connect: :block :from (Knoten) :to (Knoten.Anschluss oder output). Ein Eingang hat ein Kabel: ein neues ersetzt
  das alte in seiner Zeile."
  (let [block command.block
        to (and (= (type command.to) :string) (at.target-key command.to))
        unit (.. (tostring block) "/wire " (tostring to))]
    (if (not= (block-kind document block) :graph) (refuse :cmd_no_graph {:block (tostring block)})
        (not (at.line-of document (.. block "/node " (tostring command.from))))
        (refuse :wire_from_unknown {:id (tostring command.from) :block block})
        (not (and to (to:find "^[^.]+%.[^.]+$"))) (refuse :wire_form)
        (let [line (at.line-of document unit)]
          (if line
              (do (set command.old line.from)
                  (at.set-word line 2 command.from)
                  (jput line :from command.from))
              (let [fresh (add-line document (place document block [{:wire true} {:node true :point true}])
                                    {:indent (at.block-indent document block)
                                     :words ["wire" command.from (if (= to "output.in") "output" to)]
                                     :key to : block :from command.from})]
                fresh))
          [unit]))))

(fn command-bind [document command]
  "bind: :block :to (Knoten.Eingang) :parameter; eine Zeile value, eine vorhandene bekommt den neuen Parameter."
  (let [block command.block
        unit (.. (tostring block) "/value " (tostring command.to))]
    (if (not= (block-kind document block) :graph) (refuse :cmd_no_graph {:block (tostring block)})
        (not (and (= (type command.to) :string) (command.to:find "^[^.]+%.[^.]+$"))) (refuse :value_form)
        (not (at.name? command.parameter)) (refuse :name_bad {:name (tostring command.parameter)})
        (let [line (at.line-of document unit)]
          (if line
              (do (set command.old line.parameter)
                  (at.set-word line 3 command.parameter)
                  (jput line :parameter command.parameter))
              (add-line document (place document block [{:value true} {:wire true} {:node true :point true}])
                        {:indent (at.block-indent document block) :words ["value" command.to command.parameter]
                         :key command.to : block :parameter command.parameter}))
          [unit]))))

(fn command-add-point [document command]
  "add-point: :block :node :fields ([[feld wert] …], etwa clip und at); hinter den letzten Punkt des Knotens."
  (let [block command.block
        node (at.line-of document (.. (tostring block) "/node " (tostring command.node)))
        kind (and node (. node.parts 3))]
    (if (not node) (refuse :cmd_no_line {:unit (.. (tostring block) "/node " (tostring command.node))})
        (not (and kind (not kind.key) (or (= kind.value "blend1d") (= kind.value "blend2d")))) (refuse :point_owner)
        (let [spot (or (at.last-content document (fn [line] (and (= line.block block) (= line.name "point")
                                                                  (= line.owner command.node))))
                       (at.position-of document node))]
          (add-line document spot {:indent (.. node.indent "  ") :words ["point"] :fields command.fields : block
                                   :owner command.node})
          [(.. block "/point " command.node)]))))

;;; Zustände und Übergänge

(fn command-add-state [document command]
  "add-state: :block :name :fields ([[feld wert] …], etwa clip); hinter den letzten Zustand."
  (let [block command.block
        unit (.. (tostring block) "/state " (tostring command.name))]
    (if (not= (block-kind document block) :machine) (refuse :cmd_no_machine {:block (tostring block)})
        (not (at.name? command.name)) (refuse :name_bad {:name (tostring command.name)})
        (at.line-of document unit) (refuse :twice {:unit unit})
        (do (add-line document (place document block [{:state true}])
                      {:indent (at.block-indent document block) :words ["state" command.name] :fields command.fields
                       :key command.name : block})
            [unit]))))

(fn command-remove-state [document command]
  "remove-state: :block :name; dazu die Übergänge von und zu ihm und seine Lage."
  (let [unit (.. (tostring command.block) "/state " (tostring command.name))
        line (at.line-of document unit)]
    (if (not line) (refuse :cmd_no_line {:unit unit})
        (do
          (each [_ other (ipairs (at.block-lines document command.block))]
            (when (= other.name "transition")
              (let [from (at.field-of other "from") to (at.field-of other "to")]
                (when (or (and from (= from.value command.name)) (and to (= to.value command.name)))
                  (at.remove-line document other)))))
          (at.remove-line document line)
          (let [layout (at.line-of document (.. command.block "/layout"))]
            (when (and layout (at.field-of layout command.name)) (at.drop-part layout command.name)))
          [unit]))))

(fn command-add-transition [document command]
  "add-transition: :block :fields ([[from …] [to …] [when …] …]); hinten an die Übergänge (kleinster Vorrang)."
  (let [block command.block]
    (if (not= (block-kind document block) :machine) (refuse :cmd_no_machine {:block (tostring block)})
        (let [spot (place document block [{:transition true} {:state true}])
              line (add-line document spot {:indent (at.block-indent document block) :words ["transition"]
                                            :fields command.fields : block})]
          [(at.unit-of document line)]))))

(fn command-move-transition [document command]
  "move-transition: :block :index :to; verschiebt den Übergang im Vorrang (die Zeilen tauschen ihre Stellen)."
  (let [lines (icollect [_ line (ipairs (at.block-lines document command.block))]
                (when (= line.name "transition") line))
        from (. lines command.index)
        target (. lines command.to)]
    (if (or (not from) (not target)) (refuse :cmd_no_transition {:block (tostring command.block)})
        (= from target) (refuse :cmd_no_move)
        (do
          ;; Die Zeile selbst wandert (vor oder hinter das Ziel); Kommentare bleiben an ihrer Stelle.
          (at.remove-line document from)
          ;; Die letzte Zeile einer Datei ohne Zeilenwechsel am Ende: Wandert sie nach oben, bekommt sie das Ende der
          ;; Datei (sonst klebte sie an der nächsten); insert-at nimmt es ihr wieder, wenn sie zuletzt steht.
          (when (= from.ending "") (jput from :ending document.ending))
          (let [c (at.position-of document target)
                spot (if (< command.index command.to) c (- c 1))]
            (at.insert-at document spot from))
          [(.. command.block "/transition " command.index) (.. command.block "/transition " command.to)]))))

;;; Lagen und Verweise

(fn command-set-layout [document command]
  "set-layout: :block :id :x :y; die Zeile layout entsteht am Ende des Blocks."
  (let [block command.block
        unit (.. (tostring block) "/layout")
        line (at.line-of document unit)]
    (if (not (block-kind document block)) (refuse :cmd_no_block {:block (tostring block)})
        (not (at.name? command.id)) (refuse :name_bad {:name (tostring command.id)})
        (not (and (= (type command.x) :number) (= (type command.y) :number))) (refuse :layout_pair {:id command.id})
        (do
          (if line
              (set command.old (at.set-part line command.id [command.x command.y]))
              (add-line document (block-end document block)
                        {:indent (at.block-indent document block) :words ["layout"]
                         :fields [[command.id [command.x command.y]]] : block}))
          [unit]))))

(fn command-rename-asset [document command]
  "rename-asset: :from :to; layout preview=… zeigt auf ein Modell."
  (let [line (at.line-of document "layout")
        part (and line (at.field-of line "preview"))
        path (and part part.value)
        moved (and path (if (= path command.from) command.to
                            (= (path:sub 1 (+ (length command.from) 1)) (.. command.from "/"))
                            (.. command.to (path:sub (+ (length command.from) 1)))))]
    (if (not moved) (refuse :cmd_no_reference {:path (tostring command.from)})
        (do (set command.old path)
            (at.set-part line "preview" moved)
            ["layout"]))))

(local commands {:set-field command-set-field :set-condition command-set-condition :reset-field command-reset-field
                 :add-parameter command-add-parameter :set-parameter command-set-parameter
                 :rename-parameter command-rename-parameter
                 :remove-line command-remove :add-block command-add-block :remove-block command-remove-block
                 :add-node command-add-node :remove-node command-remove-node :connect command-connect
                 :bind command-bind :add-point command-add-point :add-state command-add-state
                 :remove-state command-remove-state :add-transition command-add-transition
                 :move-transition command-move-transition :set-layout command-set-layout
                 :rename-asset command-rename-asset})

(fn describe [command]
  (.. (tostring command.do) " " (tostring (or command.line command.block command.name command.from ""))
      (if command.id (.. " " command.id) "")
      (if command.field (.. "." command.field) "")
      (if (not= command.value nil) (.. "=" (or (at.value-text command.value) (tostring command.value))) "")
      (if command.to (.. " -> " (tostring command.to)) "")
      (if (not= command.old nil) (.. " (vorher " (tostring command.old) ")") "")))

(fn slot [command]
  "Befehle, die einander in einer Gruppe ersetzen (Ziehen eines Reglers oder Knotens)."
  (case command.do
    :set-field (.. (tostring command.line) " " (tostring command.field))
    :set-condition (.. (tostring command.line) " when")
    :set-layout (.. (tostring command.block) " layout " (tostring command.id))
    _ nil))

(fn parameter-word [line field]
  "Felder einer Zeile parameter für den Inspektor: name, type, words (Auswahl), default; sie stehen
  als Wörter in der Zeile, nicht als feld=wert (words-of zählt ohne das Wort parameter)."
  (let [words (at.words-of line)
        choice (= (. words 2) "choice")]
    (case field
      "name" (. words 1)
      "type" (. words 2)
      "words" (when choice (. words 3))
      "default" (if choice (. words 4) (. words 3))
      _ nil)))

(fn value [document unit _component field]
  (let [line (at.line-of document unit)]
    (if (and line (= line.name "parameter"))
        (parameter-word line field)
        (let [part (and line (at.field-of line field))]
          (when part part.value)))))

(fn affected-fields [_document command]
  (case command.do
    (where (or :set-field :reset-field)) [{:unit command.line :component command.line :field command.field}]
    :set-condition [{:unit command.line :component command.line :field "when"}]
    :set-parameter (let [unit (.. "parameter " (tostring command.name))]
                     (icollect [_ f (ipairs ["type" "words" "default"])] {: unit :component unit :field f}))
    _ []))

(fn read [text name]
  (let [(document reason) (at.read-text text name)]
    (if (not document) (values nil reason)
        (do (check.attach document) document))))

(documents.register-format :animgraph
  {: read :write at.write-text : commands : describe : slot : value :affected-fields affected-fields})

(fn format-of [path]
  "Das Format zu einer Datei nach ihrer Endung, sonst nil."
  (when (and (= (type path) :string) (path:find "%.animgraph$")) :animgraph))

(fn check-document [doc]
  "Prüft den jetzigen Stand eines offenen Dokuments neu: das Modell und die Meldungen (auch in doc.data.problems)."
  (let [model (check.attach doc.data)] (values model doc.data.issues)))

{: format-of : commands :check check-document}
