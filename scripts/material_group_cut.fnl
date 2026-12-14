;; Knoten in eine Knotengruppe umwandeln: was aus Dokument und Auswahl wird, ohne Engine und ohne Platte.
;; `plan` rechnet nur; Dokument und Gruppen bleiben unverändert. Grenzen (512 Knoten, Tiefe, Bilder, Register, Kreise)
;; kennt es nicht: Der Aufrufer übersetzt vorher und nachher und vergleicht (editor_material_group_convert.fnl).
;;
;;   (local cut (require :material_group_cut))
;;   (cut.plan document ids read path spots)  ; {:commands :text :call :skipped} oder nil und {:why …}
;;   (cut.stays? zeile)                              ; bleibt beim Umwandeln draußen
;;   (cut.with-switches document {:x true})          ; Kopie in einer Stellung der Schalter
;;
;; Gründe: {:why :empty}, :bad, :gap (mit :fixed, wenn der Knoten nicht mitgehen kann), :kind, :seed; je mit :name.
(local mt (require :material_text))
(local mg (require :material_graph))
(local catalog (require :material_nodes))
(local lookup (require :material_lookup))

;; Namen, die ein Anschluss der neuen Gruppe nicht tragen darf (Feld des Aufrufs, reservierte Knoten).
(local TAKEN {:path true :surface true :output true :maps true})

(fn value-of [line key]
  (let [part (and line (mt.field-of line key))]
    (and part part.value)))

(fn seeded? [kind]
  (not= nil (catalog.field-of kind "seed")))

(fn stays? [line]
  "Regel 1: Ein- und Ausgänge einer Gruppe und alles, was nicht in eine Knotengruppe darf."
  (or (= line.node-kind "group-input") (= line.node-kind "group-output")
      (not= nil (mt.format-node-problem :nodegroup line))))

(fn node-line [document id] (mt.line-of document (.. "node " id)))

(fn wire-at [document key]
  "Das wirksame Kabel an einem Eingang, sonst nil."
  (let [line (mt.line-of document (.. "wire " key))]
    (and line (not line.bad) line)))

(fn group-of [read line]
  "Die Gruppe, die ein Aufruf ruft, oder nil."
  (let [path (lookup.project-path (or (value-of line "path") ""))]
    (and path (read path))))

(fn first-output [group]
  (accumulate [found nil _ line (ipairs group.lines) &until found]
    (when (and (= line.name "node") (= line.node-kind "group-output") (not line.bad)) line.key)))

(fn port-of [document read id port]
  "Regel 4: der aufgelöste Ausgang einer Quelle; beim Aufruf ohne Angabe der erste group-output."
  (let [line (and (not= id "maps") (node-line document id))]
    (if (not line) port
        (= line.node-kind "nodegroup") (or port (let [group (group-of read line)] (and group (first-output group))))
        (let [output (catalog.output-of line.node-kind port)] (and output output.id)))))

;;; Regel 5: Art eines Eingangs

(fn kind-finder [read]
  "Liefert (fn [dokument quelle ausgang] art): :image, wenn die Quelle über Aufrufe, Schalter und Gruppeneingänge auf
  eine Textur zurückgeht, sonst die Art (nur Anzeige); nil, wenn sie sich nicht bestimmen lässt."
  (let [known {}]
    (var kind-of nil)
    (fn branch [document key]
      (let [wire (wire-at document key)]
        (if wire (kind-of document wire.from wire.from-port) :none)))
    (fn switch-kind [document id]
      (let [a (branch document (.. id ".true"))
            b (branch document (.. id ".false"))]
        (if (or (not a) (not b)) nil
            (= a :none) (if (= b :none) :number b)
            (= b :none) a
            (= (= a :image) (= b :image)) a
            nil)))
    (fn call-kind [line port]
      (let [group (group-of read line)
            output (and group (or port (first-output group)))]
        (when output
          (let [kind (branch group (.. output ".value"))]
            (if (= kind :none) :number kind)))))
    (fn fresh-kind [document id port]
      (let [line (node-line document id)
            kind (and line line.node-kind)]
        (if (not line) nil
            (= kind "texture") :image
            (= kind "group-input") (or (value-of line "type") :number)
            (= kind "switch") (switch-kind document id)
            (= kind "nodegroup") (call-kind line port)
            (let [spec (. catalog.by-kind kind)]
              (if (and spec (or (= spec.group :noise) (= spec.group :pattern) (= spec.group :math) (= spec.param :number)))
                  :number :color)))))
    (set kind-of
         (fn [document id port]
           (if (= id "maps") :color
               (let [memo (or (. known document) {})
                     key (.. id " " (or port ""))]
                 (tset known document memo)
                 (when (= nil (. memo key))
                   ;; Ein Kreis endet hier: Solange gerechnet wird, gilt „nicht bestimmbar“.
                   (tset memo key false)
                   (tset memo key (or (fresh-kind document id port) false)))
                 (or (. memo key) nil)))))
    kind-of))

;;; Regel 6: Startwerte

(fn unseeded [lines read depth]
  "Der erste Knoten, dessen Startwert am Namen hängt, samt inneren Aufrufen (`g/n`); als zweiter Wert true, wenn es ein
  Aufruf einer unlesbaren Gruppe ist."
  (var name nil)
  (var unreadable nil)
  (each [_ line (ipairs lines) &until name]
    (when (and (= line.name "node") (not line.bad))
      (if (and (seeded? line.node-kind) (not (value-of line "seed")))
          (set name line.key)
          (and (= line.node-kind "nodegroup") (< depth 10))
          (let [group (group-of read line)]
            (if (not group)
                (do (set name line.key) (set unreadable true))
                (let [(inner broken) (unseeded group.lines read (+ depth 1))]
                  (when inner
                    (set name (.. line.key "/" inner))
                    (set unreadable broken))))))))
  (values name unreadable))

;;; Auswahl und Kabel

(fn selected-lines [document ids]
  "Regel 1: die Knotenzeilen, die mitgehen, in Textfolge, und die Namen der abgewählten."
  (let [want (collect [_ id (ipairs ids)] id true)
        list []
        skipped []]
    (each [_ line (ipairs document.lines)]
      (when (and (= line.name "node") line.key (. want line.key))
        (if (stays? line) (table.insert skipped line.key) (table.insert list line))))
    (values list skipped)))

(fn target-node [line] (line.key:match "^(.-)%."))

(fn sort-wires [document chosen]
  "Die wirksamen Kabel nach innen, hinein und hinaus."
  (let [inner [] into [] out []]
    (each [_ line (ipairs document.lines)]
      (when (and (= line.name "wire") (not line.bad))
        (let [from (. chosen line.from)
              to (. chosen (target-node line))]
          (if (and from to) (table.insert inner line)
              to (table.insert into line)
              from (table.insert out line)))))
    (values inner into out)))

(fn bad-line [document chosen]
  "Regel 2: eine ungültige Zeile an einem gewählten Knoten oder Kabel daran."
  (accumulate [found nil _ line (ipairs document.lines) &until found]
    (when line.bad
      (if (and (= line.name "node") (. chosen line.key)) line.key
          (and (= line.name "wire") (or (. chosen line.from) (. chosen (target-node line)))) line.key))))

(fn gap-node [document chosen out]
  "Regel 3: ein Knoten außerhalb, über den ein Weg von der Auswahl in sie zurückführt."
  (let [next-of {}
        seen {}]
    (each [_ line (ipairs document.lines)]
      (when (and (= line.name "wire") (not line.bad))
        (when (not (. next-of line.from)) (tset next-of line.from []))
        (table.insert (. next-of line.from) (target-node line))))
    (var gap nil)
    (fn walk [id]
      (when (not (or gap (. seen id)))
        (tset seen id true)
        (each [_ to (ipairs (or (. next-of id) [])) &until gap]
          (if (. chosen to) (set gap id) (walk to)))))
    (each [_ line (ipairs out) &until gap] (walk (target-node line)))
    gap))

(fn call-name [document]
  "Der Name des Aufrufs: frei gegen jedes Wort des Textes, nicht nur gegen die Knoten. Eine ungültige Zeile (Kabel, Lage),
  die ihn schon nennt, würde sonst wirksam."
  (let [taken {}]
    (each [_ line (ipairs document.lines)]
      (each [word (line.text:gmatch "[%w_-]+")] (tset taken word true)))
    (var number 1)
    (while (. taken (.. "nodegroup" number)) (set number (+ number 1)))
    (.. "nodegroup" number)))

(fn namer [list]
  "Liefert (fn [wunsch] name): frei gegen die mitgehenden Knoten, die reservierten Namen und schon vergebene. Mehr nennt der
  Text der Gruppe nicht: Ungültige Kabel gehen nie mit (Regel 2 und sort-wires), ihre Zeile layout entsteht neu."
  (let [used (collect [_ line (ipairs list)] line.key true)]
    (fn [wanted]
      (var name wanted)
      (var number 2)
      (while (or (. TAKEN name) (. used name))
        (set name (.. wanted "_" number))
        (set number (+ number 1)))
      (tset used name true)
      name)))

(fn node-text [line group?]
  "Die Zeile eines mitgehenden Knotens im Wortlaut; im Material bekommt ein Muster ohne Startwert den seines Namens."
  (let [seed (and (not group?) (seeded? line.node-kind) (not (value-of line "seed")))]
    (.. (table.concat (icollect [_ part (ipairs line.parts)] (.. part.sep part.raw)))
        (if seed (.. " seed=" (string.format "%d" (mg.name-seed line.key))) "")
        line.tail)))

(fn spot-text [spot] (string.format "%d,%d" (. spot 1) (. spot 2)))

(fn build [document list skipped inner into out read path spots kind-of]
  "Text und Befehle zu einer geprüften Auswahl; nil und der Grund, wenn die Art eines Eingangs offen bleibt (Regel 5)."
  (let [fresh (namer list)
        call (call-name document)
        unit (.. "node " call)
        inputs {} outputs {}
        head [] tail [] wires [] outward [] inward []
        key-of (fn [line] (let [port (port-of document read line.from line.from-port)]
                            (values (.. line.from "." (or port "")) port)))]
    (var unknown nil)
    (each [_ line (ipairs into)]
      (let [(key port) (key-of line)]
        (when (not (. inputs key))
          (let [kind (kind-of document line.from line.from-port)
                name (fresh (if (and port (not= port "out")) (.. line.from "_" port) line.from))]
            (tset inputs key name)
            (if (not kind) (set unknown (or unknown line.from))
                (table.insert head (.. "node " name " group-input type=" kind)))
            (table.insert inward {:do :connect :from line.from :from-port line.from-port :to (.. call "." name)})))
        (table.insert wires (.. "wire " (. inputs key) " " line.key line.tail))))
    (each [_ line (ipairs inner)] (table.insert wires (pick-values 1 (line.text:gsub "^%s+" ""))))
    (fn add-output [name from port]
      (table.insert tail (.. "node " name " group-output"))
      (table.insert wires (.. "wire " from (if port (.. "." port) "") " " name ".value")))
    (each [_ line (ipairs out)]
      (let [(key port) (key-of line)]
        (when (not (. outputs key))
          (tset outputs key (fresh (.. line.from "_" (or port "out"))))
          (add-output (. outputs key) line.from line.from-port))
        (table.insert outward {:do :connect :from call :from-port (. outputs key) :to line.key})))
    ;; Regel 7: ohne Abnehmer ein Ausgang am letzten Knoten.
    (when (= 0 (length out)) (add-output (fresh "value") (. list (length list) :key) nil))
    (if unknown (values nil {:why :kind :name unknown})
        (let [text ["nodegroup 1"]
              ;; Nach außen zuerst: connect ersetzt die Zeile an Ort und Stelle, ihr Kommentar bleibt.
              commands [{:do :add-node :id call :kind "nodegroup"} {:do :set-field :line unit :field "path" :value path}]
              places (icollect [_ line (ipairs list)]
                       (let [spot (. spots line.key)] (when spot {:id line.key : spot})))]
          (each [_ part (ipairs [head (icollect [_ line (ipairs list)] (node-text line (= document.format :nodegroup)))
                                 tail wires])]
            (each [_ line (ipairs part)] (table.insert text line)))
          (when (> (length places) 0)
            (table.insert text (.. "layout " (table.concat (icollect [_ item (ipairs places)]
                                                             (.. item.id "=" (spot-text item.spot))) " "))))
          (each [_ part (ipairs [outward inward])]
            (each [_ command (ipairs part)] (table.insert commands command)))
          (each [_ line (ipairs list)] (table.insert commands {:do :remove-node :id line.key}))
          (when (> (length places) 0)
            (let [middle (fn [axis] (math.floor (+ 0.5 (/ (accumulate [sum 0 _ item (ipairs places)] (+ sum (. item.spot axis)))
                                                          (length places)))))]
              (table.insert commands {:do :set-field :line "layout" :field call :value [(middle 1) (middle 2)]})))
          {: commands :text (.. (table.concat text "\n") "\n") : call : skipped}))))

(fn plan [document ids read path spots]
  "Was das Umwandeln der Knoten ids im Dokument schreibt: :text der Gruppe unter path, :commands am Dokument (in dieser
  Folge), :call der Name des Aufrufs, :skipped die abgewählten Knoten. read ist der Leser der Gruppen; spots (Kennung →
  [x y], freiwillig) die Lagen auf der Fläche. Geht es nicht: nil und der Grund (Kopf der Datei)."
  (let [(list skipped) (selected-lines document ids)
        chosen (collect [_ line (ipairs list)] line.key true)
        (inner into out) (sort-wires document chosen)
        bad (bad-line document chosen)
        gap (gap-node document chosen out)
        group? (= document.format :nodegroup)
        ;; Im Material behält ein Muster seinen Startwert über seed= in der Datei; in eine Gruppe schreibt niemand eins.
        loose (if group? list (icollect [_ line (ipairs list)] (when (= line.node-kind "nodegroup") line)))
        (pattern unreadable) (unseeded loose read 0)]
    (if (= 0 (length list)) (values nil {:why :empty})
        bad (values nil {:why :bad :name bad})
        gap (values nil {:why :gap :name gap :fixed (let [line (node-line document gap)] (or (not line) (stays? line)))})
        pattern (values nil {:why (if unreadable :bad :seed) :name pattern})
        (build document list skipped inner into out read path (or spots {}) (kind-finder read)))))

(fn with-switches [document switch-state]
  "Eine Kopie des Dokuments, in der die Zeile `param` die Schalter in die Stellung switch-state (Name →
  Wahrheitswert) bringt; alle anderen Zeilen sind dieselben Objekte."
  (let [own (mt.line-of document "param")
        (mini) (mt.read-text (.. "material 1\n" (if (and own (not own.bad)) (.. own.text "\n") "")) "param")
        names (icollect [name _ (pairs switch-state)] name)
        copy (collect [key value (pairs document)] key value)]
    (table.sort names)
    (each [_ name (ipairs names)]
      ((. mt.commands :set-field) mini {:line "param" :field name :value (. switch-state name)}))
    (let [line (mt.line-of mini "param")]
      (set copy.lines (icollect [_ item (ipairs document.lines)] (if (= item own) line item)))
      (when (not own) (table.insert copy.lines line)))
    copy))

{: plan : seeded? : stays? : with-switches}
