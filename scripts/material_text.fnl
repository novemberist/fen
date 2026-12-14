;; Materialdateien als Text, ohne Engine. Eine Datei je Material; sie trägt den ganzen Graphen des Materialeditors:
;; Die Wertzeilen sind der Oberflächenknoten, `node` je ein Knoten des Katalogs (material_nodes.fnl), `wire` je ein
;; Kabel, `layout` die Lagen.
;;
;;   material 1
;;   title "Altes Holz"
;;   surface rough=0.7 metal=0
;;   node maser wood period=8,4,4
;;   node farbe ramp stops=0,0.09,0.03,0.01,1,0.58,0.27,0.07
;;   wire maser farbe.in
;;   wire farbe surface.base
;;   wire coord.uv karte.uv               ; ein Knoten mit mehreren Ausgängen nennt seinen Ausgang
;;   layout maser=0,0 farbe=120,0 surface=320,0 output=540,0
;;
;; Zeilenstil wie .scene: `#` beginnt einen Kommentar am Wortanfang, Wörter enden an Leerraum. Das Dokument hält jede
;; Zeile; write-text gibt Unverändertes bytegleich aus (CRLF, BOM, fehlender Zeilenwechsel am Ende). Bauart der Datei ist
;; ein Fehler (nil und „datei:zeile: Grund“), unbekannte Zeilen, Felder und Werte sind Meldungen (document.problems): Der
;; Text bleibt stehen. Alle Änderungen über das Journal.
(local {:put jput :insert jinsert :remove jremove} (require :journal))
(local {: finite? : format-number : skip-space : read-word : lex : bare-word : plain-text : control? : encode}
       (require :text_lines))

(local catalog (require :material_nodes))
(local lookup (require :material_lookup))

(local version 1)
;; Bytes je Datei und je Zeile, Zeilen, gesammelte Meldungen (gezählt werden alle).
(local limits {:bytes (* 1024 1024) :line 4096 :lines 4096 :problems 100})

;; Eine Materialzeile: :fields Feld → Art, :any beliebige Felder (Prüfung im Setzer), :key das Feld, das eine
;; wiederholbare Zeile unterscheidet, :args :text ein Wort hinter dem Namen. Arten: :number, :list (Zahlen mit Komma),
;; :pair (genau zwei Zahlen), :bool, :word, :path (Datei des Projekts; rename-asset schreibt um), :int32 (ganze Zahl
;; −2^31..2^31 − 1, wie make-texture den Startwert nimmt).
(local material-lines
  {:title {:args :text}
   ;; shading: das Shading-Modell (material_nodes.SHADING); es liest nur seine Eingänge. blend: die Mischart
   ;; (material_nodes.BLEND), opacity und mask die Deckkraft (Unreal Opacity, Opacity Mask), cutoff die Schwelle der Maske.
   ;; base hat drei Anteile; die Deckkraft steht nicht darin. domain: surface oder decal (material_nodes.DOMAIN).
   :surface {:fields {:base :rgb :rough :number :metal :number :normal :number :occlusion :number :emission :list
                      :shading :shading :blend :blend :opacity :unit :mask :unit :cutoff :unit
                      :domain :domain :two-sided :bool}}
   :specular {:fields {:factor :number :color :list}}
   :scatter {:fields {:amount :number :color :list}}
   :coat {:fields {:strength :number :rough :number}}
   :grain {:fields {:strength :number :turn :number}}
   :sheen {:fields {:color :list}}
   :environment {:fields {:path :path :strength :number :mode :word}}
   :diffuse {:fields {:model :word}}
   :uv-scroll {:fields {:speed :list}}
   ;; Karten aus Bilddateien je Kanal (wie die Bildfelder von Godot, Unity und Unreal): ORM gepackt (R
   ;; Verdeckung, G Rauheit, B Metall) oder getrennt als Graubilder, die die Engine packt; Höhe für Relief und Parallaxe
   ;; (Stärke und Lage in der Zeile height). Regel vor dem Laden (materials.fnl, set-model-maps); erbt je Feld.
   :maps {:fields {:color :path :normal :path :orm :path :rough :path :metal :path :occlusion :path :emission :path
                   :height :path}}
   :derived {:any true}
   :height {:fields {:scale :number :midlevel :number :uv-scale :list :uv-offset :list}}
   :parallax {:any true}
   :sampler {:key :channel :fields {:channel :word :anisotropy :number}}
   :output {:fields {:surface :bool}}
   ;; Werte der Parameter: je Feld ein Name eines Knotens param/param-color und eine Zahl oder drei
   ;; Zahlen (Farbe). Ein Kindmaterial (parent) überschreibt so die Vorgaben, wie eine Material Instance in Unreal.
   :param {:params true}
   ;; Erbe statt Kopie: Die Datei eines Teils nennt das Material, von dem sie erbt; was sie selbst
   ;; nicht nennt, kommt von dort, und was auch das nicht nennt, aus der glb (material_chain.fnl).
   :parent {:fields {:path :path} :needs :path}
   ;; Größe und Startwert der Bilder des Graphen (Kleinbilder, „Als Bild speichern“).
   :bake {:fields {:size :bake-size :seed :int32}}
   :node {:node true}
   :wire {:wire true}
   :layout {:pairs true}})

;; Knotengruppen: eigene Kopfzeile `nodegroup 1` und nur diese Zeilen.
;; Wertzeilen des Materials sind dort Bau-Fehler, nicht Meldungen; `description` gibt es nur hier.
(local nodegroup-lines
  {:title (. material-lines :title)
   :description {:args :text}
   :node (. material-lines :node)
   :wire (. material-lines :wire)
   :bake {:fields {:size :bake-size :seed :int32}}
   :layout (. material-lines :layout)})
(local line-schemas {:material material-lines :nodegroup nodegroup-lines})

(fn schema-of [document name]
  "Die Zeile name im Format des Dokuments, sonst nil."
  (let [schemas (. line-schemas (or (and document document.format) :material))]
    (and schemas name (. schemas name))))

;; Zeilen, die ein Feld ersetzt hat: Sie lesen sich als Meldung mit dem neuen Weg.
(local retired-lines {:unlit "unlit gibt es nicht mehr: surface shading=unlit"
                      :blend (.. "blend gibt es nicht mehr: surface blend=" (table.concat (catalog.blend-ids) "|"))
                      :texture "texture gibt es nicht mehr: maps color=…"
                      :textures (.. "textures gibt es nicht mehr: Bilddateien nennt maps color=… normal=… orm=… "
                                    "emission=…; einen Satz weist ein Skript zu (load-texture-set, set-model-textures)")})
;; Entfallene Wertzeilen, die in einer Knotengruppe wie die geltenden ein Bau-Fehler bleiben.
(local retired-value-lines {:textures true})
;; Felder, die in eine andere Zeile gewandert sind: Meldung mit dem neuen Ort, das Feld wirkt nicht.
(local stored-images (.. "gespeicherte Bildsätze gibt es nicht mehr: „Als Bild speichern“ legt ein "
                         "eigenes Material an; Bilder weist maps color=… rough=… zu"))
(local retired-fields {"height.map" "height map gibt es nicht mehr: maps height=…"
                       "bake.images" (.. "bake images: " stored-images) "bake.channels" (.. "bake channels: " stored-images)
                       "bake.key" (.. "bake key: " stored-images)})
;; Die Graubilder, die maps orm ersetzt: nennt eine Zeile beide, gilt orm.
(local ORM-PARTS ["occlusion" "rough" "metal"])


;;; Wörter

(fn split-field [token]
  "feld=wert eines Worts: Feld und Text des Werts, sonst nil. In Klammern steht kein Feld."
  (let [raw token.raw
        equals (raw:find "=" 1 true)
        paren (raw:find "(" 1 true)]
    (when (and equals (> equals 1) (or (not paren) (> paren equals)) (not= (raw:byte 1) 34))
      (values (raw:sub 1 (- equals 1)) (or token.quoted (raw:sub (+ equals 1)))))))

(fn parts-of [tokens]
  "Die Teile einer Zeile aus den Wörtern: {:sep :raw :key :value}; :quoted bei Wörtern in Anführungszeichen."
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

(fn typed [text]
  "Der Wert eines Felds: Zahl, Zahlenliste, Wahrheitswert oder der Text."
  (let [list (numbers text)]
    (if (and list (= (length list) 1)) (. list 1)
        list list
        (= text "true") true
        (= text "false") false
        text)))

(fn param-path? [text]
  "Ob der Wert einer Zeile `param` ein Bildpfad ist (Name eines sample-Knotens): keine Zahlen, eine Endung.
  Leerzeichen gehen in Anführungszeichen wie bei `sample path=`; ohne sie trennt schon der Leser."
  (and (= (type text) :string) (not (numbers text)) (not= nil (text:find "^[^,%s][^,]*%.[%w]+$"))))

(local IMAGE-CHANNELS [:color :normal :rough :metal :emission :alpha])

(fn value-problem [value-type text]
  (case value-type
    ;; Bildnamen aus Rezepten (recipe:…) schreibt nur der Übersetzer; in jedem Pfadfeld und Bildparameter einer
    ;; Datei sind sie eine Meldung (material_nodes.image-name?, dieselbe Stelle für Felder der Knoten).
    :path (when (catalog.image-name? text) catalog.RESERVED-NAME)
    :bake-size (when (not (and (text:match "^[1-9]%d*$")
                               (. {16 true 32 true 64 true 128 true 256 true 512 true 1024 true 2048 true} (tonumber text))))
                 "erwartet eine Zweierpotenz von 16 bis 2048")
    :number (when (not (and (tonumber text) (finite? (tonumber text)))) "erwartet eine Zahl")
    :int32 (let [value (tonumber text)]
             (when (not (and value (= value (math.floor value)) (>= value -2147483648) (<= value 2147483647)))
               "erwartet eine ganze Zahl von -2147483648 bis 2147483647"))
    :list (when (not (numbers text)) "erwartet Zahlen mit Komma")
    :pair (let [list (numbers text)]
            (when (not (and list (= (length list) 2))) "erwartet zwei Zahlen mit Komma"))
    :bool (when (and (not= text "true") (not= text "false")) "erwartet true oder false")
    :param-value (let [list (numbers text)]
                   (if (catalog.image-name? text) catalog.RESERVED-NAME
                       (not (or (and list (or (= (length list) 1) (= (length list) 3))) (param-path? text)))
                       "erwartet eine Zahl, drei Zahlen mit Komma oder einen Bildpfad"))
    ;; Zeile `param`: dazu true|false für Schalter. Ob der Name ein Schalter ist, weiß erst die Übersetzung
    ;; (das Kindmaterial trägt oft keinen Graphen); an einem anderen Namen ist der Wahrheitswert dort ein Fehler mit Zeile.
    :param-setting (if (catalog.image-name? text) catalog.RESERVED-NAME
                       (and (not= text "true") (not= text "false") (value-problem :param-value text))
                       "erwartet eine Zahl, drei Zahlen mit Komma, einen Bildpfad oder true/false")
    :shading (when (not (catalog.shading-of text)) (.. "erwartet " (table.concat (catalog.shading-ids) ", ")))
    :blend (when (not (catalog.blend-of text)) (.. "erwartet " (table.concat (catalog.blend-ids) ", ")))
    :domain (when (not (catalog.domain-of text)) (.. "erwartet " (table.concat (catalog.domain-ids) ", ")))
    :unit (let [value (tonumber text)]
            (when (not (and value (finite? value) (>= value 0) (<= value 1))) "erwartet eine Zahl von 0 bis 1"))
    :rgb (let [list (numbers text)]
           (if (not list) "erwartet Zahlen mit Komma"
               (= (length list) 4) "erwartet drei Zahlen; die Deckkraft steht in surface opacity= oder mask="
               (not= (length list) 3) "erwartet drei Zahlen mit Komma"))
    _ nil))

;;; Lesen

(fn fail [reading reason]
  (error {:material-error (.. reading.name ":" reading.number ": " reason)}))

(fn note-problem [reading reason]
  (let [document reading.document]
    (set document.problem-count (+ document.problem-count 1))
    (when (<= document.problem-count reading.limits.problems)
      (table.insert document.problems (.. reading.name ":" reading.number ": " reason)))))

(fn unit-of [line]
  "Name einer Zeile im Dokument: ihre Art, bei wiederholbaren dazu der Schlüssel."
  (if line.key (.. line.name " " line.key) line.name))

(fn line-of [document unit]
  "Die Zeile mit diesem Namen oder nil. Dateien sind klein; eine Tabelle müsste das Journal mitführen."
  (var found nil)
  (each [_ line (ipairs document.lines) &until found]
    (when (and line.name (= (unit-of line) unit)) (set found line)))
  found)

(fn field-of [line key]
  "Der Teil des Felds key oder nil."
  (var found nil)
  (each [_ part (ipairs line.parts) &until found]
    (when (= part.key key) (set found part)))
  found)

(local lookup (require :material_lookup))

(fn fields-doubled [reading line]
  (let [seen {}]
    (each [_ part (ipairs line.parts)]
      (when part.key
        (when (. seen part.key) (fail reading (.. "Feld " part.key " steht zweimal in der Zeile")))
        (tset seen part.key true)))))

;; Arten, die es nur in einer Knotengruppe gibt und in einem Material nichts zu suchen haben; umgekehrt gehören
;; Parameter und Schalter nicht in eine Gruppe (Godot und Unity erlauben sie dort nicht).
(local NODEGROUP-FORBIDDEN {"param" true "param-color" true "switch" true
                            "surface" true "maps" true "output" true})

(fn node-problem [line]
  "Was an einem Aufruf oder Gruppeneingang nur zusammen gilt, sonst nil. Eine Meldung, kein Bau-Fehler:
  Befehle legen solche Stände an (add-node ohne Pfad, set-field type=image neben einer Vorgabe), und eine Datei, die
  ein Befehl schreibt, liest sich wieder; die Zeile gilt nicht (line.bad)."
  (case line.node-kind
    "nodegroup" (let [part (field-of line "path")]
                  (when (or (not part) (= part.value "")) "Feld path fehlt (welche .nodegroup aufgerufen wird)"))
    "group-input"
    (let [value-of (fn [name] (let [part (field-of line name)] (and part (typed part.value))))
          input-type (or (value-of "type") "number")
          default (value-of "default")
          low (value-of "min")
          high (value-of "max")]
      (if (and (not= default nil) (= input-type "image"))
          "ein Eingang image hat keine Vorgabe; das Bild kommt über ein Kabel"
          (and (not= default nil) (= input-type "number") (not= (type default) :number))
          "default erwartet bei type=number eine Zahl"
          (and (not= default nil) (not= input-type "number") (not= (type default) :table))
          (.. "default erwartet bei type=" input-type " drei Zahlen mit Komma")
          (and (or (not= low nil) (not= high nil)) (not= input-type "number"))
          "min und max gelten nur bei type=number"
          (and (= (type low) :number) (= (type high) :number) (> low high))
          "min ist größer als max"))
    _ nil))

(fn name-rule [kind]
  "Grund, warum ein Bildparameter (name=) nicht in eine Gruppe gehört; texture mit seinem Anzeigenamen."
  (if (= kind "texture")
      "eine Textur mit Namen ist ein Bildparameter und gehört nicht in eine Knotengruppe; das Bild kommt über einen Eingang"
      (.. kind " name= gehört nicht in eine Knotengruppe; das Bild kommt über einen Eingang")))

(fn format-node-problem [format line]
  "Bau-Regel eines Knotens je Format, sonst nil: was in eine Knotengruppe nicht gehört und umgekehrt. Eine
  Stelle für Leser, add-node und adopt-lines, damit kein Befehl einen Text schreibt, der sich nicht wieder liest."
  (let [id line.key
        kind line.node-kind
        ;; texture name= ist ein Bildparameter wie sample name= und gehört ebenso nicht in eine Gruppe.
        name (and (or (= kind "sample") (= kind "texture")) (field-of line "name"))]
    (if (and (= format :nodegroup) (= kind "group-input") (= id "path"))
        "node path: ein Eingang path stößt mit dem Feld path des Aufrufs zusammen"
        (and (= format :nodegroup) (. NODEGROUP-FORBIDDEN kind))
        (.. "node " (tostring id) ": Art " kind " gehört nicht in eine Knotengruppe")
        (and (= format :material) (or (= kind "group-input") (= kind "group-output")))
        (.. "node " (tostring id) ": Art " kind " gehört in eine Knotengruppe")
        (and (= format :nodegroup) name (not= name.value ""))
        (.. "node " (tostring id) ": " (name-rule kind)))))

(fn read-node-line [reading line]
  "node <Name> <Art> feld=wert …: Der Katalog prüft Art und Felder; eine falsche Angabe gilt nicht (line.bad)."
  (let [id (. line.parts 2)
        kind (. line.parts 3)]
    (when (or (not id) id.key (not kind) kind.key) (fail reading "erwartet node <Name> <Art> feld=wert …"))
    (when (or (not (id.value:find "^[%a_][%w_-]*$")) (= id.value "surface") (= id.value "output") (= id.value "maps"))
      (fail reading (.. "node: Name " id.value " geht nicht (Buchstaben, Ziffern, _ und -; nicht surface, output, maps)")))
    (set line.key id.value)
    (set line.node-kind kind.value)
    (let [problem (format-node-problem reading.format line)]
      (when problem (fail reading problem)))
    (if (not (. catalog.by-kind kind.value))
        (do (set line.bad true)
            (note-problem reading (.. "node " id.value ": Art " kind.value " kennt der Katalog nicht")))
        (each [index part (ipairs line.parts)]
          (when (> index 3)
            (if (not part.key)
                (note-problem reading (.. "node " id.value ": Wort " part.raw " ohne Feld"))
                (let [field (catalog.field-of kind.value part.key)]
                  (if (not field)
                      ;; Der Aufruf einer Gruppe trägt freie Felder (ihre Eingänge); geprüft werden sie beim Einbetten.
                      ;; Ein unpassender Wert bleibt eine Meldung, die Zeile gilt nicht.
                      (if (and (catalog.free-fields? kind.value) (part.key:find "^[%a_][%w_-]*$")
                               (not (value-problem :param-value part.value)))
                          nil
                          (do (set line.bad true)
                              (note-problem reading (.. "node " id.value ": Feld " part.key " gibt es bei " kind.value " nicht"))))
                      (let [value (typed part.value)
                            problem (or (catalog.field-problem field value)
                                        (and (= part.key "period") (= (type value) :table)
                                             (catalog.pattern-problem kind.value value)))]
                        (when problem
                          (set line.bad true)
                          (note-problem reading (.. "node " id.value "." part.key ": " problem))))))))))
    (let [problem (and (not line.bad) (node-problem line))]
      (when problem
        (set line.bad true)
        (note-problem reading (.. "node " id.value ": " problem))))))

(fn split-source [text]
  "Quelle eines Kabels: Knoten und Ausgang (`von.ausgang`) oder nur der Knoten (sein erster Ausgang, Ausgang nil)."
  (let [(node port) (text:match "^([%w_-]+)%.([%w_-]+)$")]
    (if node (values node port) (values text nil))))

(fn read-wire-line [reading line]
  "wire <von>[.<Ausgang>] <nach>.<Anschluss>: Name der Zeile ist ihr Ziel, ein Eingang hat höchstens ein Kabel."
  (let [from (. line.parts 2)
        to (. line.parts 3)]
    (when (or (not from) from.key (not to) to.key (. line.parts 4) (not (to.value:find "^[%w_-]+%.[%w_-]+$"))
              (not (or (from.value:find "^[%w_-]+$") (from.value:find "^[%w_-]+%.[%w_-]+$"))))
      (fail reading "erwartet wire <von>[.<Ausgang>] <nach>.<Anschluss>"))
    (set line.key to.value)
    (let [(node port) (split-source from.value)]
      (set line.from node)
      (set line.from-port port))))

(fn read-material-line [reading line]
  (let [schema (schema-of reading.document line.name)]
    (if (not schema)
        (if (and (= reading.format :nodegroup)
                 (or (. material-lines line.name) (. retired-value-lines line.name)))
            (fail reading (.. "Zeile " line.name " gehört nicht in eine Knotengruppe"))
            (note-problem reading (or (. retired-lines line.name)
                                      (.. "Zeile " line.name " kennt der Leser nicht; der Text bleibt stehen"))))
        schema.node (read-node-line reading line)
        schema.wire (read-wire-line reading line)
        (do
          (when schema.key
            (var key nil)
            (each [_ part (ipairs line.parts) &until key]
              (when (= part.key schema.key) (set key part.value)))
            (when (not key) (fail reading (.. "Zeile " line.name " braucht " schema.key)))
            (set line.key key))
          (when schema.args
            (let [word (. line.parts 2)]
              (when (or (not word) word.key (. line.parts 3))
                (fail reading (.. "erwartet " line.name " <Text>")))))
          (each [index part (ipairs line.parts)]
            (when (> index 1)
              (if part.key
                  (when (not schema.any)
                    (let [value-type (if schema.pairs :pair
                                  schema.params (when (part.key:find "^[%a_][%w_-]*$") :param-setting)
                                  (and schema.fields (. schema.fields part.key)))]
                      (if (not value-type)
                          (do (when (and (= line.name "bake") (not (. retired-fields (.. "bake." part.key))))
                                (set line.bad true))
                              (note-problem reading (or (. retired-fields (.. line.name "." part.key))
                                                    (.. line.name ": Feld " part.key " gibt es nicht"))))
                          (let [problem (value-problem value-type part.value)]
                            (when problem
                              (set line.bad true)
                              (note-problem reading (.. line.name "." part.key ": " problem)))))))
                  (when (not schema.args)
                    (when (= line.name "bake") (set line.bad true))
                    (note-problem reading (.. line.name ": Wort " part.raw " ohne Feld"))))))
          ;; Ein Feld, ohne das die Zeile nichts sagt (parent ohne path): Meldung, die Zeile gilt nicht.
          (when (and schema.needs (not (field-of line schema.needs)))
            (set line.bad true)
            (note-problem reading (.. line.name ": Feld " schema.needs " fehlt")))))
    (when (and schema (line-of reading.document (unit-of line)))
      (fail reading (.. "Zeile " (unit-of line) " steht zweimal")))))

(fn read-head [reading line tokens]
  (let [document reading.document
        expected (if (= reading.format :nodegroup) "nodegroup" "material")
        word (bare-word (. tokens 1))
        number (. tokens 2)
        given (and number (bare-word number))
        file-version (and given (given:find "^%d+$") (tonumber given))]
    (when (not= word expected) (fail reading (.. "erwartet als erste Zeile " expected " 1")))
    (when (not file-version) (fail reading (.. "erwartet " expected " <Fassung>")))
    (when (or (< file-version 1) (> file-version version))
      (fail reading (.. "Fassung " given " kennt dieser Leser nicht (bis " version ")")))
    (set document.version file-version)
    (set line.kind :head)
    (when (. tokens 3) (fail reading (.. "hinter " expected " 1 steht nichts")))))

(fn read-line [reading text ending]
  (let [document reading.document]
    (when (> (length text) reading.limits.line)
      (fail reading (.. "Zeile länger als " reading.limits.line " Bytes")))
    (when (control? text) (fail reading "Steuerzeichen in der Zeile"))
    (when (>= (length document.lines) reading.limits.lines)
      (fail reading (.. "mehr als " reading.limits.lines " Zeilen")))
    (let [first (skip-space text 1)
          head (text:byte first)
          line {: text : ending :number reading.number}]
      (if (not head) (set line.kind :blank)
          (= head 35) (set line.kind :comment)
          (let [(indent tokens tail) (lex text)]
            (when (not indent) (fail reading tokens))
            (set line.indent indent)
            (set line.tail tail)
            (set line.parts (parts-of tokens))
            (if (not document.version)
                (read-head reading line tokens)
                (let [name (bare-word (. tokens 1))]
                  (when (not name) (fail reading "erwartet einen Namen am Anfang der Zeile"))
                  (set line.name name)
                  (set line.kind :line)
                  (fields-doubled reading line)
                  (read-material-line reading line)))))
      (table.insert document.lines line))))

(fn graph-problem [document line reason]
  "Eine Meldung mit Zeile aus der Prüfung des ganzen Graphen; die Zeile gilt nicht."
  (set line.bad true)
  (set document.problem-count (+ document.problem-count 1))
  (when (<= document.problem-count limits.problems)
    (table.insert document.problems (.. document.name ":" line.number ": " reason))))

(fn check-graph [document]
  "Kabel gegen Knoten und Anschlüsse, Kreise. Liest nur Zeilen; ein Kabel, das nicht passt, gilt nicht."
  (let [kinds {}
        wires []]
    (each [_ line (ipairs document.lines)]
      (when (and (= line.name "node") line.key) (tset kinds line.key line.node-kind))
      (when (and (= line.name "wire") line.key) (table.insert wires line)))
    ;; maps ist der Knoten „Karten“ ohne Zeile node (Ausgänge je Kanal, keine Eingänge). Eine
    ;; Knotengruppe hat keine Oberfläche und damit auch keine Karten.
    (when (= document.format :material) (tset kinds "maps" "maps"))
    (let [layout (line-of document "layout")]
      (when layout
        (each [_ part (ipairs layout.parts)]
          (when (and part.key
                     ;; Vorschaufenster (output, output-size) hat auch der Gruppenreiter.
                     (not (or (= part.key "output") (= part.key "output-size")
                              (and (= document.format :material) (= part.key "surface"))))
                     (not (. kinds part.key)))
            (set document.problem-count (+ document.problem-count 1))
            (when (<= document.problem-count limits.problems)
              (table.insert document.problems (.. document.name ":" layout.number ": layout: Knoten " part.key " gibt es nicht")))))))
    (let [from-of {}]
      (each [_ line (ipairs wires)]
        (let [(node port) (line.key:match "^(.-)%.(.+)$")
              surface? (= node "surface")]
          (if (and (not (. kinds line.from)))
              (graph-problem document line (.. "wire: Knoten " line.from " gibt es nicht"))
              (and (= document.format :material) (= line.from "maps") line.from-port
                   (not (catalog.output-of "maps" line.from-port)))
              (graph-problem document line (.. "wire: maps hat keinen Ausgang " (tostring line.from-port)))
              (and (= document.format :material) (= node "maps"))
              (graph-problem document line "wire: maps nimmt kein Kabel")
              (and line.from-port (. catalog.by-kind (. kinds line.from))
                   (not (catalog.output-of (. kinds line.from) line.from-port))
                   (not (catalog.free-ports? (. kinds line.from))))
              (graph-problem document line (.. "wire: " (. kinds line.from) " hat keinen Ausgang " line.from-port))
              (and (not line.from-port) (. catalog.by-kind (. kinds line.from))
                   (= 0 (length (catalog.outputs-of (. kinds line.from)))))
              (graph-problem document line (.. "wire: " (. kinds line.from) " hat keinen Ausgang"))
              (and (not surface?) (not (. kinds node)))
              (graph-problem document line (.. "wire: Knoten " node " gibt es nicht"))
              (and (= document.format :nodegroup) surface?)
              (graph-problem document line "wire: eine Knotengruppe hat keine Oberfläche")
              (and surface? (not (. catalog.SURFACE-WIRES port)))
              (graph-problem document line (.. "wire: surface." port " nimmt kein Kabel"))
              (and (not surface?) (. catalog.by-kind (. kinds node))
                   (not (catalog.input-of (. kinds node) port))
                   (not (catalog.free-ports? (. kinds node))))
              (graph-problem document line (.. "wire: " (. kinds node) " hat keinen Eingang " port))
              (do
                (when (not (. from-of node)) (tset from-of node []))
                (table.insert (. from-of node) line)))))
      ;; Kreise: Tiefensuche über die Quellen; die Zeile, die den Kreis schließt, gilt nicht.
      (let [seen {}]
        (var visit nil)
        (set visit (fn [node]
                     (tset seen node :open)
                     (each [_ line (ipairs (or (. from-of node) []))]
                       (when (not line.bad)
                         (case (. seen line.from)
                           :open (graph-problem document line (.. "wire: " line.from " nach " line.key " schließt einen Kreis"))
                           nil (visit line.from)
                           _ nil)))
                     (tset seen node :done)))
        (each [_ line (ipairs wires)]
          (let [(node) (line.key:match "^(.-)%.")]
            (when (not (. seen node)) (visit node))))))))

(fn document-note [document line reason]
  "Eine Meldung mit Zeile aus der Prüfung des ganzen Dokuments; die Zeile gilt weiter."
  (set document.problem-count (+ document.problem-count 1))
  (when (<= document.problem-count limits.problems)
    (table.insert document.problems (.. document.name ":" line.number ": " reason))))

(fn check-maps [document]
  "orm zusammen mit Graubildern ist eine Meldung; die Zeile gilt (es gilt orm, die Engine meldet es ebenso)."
  (let [maps (line-of document "maps")]
    (when (and maps (not maps.bad))
      (when (field-of maps "orm")
        (let [singles (icollect [_ name (ipairs ORM-PARTS)] (when (field-of maps name) name))]
          (when (> (length singles) 0)
            (document-note document maps (.. "maps: orm und " (table.concat singles ", ") " zugleich; es gilt orm"))))))))

(fn check-nodegroup [document]
  "Eine Knotengruppe braucht mindestens einen group-output. Eine Meldung an der Kopfzeile, kein Bau-Fehler:
  remove-node darf den letzten Ausgang nehmen, und die Datei liest sich danach wieder; das Einbetten nennt
  die Gruppe ohne Ausgang am Aufruf."
  (when (not (accumulate [found false _ line (ipairs document.lines) &until found]
               (and (= line.name "node") (= line.node-kind "group-output"))))
    (let [head (accumulate [found nil _ line (ipairs document.lines) &until found]
                 (when (= line.kind :head) line))]
      (document-note document head "eine Knotengruppe braucht mindestens einen Knoten group-output"))))

(fn parse [text name chosen format]
  (let [document {: name :format format :bom "" :lines [] :problems [] :problem-count 0 :ending "\n"}
        reading {: document : name :format format :limits chosen :number 0}
        size (length text)]
    (when (> size chosen.bytes) (error {:material-error (.. name ": größer als " chosen.bytes " Bytes")}))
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
      (error {:material-error (.. name ": keine Kopfzeile (" (if (= format :nodegroup) "nodegroup 1" "material 1") ")")}))
    (check-graph document)
    (check-maps document)
    (when (= format :nodegroup) (check-nodegroup document))
    document))

(fn read-text [text name options]
  "Liest den Text einer Materialdatei (:format :material, Vorgabe) oder Knotengruppe (:format :nodegroup). Liefert das
  Dokument oder nil und „name:zeile: Grund“."
  (let [format (or (and options options.format) :material)
        label (or name (if (= format :nodegroup) "nodegroup" "material"))
        chosen {}]
    (each [key value (pairs limits)] (tset chosen key value))
    (each [key value (pairs (or (and options options.limits) {}))] (tset chosen key value))
    (if (not (or (= format :material) (= format :nodegroup))) (values nil (.. label ": unbekanntes Format " (tostring format)))
        (not= (type text) :string) (values nil (.. label ": kein Text"))
        (let [(ok result) (pcall parse text label chosen format)]
          (if ok result
              (and (= (type result) :table) result.material-error) (values nil result.material-error)
              (error result 0))))))

(fn write-text [document]
  "Der Text des Dokuments; unverändert, wo nichts geändert wurde."
  (let [out [document.bom]]
    (each [_ line (ipairs document.lines)]
      (table.insert out line.text)
      (table.insert out line.ending))
    (table.concat out)))

;;; Verweise auf Dateien

(fn references [document]
  "Alle Verweise auf Dateien: {:line :number :field :path}; die Bezugspunkte schreibt rename-asset um."
  (let [found []]
    (each [_ line (ipairs document.lines)]
      (let [schema (and (= line.kind :line) (schema-of document line.name))]
        (when (and schema (not (and (= line.name "bake") line.bad)))
          (each [_ part (ipairs line.parts)]
            (when (and part.key
                       (if schema.node
                           (let [field (catalog.field-of line.node-kind part.key)]
                             (if field (and (= field.type :path) (not (and field.optional (= part.value ""))))
                                 ;; Freies Feld eines Gruppenaufrufs mit Bildpfad (Eingang image): ein Verweis.
                                 (and (catalog.free-fields? line.node-kind) (param-path? part.value))))
                           ;; Ein Bild als Parameter (param <sample-Name>=<pfad>) ist ein Verweis wie jeder.
                           schema.params (param-path? part.value)
                           (and schema.fields (= (. schema.fields part.key) :path))))
              (table.insert found {: line :number line.number : part :field part.key :path part.value}))))))
    found))

;;; Werte

(fn options-of [line]
  "Die Felder einer Zeile als Tabelle (Zahlen, Listen, Wahrheitswerte, Texte); Schlüssel wie im Text."
  (let [result {}]
    (each [_ part (ipairs line.parts)]
      (when part.key (tset result part.key (typed part.value))))
    result))

(fn value-at [document unit field]
  (let [line (line-of document unit)
        part (and line line.parts (field-of line field))]
    (when part (typed part.value))))

(fn output-off? [document]
  "Ob der Materialknoten die Oberfläche nicht annimmt: Die Zeile `output surface=false` sagt, dass das Kabel gelöst
  ist. Ohne die Zeile (oder mit `true`) gilt die Oberfläche angeschlossen."
  (= false (value-at document "output" "surface")))

(fn parent-path [document]
  "Der Pfad des Elternmaterials aus der Zeile `parent path=…`, sonst nil. Die Auflösung der Kette steht in
  material_chain.fnl."
  (let [value (and document (value-at document "parent" "path"))]
    (when (and (= (type value) :string) (> (length value) 0)) value)))

;;; Ändern (Befehle des Dokumentmodells; alles über das Journal)

(fn value-text [value]
  (let [kind (type value)]
    (if (= kind :number) (format-number value)
        (= kind :boolean) (if value "true" "false")
        (= kind :table) (table.concat (icollect [_ item (ipairs value)] (format-number item)) ",")
        (= kind :string) (encode value)
        nil)))

(fn rebuild [line]
  "Baut den Text einer Zeile aus ihren Teilen neu."
  (let [out [line.indent]]
    (each [_ part (ipairs line.parts)]
      (table.insert out part.sep)
      (table.insert out part.raw))
    (table.insert out line.tail)
    (jput line :text (table.concat out))))

(fn check-new-value [document line-name field value line]
  "Der Grund, warum ein Wert nicht in das Feld passt, sonst nil."
  (let [text (value-text value)
        plain (if (= (type value) :string) value text)
        schema (schema-of document line-name)]
    (if (not text) (.. "Wert dieser Art gibt es nicht: " (tostring value))
        (not schema) (or (. retired-lines line-name) (.. "Zeile " line-name " gibt es nicht"))
        schema.any nil
        schema.wire "ein Kabel ändert der Befehl connect"
        schema.node (if (not line) "node: den Knoten gibt es nicht"
                        ;; Wie beim Leser ein Bau-Fehler: Ein Befehl legt keinen Stand an, der sich nicht wieder liest.
                        (and (= document.format :nodegroup) (or (= line.node-kind "sample") (= line.node-kind "texture"))
                             (= field "name") (not= plain ""))
                        (name-rule line.node-kind)
                        (let [known (catalog.field-of line.node-kind field)]
                          (if (not known)
                              ;; Freie Felder eines Gruppenaufrufs: Name und Wert wie beim Leser.
                              (if (and (catalog.free-fields? line.node-kind)
                                       (= (type field) :string) (field:find "^[%a_][%w_-]*$")
                                       (not (value-problem :param-value plain)))
                                  nil
                                  (.. line.node-kind ": Feld " field " gibt es nicht"))
                              (or (catalog.field-problem known value)
                                  (and (= field "period") (catalog.pattern-problem line.node-kind value))))))
        (let [value-type (if schema.pairs :pair
                      schema.params (when (field:find "^[%a_][%w_-]*$") :param-setting)
                      (and schema.fields (. schema.fields field)))]
          (if (not value-type) (or (. retired-fields (.. line-name "." field)) (.. line-name ": Feld " field " gibt es nicht"))
              (value-problem value-type plain))))))

(fn line-bad? [document line]
  "Ob die Zeile einen Wert trägt, den ihr Feld nicht zulässt (wie beim Lesen)."
  (let [schema (and (= line.kind :line) (schema-of document line.name))]
    (var bad false)
    (when (and schema schema.node (. catalog.by-kind line.node-kind))
      (each [_ part (ipairs line.parts) &until bad]
        (when part.key
          (let [field (catalog.field-of line.node-kind part.key)
                value (typed part.value)
                free-ok (and (catalog.free-fields? line.node-kind) (part.key:find "^[%a_][%w_-]*$")
                             (not (value-problem :param-value part.value)))]
            (if (not field)
                (when (not free-ok) (set bad true))
                (when (or (catalog.field-problem field value)
                          (and (= part.key "period") (= (type value) :table)
                               (catalog.pattern-problem line.node-kind value)))
                  (set bad true))))))
      (when (and (not bad) (node-problem line)) (set bad true)))
    (when (and schema schema.pairs)
      (each [_ part (ipairs line.parts) &until bad]
        (when (and part.key (value-problem :pair part.value)) (set bad true))))
    (when (and schema schema.params)
      (each [_ part (ipairs line.parts) &until bad]
        (when (and part.key (value-problem :param-setting part.value)) (set bad true))))
    (when (and schema (not schema.any) (not schema.node) (not schema.wire) (not schema.pairs))
      (each [_ part (ipairs line.parts) &until bad]
        (when part.key
          (let [value-type (and schema.fields (. schema.fields part.key))]
            (when (and value-type (value-problem value-type part.value)) (set bad true))))))
    (if (= line.name "bake")
        (or bad
            (accumulate [invalid false i part (ipairs line.parts) &until invalid]
              (and (> i 1) (not (and part.key (or (. schema.fields part.key) (. retired-fields (.. "bake." part.key))))))))
        bad)))

(fn refresh-bad [document line]
  "Setzt line.bad nach einer Änderung neu: Ein korrigierter Wert lässt die Zeile wieder gelten, ein verbliebener
  falscher nicht."
  (let [bad (line-bad? document line)]
    (when (not= (and line.bad true) bad)
      (jput line :bad (if bad true nil)))))

(fn key-taken? [document name key line]
  "Ob eine andere Zeile derselben Art diesen Schlüssel schon trägt."
  (accumulate [found false _ other (ipairs document.lines) &until found]
    (when (and (not= other line) (= other.name name) (= other.key key)) true)))

(fn new-line [document name parts kind key]
  (let [line {:text "" :ending document.ending :indent "" :tail "" : parts : name : kind : key}]
    (let [out []]
      (each [_ part (ipairs parts)]
        (table.insert out part.sep)
        (table.insert out part.raw))
      (set line.text (table.concat out)))
    line))

(fn position-of [document line]
  (accumulate [found nil index other (ipairs document.lines) &until found]
    (when (= other line) index)))

(fn insert-line [document line after]
  "Hängt eine Zeile hinter after ein, sonst hinter die letzte Zeile mit Inhalt."
  (var at (and after (position-of document after)))
  (when (not at)
    (set at 1)
    (each [index other (ipairs document.lines)]
      (when (or (= other.kind :line) (= other.kind :head)) (set at index))))
  (let [previous (. document.lines at)]
    ;; Die letzte Zeile ohne Zeilenwechsel: Der Wechsel kommt dazwischen, die neue endet ohne.
    (when (= previous.ending "")
      (jput previous :ending document.ending)
      (set line.ending ""))
    (jinsert document.lines (+ at 1) line)))

(fn remove-line-at [document line]
  (let [at (position-of document line)
        last? (= at (length document.lines))]
    (when (and last? (= line.ending "") (> at 1))
      (jput (. document.lines (- at 1)) :ending ""))
    (jremove document.lines at)))

(fn set-part [line part key value-string]
  (jput part :raw (.. key "=" value-string))
  (jput part :value value-string))

(fn command-set-field [document command]
  "set-field: :line Name der Zeile, :field, :value. Fehlt die Zeile und ist es eine Materialzeile, entsteht sie."
  (let [unit command.line
        field command.field
        value command.value
        line (and unit (line-of document unit))
        kind-name (if line line.name (and unit (unit:match "^[^ ]+")))]
    (if (not unit) (values nil "set-field: :line fehlt")
        (not= (type field) :string) (values nil "set-field: :field fehlt (ein Feldname als Text)")
        (let [problem (check-new-value document kind-name field value line)]
          (if problem (values nil problem)
              (and (not line) (. (schema-of document kind-name) :key) (not (unit:match " (.+)$")))
              (values nil (.. unit " braucht einen Schlüssel: " unit " <Schlüssel>"))
              (let [text (value-text value)
                    plain (if (= (type value) :string) value text)
                    schema (schema-of document kind-name)
                    key-field (and schema (= (type schema.key) :string) schema.key)
                    follows-key (and key-field (= field key-field))]
                (if (and follows-key (key-taken? document kind-name plain line))
                    (values nil (.. kind-name " " plain " steht schon in der Datei"))
                    (if line
                        (do
                          (let [part (field-of line field)]
                            (set command.old (and part part.value))
                            (if part
                                (do (jput part :raw (.. field "=" text)) (jput part :value plain))
                                (jinsert line.parts {:sep " " :raw (.. field "=" text) :key field :value plain}))
                            (when follows-key (jput line :key plain))
                            (refresh-bad document line)
                            (rebuild line))
                          [unit])
                        (do
                          (let [key (unit:match " (.+)$")
                                line-key (if follows-key plain key)
                                parts [{:sep "" :raw kind-name :value kind-name}]]
                            (when (and key (= (type schema.key) :string) (not= field schema.key))
                              (table.insert parts {:sep " " :raw (.. schema.key "=" (encode key))
                                                   :key schema.key :value key}))
                            (table.insert parts {:sep " " :raw (.. field "=" text) :key field :value plain})
                            (let [fresh (new-line document kind-name parts :line line-key)]
                              (when (line-bad? document fresh) (set fresh.bad true))
                              (insert-line document fresh)))
                          [unit])))))))))

(fn command-reset-field [document command]
  "reset-field: nimmt ein Feld heraus; eine leere Eigenschaftszeile entfällt. Ein Knoten behält seine Kennung und Art."
  (let [line (and command.line (line-of document command.line))
        ;; Ohne Feld träfe field-of den ersten Teil ohne Schlüssel (den Namen der Zeile).
        part (and line command.field (field-of line command.field))]
    (if (not part) (values nil (.. (tostring command.line) "." (tostring command.field) " steht nicht in der Datei"))
        (let [at (accumulate [found nil index other (ipairs line.parts) &until found]
                   (when (= other part) index))]
          (set command.old part.value)
          (jremove line.parts at)
          (refresh-bad document line)
          (rebuild line)
          (var rest false)
          (each [_ other (ipairs line.parts)] (when other.key (set rest true)))
          (when (and (not rest) (not= line.name "node")) (remove-line-at document line))
          [command.line]))))

(fn command-set-word [document command]
  "set-word: title mit Text; legt die Zeile an, nil nimmt sie heraus."
  (let [unit command.line
        schema (schema-of document unit)
        line (and unit (line-of document unit))]
    (if (not (and schema schema.args)) (values nil "set-word gilt für title und description")
        (= command.value nil)
        (if line
            (do (remove-line-at document line) [unit])
            (values nil (.. unit " steht nicht in der Datei")))
        (not= (type command.value) :string) (values nil "set-word: Text erwartet")
        (if line
            (do (jput (. line.parts 2) :raw (encode command.value))
                (jput (. line.parts 2) :value command.value)
                (rebuild line)
                [unit])
            (let [word {:sep " " :raw (encode command.value) :value command.value}]
              (insert-line document (new-line document unit [{:sep "" :raw unit :value unit} word] :line))
              [unit])))))

(fn comment-tail [line]
  "Der Kommentar am Ende einer Wertzeile (ohne den Leerraum davor), sonst nil. Ein `#` im Wort selbst zählt nicht: Er
  steht in einem Wort der Zeile, nicht in line.tail."
  (let [tail (or (and line line.tail) "")]
    (when (not= nil (tail:find "#" 1 true))
      (or (tail:match "^%s*(#.*)$") tail))))

(fn as-comment [line text]
  "Die Zeile trägt danach nur noch ihren Kommentar: Der Nutzertext bleibt in der Datei, die Zuordnung (der Name der
  Zeile und ihre Felder) ist fort."
  (jput line :kind :comment)
  (jput line :name nil)
  (jput line :key nil)
  (jput line :parts nil)
  (jput line :indent "")
  (jput line :tail "")
  (jput line :text text)
  [line])

(fn command-remove-line [document command]
  "remove-line: nimmt eine Zeile heraus. Mit :keep-comment bleibt ein Kommentar am Ende der Zeile als eigene
  Kommentarzeile stehen (die Teildatei eines Materials behält so, was der Nutzer notiert hat)."
  (let [line (and command.line (line-of document command.line))
        tail-comment (and command.keep-comment (comment-tail line))]
    (if (not line) (values nil (.. (tostring command.line) " steht nicht in der Datei"))
        (if tail-comment
            (do (as-comment line tail-comment)
                [command.line])
            (do (remove-line-at document line)
                [command.line])))))

(fn line-unit-name [id] (.. "node " id))

(fn command-add-node [document command]
  "add-node: :id :kind; eine neue Zeile am Ende, die Felder bleiben Vorgaben."
  (let [id command.id kind command.kind]
    (if (not (and (= (type id) :string) (id:find "^[%a_][%w_-]*$") (not= id "surface") (not= id "output") (not= id "maps")))
        (values nil (.. "add-node: Name " (tostring id) " geht nicht"))
        (not (. catalog.by-kind kind)) (values nil (.. "add-node: Art " (tostring kind) " kennt der Katalog nicht"))
        ;; Eine Knotengruppe hat ihre eigenen Arten (dieselbe Bau-Regel wie der Leser).
        (format-node-problem document.format {:key id :node-kind kind :parts []})
        (values nil (.. "add-node: " (format-node-problem document.format {:key id :node-kind kind :parts []})))
        (line-of document (line-unit-name id)) (values nil (.. "Knoten " id " steht schon in der Datei"))
        (let [line (new-line document "node" [{:sep "" :raw "node" :value "node"} {:sep " " :raw id :value id}
                                              {:sep " " :raw kind :value kind}] :line id)]
          (set line.node-kind kind)
          ;; Wie beim Lesen: Ein Aufruf ohne Pfad gilt nicht, bis set-field ihn nennt.
          (when (line-bad? document line) (set line.bad true))
          (insert-line document line)
          [(line-unit-name id)]))))

(fn wire-reaches? [document start goal]
  "Ob von start über Kabel rückwärts goal erreichbar ist (Kreisprüfung)."
  (var found (= start goal))
  (let [seen {}]
    (var visit nil)
    (set visit (fn [node]
                 (when (not (. seen node))
                   (tset seen node true)
                   (each [_ line (ipairs document.lines)]
                     (when (and (= line.name "wire") (= (line.key:match "^(.-)%.") node))
                       (if (= line.from goal) (set found true) (visit line.from)))))))
    (visit start))
  found)

(fn command-connect [document command]
  "connect: :from (Knoten) :from-port (Ausgang, freiwillig) :to (Knoten.Anschluss). Ein Eingang hat ein Kabel: Ein neues
  ersetzt das alte in seiner Zeile. Der Ausgang steht nur in der Zeile, wenn die Art mehrere hat (`wire coord.uv …`);
  ohne Angabe gilt der erste."
  (let [from command.from to command.to
        (node port) (if (= (type to) :string) (to:match "^(.-)%.(.+)$"))
        target-kind (and node (let [line (line-of document (line-unit-name node))] (and line line.node-kind)))
        source-line (if (and (= document.format :material) (= from "maps"))
                        {:node-kind "maps"}
                        (line-of document (line-unit-name (tostring from))))
        source-kind (and source-line source-line.node-kind)
        outputs (and source-kind (catalog.outputs-of source-kind))
        ;; Ein Aufruf einer Knotengruppe trägt freie Anschlüsse: Sein Ausgangsname bleibt stehen, bis das Einbetten ihn prüft.
        from-port (if (and source-kind (catalog.free-ports? source-kind) command.from-port)
                       command.from-port
                       (and outputs (> (length outputs) 1)
                            (. (or (catalog.output-of source-kind command.from-port) {}) :id)))
        raw (if from-port (.. from "." from-port) from)]
    (if (not source-line) (values nil (.. "Knoten " (tostring from) " gibt es nicht"))
        (and source-kind (= 0 (length outputs)))
        (values nil (.. source-kind " hat keinen Ausgang"))
        (and command.from-port source-kind (not (catalog.output-of source-kind command.from-port))
             (not (catalog.free-ports? source-kind)))
        (values nil (.. source-kind " hat keinen Ausgang " (tostring command.from-port)))
        (not node) (values nil "connect: :to ist Knoten.Anschluss")
        (and (= document.format :nodegroup) (= node "surface"))
        (values nil "eine Knotengruppe hat keine Oberfläche")
        (and (= document.format :material) (= node "maps")) (values nil "maps nimmt kein Kabel")
        (and (= node "surface") (not (. catalog.SURFACE-WIRES port))) (values nil (.. "surface." port " nimmt kein Kabel"))
        (and (not= node "surface")
             (not (and target-kind (catalog.input-of target-kind port)))
             (not (and target-kind (catalog.free-ports? target-kind))))
        (values nil (.. node " hat keinen Eingang " port))
        (and (not= node "surface") (wire-reaches? document from node)) (values nil "das Kabel schlösse einen Kreis")
        (let [unit (.. "wire " to)
              line (line-of document unit)]
          (if line
              (do (set command.old line.from)
                  (let [part (. line.parts 2)]
                    (jput part :raw raw)
                    (jput part :value raw))
                  (jput line :from from)
                  (jput line :from-port from-port)
                  ;; Ein ersetztes Kabel gilt sofort: Der Befehl hat Quelle, Anschluss und Kreis geprüft, der Merker
                  ;; „gilt nicht“ stammt aus dem Laden der alten Zeile.
                  (refresh-bad document line)
                  (rebuild line))
              (let [fresh (new-line document "wire" [{:sep "" :raw "wire" :value "wire"} {:sep " " :raw raw :value raw}
                                                     {:sep " " :raw to :value to}] :line to)]
                (set fresh.from from)
                (set fresh.from-port from-port)
                (insert-line document fresh)))
          [unit]))))

(fn command-disconnect [document command]
  "disconnect: :to (Knoten.Anschluss)."
  (let [unit (.. "wire " (tostring command.to))
        line (line-of document unit)]
    (if (not line) (values nil (.. (tostring command.to) ": kein Kabel"))
        (do (remove-line-at document line) [unit]))))

(local ADOPTED {:node true :wire true :bake true :layout true})

(fn command-adopt-lines [document command]
  "adopt-lines: :lines (Zeilen node, wire, bake, layout eines anderen Dokuments, etwa des Elternmaterials). Hängt sie
  Byte für Byte als neue Zeilen an (Text aus Trennern und Rohtext der Teile, ohne Kommentar am Ende); eine Zeile, deren
  Name schon steht, ist ein Fehler. Liefert die neuen Einheiten (Editor: Graph vom Elternmaterial übernehmen, bevor ein
  Kind ohne eigenen Graphen einen bekommt)."
  (let [lines (or command.lines [])
        clash (accumulate [found nil _ line (ipairs lines) &until found]
                (if (not (. ADOPTED line.name)) (.. "adopt-lines: Zeile " (tostring line.name) " geht nicht")
                    (line-of document (unit-of line)) (.. (unit-of line) " steht schon in der Datei")
                    ;; Dieselbe Bau-Regel wie Leser und add-node: kein param in eine Gruppe, kein
                    ;; group-input in ein Material; sonst läse sich der geschriebene Text nicht wieder.
                    (and (= line.name "node") line.parts)
                    (let [problem (format-node-problem document.format line)]
                      (when problem (.. "adopt-lines: " problem)))))]
    (if clash (values nil clash)
        (let [units []]
          (each [_ source (ipairs lines)]
            (let [parts (icollect [_ part (ipairs source.parts)]
                          {:sep part.sep :raw part.raw :key part.key :value part.value})
                  fresh (new-line document source.name parts :line source.key)]
              (set fresh.node-kind source.node-kind)
              (set fresh.from source.from)
              (set fresh.from-port source.from-port)
              (set fresh.bad source.bad)
              (insert-line document fresh)
              (table.insert units (unit-of fresh))))
          units))))

(fn command-remove-node [document command]
  "remove-node: :id; dazu seine Kabel und seine Lage."
  (let [id command.id
        unit (line-unit-name (tostring id))
        line (line-of document unit)]
    (if (not line) (values nil (.. (tostring id) ": den Knoten gibt es nicht"))
        (let [gone [unit]
              wires (icollect [_ other (ipairs document.lines)]
                      (when (and (= other.name "wire") (or (= other.from id) (= (other.key:match "^(.-)%.") id))) other))]
          (each [_ wire (ipairs wires)]
            (table.insert gone (unit-of wire))
            (remove-line-at document wire))
          (remove-line-at document line)
          (let [layout (line-of document "layout")
                part (and layout (field-of layout id))]
            (when part (command-reset-field document {:line "layout" :field id})))
          gone))))

(fn moved [path from to]
  (if (= path from) to
      (= (path:sub 1 (+ (length from) 1)) (.. from "/")) (.. to (path:sub (+ (length from) 1)))
      nil))

(fn plain-path [path]
  "Ein Verweis, wie die Engine ihn auflöst (material_lookup.project-path: ohne `./` und doppelte `/`), zum Vergleich
  beim Umbenennen; was dort nicht gilt (absolut, Glied `..`), bleibt, wie es ist. Ein `..` im Namen (`a..b.nodegroup`)
  ist kein Glied."
  (or (lookup.project-path path) path))

(fn command-rename-asset [document command]
  "rename-asset: :from :to; jeder Verweis auf die Datei oder unter dem Verzeichnis wird umgeschrieben, auch mit `./`
  oder `//` im Pfad (dieselbe Datei für die Engine)."
  (var count 0)
  (let [units []]
    (each [_ ref (ipairs (references document))]
      (let [target (moved (plain-path ref.path) command.from command.to)]
        (when target
          (set count (+ count 1))
          (let [part ref.part]
            (jput part :raw (.. part.key "=" (encode target)))
            (jput part :value target))
          (rebuild ref.line)
          (table.insert units (unit-of ref.line)))))
    (if (> count 0) units (values nil (.. command.from ": kein Verweis in der Datei")))))

(local commands {:set-field command-set-field :reset-field command-reset-field :set-word command-set-word
                 :remove-line command-remove-line :rename-asset command-rename-asset
                 :add-node command-add-node :remove-node command-remove-node
                 :connect command-connect :disconnect command-disconnect :adopt-lines command-adopt-lines})

{: IMAGE-CHANNELS : version : limits : material-lines : read-text : write-text : references : line-of : unit-of
 : field-of : options-of : value-at : typed : numbers : commands : moved : output-off? : parent-path
 : format-node-problem}
