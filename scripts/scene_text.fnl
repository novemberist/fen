;; Szenendateien als Text (.scene): lesen, ändern, schreiben, ohne Engine.
;;
;;   (local {: read-scene : write-scene : entity-of : set-field} (require :scene_text))
;;   (let [(document cause) (read-scene text "scenes/yard.scene")]
;;     (if (not document) (print cause)                       ; nil und „scenes/yard.scene:12: Grund“
;;         (do
;;           (set-field document (entity-of document "7c2e91a04b3f") :transform :position [1 0 -2])
;;           (write-scene document))))                         ; nur die Zeile der Lage ist anders
;;
;; Das Format:
;;
;;   # Kommentar
;;   scene 1
;;   import assets/levels/hof.glb
;;   entity @Tor_Nord                      # ergänzt oder überschreibt Komponenten eines Knotens der glb
;;     transform position=0,0,-3
;;   remove @Fass_3                        # nimmt einen Knoten heraus (remove @Fass_4 body: nur seinen Körper)
;;   entity 7c2e91a04b3f "Wache am Tor"    # eigene Entity: Kennung aus zwölf Hexziffern, Name für Menschen
;;     transform position=12.5,0,-4 rotation=0,90,0
;;     model path=assets/models/guard.glb
;;     Guard route=Rundgang_1              # großgeschrieben: Spielkomponente (mit Schema geprüft, sonst Text)
;;
;; `#` beginnt einen Kommentar nur am Anfang eines Worts (nach Leerraum): `path=a.glb#Tor` ist ein Wert. Werte sind
;; Wörter ohne Leerraum oder Text in Anführungszeichen mit \" \\ \n. Die Komponenten der Engine liest das Schema
;; (component_values.fnl): Werte, die es ablehnt, unbekannte Felder und Komponenten stehen in document.problems
;; (mit Datei und Zeile) und nicht in values; der Text bleibt, wie er ist. Falsch gebaute Zeilen, doppelte Kennungen,
;; Kreise über parent und überschrittene Grenzen machen das Lesen scheitern: nil und die Ursache. Nichts bricht ab.
;;
;; Das Dokument hält jede Zeile (auch Kommentare und Leerzeilen) in Dateifolge; write-scene gibt sie unverändert
;; wieder aus. Die Änderungen unten fassen nur die Zeilen an, die sie betreffen, und lehnen ab, was das Dokument
;; ungültig machte (Wert außerhalb des Schemas, doppelte Kennung, Kreis, Verweis ins Leere): nil und der Grund.
;; Aufgestellt wird anderswo (scene_nodes.fnl, scenes.fnl); prefab, override und remove in einem Block liest und
;; schreibt der Leser, aufgestellt werden die Vorlagen in scene_nodes.fnl. Komponenten eines Blocks mit prefab
;; ergänzen die Wurzel der Vorlage: Pflichtfelder fehlen dort nicht.
;; Spielkomponenten, die ein Skript mit dem Makro component angelegt hat (component_types.fnl), prüft der Leser ebenso
;; nach ihrem Schema (Feldnamen mit Unterstrich meinen das Feld mit Bindestrich); ohne Schema bleiben ihre Felder Text.
;; Setzt nur component_values, component_types und keys voraus und läuft unter LuaJIT allein.
(local cv (require :component_values))
(local ct (require :component_types))
(local {: sorted-keys} (require :keys))
;; Änderungen am Dokument gehen über das Journal: ohne Aufzeichnung wie tset, table.insert, table.remove.
(local {:put jput :insert jinsert :remove jremove} (require :journal))
;; Gemeinsame Zeilenhilfen mit Oberflächen als Text (.ui): Zahlen, Wörter, Anführungszeichen, Einrückung.
(local {: finite? : format-number : name-bytes? : skip-space : read-word : word-start : lex : bare-word : plain-text
        : control? : quoted : encode : join-line : new-table : read-bounded}
       (require :text_lines))
;; Tabellen mit vorbestimmter Größe (LuaJIT: table.new), sonst leere: Wer ohnehin vier Einträge bekommt, wächst so
;; nicht in drei Schritten.
(local new-table (let [(ok made) (pcall require :table.new)] (if ok made (fn [] {}))))

;; Fassung des Formats, die dieser Leser kennt.
(local scene-version 1)
;; Grenzen: Bytes je Datei, Bytes je Zeile, Entitäten je Datei, Komponenten je Entity, Felder je Zeile, Glieder eines
;; Kennungspfads (Tiefe der Vorlagen), Glieder einer Kette über parent, gesammelte Meldungen (gezählt werden alle).
(local limits {:bytes (* 64 1024 1024) :line 4096 :entities 131072 :components 64 :fields 64 :depth 8 :parents 64
               :problems 100})
;; Wörter, die in einem Block keine Komponente sind.
(local block-words {:prefab true :override true :remove true})

;; Kennungen: zwölf kleine Hexziffern, wie new-id und die Werkzeuge sie erzeugen, oder ein lesbares Wort für
;; Entitäten, die ein Skript nennt: vorn ein Kleinbuchstabe, dann Kleinbuchstaben, Ziffern, _ und -, höchstens
;; id-bytes Bytes. Ein Wort, das beides ist (cafecafecafe), ist einfach eine Kennung; beide Formen sind gleichrangig.
;; Nie mit @ (das ist ein Knoten der glb) und nie mit / (das trennt Kennungspfade).
(local id-bytes 64)

(fn id-tail? [b] (or (and (>= b 97) (<= b 122)) (and (>= b 48) (<= b 57)) (= b 95) (= b 45)))

(fn hex-byte? [b] (or (and (>= b 48) (<= b 57)) (and (>= b 97) (<= b 102))))

(fn hex-id? [text]
  (and (= (type text) :string) (= (length text) 12) (hex-byte? (string.byte text 1)) (name-bytes? text 0 255 hex-byte?)))

(fn id? [text]
  "Ob text eine Kennung ist: zwölf Hexziffern oder ein lesbares Wort (siehe oben)."
  (or (hex-id? text)
      (and (= (type text) :string) (<= (length text) id-bytes) (name-bytes? text 97 122 id-tail?))))

(local id-rule (.. "zwölf Hexziffern oder ein Wort aus a-z, 0-9, _ und -, vorn ein Buchstabe, höchstens " id-bytes
                   " Bytes"))

(fn id-problem [text]
  "nil, wenn text eine Kennung ist; sonst der Grund (für Schichten, die Kennungen vergeben: scenes.name-entity)."
  (when (not (id? text)) (.. (tostring text) " ist keine Kennung (" id-rule ")")))

(fn id-path? [text depth]
  "Ob text ein Pfad aus Kennungen ist (7c2e91a04b3f oder 7c2e91a04b3f/51d0aa3e9c27), höchstens depth Glieder."
  (var parts 0)
  (var good (and (= (type text) :string) (not= text "")))
  (when good
    (each [part (string.gmatch (.. text "/") "([^/]*)/") &until (not good)]
      (set parts (+ parts 1))
      (set good (and (id? part) (<= parts depth)))))
  good)

(fn engine-tail? [b] (or (and (>= b 97) (<= b 122)) (and (>= b 48) (<= b 57)) (= b 45)))
(fn game-tail? [b] (or (and (>= b 97) (<= b 122)) (and (>= b 65) (<= b 90)) (and (>= b 48) (<= b 57)) (= b 95)))
(fn key-tail? [b] (or (game-tail? b) (= b 45)))

(fn key-bytes? [name]
  (let [first (string.byte name 1)]
    (and first (or (game-tail? first) (= first 95)) (not (and (>= first 48) (<= first 57)))
         (name-bytes? name 0 255 key-tail?))))

;; Art eines Namens als Summe: 1 Komponente der Engine, 2 Komponente des Spiels, 4 Feld. In einer Datei kommen
;; dieselben Namen zehntausendfach vor; gemerkt wird je Name einmal (höchstens name-cache-size, dann von vorn).
(local name-cache-size 4096)
(var name-kinds {})
(var name-count 0)

(fn name-kind [name]
  (or (. name-kinds name)
      (let [kind (+ (if (name-bytes? name 97 122 engine-tail?) 1 0) (if (name-bytes? name 65 90 game-tail?) 2 0)
                    (if (key-bytes? name) 4 0))]
        (when (>= name-count name-cache-size)
          (set name-kinds {})
          (set name-count 0))
        (set name-count (+ name-count 1))
        (tset name-kinds name kind)
        kind)))

(fn engine-name? [name] (= (% (name-kind name) 2) 1))
(fn game-name? [name] (>= (% (name-kind name) 4) 2))
(fn key-name? [name]
  "Name eines Felds: Buchstabe oder _, dann Buchstaben, Ziffern, _ und -."
  (>= (name-kind name) 4))

;;; Wörter einer Zeile

;; Die Leser gehen Byte für Byte vor: string.byte übersetzt LuaJIT zu einem Laden aus dem Speicher, string.find mit
;; einem Muster nicht (gemessen: zehnmal langsamer als die Schleife). Nur Suchen ohne Muster (plain) gehen über
;; string.find. Zeilen mit Komponente zerlegt scan-fields direkt in Felder, ohne Wörter als Tabellen.
(local byte string.byte)
(local sub string.sub)
(local find string.find)

(fn scan-fields [text pos name]
  "Zerlegt den Rest einer Zeile mit der Komponente name ab pos (hinter ihrem Namen) direkt in Felder {:key :text :sep
  :raw}. Liefert die Felder, Feld -> Text, den Rest der Zeile (Leerraum, Kommentar), die Zahl der Wörter, den Grund
  eines falsch gebauten Worts (wie lex) und den des ersten Worts, das nicht feld=wert ist oder ein Feld zum zweiten
  Mal nennt (wie read-fields; der Aufrufer meldet in derselben Folge)."
  (let [fields []
        texts {}]
    (var pos pos)
    (var tail nil)
    (var problem nil)
    (var wrong nil)
    (var count 0)
    (while (and (not tail) (not problem))
      (let [gap pos
            (start word?) (word-start text pos)]
        (if (not word?) (set tail (sub text gap))
            (let [(raw prefix quoted after) (read-word text start)]
              (if (not raw) (set problem prefix)
                  (let [equals (find prefix "=" 1 true)
                        key (and equals (sub prefix 1 (- equals 1)))]
                    (set count (+ count 1))
                    (set pos after)
                    (if wrong nil
                        (not (and key (key-name? key))) (set wrong (.. raw " ist nicht feld=wert"))
                        (. texts key) (set wrong (.. "Feld " key " steht zweimal in " name))
                        (let [value (or quoted (sub prefix (+ equals 1)))]
                          (tset texts key value)
                          ;; Meist trennt ein Leerzeichen: dann ohne neues Stück Text.
                          (table.insert fields {: key :text value : raw
                                                :sep (if (and (= start (+ gap 1)) (= (byte text gap) 32)) " "
                                                         (sub text gap (- start 1)))})))))))))
    (values fields texts tail count problem wrong)))

(fn field-token [token]
  "feld=wert: Feld und Text des Werts, sonst nil."
  (let [prefix token.prefix
        equals (string.find prefix "=" 1 true)
        key (and equals (string.sub prefix 1 (- equals 1)))]
    (if (not (and key (key-name? key))) nil
        token.quoted (values key token.quoted)
        (values key (string.sub prefix (+ equals 1))))))

(fn node-reference [token]
  "@Knoten oder @\"Knoten mit Leerzeichen\": der Name oder nil."
  (if (and token.quoted (= token.prefix "@")) (when (not= token.quoted "") token.quoted)
      (and (not token.quoted) (= (token.prefix:sub 1 1) "@") (> (length token.prefix) 1)) (token.prefix:sub 2)
      nil))

(fn node-word [name]
  (.. "@" (encode name)))

(fn component-text [line component]
  "Text einer Zeile mit Komponente aus ihren Teilen (unverändertes ergibt die gelesene Zeile). Eine Zeile override
  trägt vor den Feldern ihren Anfang (lead) statt des Namens der Komponente."
  (let [component (or component line.component)
        parts [line.indent (or line.lead component.name)]]
    (each [_ field (ipairs component.fields)]
      (table.insert parts field.sep)
      (table.insert parts field.raw))
    (table.insert parts line.tail)
    (table.concat parts)))

;;; Lesen

(fn scene-error [reading reason]
  (error {:scene-error (.. reading.name ":" reading.number ": " reason)}))

(fn note-problem [reading line-number reason]
  (let [document reading.document]
    (set document.problem-count (+ document.problem-count 1))
    (when (<= document.problem-count reading.limits.problems)
      (table.insert document.problems (.. reading.name ":" line-number ": " reason)))))

(fn missing-required? [problem]
  (not= nil (problem:find "^[^.]+%.%S+ fehlt %(Pflicht%)$")))

(local schema-info {})

(fn info-of [name]
  "Was der Leser je Komponente der Engine wiederholt braucht: Pflichtfelder, Felder der Art entity, ob die Felder frei
  sind (extras); einmal je Name gesammelt."
  (or (. schema-info name)
      (let [schema (cv.component name)
            info {:required [] :entity-fields [] :free (= schema.free true)}]
        (each [_ field (ipairs schema.fields)]
          (when field.required (table.insert info.required field.name))
          (when (cv.reference-field? field) (table.insert info.entity-fields field.name)))
        (tset schema-info name info)
        info)))

(fn fast-values [component layered]
  "Die Werte einer Komponente der Engine, wenn das Schema jedes Feld kennt und annimmt und kein Pflichtfeld fehlt;
  sonst nil (dann liest cv.from-texts sie mit den Meldungen in ihrer festen Folge). Dieselben Werte wie dort, nur ohne
  die Listen und Sortierungen, die erst für Meldungen nötig sind."
  (let [name component.name
        info (info-of name)
        read {}]
    (var good (not info.free))
    (each [_ field (ipairs component.fields) &until (not good)]
      (let [schema (cv.field-of name field.key)
            value (and schema (cv.from-text schema field.text))]
        (if (= value nil) (set good false) (tset read field.key value))))
    (when (and good (not layered))
      (each [_ required (ipairs info.required) &until (not good)]
        (when (= (. component.texts required) nil) (set good false))))
    (when good read)))

(fn check-engine-values [reading component layered]
  "Liest die Felder einer Komponente der Engine nach dem Schema in component.values und meldet jede Abweichung mit
  der Zeile. layered: Die Komponente ergänzt eine darunter (an @Knoten aus der glb, override aus der Vorlage),
  fehlende Pflichtfelder kommen von dort. Spielkomponenten ebenso, wenn ein Skript ihr Schema angelegt hat."
  (if component.game
      (when (ct.schema-of component.name)
        (let [(clean problems) (ct.from-texts component.name component.texts)]
          (set component.values clean)
          (each [_ problem (ipairs problems)]
            (when (not (and layered (missing-required? problem))) (note-problem reading reading.number problem)))))
      (cv.component component.name)
      (let [fast (fast-values component layered)]
        (if fast (set component.values fast)
            (let [(clean problems) (cv.from-texts component.name component.texts)]
              (set component.values clean)
              (each [_ problem (ipairs problems)]
                (when (not (and layered (missing-required? problem))) (note-problem reading reading.number problem))))))
      (note-problem reading reading.number (.. "Komponente " component.name " gibt es nicht"))))

(fn read-fields [reading tokens first name layered]
  "Eine Komponente aus den Wörtern ab first: {:name :game :fields [{:key :text :sep :raw}] :texts :values}."
  (when (> (- (length tokens) first -1) reading.limits.fields)
    (scene-error reading (.. "mehr als " reading.limits.fields " Felder in einer Zeile")))
  (let [component {: name :game (game-name? name) :fields [] :texts {} :values {}}]
    (for [index first (length tokens)]
      (let [token (. tokens index)
            (key text) (field-token token)]
        (when (not key) (scene-error reading (.. token.raw " ist nicht feld=wert")))
        (when (. component.texts key) (scene-error reading (.. "Feld " key " steht zweimal in " name)))
        (tset component.texts key text)
        ;; Das Wort wird zum Feld (eine Tabelle weniger je Feld): :key :text :sep :raw.
        (set token.key key)
        (set token.text text)
        (table.insert component.fields token)))
    (check-engine-values reading component layered)
    component))

(fn component-name [reading token]
  (let [name (bare-word token)]
    (when (not (and name (or (engine-name? name) (game-name? name))))
      (scene-error reading (.. token.raw " ist kein Name einer Komponente (klein für die Engine, groß für das Spiel)")))
    name))

(fn read-version [reading tokens]
  (when reading.version-line (scene-error reading (.. "zweite Zeile scene (die erste steht in Zeile "
                                                      reading.version-line ")")))
  (let [text (and (= (length tokens) 2) (bare-word (. tokens 2)))
        number (and text (text:find "^%d+$") (tonumber text))]
    (when (not number) (scene-error reading "erwartet scene <Fassung>, etwa scene 1"))
    (when (or (< number 1) (> number scene-version))
      (scene-error reading (.. "Fassung " text " kennt dieser Leser nicht (bis " scene-version ")")))
    (set reading.version-line reading.number)
    (set reading.document.version number)))

(fn read-import [reading tokens line]
  (let [path (and (= (length tokens) 2) (plain-text (. tokens 2)))
        document reading.document]
    (when (not (and path (not= path ""))) (scene-error reading "erwartet import <Pfad>"))
    (each [_ other (ipairs document.imports)]
      (when (= other.path path)
        (scene-error reading (.. "import " path " steht schon in Zeile " other.line.number))))
    (set line.kind :import)
    (table.insert document.imports {: path : line})))

(fn read-header [reading tokens line]
  (let [document reading.document
        count (length tokens)
        target (. tokens 2)
        node (and target (node-reference target))
        id (and target (not node) (bare-word target))
        title (when (= count 3) (plain-text (. tokens 3)))]
    (when (or (< count 2) (> count 3) (and (= count 3) (not title)))
      (scene-error reading "erwartet entity <Kennung> [\"Name\"] oder entity @Knoten"))
    (when (not (or node (id? id)))
      (scene-error reading (.. target.raw " ist weder eine Kennung (" id-rule ") noch @Knoten")))
    (when (and node title) (scene-error reading "ein Knoten der glb hat seinen Namen schon (kein Name hinter @Knoten)"))
    (when (and title (control? title)) (scene-error reading "Steuerzeichen im Namen"))
    (when (>= (length document.entities) reading.limits.entities)
      (scene-error reading (.. "mehr als " reading.limits.entities " Entitäten")))
    (let [key (if node (.. "@" node) id)
          other (. document.by-key key)]
      (when other (scene-error reading (.. "entity " target.raw " steht schon in Zeile " other.line.number)))
      (let [entity {:id (when (not node) id) : node : key :name title : line :components [] :by-component (new-table 0 4)
                    :overrides [] :removes []}]
        (set line.kind :entity)
        (set line.entity entity)
        (set line.owner entity)
        (set line.tokens tokens)
        (table.insert document.entities entity)
        (tset document.by-key key entity)
        entity))))

(fn read-top-remove [reading tokens line]
  (let [document reading.document
        count (length tokens)
        node (and (>= count 2) (node-reference (. tokens 2)))
        name (when (= count 3) (component-name reading (. tokens 3)))]
    (when (or (< count 2) (> count 3) (not node))
      (scene-error reading "erwartet remove @Knoten [Komponente] (Entitäten mit Kennung entfernt man aus der Datei)"))
    (each [_ other (ipairs document.removes)]
      (when (and (= other.node node) (= other.component name))
        (scene-error reading (.. "dieselbe Zeile remove steht schon in Zeile " other.line.number))))
    (set line.kind :remove)
    (table.insert document.removes {: node :component name : line})))

(fn read-block-line [reading tokens line]
  (let [entity reading.block
        word (bare-word (. tokens 1))
        count (length tokens)]
    (set line.owner entity)
    ;; Die Einrückung neuer Zeilen dieses Blocks: die seiner ersten Zeile (block-indent).
    (when (not entity.indent) (set entity.indent line.indent))
    (if (= word "prefab")
        (let [path (and (= count 2) (plain-text (. tokens 2)))]
          (when (not (and path (not= path ""))) (scene-error reading "erwartet prefab <Pfad>"))
          (when entity.node (scene-error reading "prefab nur in Entitäten mit Kennung, nicht an @Knoten"))
          (when entity.prefab (scene-error reading (.. "zweites prefab im Block (das erste steht in Zeile "
                                                        entity.prefab.line.number ")")))
          (set line.kind :prefab)
          (set entity.prefab {: path : line}))
        (= word "override")
        (let [target (and (>= count 3) (bare-word (. tokens 2)))]
          (when (not (and target (id-path? target reading.limits.depth)))
            (scene-error reading (.. "erwartet override <Kennungspfad> <Komponente> feld=…; Pfad aus höchstens "
                                     reading.limits.depth " Kennungen mit /")))
          (let [component (read-fields reading tokens 4 (component-name reading (. tokens 3)) true)]
            (each [_ other (ipairs entity.overrides)]
              (when (and (= other.target target) (= other.component.name component.name))
                (scene-error reading (.. "override " target " " component.name " steht schon in Zeile "
                                         other.line.number))))
            (set line.kind :override)
            ;; Was vor den Feldern steht (override <Pfad> <Komponente>), für das Umschreiben der Zeile.
            (set line.lead (.. (. tokens 1 :raw) (. tokens 2 :sep) (. tokens 2 :raw) (. tokens 3 :sep) (. tokens 3 :raw)))
            (table.insert entity.overrides {: target : component : line})))
        (= word "remove")
        (let [target (and (>= count 2) (<= count 3) (bare-word (. tokens 2)))
              name (when (= count 3) (component-name reading (. tokens 3)))]
          (when (not (and target (id-path? target reading.limits.depth)))
            (scene-error reading (.. "erwartet remove <Kennungspfad> [Komponente]; Pfad aus höchstens "
                                     reading.limits.depth " Kennungen mit /")))
          (each [_ other (ipairs entity.removes)]
            (when (and (= other.target target) (= other.component name))
              (scene-error reading (.. "dieselbe Zeile remove steht schon in Zeile " other.line.number))))
          (set line.kind :inner-remove)
          (table.insert entity.removes {: target :component name : line}))
        (let [name (component-name reading (. tokens 1))]
          (when (and (. entity.by-component name) (not (game-name? name)))
            (scene-error reading (.. "Komponente " name " steht schon in Zeile "
                                     (. entity.by-component name :line :number) " (je Entity höchstens einmal)")))
          (when (>= (length entity.components) reading.limits.components)
            (scene-error reading (.. "mehr als " reading.limits.components " Komponenten in einer Entity")))
          (let [component (read-fields reading tokens 2 name entity.node)]
            (set component.line line)
            (set line.kind :component)
            (set line.component component)
            (when (not (. entity.by-component name)) (tset entity.by-component name component))
            (table.insert entity.components component))))))

(fn adopt-pending [reading]
  "Kommentare und Leerzeilen zwischen Zeilen eines Blocks gehören zum Block."
  (when (> (length reading.pending) 0)
    (each [_ waiting (ipairs reading.pending)] (set waiting.owner reading.block))
    (set reading.pending [])))

(fn read-component [reading text first ending]
  "Eine eingerückte Zeile mit Komponente im Block, ohne Umweg über lex und Wörter als Tabellen: die häufigste Zeile.
  Liefert nil (ohne etwas zu ändern), wenn die Zeile mit etwas anderem beginnt als dem Namen einer Komponente; dann
  liest sie read-block-line wie jede andere."
  (let [(name _ quoted after) (read-word text first)]
    (when (and name (not quoted) (not (. block-words name)) (or (engine-name? name) (game-name? name)))
      (let [document reading.document
            entity reading.block
            (fields texts tail count problem wrong) (scan-fields text after name)]
        (when problem (scene-error reading problem))
        (let [indent (sub text 1 (- first 1))
              line {: text : ending :number reading.number : indent : tail :kind :component :owner entity}]
          (table.insert document.lines line)
          (when (not document.indent) (set document.indent indent))
          (adopt-pending reading)
          (when (not entity.indent) (set entity.indent indent))
          ;; Die Folge der Fehler wie in read-block-line und read-fields.
          (let [other (. entity.by-component name)]
            (when (and other (not (game-name? name)))
              (scene-error reading (.. "Komponente " name " steht schon in Zeile " other.line.number
                                       " (je Entity höchstens einmal)"))))
          (when (>= (length entity.components) reading.limits.components)
            (scene-error reading (.. "mehr als " reading.limits.components " Komponenten in einer Entity")))
          (when (> count reading.limits.fields)
            (scene-error reading (.. "mehr als " reading.limits.fields " Felder in einer Zeile")))
          (when wrong (scene-error reading wrong))
          (let [component {: name :game (game-name? name) : fields : texts :values {} : line}]
            (check-engine-values reading component entity.node)
            (set line.component component)
            (when (not (. entity.by-component name)) (tset entity.by-component name component))
            (table.insert entity.components component)
            true))))))

(fn read-line [reading text ending]
  (let [document reading.document]
    (when (> (length text) reading.limits.line)
      (scene-error reading (.. "Zeile länger als " reading.limits.line " Bytes")))
    (when (control? text) (scene-error reading "Steuerzeichen in der Zeile"))
    (let [first (skip-space text 1)
          lead (byte text first)]
      (if (or (= lead nil) (= lead 35))
          ;; Leerzeile oder Kommentar: Was in einem Block steht, gehört ihm, sobald eine Zeile des Blocks folgt.
          (let [tail (sub text first)
                line {: text : ending :number reading.number :indent (sub text 1 (- first 1)) : tail
                      :kind (if (= tail "") :blank :comment)}]
            (table.insert document.lines line)
            (when reading.block (table.insert reading.pending line)))
          (and (> first 1) reading.block (read-component reading text first ending))
          nil
          (let [(indent tokens tail) (lex text)
                line {: text : ending :number reading.number : indent : tail}]
            (when (not indent) (scene-error reading tokens))
            (table.insert document.lines line)
            (if (not= indent "")
                (do
                  (when (not reading.block) (scene-error reading "eingerückte Zeile ohne entity davor"))
                  (when (not document.indent) (set document.indent indent))
                  (adopt-pending reading)
                  (read-block-line reading tokens line))
                (let [word (bare-word (. tokens 1))]
                  (set reading.block nil)
                  (when (> (length reading.pending) 0) (set reading.pending []))
                  (if (= word "scene") (do (read-version reading tokens) (set line.kind :version))
                      (not reading.version-line)
                      (scene-error reading "die erste Zeile außer Kommentaren muss scene <Fassung> sein")
                      (= word "import") (read-import reading tokens line)
                      (= word "entity") (set reading.block (read-header reading tokens line))
                      (= word "remove") (read-top-remove reading tokens line)
                      (scene-error reading (.. "unbekanntes Wort " (. tokens 1 :raw)
                                               " (erwartet import, entity oder remove; Komponenten eingerückt)"))))))))))

(fn reference-target [text depth]
  "Wohin ein Wert der Feldart entity zeigt: den Schlüssel in by-key (Kennung oder @Knoten), :path für ein Kind
  einer Vorlage (Kennungspfad mit /, höchstens depth Glieder), nil für einen ungültigen Wert."
  (if (and (= (text:sub 1 1) "@") (> (length text) 1)) text
      (id? text) text
      (id-path? text depth) :path
      nil))

(local no-fields [])

(fn entity-fields [component]
  "Felder der Feldart entity einer Komponente (Liste aus dem Schema, leer für Spielkomponenten ohne Schema; dieselbe
  Liste bei jedem Aufruf, nicht ändern)."
  (if component.game (ct.entity-fields component.name)
      (not (cv.component component.name)) no-fields
      (. (info-of component.name) :entity-fields)))

(fn parent-key [document entity]
  "Schlüssel der Eltern-Entity in dieser Datei (über parent), oder nil."
  (let [parent (. entity.by-component :parent)
        text (and parent (. parent.values :entity))]
    (when (and text (not= (reference-target text document.limits.depth) :path) (. document.by-key text)) text)))

(fn parent-chain [document entity most]
  "Geht die Kette über parent ab entity hinauf: nil, wenn sie nach höchstens most Gliedern endet, sonst :circle oder
  :deep und die Kette als Text."
  (let [path [entity.key]
        on-path {entity.key true}]
    (var key (parent-key document entity))
    (var kind nil)
    (while (and key (not kind))
      (table.insert path key)
      (if (. on-path key) (set kind :circle)
          (> (length path) (+ most 1)) (set kind :deep)
          (do
            (tset on-path key true)
            (set key (parent-key document (. document.by-key key))))))
    (values kind (table.concat path " -> "))))

(fn reference-problem [document text where]
  "Warum ein Verweis (Feldart entity oder Eintrag einer Liste mit items entity) in dieser Datei nicht gilt, oder nil.
  where steht vor der Meldung (Komponente.Feld)."
  (let [target (reference-target text document.limits.depth)]
    (if (not target)
        (.. where ": " text " ist weder eine Kennung, ein Kennungspfad noch @Knoten")
        (and (not= target :path) (= (text:sub 1 1) "@") (= (length document.imports) 0))
        (.. where ": " text " nennt einen Knoten, aber es fehlt import")
        (and (not= target :path) (not= (text:sub 1 1) "@") (not (. document.by-key text)))
        (.. where ": Kennung " text " steht nicht in der Datei")
        nil)))

(fn unique-name? [document text]
  "Ob genau eine Entity der Datei diesen Namen trägt (ein Eintrag einer Liste von Verweisen darf sie beim Namen nennen,
  wie waypoints des Npc; das Spiel löst ihn über by-name auf)."
  (= 1 (accumulate [n 0 _ entity (ipairs document.entities)] (if (= entity.name text) (+ n 1) n))))

(fn item-problem [document text where]
  "reference-problem für einen Eintrag einer Liste: ein eindeutiger Name gilt."
  (let [problem (reference-problem document text where)]
    (when (and problem (not (unique-name? document text))) problem)))

(fn game-component? [name]
  "Ob eine Komponentenart eine Spielkomponente ist (großgeschrieben, Typname)."
  (and (= (type name) :string) (not= nil (name:find "^%u"))))

(fn check-references [reading]
  "Werte der Feldart entity: Kennungen müssen in der Datei stehen (sonst Meldung, Wert nicht übernommen); in einer
  Liste mit items entity fällt nur der unbekannte Eintrag weg (je Eintrag eine Meldung). Ketten über parent dürfen
  keinen Kreis bilden und nicht länger als die Grenze sein (sonst scheitert das Lesen)."
  (let [document reading.document]
    (each [_ entity (ipairs document.entities)]
      (each [_ component (ipairs entity.components)]
        (each [_ name (ipairs (entity-fields component))]
          (let [value (. component.values name)
                where (.. component.name "." name)]
            (if (= (type value) :string)
                ;; Ein einzelner Verweis einer Spielkomponente (Npc.goal) darf wie ein Eintrag einer Liste einen
                ;; eindeutigen Namen nennen (das Spiel löst über by-name auf); die der Engine (parent, navigation.keep,
                ;; scatter.ground) nur eine Kennung (scene_nodes.reference-node löst nur Kennungen auf).
                (let [problem (if (game-component? component.name) (item-problem document value where)
                                  (reference-problem document value where))]
                  (when problem
                    (tset component.values name nil)
                    (note-problem reading component.line.number problem)))
                (= (type value) :table)
                (let [kept []]
                  (each [_ item (ipairs value)]
                    (let [problem (item-problem document item where)]
                      (if problem (note-problem reading component.line.number problem)
                          (table.insert kept item))))
                  (when (not= (length kept) (length value))
                    (tset component.values name (if (> (length kept) 0) kept nil)))))))))
    ;; Ein Fund je Entity genügt; jede Kette ist höchstens so lang wie die Grenze, also linear in der Zahl. Wer kein
    ;; parent hat, beginnt keine Kette.
    (each [_ entity (ipairs document.entities)]
      (let [(kind chain) (when (. entity.by-component :parent)
                           (parent-chain document entity reading.limits.parents))]
        (when kind
          (set reading.number (. entity.by-component :parent :line :number))
          (if (= kind :circle) (scene-error reading (.. "Kreis über parent: " chain))
              (scene-error reading (.. "Kette über parent länger als " reading.limits.parents " Glieder"))))))))

(fn forgive-required [reading entity]
  "Ein Exemplar einer Vorlage ergänzt deren Wurzel: Pflichtfelder seiner Komponenten kommen von dort, wie an @Knoten
  aus der glb. Weil prefab auch hinter den Komponenten stehen darf, fallen solche Meldungen erst am Ende weg."
  (let [document reading.document
        prefixes (icollect [_ component (ipairs entity.components)]
                   (.. reading.name ":" component.line.number ": "))
        kept []]
    (var dropped 0)
    (each [_ problem (ipairs document.problems)]
      (var forgiven false)
      (each [_ prefix (ipairs prefixes) &until forgiven]
        (when (and (= (problem:sub 1 (length prefix)) prefix) (missing-required? (problem:sub (+ (length prefix) 1))))
          (set forgiven true)))
      (if forgiven (set dropped (+ dropped 1)) (table.insert kept problem)))
    (set document.problems kept)
    (set document.problem-count (- document.problem-count dropped))))

(fn finish [reading]
  (let [document reading.document
        imported (> (length document.imports) 0)]
    (when (not reading.version-line)
      (error {:scene-error (.. reading.name ": keine Zeile scene <Fassung>")}))
    (each [_ entity (ipairs document.entities)]
      (set reading.number entity.line.number)
      (when (and entity.node (not imported))
        (scene-error reading (.. "entity @" entity.node " ohne import einer glb")))
      (let [first (or (. entity.overrides 1) (. entity.removes 1))]
        (when (and first (not entity.prefab))
          (set reading.number first.line.number)
          (scene-error reading "override und remove im Block nur mit prefab")))
      (when (and entity.prefab (> (length entity.components) 0) (> document.problem-count 0))
        (forgive-required reading entity)))
    (each [_ remove (ipairs document.removes)]
      (set reading.number remove.line.number)
      (when (not imported) (scene-error reading (.. "remove @" remove.node " ohne import einer glb")))
      (let [block (. document.by-key (.. "@" remove.node))]
        (when (and block (not remove.component))
          (scene-error reading (.. "remove @" remove.node " und entity @" remove.node " (Zeile " block.line.number
                                   ") widersprechen sich")))
        (when (and block remove.component (. block.by-component remove.component))
          (scene-error reading (.. "remove @" remove.node " " remove.component " und die Komponente in Zeile "
                                   (. block.by-component remove.component :line :number) " widersprechen sich")))))
    (each [_ remove (ipairs document.removes)]
      (when (and remove.component (not (game-name? remove.component)) (not (cv.component remove.component)))
        (note-problem reading remove.line.number (.. "Komponente " remove.component " gibt es nicht"))))
    (check-references reading)
    (set document.ending (or (and (. document.lines 1) (not= (. document.lines 1 :ending) "")
                                  (. document.lines 1 :ending))
                             "\n"))
    (set document.indent (or document.indent "  "))
    document))

(fn merged-limits [given]
  (let [result {}]
    (each [key value (pairs limits)] (tset result key value))
    (each [key value (pairs (or given {}))] (tset result key value))
    result))

(fn parse [text name options]
  (let [chosen (merged-limits options.limits)
        document {: name :version nil :bom "" :lines [] :imports [] :entities [] :by-key {} :removes []
                  :problems [] :problem-count 0 :limits chosen}
        reading {: document : name :limits chosen :number 0 :pending []}
        size (length text)]
    (when (> size chosen.bytes)
      (error {:scene-error (.. name ": größer als " chosen.bytes " Bytes")}))
    (when (and options.depth (> options.depth chosen.depth))
      (error {:scene-error (.. name ": Vorlagen tiefer als " chosen.depth " geschachtelt")}))
    (var pos 1)
    (when (= (text:sub 1 3) "\239\187\191")
      (set document.bom "\239\187\191")
      (set pos 4))
    (while (<= pos size)
      (let [newline (text:find "\n" pos true)
            stop (if newline (- newline 1) size)
            crlf (and newline (> stop (- pos 1)) (= (text:byte stop) 13))
            content-end (if crlf (- stop 1) stop)
            ending (if crlf "\r\n" newline "\n" "")]
        (set reading.number (+ reading.number 1))
        (read-line reading (text:sub pos content-end) ending)
        (set pos (+ stop 2))))
    (finish reading)))

(fn read-scene [text name options]
  "Liest den Text einer Szenendatei. name steht in Meldungen (Pfad der Datei). options (alles freiwillig):
  :limits (Tabelle, ersetzt einzelne Grenzen aus limits), :depth (wie tief die Datei als Vorlage geschachtelt ist;
  über der Grenze ein Fehler), :strict (eine Meldung des Schemas macht das Lesen scheitern). Liefert das Dokument
  oder nil und die Ursache „name:zeile: Grund“."
  (let [label (or name "scene")
        settings (or options {})]
    (if (not= (type text) :string) (values nil (.. label ": kein Text"))
        ;; Was der Leser anlegt, bleibt fast alles (das Dokument); die Speicherbereinigung ginge während des Lesens
        ;; nur immer wieder über den wachsenden Haufen (ein Viertel der Zeit bei 81.000 Entitäten, Abfall unter 3 %).
        ;; Sie ruht deshalb bis zum Ende, auch wenn das Lesen scheitert.
        (let [running (collectgarbage :isrunning)
              _ (collectgarbage :stop)
              (ok result) (pcall parse text label settings)]
          (when running (collectgarbage :restart))
          (if (and ok settings.strict (> result.problem-count 0))
              (values nil (.. (. result.problems 1)
                              (if (> result.problem-count 1) (.. " (und " (- result.problem-count 1) " weitere)") "")))
              ok result
              (and (= (type result) :table) result.scene-error) (values nil result.scene-error)
              (error result 0))))))

(fn read-scene-file [path options]
  "Wie read-scene für eine Datei; liest höchstens ein Byte über der Größenbegrenzung."
  (let [most (. (merged-limits (and options options.limits)) :bytes)
        (text cause) (read-bounded path most)]
    (if text (read-scene text path options) (values nil cause))))

(fn write-scene [document]
  "Der Text des Dokuments: jede Zeile in ihrer Folge, unverändert, wo nichts geändert wurde."
  (let [parts [document.bom]]
    (each [_ line (ipairs document.lines)]
      (table.insert parts line.text)
      (table.insert parts line.ending))
    (table.concat parts)))

;;; Ändern

(fn entity-of [document key]
  "Die Entity zur Kennung oder zu \"@Knoten\" (ein Block entity @Knoten), sonst nil."
  (. document.by-key key))

(fn index-of [document line]
  (var found nil)
  (each [index other (ipairs document.lines) &until found]
    (when (= other line) (set found index)))
  found)

(fn block-end [document entity]
  "Stelle der letzten Zeile, die zum Block der Entity gehört."
  (var last (index-of document entity.line))
  (while (let [following (. document.lines (+ last 1))] (and following (= following.owner entity)))
    (set last (+ last 1)))
  last)

(fn insert-lines [document at records]
  "Fügt records ab der Stelle at ein. Endete die Datei dort ohne Zeilenwechsel, bleibt es so: Die bisher letzte
  Zeile bekommt einen, die neue letzte keinen."
  (let [lines document.lines
        last (. lines (length lines))]
    (when (and (> at (length lines)) last (= last.ending ""))
      (jput last :ending document.ending)
      (jput (. records (length records)) :ending ""))
    (each [offset record (ipairs records)]
      (jinsert lines (+ at offset -1) record))))

(fn cut-lines [document first last]
  "Nimmt die Zeilen first bis last heraus. Stehen danach zwei Leerzeilen beieinander oder eine am Ende, fällt eine
  weg; endete die Datei mit den herausgenommenen Zeilen, übernimmt die neue letzte deren Zeilenende."
  (let [lines document.lines
        final-ending (. lines last :ending)]
    (for [_ first last] (jremove lines first))
    (let [before (. lines (- first 1))
          after (. lines first)]
      (when (and before (= before.kind :blank) (or (not after) (= after.kind :blank)))
        (jremove lines (- first 1))))
    (when (and (> (length lines) 0) (> first (length lines)))
      (jput (. lines (length lines)) :ending final-ending))))

(fn leading-comments [document index owner]
  "Erste Stelle der Kommentare direkt über der Zeile index (ohne Leerzeile dazwischen, mit demselben Besitzer)."
  (var first index)
  (while (let [above (. document.lines (- first 1))]
           (and above (= above.kind :comment) (= above.owner owner)
                (or owner (= above.indent ""))))
    (set first (- first 1)))
  first)

(fn blank-line [document]
  {:kind :blank :text "" :ending document.ending :indent "" :tail ""})

(fn block-indent [document entity]
  "Einrückung einer neuen Zeile im Block: die der ersten gelesenen Zeile des Blocks, sonst die der Datei (nicht
  jedes Mal über alle Zeilen der Datei gesucht; 20.000 neue Blöcke brauchten so 27 s)."
  (or entity.indent document.indent))

(fn text-list? [value]
  "Ob value eine Liste von Texten ist (Feld der Art list mit items)."
  (and (= (type value) :table) (> (length value) 0)
       (not (and (= (length value) 3) (finite? (. value 1)) (finite? (. value 2)) (finite? (. value 3))))
       (accumulate [texts true _ item (ipairs value) &until (not texts)] (= (type item) :string))))

(fn value-text [value]
  "Ein Wert als Text der Datei: Zahl (kürzeste Schreibweise), Wahrheitswert, Text, drei Zahlen mit Komma oder eine
  Liste von Texten mit Komma."
  (let [kind (type value)]
    (if (= kind :string) (if (control? value) (values nil "Steuerzeichen im Text") value)
        (= kind :boolean) (if value "true" "false")
        (= kind :number) (let [text (format-number value)] (if text text (values nil "keine endliche Zahl")))
        (text-list? value) (table.concat value ",")
        (and (= kind :table) (= (length value) 3) (finite? (. value 1)) (finite? (. value 2)) (finite? (. value 3)))
        (.. (format-number (. value 1)) "," (format-number (. value 2)) "," (format-number (. value 3)))
        (values nil (.. (tostring value) " lässt sich nicht als Wert schreiben")))))

(fn would-circle? [document entity text]
  "Ob parent entity=text an entity einen Kreis schlösse."
  (var key text)
  (var steps 0)
  (var circle false)
  (while (and key (not circle) (<= steps document.limits.parents))
    (if (= key entity.key) (set circle true)
        (let [other (. document.by-key key)]
          (set key (and other (parent-key document other)))
          (set steps (+ steps 1)))))
  circle)

(fn schema-field [component-name key]
  "Das Feld des Schemas einer Komponente (Engine, oder Spiel mit Schema; dort auch mit Unterstrich) oder nil."
  (if (game-name? component-name) (ct.field-of component-name key) (cv.field-of component-name key)))

(fn has-schema? [component-name]
  "Ob die Komponente ein Schema der Felder hat (Engine außer extras; Spiel, wenn ein Skript es angelegt hat)."
  (if (game-name? component-name) (not= (ct.schema-of component-name) nil)
      (and (cv.component component-name) (not (cv.free? component-name)))))

(fn checked-field [document entity component-name key value inner old-text]
  "Prüft einen neuen Wert: liefert Text, geprüften Wert (mit Schema) oder nil und den Grund. inner: Der Wert gilt in
  einer Vorlage (override): Verweise der Art entity werden nur auf ihre Form geprüft, nicht gegen diese Datei."
  (if (and (game-name? component-name) (not (ct.schema-of component-name)))
      (if (not (key-name? key)) (values nil (.. key " ist kein Name eines Felds"))
          (let [(text reason) (value-text value)]
            (if text (values text text) (values nil reason))))
      (cv.free? component-name)
      ;; Freie Felder (extras): jeder Name, den keine Komponente liest; der Wert als Text.
      (let [problem (or (and (not (key-name? key)) (.. key " ist kein Name eines Felds")) (cv.free-key-problem key component-name))
            (text reason) (value-text value)]
        (if problem (values nil (.. component-name ": " problem))
            text (values text text)
            (values nil reason)))
      (let [field (schema-field component-name key)]
        (if (not field) (values nil (.. component-name "." key " gibt es nicht"))
            (= field.type :list)
            (if (not field.items) (values nil (.. component-name "." key ": Listen stehen nicht in einer Zeile"))
                (let [(checked reason) (if (= (type value) :string) (cv.from-text field value)
                                           (cv.check-value field value))]
                  (if (= checked nil) (values nil (.. component-name "." key ": " reason))
                      (= (length checked) 0)
                      (values nil (.. component-name "." key ": die Liste ist leer (Feld herausnehmen)"))
                      ;; Verweise in einer Liste (items entity): jeder Eintrag wie ein Feld der Art entity; in einer
                      ;; Vorlage (inner) nur die Form.
                      (= field.items :entity)
                      ;; Ein Eintrag, der schon in der Zeile stand, sperrt die Änderung nicht (er fehlt
                      ;; weiter mit ⚠); abgelehnt wird nur ein neu hinzukommender unbekannter.
                      (let [where (.. component-name "." key)
                            before (collect [part (string.gmatch (or old-text "") "[^,]+")]
                                     (values (part:match "^%s*(.-)%s*$") true))
                            problem (accumulate [found nil _ item (ipairs checked) &until found]
                                      (if (and (not (reference-target item document.limits.depth))
                                               (not (unique-name? document item)))
                                          (.. where ": " item " ist weder Kennung, Kennungspfad noch @Knoten")
                                          (and (not inner) (not (. before item))) (item-problem document item where)
                                          nil))]
                        (if problem (values nil problem) (values (value-text checked) checked)))
                      (values (value-text checked) checked))))
            (let [(checked reason) (if (= (type value) :string) (cv.from-text field value) (cv.check-value field value))]
              (if (= checked nil) (values nil (.. component-name "." key ": " reason))
                  ;; Eine gleichmäßige Größe schreibt sich als eine Zahl (scale=0.6).
                  (let [text (if (and field.uniform (= (. checked 1) (. checked 2)) (= (. checked 2) (. checked 3)))
                                 (value-text (. checked 1))
                                 (value-text checked))
                        target (and (= field.type :entity) (reference-target text document.limits.depth))]
                    (if (and (= field.type :entity) (not target))
                        (values nil (.. component-name "." key ": " text " ist weder Kennung, Kennungspfad noch @Knoten"))
                        inner (values text checked)
                        (and target (not= target :path) (not= (text:sub 1 1) "@") (not (. document.by-key text)))
                        (values nil (.. component-name "." key ": Kennung " text " steht nicht in der Datei"))
                        (and target (= (text:sub 1 1) "@") (= (length document.imports) 0))
                        (values nil (.. component-name "." key ": " text " nennt einen Knoten, aber es fehlt import"))
                        (and (= component-name :parent) (= key :entity) (would-circle? document entity text))
                        (values nil (.. "parent " text " schlösse einen Kreis über " entity.key))
                        (values text checked)))))))))

(fn new-field [key text]
  {: key : text :sep " " :raw (.. key "=" (encode text))})

(fn schema-index [component-name key]
  (var found nil)
  (let [schema (if (game-name? component-name) (ct.schema-of component-name) (cv.component component-name))
        key (if (game-name? component-name) (ct.normal-key key) key)]
    (when schema
      (each [index field (ipairs schema.fields) &until found]
        (when (= field.name key) (set found index)))))
  found)

(fn build-component [document entity name fields]
  "Eine neue Komponente mit Feldern (Tabelle Feld -> Wert, in Schemafolge oder nach Namen), geprüft (auch, dass
  jedes Pflichtfeld dabei ist); oder nil und den Grund. Ändert nichts."
  (if (not (and (= (type name) :string) (or (engine-name? name) (game-name? name)) (not (. block-words name))))
      (values nil (.. (tostring name) " ist kein Name einer Komponente"))
      (and (not (game-name? name)) (not (cv.component name))) (values nil (.. "Komponente " name " gibt es nicht"))
      (and (. entity.by-component name) (not (game-name? name))) (values nil (.. "Komponente " name " steht schon in der Entity"))
      (>= (length entity.components) document.limits.components)
      (values nil (.. "mehr als " document.limits.components " Komponenten in einer Entity"))
      (let [keys (sorted-keys (or fields {}))
            component {: name :game (game-name? name) :fields [] :texts {} :values {}}
            typed (has-schema? name)]
        (when typed
          (table.sort keys #(< (or (schema-index name $1) math.huge) (or (schema-index name $2) math.huge))))
        (var problem nil)
        (each [_ key (ipairs keys) &until problem]
          (if (not= (type key) :string) (set problem (.. (tostring key) " ist kein Name eines Felds"))
              (let [(text checked) (checked-field document entity name key (. fields key))]
                (if (= text nil) (set problem checked)
                    (do
                      (table.insert component.fields (new-field key text))
                      (tset component.texts key text)
                      (when (or (not component.game) typed)
                        (tset component.values (if component.game (ct.normal-key key) key) checked)))))))
        (when (and (not problem) (> (length component.fields) document.limits.fields))
          (set problem (.. "mehr als " document.limits.fields " Felder in einer Zeile")))
        (when (and typed (not problem) (not entity.node) (not entity.prefab))
          (each [_ field (ipairs (if component.game (. (ct.schema-of name) :fields) (. (cv.component name) :fields)))
                 &until problem]
            (when (and field.required (= (. component.values field.name) nil))
              (set problem (.. name "." field.name " fehlt (Pflicht)")))))
        (if problem (values nil problem) component))))

(fn component-line [document entity component]
  (let [line {:kind :component :owner entity : component :indent (block-indent document entity)
              :tail "" :ending document.ending}]
    (set component.line line)
    (set line.text (component-text line))
    line))

(fn node-removed [document node name]
  "Die Zeile remove @node [name], wenn es sie gibt."
  (var found nil)
  (each [_ remove (ipairs document.removes) &until found]
    (when (and (= remove.node node) (= remove.component name)) (set found remove)))
  found)

(fn last-component-line [entity name]
  "Die Zeile des letzten Vorkommens dieser Komponentenart im Block, sonst nil."
  (var found nil)
  (each [_ other (ipairs entity.components)]
    (when (= (tostring other.name) (tostring name)) (set found other.line)))
  found)

(fn add-component [document entity name fields]
  "Hängt eine Komponente als neue Zeile an den Block der Entity an (Felder: Tabelle Feld -> Wert), eine Verhaltensart
  hinter ihrem letzten Vorkommen. Liefert die Komponente oder nil und den Grund."
  (if (and entity.node (node-removed document entity.node name))
      (values nil (.. "remove @" entity.node " " name " steht in der Datei (zuerst restore-node)"))
      (let [(component reason) (build-component document entity name fields)]
        (if (not component) (values nil reason)
            (let [last (last-component-line entity name)
                  at (+ (if last (index-of document last) (block-end document entity)) 1)]
              (insert-lines document at [(component-line document entity component)])
              (when (not (. entity.by-component name)) (jput entity.by-component name component))
              (jinsert entity.components component)
              component)))))

(fn refresh [component]
  (jput component.line :text (component-text component.line component)))

(fn place-field [component key text]
  "Setzt den Text eines Felds an seiner Stelle oder fügt es ein: bei Komponenten der Engine vor das erste Feld, das
  im Schema später kommt, sonst ans Ende."
  (var placed false)
  (each [_ field (ipairs component.fields) &until placed]
    (when (= field.key key)
      (jput field :text text)
      (jput field :raw (.. key "=" (encode text)))
      (set placed true)))
  (when (not placed)
    (let [own (schema-index component.name key)]
      (var at nil)
      (when own
        (each [index field (ipairs component.fields) &until at]
          (let [other (schema-index component.name field.key)]
            (when (and other (> other own)) (set at index)))))
      (jinsert component.fields (or at (+ (length component.fields) 1)) (new-field key text)))))

(fn written-key [component key]
  "Wie ein Feld in der Zeile einer Spielkomponente mit Schema heißt: steht es dort schon (auch mit Unterstrich statt
  Bindestrich), so wie dort, sonst key."
  (var found key)
  (when (and component component.game (ct.schema-of component.name) (= (type key) :string))
    (let [wanted (ct.normal-key key)]
      (each [_ field (ipairs component.fields)]
        (when (= (ct.normal-key field.key) wanted) (set found field.key)))))
  found)

(fn named-components [entity name]
  "Alle Komponentenzeilen dieser Art in Dateifolge (eine Entity darf mehrere Exemplare haben)."
  (let [result []]
    (each [_ component (ipairs entity.components)]
      (when (= (tostring component.name) (tostring name)) (table.insert result component)))
    result))

(fn single-component [entity name occurrence]
  "Das genannte Vorkommen (ohne Angabe die erste Komponente). Bei mehreren Exemplaren ohne Angabe nil und der Grund:
  Die Befehle nach Namen dürfen nicht stillschweigend die erste Zeile treffen."
  (let [list (named-components entity name)]
    (if occurrence
        (if (. list occurrence)
            (values (. list occurrence) nil)
            ;; Kein Vorkommen der Art: Das erste darf der Aufrufer anlegen (set-field legt die Zeile an).
            (if (and (= occurrence 1) (= (length list) 0))
                (values nil nil)
                (values nil (.. "Komponente " name " hat kein " (tostring occurrence) ". Vorkommen"))))
        (> (length list) 1)
        (values nil (.. "Komponente " name " steht " (length list) "× in der Entity; ein Vorkommen angeben"
                        " (oder nur im Szenentext ändern)"))
        (values (. list 1) nil))))

(fn set-field [document entity name key value occurrence]
  "Setzt ein Feld einer Komponente (legt sie an, wenn sie fehlt). Nur diese Zeile ändert sich: ein vorhandenes Feld
  an seiner Stelle, ein neues in Schemafolge (Spielkomponenten ohne Schema: am Ende). occurrence wählt das Vorkommen.
  Liefert die Komponente oder nil und den Grund; ein abgelehnter Wert ändert nichts, ein mehrfaches Exemplar ohne
  Vorkommen wird abgelehnt."
  (let [(component problem) (single-component entity name occurrence)
        key (written-key component key)]
    (if problem (values nil problem)
        (not component) (add-component document entity name {key value})
        (let [(text checked) (checked-field document entity name key value nil (. component.texts key))]
          (if (= text nil) (values nil checked)
              (and (= (. component.texts key) nil) (>= (length component.fields) document.limits.fields))
              (values nil (.. "mehr als " document.limits.fields " Felder in einer Zeile"))
              (do
                (place-field component key text)
                (jput component.texts key text)
                (when (or (not component.game) (has-schema? name))
                  (jput component.values (if component.game (ct.normal-key key) key) checked))
                (refresh component)
                component))))))

(fn reset-field [document entity name key occurrence]
  "Nimmt ein Feld aus der Zeile seiner Komponente (es hat dann wieder die Vorgabe). Liefert die Komponente oder nil;
  ein mehrfaches Exemplar ohne Vorkommen wird abgelehnt."
  (let [(component problem) (single-component entity name occurrence)
        key (written-key component key)]
    (var found nil)
    (when component
      (each [index field (ipairs component.fields) &until found]
        (when (= field.key key) (set found index))))
    (if problem (values nil problem)
        (not found) (values nil (.. name "." key " steht nicht in der Entity"))
        (and (not entity.node) (not entity.prefab) (let [field (schema-field name key)] (and field field.required)))
        (values nil (.. name "." key " ist Pflicht (zum Entfernen remove-component)"))
        (do
          (jremove component.fields found)
          (jput component.texts key nil)
          (jput component.values (if component.game (ct.normal-key key) key) nil)
          (refresh component)
          component))))

(fn remove-component [document entity name occurrence]
  "Nimmt die Zeile einer Komponente heraus, mit den eingerückten Kommentaren direkt darüber. Liefert true oder nil;
  ein mehrfaches Exemplar ohne Vorkommen wird abgelehnt."
  (let [(component problem) (single-component entity name occurrence)]
    (if problem (values nil problem)
        (not component) (values nil (.. "Komponente " name " steht nicht in der Entity"))
        (let [index (index-of document component.line)]
          (cut-lines document (leading-comments document index entity) index)
          (jput entity.by-component name nil)
          (for [i (length entity.components) 1 -1]
            (when (= (. entity.components i) component) (jremove entity.components i)))
          (each [_ other (ipairs entity.components) &until (. entity.by-component name)]
            (when (= other.name name) (jput entity.by-component name other)))
          true))))

(fn set-name [document entity title]
  "Setzt den Namen einer Entity mit Kennung (nil nimmt ihn heraus); nur ihre Kopfzeile ändert sich."
  (if entity.node (values nil "ein Knoten der glb hat seinen Namen schon")
      (and title (or (not= (type title) :string) (control? title))) (values nil "Name ist kein Text ohne Steuerzeichen")
      (let [line entity.line
            tokens line.tokens]
        (if (not title) (jput tokens 3 nil)
            (. tokens 3) (jput (. tokens 3) :raw (quoted title))
            (jput tokens 3 {:sep " " :raw (quoted title)}))
        (jput entity :name title)
        (jput line :text (join-line line.indent tokens line.tail))
        entity)))

(fn referrers [document keys names?]
  "Wer auf eine der Kennungen in keys (Menge Kennung -> true) verweist: Feld der Art entity oder Eintrag einer Liste
  mit items entity, auch kennung/… in jeder Tiefe (Kind eines Exemplars, auch wenn keys selbst einen Pfad nennt). Mit
  names? auch ein Eintrag einer Liste, der eine dieser Entities beim eindeutigen Namen nennt, außer der Name ist
  zugleich die Kennung einer anderen Entity (die Kennung gilt beim Lesen zuerst); nur der Editor beim Löschen fragt
  so, das Dokument (references-to, Vorlage speichern) sperrt nur über Kennungen. Liste {:entity :component
  :occurrence :count :field :list? :kept} in Dateifolge; :occurrence ist das Vorkommen der Komponentenart im Block,
  :count ihre Zahl dort; :kept die Einträge der Liste ohne die getroffenen, wie sie in der Zeile stehen (auch
  fehlende, damit ⚠ bleibt; ohne Zeilentext die gelesenen Werte). Zeilen override sieht sie nicht."
  (let [found []
        names {}
        hits? (fn [text]
                (and (= (type text) :string)
                     (or (= true (. keys text))
                         (accumulate [hit false at (text:gmatch "()/") &until hit]
                           (= true (. keys (text:sub 1 (- at 1))))))))
        named? (fn [item] (and (. names item) (not (. document.by-key item))))]
    (when names?
      (each [key (pairs keys)]
        (let [entity (. document.by-key key)]
          (when (and entity entity.name (unique-name? document entity.name)) (tset names entity.name true)))))
    (each [_ entity (ipairs document.entities)]
      (let [counts {}]
        (each [_ component (ipairs entity.components)]
          (tset counts component.name (+ (or (. counts component.name) 0) 1)))
        (let [seen {}]
          (each [_ component (ipairs entity.components)]
            (tset seen component.name (+ (or (. seen component.name) 0) 1))
            (each [_ name (ipairs (entity-fields component))]
              (let [value (. component.values name)
                    hit {: entity :component component.name :occurrence (. seen component.name)
                         :count (. counts component.name) :field name}]
                (if (hits? value) (table.insert found hit)
                    (= (type value) :table)
                    (let [text (or (. component.texts (written-key component name)) (table.concat value ","))
                          items (icollect [item (text:gmatch "[^,]+")]
                                  (let [trimmed (item:match "^%s*(.-)%s*$")] (when (not= trimmed "") trimmed)))
                          kept (icollect [_ item (ipairs items)] (when (not (or (hits? item) (named? item))) item))]
                      (when (< (length kept) (length items))
                        (set hit.list? true)
                        (set hit.kept kept)
                        (table.insert found hit))))))))))
    found))

(fn references-to [document key]
  "Wer auf key verweist (referrers): ein Text für Meldungen mit allen Verweisern (Entity und Komponente.Feld; ab
  sechs die ersten fünf und die Zahl der übrigen) und ihre Zahl, sonst nil. Das Dokument lehnt damit das
  Herausnehmen ab; der Editor leert die Verweise vorher im selben Schritt (scene_edit.delete)."
  (let [found (icollect [_ hit (ipairs (referrers document {key true}))]
                (.. (if hit.entity.node (.. "@" hit.entity.node) hit.entity.key) " (" hit.component "." hit.field ")"))]
  (when (> (length found) 0)
    (values (if (> (length found) 5)
                (.. (table.concat [(table.unpack found 1 5)] ", ") " und " (- (length found) 5) " weitere")
                (table.concat found ", "))
            (length found)))))

(fn still-referred [what referring count]
  (.. "auf " what (if (> count 1) " verweisen noch " " verweist noch ") referring))

(fn add-entity [document spec after]
  "Legt einen neuen Block an: spec ist {:id Kennung :name \"Name\"} oder {:node Knotenname}, dazu :components als
  Liste von {:name :fields} und wahlweise :prefab (Pfad einer Vorlage: der Block wird ihr Exemplar, Pflichtfelder
  fehlen dann nicht). Für ein Exemplar dürfen mit :overrides (Liste von {:target :name :fields :texts :values}) und
  :removes (Liste von {:target :component}) seine Abweichungen mitkommen (Duplizieren eines Exemplars, Strg+D).
  Der Block kommt hinter die Entity after, sonst ans Ende, mit einer Leerzeile davor.
  Liefert die Entity oder nil und den Grund; abgelehnt wird vor jeder Änderung."
  (let [node spec.node
        id spec.id
        key (if node (.. "@" (tostring node)) id)
        prefab spec.prefab
        overrides (or spec.overrides [])
        inner-removes (or spec.removes [])]
    (if (and node id) (values nil "entweder :id oder :node")
        (and prefab node) (values nil "prefab nur in Entitäten mit Kennung, nicht an @Knoten")
        (and prefab (or (not= (type prefab) :string) (= prefab "") (control? prefab)))
        (values nil "prefab: der Pfad der Vorlage ist kein Text")
        (and node (or (not= (type node) :string) (= node "") (control? node))) (values nil "Knotenname ist kein Text")
        (and (not node) (not (id? id))) (values nil (.. (tostring id) " ist keine Kennung (" id-rule ")"))
        (. document.by-key key) (values nil (.. "entity " key " steht schon in der Datei"))
        (and node (= (length document.imports) 0)) (values nil "@Knoten nur mit import einer glb")
        (and node (node-removed document node nil)) (values nil (.. "remove @" node " steht in der Datei"))
        (and node spec.name) (values nil "ein Knoten der glb hat seinen Namen schon")
        (and spec.name (or (not= (type spec.name) :string) (control? spec.name))) (values nil "Name ist kein Text")
        (>= (length document.entities) document.limits.entities)
        (values nil (.. "mehr als " document.limits.entities " Entitäten"))
        (let [header {:kind :entity :ending document.ending :indent "" :tail ""
                      :tokens [{:sep "" :raw "entity"} {:sep " " :raw (if node (node-word node) id)}]}
              entity {: id : node : key :name spec.name :line header :components [] :by-component {} :overrides []
                      :removes [] :prefab (when prefab {:path prefab})}
              records [header]]
          (set header.entity entity)
          (set header.owner entity)
          (when spec.name (table.insert header.tokens {:sep " " :raw (quoted spec.name)}))
          (set header.text (join-line "" header.tokens ""))
          ;; Vorab prüfen: Komponenten sehen die neue Entity schon (Verweise auf sich selbst sind ein Kreis).
          (jput document.by-key key entity)
          (var problem nil)
          (each [_ wanted (ipairs (or spec.components [])) &until problem]
            (if (and node (node-removed document node wanted.name))
                (set problem (.. "remove @" node " " wanted.name " steht in der Datei"))
                (let [(component reason) (build-component document entity wanted.name wanted.fields)]
                  (if (not component) (set problem reason)
                      (do
                        (tset entity.by-component wanted.name component)
                        (table.insert entity.components component))))))
          (if problem
              (do (jput document.by-key key nil) (values nil problem))
              (do
                (each [_ override (ipairs overrides) &until problem]
                  (if (not prefab) (set problem "override und remove nur in Entitäten mit prefab")
                      (not (id-path? override.target document.limits.depth))
                      (set problem (.. (tostring override.target) " ist kein Kennungspfad (höchstens "
                                       document.limits.depth " Kennungen mit /)"))
                      (and override.name (not (and (= (type override.name) :string)
                                                   (or (engine-name? override.name) (game-name? override.name))
                                                   (not (. block-words override.name)))))
                      (set problem (.. (tostring override.name) " ist kein Name einer Komponente"))
                      (and (not (game-name? override.name)) (not (cv.component override.name)))
                      (set problem (.. "Komponente " (tostring override.name) " gibt es nicht"))))
                (each [_ remove (ipairs inner-removes) &until problem]
                  (if (not prefab) (set problem "override und remove nur in Entitäten mit prefab")
                      (not (id-path? remove.target document.limits.depth))
                      (set problem (.. (tostring remove.target) " ist kein Kennungspfad (höchstens "
                                       document.limits.depth " Kennungen mit /)"))
                      (and remove.component (not (and (= (type remove.component) :string)
                                                      (or (engine-name? remove.component) (game-name? remove.component))
                                                      (not (. block-words remove.component)))))
                      (set problem (.. (tostring remove.component) " ist kein Name einer Komponente"))))))
          (if problem
              (do (jput document.by-key key nil) (values nil problem))
              (let [at (if after (+ (block-end document after) 1) (+ (length document.lines) 1))
                    following (. document.lines at)
                    previous (. document.lines (- at 1))]
                (each [_ component (ipairs entity.components)]
                  (table.insert records (component-line document entity component)))
                (when prefab
                  (let [indent (block-indent document entity)
                        line {:kind :prefab :owner entity : indent :tail "" :ending document.ending
                              :text (.. indent "prefab " (encode prefab))}]
                    (set entity.prefab.line line)
                    (table.insert records line)))
                ;; Abweichungen eines Exemplars (overrides, removes) stehen wie in der Vorlage im Block.
                (each [_ override (ipairs overrides)]
                  (let [indent (block-indent document entity)
                        fields [] texts {} value-map {}
                        _ (each [_ field (ipairs (or override.fields []))]
                            (table.insert fields {:key field.key :text field.text :raw field.raw :sep field.sep})
                            (tset texts field.key field.text))
                        _ (each [name value (pairs (or override.values {}))] (tset value-map name value))
                        component {:name override.name :game (game-name? override.name) :fields fields
                                   :texts texts :values value-map}
                        line {:kind :override :owner entity :indent indent :tail "" :ending document.ending
                              :lead (.. "override " override.target " " override.name)}]
                    (set line.text (component-text line component))
                    (table.insert records line)
                    (jinsert entity.overrides {:target override.target :component component :line line})))
                (each [_ remove (ipairs inner-removes)]
                  (let [indent (block-indent document entity)
                        line {:kind :inner-remove :owner entity :indent indent :tail "" :ending document.ending
                              :text (.. indent "remove " remove.target
                                        (if remove.component (.. " " remove.component) ""))}]
                    (table.insert records line)
                    (jinsert entity.removes {:target remove.target :component remove.component :line line})))
                (when (and previous (not= previous.kind :blank)) (table.insert records 1 (blank-line document)))
                (when (and following (not= following.kind :blank)) (table.insert records (blank-line document)))
                (insert-lines document at records)
                (var position (+ (length document.entities) 1))
                (when after
                  (each [index other (ipairs document.entities)]
                    (when (= other after) (set position (+ index 1)))))
                (jinsert document.entities position entity)
                entity))))))

(fn remove-entity [document entity]
  "Nimmt den Block einer Entity heraus, mit den Kommentaren direkt darüber. Abgelehnt, solange eine andere Entity
  auf sie verweist (parent, ground). Liefert true oder nil und den Grund."
  (let [(referring count) (if entity.id (references-to document entity.key) nil)]
    (if referring (values nil (still-referred entity.key referring count))
        (let [first (index-of document entity.line)]
          (cut-lines document (leading-comments document first nil) (block-end document entity))
          (jput document.by-key entity.key nil)
          (for [i (length document.entities) 1 -1]
            (when (= (. document.entities i) entity) (jremove document.entities i)))
          true))))

(fn remove-line [document node name]
  {:kind :remove :ending document.ending :indent "" :tail ""
   :text (.. "remove " (node-word node) (if name (.. " " name) ""))})

(fn last-remove-index [document]
  (var last nil)
  (each [_ other (ipairs document.removes)]
    (let [index (index-of document other.line)]
      (when (or (not last) (> index last)) (set last index))))
  last)

(fn remove-node [document node name]
  "Nimmt einen Knoten der glb heraus (remove @node) oder nur eine seiner Komponenten (remove @node name). Ein Block
  entity @node fällt dabei weg (ganz; die Zeile remove kommt an seine Stelle) oder verliert die Komponente (die Zeile
  kommt dahinter); sonst kommt sie hinter die letzte Zeile remove oder ans Ende. Liefert true oder nil und den Grund."
  (let [block (. document.by-key (.. "@" node))
        (referring count) (if (not name) (references-to document (.. "@" node)) nil)]
    (if (= (length document.imports) 0) (values nil "@Knoten nur mit import einer glb")
        (node-removed document node nil) (values nil (.. "remove @" node " steht schon in der Datei"))
        (node-removed document node name) (values nil (.. "remove @" node " " name " steht schon in der Datei"))
        (and name (not (or (game-name? name) (cv.component name)))) (values nil (.. "Komponente " name " gibt es nicht"))
        referring (values nil (still-referred (.. "@" node) referring count))
        (let [line (remove-line document node name)]
          (if (and block (not name))
              (let [first (index-of document block.line)
                    last (block-end document block)]
                (set line.ending block.line.ending)
                (jput document.lines first line)
                (when (> last first) (cut-lines document (+ first 1) last))
                (jput document.by-key block.key nil)
                (for [i (length document.entities) 1 -1]
                  (when (= (. document.entities i) block) (jremove document.entities i))))
              (do
                (when (and block (. block.by-component name)) (remove-component document block name))
                (let [at (if block (+ (block-end document block) 1)
                             (let [last (last-remove-index document)] (and last (+ last 1))))
                      records [line]
                      position (or at (+ (length document.lines) 1))
                      previous (. document.lines (- position 1))
                      following (. document.lines position)]
                  (when (and (not at) previous (not= previous.kind :blank)) (table.insert records 1 (blank-line document)))
                  (when (and block following (not= following.kind :blank)) (table.insert records (blank-line document)))
                  (insert-lines document position records))))
          ;; Ein ganzer Knoten schließt die Zeilen für einzelne seiner Komponenten ein.
          (when (not name)
            (for [i (length document.removes) 1 -1]
              (let [other (. document.removes i)]
                (when (= other.node node)
                  (let [index (index-of document other.line)] (cut-lines document index index))
                  (jremove document.removes i)))))
          (jinsert document.removes {: node :component name : line})
          true))))

(fn restore-node [document node name]
  "Nimmt die Zeile remove @node [name] heraus (der Knoten oder seine Komponente gilt wieder). true oder nil."
  (let [remove (node-removed document node name)]
    (if (not remove) (values nil (.. "remove @" node (if name (.. " " name) "") " steht nicht in der Datei"))
        (let [index (index-of document remove.line)]
          (cut-lines document index index)
          (for [i (length document.removes) 1 -1]
            (when (= (. document.removes i) remove) (jremove document.removes i)))
          true))))

(fn node-entity [document node]
  "Der Block entity @node; fehlt er, kommt er neu ans Ende (für Überschreibungen an einem Knoten der glb)."
  (or (. document.by-key (.. "@" node)) (add-entity document {: node})))



;;; Exemplare von Vorlagen: Zeilen override und remove im Block ändern

(fn override-of [entity target name]
  "Die Zeile override target name im Block eines Exemplars ({:target :component :line}), sonst nil."
  (var found nil)
  (each [_ override (ipairs entity.overrides) &until found]
    (when (and (= override.target target) (= override.component.name name)) (set found override)))
  found)

(fn inner-removed [entity target name]
  "Die Zeile remove target [name] im Block eines Exemplars, sonst nil."
  (var found nil)
  (each [_ remove (ipairs entity.removes) &until found]
    (when (and (= remove.target target) (= remove.component name)) (set found remove)))
  found)

(fn instance-problem [document entity target name]
  "Der Grund, warum der Block keine Zeile override oder remove für target (und name) bekommen kann, sonst nil."
  (if (not entity.prefab) (.. "override und remove nur in Entitäten mit prefab (" entity.key " hat keins)")
      (not (id-path? target document.limits.depth))
      (.. (tostring target) " ist kein Kennungspfad (höchstens " document.limits.depth " Kennungen mit /)")
      (and name (not (and (= (type name) :string) (or (engine-name? name) (game-name? name)) (not (. block-words name)))))
      (.. (tostring name) " ist kein Name einer Komponente")
      (and name (not (game-name? name)) (not (cv.component name))) (.. "Komponente " name " gibt es nicht")
      nil))

(fn block-line [document entity text kind]
  "Eine neue Zeile ans Ende des Blocks."
  (let [indent (block-indent document entity)
        line {: kind :owner entity : indent :tail "" :ending document.ending :text (.. indent text)}]
    (insert-lines document (+ (block-end document entity) 1) [line])
    line))

(fn cut-block-line [document entity line]
  "Nimmt eine Zeile des Blocks heraus, mit den eingerückten Kommentaren direkt darüber."
  (let [index (index-of document line)]
    (cut-lines document (leading-comments document index entity) index)))

(fn set-override [document entity target name key value]
  "Setzt in einem Exemplar (Block mit prefab) ein Feld einer Entity der Vorlage: override target name feld=wert. Ein
  Feld, das die Zeile schon nennt, bleibt an seiner Stelle, ein neues kommt in Schemafolge; fehlt die Zeile, kommt sie
  ans Ende des Blocks. Verweise der Art entity gelten in der Vorlage (geprüft wird nur ihre Form). Liefert die
  Komponente der Zeile oder nil und den Grund."
  (let [problem (instance-problem document entity target name)
        found (when (not problem) (override-of entity target name))
        component (and found found.component)
        key (written-key component key)]
    (if problem (values nil problem)
        (or (inner-removed entity target nil) (inner-removed entity target name))
        (values nil (.. "remove " target " steht im Block " entity.key " (zuerst restore-inner)"))
        (let [(text checked) (checked-field document entity name key value true)
              typed (or (not (game-name? name)) (has-schema? name))
              value-key (if (game-name? name) (ct.normal-key key) key)]
          (if (= text nil) (values nil checked)
              (and component (= (. component.texts key) nil) (>= (length component.fields) document.limits.fields))
              (values nil (.. "mehr als " document.limits.fields " Felder in einer Zeile"))
              component
              (do
                (place-field component key text)
                (jput component.texts key text)
                (when typed (jput component.values value-key checked))
                (jput found.line :text (component-text found.line component))
                component)
              (let [fresh {: name :game (game-name? name) :fields [(new-field key text)] :texts {key text} :values {}}
                    line {:kind :override :owner entity :indent (block-indent document entity) :tail ""
                          :ending document.ending :lead (.. "override " target " " name)}]
                (when typed (tset fresh.values value-key checked))
                (set line.text (component-text line fresh))
                (insert-lines document (+ (block-end document entity) 1) [line])
                (jinsert entity.overrides {: target :component fresh : line})
                fresh))))))

(fn reset-override [document entity target name key]
  "Nimmt ein Feld aus der Zeile override target name (es gilt wieder der Wert der Vorlage); war es das letzte, fällt
  die Zeile weg. Liefert true oder nil und den Grund."
  (let [found (override-of entity target name)
        component (and found found.component)
        key (written-key component key)]
    (var at nil)
    (when component
      (each [index field (ipairs component.fields) &until at]
        (when (= field.key key) (set at index))))
    (if (not at) (values nil (.. "override " (tostring target) " " (tostring name) "." (tostring key)
                                 " steht nicht im Block " entity.key))
        (= (length component.fields) 1)
        (do
          ;; Kommentare bleiben: die Zeilen darüber stehen weiter, ein Kommentar am Zeilenende wird
          ;; eine Kommentarzeile an derselben Stelle; nur die Zeile override selbst fällt.
          (let [line found.line
                remark (and line.tail (line.tail:match "#.*$"))
                index (index-of document line)]
            (if remark
                (do (jput line :kind :comment)
                    (jput line :text (.. (or line.indent "") remark)))
                (cut-lines document index index)))
          (for [i (length entity.overrides) 1 -1]
            (when (= (. entity.overrides i) found) (jremove entity.overrides i)))
          true)
        (do
          (jremove component.fields at)
          (jput component.texts key nil)
          (jput component.values (if component.game (ct.normal-key key) key) nil)
          (jput found.line :text (component-text found.line component))
          true))))

(fn below? [text target]
  "Ob der Kennungspfad text target ist oder darunter liegt (target/…)."
  (or (= text target) (= (text:sub 1 (+ (length target) 1)) (.. target "/"))))

(fn remove-inner [document entity target name]
  "Nimmt in einem Exemplar eine Entity der Vorlage heraus (remove target, samt allem, was an ihr hängt) oder nur eine
  ihrer Komponenten (remove target name). Zeilen override für das Herausgenommene fallen weg, ebenso remove für
  einzelne Komponenten einer ganz herausgenommenen Entity. Liefert true oder nil und den Grund."
  (let [problem (instance-problem document entity target name)]
    (if problem (values nil problem)
        (inner-removed entity target name)
        (values nil (.. "remove " target (if name (.. " " name) "") " steht schon im Block " entity.key))
        (and name (inner-removed entity target nil))
        (values nil (.. "remove " target " steht schon im Block " entity.key " (ganz)"))
        (do
          (for [i (length entity.overrides) 1 -1]
            (let [override (. entity.overrides i)]
              (when (if name (and (= override.target target) (= override.component.name name))
                        (below? override.target target))
                (cut-block-line document entity override.line)
                (jremove entity.overrides i))))
          (when (not name)
            (for [i (length entity.removes) 1 -1]
              (let [other (. entity.removes i)]
                (when (and other.component (below? other.target target))
                  (cut-block-line document entity other.line)
                  (jremove entity.removes i)))))
          (let [line (block-line document entity (.. "remove " target (if name (.. " " name) "")) :inner-remove)]
            (jinsert entity.removes {: target :component name : line})
            true)))))

(fn restore-inner [document entity target name]
  "Nimmt die Zeile remove target [name] aus dem Block eines Exemplars (es gilt wieder, was die Vorlage hat). true
  oder nil und den Grund."
  (let [found (inner-removed entity target name)]
    (if (not found) (values nil (.. "remove " (tostring target) (if name (.. " " name) "") " steht nicht im Block "
                                    entity.key))
        (do
          (cut-block-line document entity found.line)
          (for [i (length entity.removes) 1 -1]
            (when (= (. entity.removes i) found) (jremove entity.removes i)))
          true))))

(fn owner-key [document entity]
  "Wie parent-key, dazu ein Elternteil kennung/kind (Kind eines Exemplars ohne eigenen Block): dann das Exemplar
  kennung, wenn es in dieser Datei steht (Inspektor v2: so ein Block gehört zum Teilbaum des Exemplars)."
  (or (parent-key document entity)
      (let [parent (. entity.by-component :parent)
            text (and parent (. parent.values :entity))
            head (and (= (type text) :string) (text:match "^([^/]+)/"))]
        (when (and head (. document.by-key head)) head))))

(fn descendants [document key]
  "Die Blöcke unter key (Kette über parent führt zu key, auch über ein Kind eines Exemplars key/…), in Dateifolge;
  key selbst nicht. Höchstens limits.parents Glieder je Kette (ein Kreis kann im gelesenen Dokument nicht stehen)."
  (let [found []]
    (each [_ entity (ipairs document.entities)]
      (when (not= entity.key key)
        (var current (owner-key document entity))
        (var hit false)
        (for [_ 1 document.limits.parents &until (or hit (not current))]
          (if (= current key) (set hit true)
              (let [above (. document.by-key current)]
                (set current (and above (owner-key document above))))))
        (when hit (table.insert found entity))))
    found))

(fn behind [document key skip]
  "Die Blöcke direkt hinter dem Block key, die zu seinem Teilbaum gehören (zusammenhängend in der Datei), und der
  erste Block danach, der weder zum Teilbaum gehört noch in skip (Tabelle Entity -> wahr) steht. Liefert den letzten
  Block des Laufs (key selbst, wenn keiner folgt) und den Block danach (nil: Ende der Datei). Ein Kind, das weit
  hinten in der Datei steht, zählt nicht: Hinter es zu setzen hieße, über andere Geschwister zu springen."
  (let [anchor (. document.by-key key)
        below {}]
    (each [_ entity (ipairs (descendants document key))] (tset below entity true))
    (var last anchor)
    (var after nil)
    (var seen false)
    (each [_ entity (ipairs document.entities) &until after]
      (if (= entity anchor) (set seen true)
          (and seen (. skip entity)) nil
          (and seen (. below entity) (= after nil)) (set last entity)
          seen (set after entity)))
    (values last after)))

(fn move-blocks [document blocks before]
  "Setzt die Blöcke blocks (Dateifolge, je mit den Kommentaren direkt darüber) vor den Block before (dessen
  Kommentare darüber bleiben bei ihm) oder ans Ende der Datei (before nil). Vor, zwischen und hinter den Blöcken steht
  je eine Leerzeile. Alle Änderungen über das Journal: Rückgängig gibt den Text Byte für Byte zurück. Liefert true
  oder nil und den Grund."
  (let [moving {}]
    (each [_ entity (ipairs blocks)] (tset moving entity true))
    (if (= (length blocks) 0) (values nil "nichts zu verschieben")
        (and before (. moving before)) (values nil (.. before.key " wird selbst verschoben"))
        (let [groups []]
          (each [_ entity (ipairs blocks)]
            (let [first (leading-comments document (index-of document entity.line) nil)
                  last (block-end document entity)]
              (table.insert groups (fcollect [i first last] (. document.lines i)))))
          ;; Von hinten herausnehmen: Die Stellen der vorderen Blöcke bleiben dabei gleich.
          (for [g (length blocks) 1 -1]
            (let [entity (. blocks g)]
              (cut-lines document (leading-comments document (index-of document entity.line) nil)
                         (block-end document entity))))
          (let [lines document.lines
                at (if before (leading-comments document (index-of document before.line) nil) (+ (length lines) 1))
                previous (. lines (- at 1))
                following (. lines at)
                records []]
            (each [index group (ipairs groups)]
              (when (or (> index 1) (and previous (not= previous.kind :blank)))
                (table.insert records (blank-line document)))
              (each [_ line (ipairs group)]
                ;; Die bisher letzte Zeile der Datei hatte womöglich keinen Zeilenwechsel; mitten im Text braucht sie
                ;; einen (insert-lines nimmt ihn der neuen letzten wieder, wenn die Blöcke ans Ende kommen).
                (when (= line.ending "") (jput line :ending document.ending))
                (table.insert records line)))
            (when (and following (not= following.kind :blank)) (table.insert records (blank-line document)))
            (insert-lines document at records))
          (for [i (length document.entities) 1 -1]
            (when (. moving (. document.entities i)) (jremove document.entities i)))
          (var position (+ (length document.entities) 1))
          (when before
            (each [index other (ipairs document.entities)]
              (when (= other before) (set position index))))
          (each [offset entity (ipairs blocks)]
            (jinsert document.entities (+ position offset -1) entity))
          true))))

(fn new-id [document draw]
  "Eine neue Kennung, die in der Datei noch nicht vorkommt; draw liefert je Aufruf eine ganze Zahl von 0 bis
  2^24 - 1 (zweimal je Kennung). Woher der Zufall kommt, entscheidet der Aufrufer (der Editor: echter Zufall, weil
  mehrere Sitzungen nebeneinander anlegen)."
  (var found nil)
  (for [_ 1 100 &until found]
    (let [high (draw)
          low (draw)]
      (assert (and (finite? high) (finite? low) (= high (math.floor high)) (= low (math.floor low)) (>= high 0)
                   (>= low 0) (< high 16777216) (< low 16777216))
              "new-id: draw liefert keine ganze Zahl von 0 bis 2^24 - 1")
      (let [id (string.format "%06x%06x" high low)]
        (when (not (. document.by-key id)) (set found id)))))
  found)

;;; Verweise auf Dateien

(fn split-asset [text]
  "Pfad und Knoten eines Verweises (\"a.glb#Tor\" -> \"a.glb\" \"#Tor\"; ohne Knoten der Pfad und \"\")."
  (let [hash (text:find "#" 1 true)]
    (if hash (values (text:sub 1 (- hash 1)) (text:sub hash)) (values text ""))))

(fn asset-kind [component key]
  "Die Art der Datei (model, scene, image, heightmap), wenn das Feld key der Komponente ein Asset ist, sonst nil.
  Spielkomponenten ohne Schema kennen keine Art."
  (let [field (if component.game
                  (and (ct.schema-of component.name) (ct.field-of component.name key))
                  (cv.field-of component.name key))]
    (and field (= field.type :asset) (or field.asset "asset"))))

(fn scan-references [found component entity target wanted? line]
  (each [_ field (ipairs component.fields)]
    (let [text field.text
          kind (asset-kind component field.key)]
      (when (= (type text) :string)
        (let [(path node) (split-asset text)]
          (when (or (and kind (or (not wanted?) (wanted? path))) (and wanted? (not kind) (wanted? path)))
            (table.insert found {:kind (if kind :asset :loose) :asset kind : path : node :entity entity.key
                                 :component component.name :field field.key : target
                                 : line})))))))

(fn references [document wanted?]
  "Alle Verweise der Datei auf andere Dateien, in Dateifolge: Zeilen import (:import), prefab (:prefab) und Felder der
  Art asset (:asset, mit :asset als Art der Datei), jeweils mit :path (ohne #Knoten), :node (\"#Knoten\" oder \"\"),
  :line und :entity (Kennung des Blocks), bei Feldern :component, :field und in override :target. Mit wanted? (Funktion
  Pfad -> Wahrheitswert) nur die, deren Pfad passt; dann kommen auch Felder ohne Art (Spielkomponenten ohne Schema,
  extras) als :loose dazu, deren Text so ein Pfad ist."
  (let [found []]
    (each [_ entry (ipairs document.imports)]
      (when (or (not wanted?) (wanted? entry.path))
        (table.insert found {:kind :import :path entry.path :node "" :line entry.line.number})))
    (each [_ entity (ipairs document.entities)]
      (when (and entity.prefab (or (not wanted?) (wanted? entity.prefab.path)))
        (table.insert found {:kind :prefab :path entity.prefab.path :node "" :entity entity.key
                             :line entity.prefab.line.number}))
      (each [_ component (ipairs entity.components)]
        (scan-references found component entity nil wanted? component.line.number))
      (each [_ override (ipairs entity.overrides)]
        (scan-references found override.component entity override.target wanted? override.line.number)))
    found))

(fn set-path-line [line path]
  "Schreibt den Pfad (das zweite Wort) einer Zeile import oder prefab neu; Einrückung und Kommentar am Ende bleiben."
  (let [(indent tokens tail) (lex line.text)]
    (tset (. tokens 2) :raw (encode path))
    (jput line :text (join-line indent tokens tail))))

(fn path-problem [path]
  (if (not (and (= (type path) :string) (not= path ""))) "Pfad fehlt"
      (control? path) "Steuerzeichen im Pfad"
      nil))

(fn set-import [document old new]
  "Ändert den Pfad der Zeile import old in new (nur diese Zeile). Liefert den Eintrag oder nil und den Grund."
  (let [problem (path-problem new)]
    (var entry nil)
    (var twin nil)
    (each [_ candidate (ipairs document.imports)]
      (when (= candidate.path old) (set entry candidate))
      (when (= candidate.path new) (set twin candidate)))
    (if problem (values nil problem)
        (not entry) (values nil (.. "import " old " steht nicht in der Datei"))
        (and twin (not= twin entry)) (values nil (.. "import " new " steht schon in Zeile " twin.line.number))
        (do
          (jput entry :path new)
          (set-path-line entry.line new)
          entry))))

(fn set-prefab [document entity new]
  "Ändert den Pfad der Zeile prefab im Block der Entity (nur diese Zeile). Liefert die Entity oder nil und den Grund."
  (let [problem (path-problem new)]
    (if problem (values nil problem)
        (not entity.prefab) (values nil (.. entity.key " ist kein Exemplar (keine Zeile prefab)"))
        (do
          (jput entity.prefab :path new)
          (set-path-line entity.prefab.line new)
          entity))))

(fn add-prefab [document entity path]
  "Macht einen Block mit Kennung zum Exemplar („Als Vorlage speichern“): eine Zeile prefab ans Ende des
  Blocks; der Rest des Blocks bleibt. Liefert die Entity oder nil und den Grund (nichts geändert)."
  (let [problem (path-problem path)]
    (if problem (values nil problem)
        entity.node (values nil "prefab nur in Entitäten mit Kennung, nicht an @Knoten")
        entity.prefab (values nil (.. entity.key " ist schon ein Exemplar (Zeile prefab)"))
        (let [indent (or (block-indent document entity) "  ")
              ;; Neue Zeilen haben keine Nummer; Meldungen über die Vorlage nennen die des Kopfs.
              line {:kind :prefab :owner entity : indent :tail "" :ending document.ending
                    :number (and entity.line entity.line.number)
                    :text (.. indent "prefab " (encode path))}]
          (insert-lines document (+ (block-end document entity) 1) [line])
          (jput entity :prefab {: path : line})
          entity))))

(fn entity-references [entity]
  "Die Werte der Feldart entity eines Blocks (parent, scatter.ground, Felder der Spielkomponenten): Liste
  {:component :field :value}. Für das Herauslösen eines Teilbaums als Vorlage."
  (let [found []]
    (each [_ component (ipairs entity.components)]
      (each [_ name (ipairs (entity-fields component))]
        (let [text (. component.values name)]
          (when (= (type text) :string)
            (table.insert found {:component component.name :field name :value text})))))
    found))

(fn component-values [component]
  "Alle Felder einer Komponente der Engine mit Vorgaben (Kopie, cv.complete); für eine Spielkomponente die Texte."
  (if component.game component.texts (cv.complete component.name component.values)))

{: read-scene : read-scene-file : write-scene : entity-of : set-field : reset-field : add-component
 : remove-component : set-name : add-entity : remove-entity : remove-node : restore-node : node-entity : new-id
 : component-values : format-number : limits : scene-version : id-problem : id? : override-of : inner-removed
 : set-override : reset-override : remove-inner : restore-inner : references : set-import : set-prefab : split-asset
 : add-prefab : entity-references : single-component : descendants : move-blocks : behind : referrers}
