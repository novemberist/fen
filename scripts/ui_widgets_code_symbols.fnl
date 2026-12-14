;; Code-Hilfe im Skripteditor: Namen einer Fennel-Datei aus den Teilen des Lexers, ohne Übersetzung und ohne Engine.
;; Liefert den Index, aus dem Hinweisfenster (ui_widgets_code_hover) und Vorschlagsliste (ui_widgets_code_complete)
;; schöpfen, die Vorschläge samt Rangfolge und den Leser der Datentabelle der Skript-Funktionen (dieselbe Tabelle wie
;; Hilfe → Skript-Funktionen im Editor).
;;
;;   (local symbols (require :ui_widgets_code_symbols))
;;   (local index (symbols.index text lines))      ; lines: editor.tokens.lines (FennelLine mit Teilen)
;;   index.definitions  ; Name -> {:kind :line :args :doc :fields} der obersten Ebene
;;   index.bound        ; Name -> true: irgendwo als Parameter, let, each … oder lokal gebunden
;;   index.headers      ; eigener Name -> {:layer :export} aus (local {: name} (require :schicht))
;;   index.aliases      ; Name -> Modul aus (local m (require :modul))
;;   index.words        ; Name -> Zahl der Vorkommen (Namen und Rufe)
;;   (symbols.prefix-at text caret)                ; Namensanfang links der Marke: Text, erstes Byte (ab 0)
;;   (symbols.candidates index prefix sources)     ; Vorschläge in Rangfolge
;;   (symbols.read-table path resolve)             ; {:entries [...] :by-name {}} der Datentabelle, einmal je Pfad
;;
;; Der Index ist eine Näherung (der Lexer wertet nicht aus): Er erkennt Definitionen an ihrer Form, nicht an Fennels
;; Bindung. Wer exakt wissen will, ob ein Name einer Schicht gehört, nimmt ui_widgets_code_origin (Übersetzung).

;; Zeichen eines Fennel-Namens (wie ui_widgets_code_origin): alles außer Leerraum und Trennzeichen.
(local NAME-BYTE "[^%s%(%)%[%]{}\"';,`~@]")

;; Kopf einer Form -> Art der Definition, die ihr nächster Name einführt.
(local DEFINERS {"fn" :function "lambda" :function "λ" :function "macro" :macro "local" :local "var" :var
                 "global" :global "component" :component "struct" :struct "mutable-struct" :struct
                 "abstract" :type "generic" :generic "method" :method})
;; Formen, deren erster Vektor Namen bindet.
(local BINDERS {"let" true "each" true "for" true "icollect" true "collect" true "accumulate" true
                "with-open" true "faccumulate" true "fcollect" true "when-let" true "if-let" true})
(local NAME-ROLES {:name true :call true :constant true})
;; Bindungsvektoren mit Paaren aus Ziel und Wert; Formen mit Mustern.
(local PAIRED {"let" true "with-open" true "when-let" true "if-let" true})
(local PATTERNS {"case" true "match" true "case-try" true "match-try" true})
(local OPEN {"(" ")" "[" "]" "{" "}"})

;; Wörter, die nie als Vorschlag aus der Datei zählen (Werte, keine Namen).
(local NOT-WORDS {"nil" true "true" true "false" true "..." true "&" true "_" true "&as" true})

(fn whitespace? [value] (not= nil (value:match "^%s+$")))

(fn closes? [value opening]
  "Ob ein Teil eines Texts mit dem Anführungszeichen endet (nicht maskiert); der öffnende Teil braucht zwei Zeichen."
  (let [size (length value)]
    (and (= (value:sub size size) "\"")
         (if opening (> size 1) true)
         (not= (value:sub (- size 1) (- size 1)) "\\"))))

(fn stream [lines]
  "Die Teile aller Zeilen ohne Leerraum: [{:value :role :line :start}] (start: erstes Byte im Text, ab 0). Ein
  mehrzeiliger Text wird ein Teil."
  (let [out []]
    (var open-string nil)
    (each [index line (ipairs lines)]
      (var at (or line.start 0))
      (each [_ token (ipairs (or line.tokens []))]
        (let [value token.value]
          (if (and open-string (= token.role :string) (= at (or line.start 0)))
              (do (set open-string.value (.. open-string.value "\n" value))
                  (set open-string.stop (+ at (length value)))
                  (when (closes? value false) (set open-string nil)))
              (and (= token.role :plain) (whitespace? value))
              nil
              (let [entry {:value value :role token.role :line index :start at :stop (+ at (length value))
                           ;; Klammer am Zeilenanfang: Beginn einer Form der obersten Ebene (Fennel-Stil)
                           :top (and (= value "(") (= token.role :bracket) (= at (or line.start 0)))}]
                (table.insert out entry)
                (set open-string (when (and (= token.role :string) (not (closes? value true))) entry)))))
        (set at (+ at (length token.value)))))
    out))

(fn closing [items from]
  "Stelle der Klammer, die die Klammer bei from schließt; eine offene Form endet vor der nächsten Form der obersten
  Ebene (Klammer am Zeilenanfang) oder am Ende."
  (let [wanted (. OPEN (. items from :value))]
    (var depth 0)
    (var found nil)
    (for [index from (length items) &until found]
      (let [value (. items index :value)
            role (. items index :role)]
        (when (and (> index from) (. items index :top)) (set found (- index 1)))
        (when (and (not found) (= role :bracket))
          (if (. OPEN value) (set depth (+ depth 1))
              (do (set depth (- depth 1))
                  (when (and (= depth 0) (= value wanted)) (set found index)))))))
    (or found (length items))))

(fn name-token? [item]
  (and item (. NAME-ROLES item.role) (not (. NOT-WORDS item.value))))

(fn module-of [item]
  "Modulname aus :modul oder \"modul\"."
  (when item
    (if (= item.role :keyword) (item.value:sub 2)
        (= item.role :string) (item.value:match "^\"(.*)\"$")
        nil)))

(fn require-at [items at]
  "Modul, wenn bei at die Form (require :modul) steht; sonst nil."
  (let [open (. items at)
        head (. items (+ at 1))]
    (when (and open (= open.value "(") head (= head.value "require"))
      (module-of (. items (+ at 2))))))

(fn unquote-string [value]
  (let [inner (or (value:match "^\"(.*)\"$") (value:match "^\"(.*)$") value)]
    (-> inner (: :gsub "\\n" "\n") (: :gsub "\\\"" "\"") (: :gsub "\\\\" "\\"))))

(fn mark-all [result items from to]
  "Jeder Name zwischen from und to ist gebunden (Ziel einer Bindung, Muster)."
  (for [index from to]
    (let [item (. items index)]
      (when (name-token? item) (tset result.bound item.value true)))))

(fn children [items from to]
  "Die direkten Kinder zwischen from und to: je Kind [erstes letztes]."
  (let [out []]
    (var index from)
    (while (<= index to)
      (let [item (. items index)
            last (if (and (= item.role :bracket) (. OPEN item.value)) (math.min to (closing items index)) index)]
        (table.insert out [index last])
        (set index (+ last 1))))
    out))

(fn bind-vector [result items open-at head]
  "Bindungsvektor einer Form bei open-at (das [): let und Verwandte binden jedes zweite Kind (Ziele samt Zerlegung und
  Mehrfachwerten (a b)), each und Sammler alle Kinder außer dem letzten (Iterator), for das erste."
  (let [stop (closing items open-at)
        parts (children items (+ open-at 1) (- stop 1))
        pairs? (. PAIRED head)]
    (each [index [first last] (ipairs parts)]
      (when (if pairs? (= 1 (% index 2))
                (= head "for") (= index 1)
                (< index (length parts)))
        (mark-all result items first last)))))

(fn bind-patterns [result items open-at]
  "case, match, case-try, match-try: Muster (nach dem Ausdruck jedes zweite Kind) binden ihre Namen."
  (let [stop (closing items open-at)
        parts (children items (+ open-at 2) (- stop 1))]
    (each [index [first last] (ipairs parts)]
      (when (and (> index 1) (= 0 (% index 2)))
        (mark-all result items first last)))))

(fn mark-bound [result items from to]
  "Jeder Name zwischen from und to, der nicht in einer runden Klammer steht, ist gebunden (Vektor, Zerlegung)."
  (var round 0)
  (for [index from to]
    (let [item (. items index)]
      (if (and (= item.role :bracket) (= item.value "(")) (set round (+ round 1))
          (and (= item.role :bracket) (= item.value ")")) (set round (- round 1))
          (and (= round 0) (name-token? item)) (tset result.bound item.value true)))))

(fn destructure [result items open-at depth]
  "(local {: a :b c} wert): Namen in der Zerlegung; aus einer Standardschicht oder einem Alias davon ein Kopf, sonst
  gebunden. Liefert die Stelle hinter der Zerlegung."
  (let [stop (closing items open-at)
        value-at (+ stop 1)
        module (or (require-at items value-at)
                   (let [item (. items value-at)] (and item (name-token? item) (. result.aliases item.value))))]
    (if (and module (= depth 0) (= (. items open-at :value) "{"))
        (do
          (var index (+ open-at 1))
          (while (< index stop)
            (let [item (. items index)
                  after (. items (+ index 1))]
              (if (and (= item.value ":") (name-token? after))
                  (do (tset result.headers after.value {:layer module :export after.value}) (set index (+ index 2)))
                  (and (= item.role :keyword) (name-token? after))
                  (do (tset result.headers after.value {:layer module :export (item.value:sub 2)})
                      (set index (+ index 2)))
                  (set index (+ index 1))))))
        (mark-bound result items (+ open-at 1) (- stop 1)))
    stop))

(fn vector-names [items open-at]
  "Erste Namen der Vektoren, die direkt in der Form bei open-at stehen (Felder einer Komponente)."
  (let [stop (closing items open-at)
        fields []]
    (var depth 0)
    (for [index (+ open-at 1) (- stop 1)]
      (let [item (. items index)]
        (when (= item.role :bracket)
          (if (. OPEN item.value)
              (do (set depth (+ depth 1))
                  (when (and (= depth 1) (= item.value "[") (name-token? (. items (+ index 1))))
                    (table.insert fields (. items (+ index 1) :value))))
              (set depth (- depth 1))))))
    fields))

(fn define [result items text open-at head-at depth]
  "Eine Definitionsform (fn, local, component …) bei open-at: trägt Definition, Parameter und Kopf ein."
  (let [kind (. DEFINERS (. items head-at :value))
        next-item (. items (+ head-at 1))]
    (if (and next-item (= next-item.role :bracket) (= next-item.value "(")
             (or (= kind :local) (= kind :var) (= kind :global)))
        ;; (local (a b) (values 1 2)): Mehrfachwerte
        (mark-all result items (+ head-at 2) (- (closing items (+ head-at 1)) 1))
        (and next-item (= next-item.role :bracket) (or (= next-item.value "{") (= next-item.value "[")))
        ;; Zerlegung (local {: a} …) oder namenlose Funktion (fn [x] …)
        (if (or (= kind :local) (= kind :var) (= kind :global))
            (destructure result items (+ head-at 1) depth)
            (let [stop (closing items (+ head-at 1))] (mark-bound result items (+ head-at 2) (- stop 1))))
        (name-token? next-item)
        (let [name next-item.value
              definition {:kind kind :line next-item.line :start next-item.start}]
          ;; Wert eines local: (require :modul) macht den Namen zum Alias des Moduls.
          (let [module (require-at items (+ head-at 2))]
            (when (and module (or (= kind :local) (= kind :var))) (tset result.aliases name module)))
          ;; Argumentvektor: direkt hinter dem Namen (fn, macro) oder hinter einem Obertyp (struct Name Parent [..]).
          (var vector-at nil)
          (for [index (+ head-at 2) (math.min (+ head-at 4) (length items)) &until (not= vector-at nil)]
            (let [item (. items index)]
              (if (and (= item.role :bracket) (= item.value "[")) (set vector-at index)
                  (not (name-token? item)) (set vector-at false))))
          (when (and vector-at (not= kind :local) (not= kind :var) (not= kind :global) (not= kind :component))
            (let [stop (closing items vector-at)]
              (set definition.args (-> (text:sub (+ (. items vector-at :start) 1) (. items stop :stop))
                                       (: :gsub "%s+" " ")))
              (when (or (= kind :function) (= kind :macro) (= kind :method) (= kind :generic))
                (mark-bound result items (+ vector-at 1) (- stop 1)))
              (when (= kind :struct)
                (set definition.fields (fcollect [index (+ vector-at 1) (- stop 1)]
                                         (let [item (. items index)] (when (name-token? item) item.value)))))
              ;; Docstring: bei fn und Verwandten nur mit Rumpf dahinter (sonst ist der Text der Wert); bei struct
              ;; und mutable-struct ist der Text direkt vor ) die Beschreibung (wie in der Datentabelle; ein leerer
              ;; Text beschreibt nichts).
              (let [doc (. items (+ stop 1))
                    after (. items (+ stop 2))
                    last? (or (= after nil) (= after.value ")"))]
                (when (and doc (= doc.role :string) (if (= kind :struct) (and after (= after.value ")")) (not last?)))
                  (let [value (unquote-string doc.value)]
                    (when (or (not= kind :struct) (not= value ""))
                      (set definition.doc value)))))))
          (when (= kind :component)
            ;; (component Name [Obertyp] ["Beschreibung"] … [feld :art …] …): Felder sind die ersten Namen der Vektoren.
            (set definition.fields (vector-names items open-at))
            (table.insert definition.fields 1 "entity")
            (for [index (+ head-at 2) (math.min (+ head-at 3) (length items))]
              (let [item (. items index)]
                (when (and (not definition.doc) (= item.role :string)) (set definition.doc (unquote-string item.value))))))
          (if (= depth 0)
              (when (= (. result.definitions name) nil) (tset result.definitions name definition))
              (tset result.bound name true))))))

(fn build-index [text lines]
  "Index einer Datei aus den Teilen des Lexers (siehe Kopf). Eine Näherung, im Zweifel gebunden."
  (let [items (stream lines)
        result {:definitions {} :bound {} :headers {} :aliases {} :words {}}]
    (var depth 0)
    (each [at item (ipairs items)]
      (when (and (. NAME-ROLES item.role) (not (. NOT-WORDS item.value)))
        (tset result.words item.value (+ 1 (or (. result.words item.value) 0))))
      ;; Eine Klammer am Zeilenanfang beginnt eine Form der obersten Ebene (Fennel-Stil): Beim Tippen ist oft eine
      ;; Form darüber noch offen, ohne diese Regel gälte der Rest der Datei als geschachtelt.
      (when item.top (set depth 0))
      (when (= item.role :bracket)
        (if (. OPEN item.value)
            (do
              (when (= item.value "(")
                (let [head (. items (+ at 1))]
                  (when head
                    (if (. DEFINERS head.value)
                        (define result items text at (+ at 1) depth)
                        (and (. BINDERS head.value) (. items (+ at 2)) (= (. items (+ at 2) :value) "["))
                        (bind-vector result items (+ at 2) head.value)
                        (. PATTERNS head.value)
                        (bind-patterns result items at)))))
              (set depth (+ depth 1)))
            (set depth (math.max 0 (- depth 1))))))
    result))

(fn prefix-at [text caret]
  "Der Name links der Marke bis zur Marke: Text und erstes Byte (ab 0); leerer Text, wenn davor kein Namenszeichen."
  (var low caret)
  (while (and (> low 0) (: (text:sub low low) :match NAME-BYTE)) (set low (- low 1)))
  (values (text:sub (+ low 1) caret) low))

;; --- Rangfolge ---

(fn score [candidate prefix]
  "Güte eines Kandidaten zum Präfix (größer ist besser), nil ohne Treffer: gleich, genau der Anfang, Anfang ohne
  Groß/Klein, zusammenhängend, verstreut (alle Zeichen in Folge, ab drei Zeichen)."
  (let [lower (string.lower candidate)
        wanted (string.lower prefix)]
    (if (= candidate prefix) 5000
        (= (candidate:sub 1 (length prefix)) prefix) 4000
        (= (lower:sub 1 (length wanted)) wanted) 3000
        (let [at (lower:find wanted 1 true)]
          (if at (- 2000 (math.min at 500))
              (do
                (var position 0)
                (var gaps 0)
                (var ok true)
                (for [index 1 (length wanted) &until (not ok)]
                  (let [found (lower:find (wanted:sub index index) (+ position 1) true)]
                    (if found
                        (do (when (> found (+ position 1)) (set gaps (+ gaps 1))) (set position found))
                        (set ok false))))
                ;; verstreut erst ab drei Zeichen (sonst ist die Liste fast nie leer)
                (when (and ok (>= (length wanted) 3) (= (lower:sub 1 1) (wanted:sub 1 1))) (- 1000 (* 20 gaps)))))))))

;; Herkunftsstufen: eigene Definitionen vor Namen der Datei vor Schichten vor Sonderformen.
(local RANK {:definition 1 :field 1 :word 2 :layer 3 :member 3 :module 3 :special 4})

(fn add [list seen item]
  (when (not (. seen item.insert))
    (tset seen item.insert true)
    (table.insert list item)))

(fn member-candidates [result index-data module field sources seen]
  "Vorschläge hinter einem Punkt: Einträge der Datentabelle unter dem Modul (things auch die von engine), Felder von
  Komponenten der Datei nach self., Wörter der Datei mit demselben Anfang."
  (let [owner (or (. index-data.aliases module) (. (or sources.modules {}) module) module)
        prefix (.. module ".")
        ;; things liefert die Funktionen von engine weiter; die Tabelle führt sie nur unter engine.
        modules (if (= owner "things") ["things" "engine"] [owner])
        functions sources.functions]
    (when functions
      (each [_ name (ipairs modules)]
        (each [_ entry (ipairs (or (. functions.by-module name) []))]
          (let [label (entry.name:sub (+ (length name) 2))]
            (when (not (label:find "." 1 true))
              (add result seen {:label label :insert (.. prefix label) :detail entry.module :kind :member
                                :entry entry}))))))
    (when (= module "self")
      (each [type-name definition (pairs index-data.definitions)]
        (each [_ name (ipairs (or definition.fields []))]
          (add result seen {:label name :insert (.. prefix name) :detail type-name :kind :field}))))
    (each [word count (pairs index-data.words)]
      (when (and (= (word:sub 1 (length prefix)) prefix) (not (: (word:sub (+ (length prefix) 1)) :find "." 1 true))
                 (> (length word) (length prefix)) (or (> count 1) (not= word (.. prefix field))))
        (add result seen {:label (word:sub (+ (length prefix) 1)) :insert word :kind :word})))
    result))

(fn plain-candidates [result index-data prefix sources seen]
  "Vorschläge ohne Punkt: eigene Definitionen, Namen der Datei (das eben getippte Wort zählt nur, wenn es noch einmal
  vorkommt), Namen der Standardschichten und Modultabellen, Sonderformen und Makros."
  (each [name definition (pairs index-data.definitions)]
    (add result seen {:label name :insert name :detail definition.kind :kind :definition :definition definition}))
  (each [word count (pairs index-data.words)]
    (when (and (or (> count 1) (not= word prefix)) (not (word:find "." 1 true)))
      ;; Ein Schichtname, den die Datei schon benutzt, steht unter den Namen der Datei, trägt aber seine Schicht.
      (let [layer (. (or sources.layers {}) word)]
        (add result seen (if layer {:label word :insert word :detail layer :kind :layer :layer layer :rank 2}
                             {:label word :insert word :kind :word})))))
  (each [name layer (pairs (or sources.layers {}))]
    (add result seen {:label name :insert name :detail layer :kind :layer :layer layer}))
  (each [name module (pairs (or sources.modules {}))]
    (add result seen {:label name :insert name :detail module :kind :module}))
  (each [name kind (pairs (or sources.specials {}))]
    (add result seen {:label name :insert name :detail kind :kind :special}))
  result)

(fn candidates [index-data prefix sources limit]
  "Vorschläge zum Präfix in Rangfolge: Güte (score), dann Herkunftsstufe, kürzerer Name, alphabetisch. Hinter einem
  Punkt (modul.feld) nur Felder. sources: {:layers Name -> Schicht :modules Name -> true :specials Name -> Art
  :functions (read-table)}; :modules ist Name der Modultabelle -> Modul. Höchstens limit Einträge (Vorgabe 50)."
  (let [(module field) (prefix:match "^(.+)%.([^%.]*)$")
        seen {}
        all (if module
                (member-candidates [] index-data module field sources seen)
                (plain-candidates [] index-data prefix sources seen))
        wanted (or field prefix)
        scored []]
    (each [_ item (ipairs all)]
      (let [value (if (= wanted "") 1 (score item.label wanted))]
        (when value
          (set item.score value)
          (table.insert scored item))))
    (table.sort scored (fn [a b]
                         (if (not= a.score b.score) (> a.score b.score)
                             (not= (or a.rank (. RANK a.kind)) (or b.rank (. RANK b.kind)))
                             (< (or a.rank (. RANK a.kind)) (or b.rank (. RANK b.kind)))
                             (not= (length a.label) (length b.label)) (< (length a.label) (length b.label))
                             (< a.insert b.insert))))
    (let [out []]
      (for [index 1 (math.min (length scored) (or limit 50))] (table.insert out (. scored index)))
      out)))

;; --- Datentabelle der Skript-Funktionen ---

(local fallback-cache {})

(fn table-cache []
  "Gelesene Tabellen je Pfad; mit Engine in engine.state (F5), ohne im Modul."
  (let [engine (. package.loaded :engine)
        state (and (= (type engine) :table) (rawget engine :state))]
    (if (= (type state) :table)
        (do (when (not state.code-assist-tables) (set state.code-assist-tables {}))
            state.code-assist-tables)
        fallback-cache)))

(fn parse-table [text]
  "Die Einträge der Datentabelle: je Zeile Name, Argumente, Modul, Quelle, Beschreibung (Tabulator)."
  (let [entries []
        by-name {}
        by-module {}]
    (each [line (text:gmatch "[^\n]+")]
      (let [(name args module source description) (line:match "^([^\t]*)\t([^\t]*)\t([^\t]*)\t([^\t]*)\t([^\t]*)$")]
        (when (and name (not= name ""))
          (let [entry {: name : args : module : source :description description}]
            (table.insert entries entry)
            (tset by-name name entry)
            (let [owner (or (name:match "^(.+)%.[^%.]+$") module)]
              (when (not (. by-module owner)) (tset by-module owner []))
              (table.insert (. by-module owner) entry))))))
    {: entries : by-name : by-module}))

(fn read-table [path resolve]
  "Die Datentabelle (build/editor/script_function_table.lua), einmal je Pfad gelesen; resolve findet den Pfad (engine.asset-file). Fehlt sie: leere Tabelle."
  (let [cache (table-cache)]
    (when (and path (= nil (. cache path)))
      (let [found (and resolve (resolve path))
            file (if (and found (not= found "")) found path)
            chunk (loadfile file)
            (ok text) (if chunk (pcall chunk) (values false nil))]
        (tset cache path (parse-table (if (and ok (= (type text) :string)) text "")))))
    (or (and path (. cache path)) (parse-table ""))))

(fn index-for [holder text lines]
  "Index des Texts, gemerkt in holder, solange der Text derselbe ist (ein Aufbau je Textstand)."
  (when (not (rawequal holder.index-text text))
    (set holder.index-text text)
    (set holder.index (build-index text lines)))
  holder.index)

(fn table-entry [functions module export]
  "Eintrag der Datentabelle für modul.name; things fällt auf engine zurück."
  (when functions
    (or (. functions.by-name (.. module "." export))
        (and (= module "things") (. functions.by-name (.. "engine." export))))))

(fn forget-table [path]
  "Für Drehbücher: liest die Tabelle beim nächsten Zugriff neu."
  (tset (table-cache) path nil))

{:index build-index : index-for : table-entry : prefix-at : candidates : score : read-table : parse-table : forget-table :NAME-BYTE NAME-BYTE
 :stream stream}
