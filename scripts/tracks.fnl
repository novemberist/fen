;; Verläufe: feste TSV-Spalten step entity series field kind value (Fassung 1).
;; start nimmt einen relativen Namen unter build/, follow eine Entity oder ein Struct und eine Liste von Feldern.
;; measure nimmt eine vorab angelegte Funktion (thing field -> skalar), record schreibt einen einzelnen Wert.
;; Kein Schritt legt Tabellen oder Closures an. Text wird mit \t, \n, \r, \\ maskiert, Zahlen mit 17 Stellen.
;; Ohne start oder --track geschieht nichts. Die Datei wird am Laufende geschlossen.
(local engine (require :engine))
(local entries [])
(local cli-entries [])
(local handles (engine.raw.engine_entity_handles))
(local capacity (engine.entity-capacity))
(var output nil)
(var rows 0)
(var automatic true)

(fn escaped [text]
  (do
    (var text (tostring text))
    (set text (text:gsub "\\" "\\\\"))
    (set text (text:gsub "\t" "\\t"))
    (set text (text:gsub "\n" "\\n"))
    (set text (text:gsub "\r" "\\r"))
    text))

(fn enabled? [] "Ob eine Verlaufdatei offen ist." (not= output nil))

(fn record [series entity field value kind]
  "Schreibt einen skalaren Wert zum aktuellen Schritt; ohne offene Datei keine Wirkung."
  (when output
    (let [value-type (type value)]
      (var text "")
      (var tag (or kind value-type))
      (if (= value-type :number)
          (do
            (var number value)
            (when (= number 0) (set number 0))
            (set text (string.format "%.17g" number)))
          (= value nil) (set tag :missing)
          (or (= value-type :string) (= value-type :boolean)) (set text (escaped value))
          (error "tracks.record erwartet Zahl, Text, Wahrheitswert oder nil"))
      (assert (output:write (engine.step-number) "\t" (or entity -1) "\t" (escaped series) "\t" (escaped field)
                            "\t" tag "\t" text "\n"))
      (set rows (+ rows 1)))))

(fn note [...]
  "Diagnoseereignis; der Wortlaut steht im Feld detail."
  (when output
    (var text "")
    (for [i 1 (select "#" ...)]
      (when (> i 1) (set text (.. text "\t")))
      (set text (.. text (tostring (select i ...)))))
    (record :diagnostic -1 :detail text :event)))

(fn stop []
  "Schließt die Datei; genau eine Zusammenfassung pro Erfassung."
  (when output
    (assert (output:close))
    (set output nil)
    (engine.raw.engine_tracks_enable false)
    (print (.. "Verlauf: " rows " Werte geschrieben"))))

(fn start [name all?]
  "Öffnet build/name. Ohne eigene Auswahl alle Entities; false unterdrückt diese automatische Auswahl."
  (assert (and (= (type name) :string) (not= name "") (not (name:find "[^%w%._%-/]"))
               (not (name:find ".." 1 true)) (not= (name:sub 1 1) "/")) "tracks.start: ungültiger Dateiname")
  (stop)
  ;; Unter der Schreibwurzel (engine_paths).
  (let [path (.. (or (?. package.loaded :engine_paths :root) "build/") name)
        directory (path:match "^(.*)/[^/]*$")]
    (os.execute (.. "mkdir -p '" directory "'"))
    (set output (assert (io.open path :w)))
    (assert (output:write "# engine-tracks 1\nstep\tentity\tseries\tfield\tkind\tvalue\n")))
  (set rows 0)
  (set automatic (and (not= all? false) (= (length entries) 0)))
  (engine.raw.engine_tracks_enable true)
  name)

(fn field-value [thing key]
  (when (= (type thing) :table)
    (let [meta (getmetatable thing)
          kind (and meta (rawget meta :struct-type))]
      (if kind
          (let [index (. kind.slots key)] (and index (rawget thing index)))
          (. thing key)))))

(fn entity-of [thing]
  (if (= (type thing) :number) thing (field-value thing :entity)))

(fn read-field [thing field parts]
  (let [entity (entity-of thing)
        slot (and entity (engine.slot entity))]
    (if (= field :x) (and slot (. engine.position-x slot))
        (= field :y) (and slot (. engine.position-y slot))
        (= field :z) (and slot (. engine.position-z slot))
        (= field :vx) (and slot (. engine.velocity-x slot))
        (= field :vy) (and slot (. engine.velocity-y slot))
        (= field :vz) (and slot (. engine.velocity-z slot))
        (= field :rx) (and slot (. engine.rotation-x slot))
        (= field :ry) (and slot (. engine.rotation-y slot))
        (= field :rz) (and slot (. engine.rotation-z slot))
        (do
          (var value thing)
          (each [_ key (ipairs parts)]
            (when (not= value nil) (set value (field-value value key))))
          value))))

(fn follow [name thing fields]
  "Wählt Felder einer Entity/eines Structs: x/y/z, vx/vy/vz, rx/ry/rz oder Feldpfade wie mind.state."
  (each [_ field (ipairs fields)]
    (let [parts []]
      (each [key (field:gmatch "[^.]+")]
        (table.insert parts key))
      (table.insert entries {: name : thing : field : parts})))
  (set automatic false)
  thing)

(fn select-entity [entity fields-text]
  "Auswahl der Hauptprogrammoption --track-select: Kennung und kommagetrennte Orts-/Tempo-/Drehfelder."
  (let [fields []
        first (+ (length entries) 1)]
    (each [field (fields-text:gmatch "[^,]+")]
      (assert (or (= field :x) (= field :y) (= field :z) (= field :vx) (= field :vy) (= field :vz)
                  (= field :rx) (= field :ry) (= field :rz)) "--track-select: unbekanntes Feld")
      (table.insert fields field))
    (assert (> (length fields) 0) "--track-select: Felder fehlen")
    (follow (.. "entity-" entity) entity fields)
    (for [index first (length entries)]
      (table.insert cli-entries (. entries index)))))

(fn measure [name reader fields thing]
  "Wählt skalare Maße: reader(thing, field), einmal angelegt; fields ist eine vorab angelegte Liste."
  (each [_ field (ipairs fields)]
    (table.insert entries {: name : thing : field : reader}))
  (set automatic false))

(fn clear []
  "Vergisst die Auswahl, ohne die Datei zu schließen; folgt danach keinen Entities automatisch."
  (engine.empty-table entries)
  (engine.empty-table cli-entries)
  (set automatic false))

(fn reset-selection []
  "Vergisst Skriptauswahlen, behält die CLI-Auswahl und erlaubt sonst die automatische Auswahl."
  (engine.empty-table entries)
  (each [_ entry (ipairs cli-entries)] (table.insert entries entry))
  (set automatic (= (length entries) 0)))

(fn capture []
  (when output
    (each [_ entry (ipairs entries)]
      (var value nil)
      (if entry.reader
          (set value (entry.reader entry.thing entry.field))
          (set value (read-field entry.thing entry.field entry.parts)))
      (record entry.name (entity-of entry.thing) entry.field value))
    (when automatic
      (for [slot 0 (- capacity 1)]
        (let [entity (. handles slot)]
          (when (>= entity 0)
            (record :entity entity :x (. engine.position-x slot))
            (record :entity entity :y (. engine.position-y slot))
            (record :entity entity :z (. engine.position-z slot))
            (record :entity entity :vx (. engine.velocity-x slot))
            (record :entity entity :vy (. engine.velocity-y slot))
            (record :entity entity :vz (. engine.velocity-z slot))))))))

(fn sample []
  "Erfasst den Schritt; ein fehlerhafter Reader schließt ab und meldet sich nur einmal."
  (when output
    (let [(ok message) (pcall capture)]
      (when (not ok)
        (engine.raw.engine_tracks_enable false)
        (output:close)
        (set output nil)
        (error message 0)))))

(tset _G :engine_tracks_step sample)
(tset _G :engine_tracks_stop stop)
{: start : stop : enabled? : follow : select-entity : measure : record : note : clear : reset-selection : sample}
