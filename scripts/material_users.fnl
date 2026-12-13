;; Träger und Rückrufe der Materialdateien: Wer nach F6 und materials.reapply seinen on-reload bekommt, in welcher Folge
;; und in wie vielen Runden. Ohne Engine: materials.fnl reicht sie als host herein, {:engine :key-of (model-key) :layers
;; {Streuschicht Modell} :links {naher Platz ferner} :decal-path (Nummer eines Decals → Pfad seiner .material oder
;; nil)}. Die Menge nennt Modelle und Decal-Pfade.
(local MOST-ROUNDS 8)

;; Je äußerem Aufruf, was auf seine nächste Runde wartet (Tafel → laufende Nummer). Nicht in state: F5 kommt nie mitten
;; im Ruf. Ein Aufruf, dessen Koroutine in einem Haken anhält, zählt so lange nicht; schwach, damit einer, den niemand
;; fortsetzt, verschwindet. late: gemeldet, als kein Aufruf lief (ein inneres reapply, das erst später fortgesetzt wurde).
(local open-calls (setmetatable {} {:__mode "k"}))
(var serial 0)
(var late nil)

(fn nothing [] {:models {} :renewed {}})

(fn current []
  "Der zuletzt geöffnete äußere Aufruf, der nicht angehalten ist."
  (accumulate [found nil call number (pairs open-calls)]
    (let [status (if call.thread (coroutine.status call.thread) "running")]
      (if (and (or (= status "running") (= status "normal")) (> number (or (. open-calls (or found 0)) 0))) call found))))

(fn target []
  (or (current) late (do (set late (nothing)) late)))

(fn note-models [models]
  "Die Namen der geänderten Modelle, für die nächste Runde."
  (each [name (pairs models)] (tset (. (target) :models) name true)))

(fn note-renewed [instance]
  "Eine Szene, die ihrer Datei gefolgt ist: Ihr on-reload kommt ohne Modelle (alles neu einrichten)."
  (tset (. (target) :renewed) instance true))

(fn live-scenes [] (or (rawget _G :__engine-live-scenes) []))
(fn live-worlds [] (or (rawget _G :__engine-worlds) []))

(fn hook-of [item]
  (let [hook (?. item :options :on-reload)]
    (when (= (type hook) :function) hook)))

(fn listed? [live item]
  (accumulate [found false _ other (ipairs live) &until found] (= other item)))

(fn due-anyway? [world]
  "Ob die Welt wegen ihrer geänderten Datei im nächsten stream ohnehin gerufen wird."
  (let [version (?. package.loaded :worlds :world-version)]
    (and version (not= (version world) world.version))))

(fn widened [host models]
  "Die Plätze der Modelle und derer, die eines davon als Fernfassung haben, über die ganze Kette."
  (let [places {}
        nearer {}
        open []
        add (fn [key]
              (when (not (. places key))
                (tset places key true)
                (table.insert open key)))]
    (each [near far (pairs host.links)]
      (when (not (. nearer far)) (tset nearer far []))
      (table.insert (. nearer far) near))
    (each [name (pairs models)] (add (host.key-of name)))
    (while (> (length open) 0)
      (each [_ near (ipairs (or (. nearer (table.remove open)) []))] (add near)))
    places))

(fn carriers [host models]
  "Die obersten Szenen und Welten mit Haken, die eines der Modelle zeigen, als Menge. Eine Entity gehört ihrer Szene,
  ohne eigene der ihres nächsten Elternteils, das eine hat; ein Platzhalter der Ferne seiner Welt."
  (let [{: engine} host
        places (widened host models)
        holder-of (or (?. package.loaded :component_types :holder-of) (fn []))
        found {}
        tops {}
        far {}
        known {}]
    (var parents nil)
    (fn shown? [name]
      (when (= nil (. known name)) (tset known name (or (. places (host.key-of name)) false)))
      (. known name))
    (fn layer-shown? [layer]
      (let [name (and layer (. host.layers layer))]
        (and name (shown? name))))
    (fn enter [instance top]
      (tset tops instance top)
      (each [_ layer (ipairs (or instance.greenery []))]
        (when (layer-shown? layer) (tset found top true)))
      ;; Decals der Szene (Komponente decal) über die Datei ihres Materials; die Menge nennt sie wie Modelle.
      (each [_ id (ipairs (or instance.decals []))]
        (let [path (and host.decal-path (host.decal-path id))]
          (when (and path (shown? path)) (tset found top true))))
      (each [_ child (ipairs (or instance.children []))] (enter child top)))
    (fn parent-of [entity]
      (when (not parents)
        (set parents {})
        (each [child parent (string.gmatch (engine.attached-pairs) "(%-?%d+) (%-?%d+)")]
          (tset parents (tonumber child) (tonumber parent))))
      (. parents entity))
    (each [_ scene (ipairs (live-scenes))]
      (when (hook-of scene) (enter scene scene)))
    (each [_ world (ipairs (live-worlds))]
      (when (and (hook-of world) (not (due-anyway? world)))
        (tset tops world world)
        (when world.base (enter world.base world))
        (each [_ instance (pairs (or world.loaded {}))] (enter instance world))
        (each [_ plan (ipairs (or (?. world :greenery :plans) []))]
          (each [_ entry (ipairs (or plan.layers []))]
            (when (layer-shown? entry.layer) (tset found world true))))
        (each [_ placeholder (pairs (or world.far {}))] (tset far placeholder.entity world))))
    (when (next tops)
      (let [handles (engine.raw.engine_entity_handles)]
        (for [place 0 (- (engine.entity-capacity) 1)]
          (let [entity (. handles place)
                model (and (>= entity 0) (engine.entity-model entity))]
            (when (and model (shown? model))
              (let [holder (holder-of entity parent-of far)
                    top (and holder (. tops holder))]
                (when top (tset found top true))))))))
    found))

(fn guarded [what hook ...]
  (let [(ok cause) (xpcall hook debug.traceback ...)]
    (when (not ok) (print (.. "Skriptfehler in " what ": " (tostring cause))))))

(fn call-round [host batch]
  "Eine Runde: Die Liste steht vor dem ersten Ruf; gerufen wird, wer dann noch lebt."
  (let [list []
        found (if (next batch.models) (carriers host batch.models) {})]
    (each [_ live (ipairs [(live-scenes) (live-worlds)])]
      (each [_ item (ipairs live)]
        (when (or (. found item) (. batch.renewed item)) (table.insert list {: item : live}))))
    (each [_ {: item : live} (ipairs list)]
      (let [hook (and (listed? live item) (hook-of item))]
        (when hook
          (guarded (.. "on-reload (" (tostring item.path) ")") hook item
                   (when (not (. batch.renewed item)) batch.models)))))
    (let [own (?. package.loaded :materials :on-reload)]
      (when (and (next batch.models) (= (type own) :function))
        (guarded "materials.on-reload" own batch.models)))))

(fn call-rounds [host call]
  (var count 0)
  (while (or (next call.models) (next call.renewed))
    (let [batch {:models call.models :renewed call.renewed}]
      (set (call.models call.renewed) (values {} {}))
      (set count (+ count 1))
      (if (<= count MOST-ROUNDS) (call-round host batch)
          (print (.. "Materialdatei: on-reload ändert immer weiter; nach " MOST-ROUNDS " Runden wird keiner mehr gerufen"))))))

(fn open-call [host]
  "Öffnet die Warteschlange. Der Abschluss kann im selben Aufruf oder im Nachhaken von F6 folgen."
  (let [inner (current)
        call (or inner late (nothing))]
    (when (not inner)
      (set (late call.thread serial) (values nil (coroutine.running) (+ serial 1)))
      (tset open-calls call serial))
    (fn [action ...]
      (let [(ok cause) (pcall action ...)
            (called why) (if (not inner) (pcall call-rounds host call)
                             (and late (not (current))) (pcall (open-call host) (fn []))
                             true)]
        (when (not inner) (tset open-calls call nil))
        (when (not ok) (error cause 0))
        (when (not called) (error why 0))))))

(fn outer [host action ...]
  "Öffnet für action die Warteschlange und schließt sie vor der Rückgabe. Ein Wurf geht nach den Rufen weiter."
  ((open-call host) action ...))

{: outer : open-call : note-models : note-renewed}
