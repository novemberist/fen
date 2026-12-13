;; Verhalten an Entities: Eine Datei nach dem Komponentennamen liefert eine Tabelle von Funktionen, die Engine
;; ruft sie für jede Entity mit dieser Datei, ohne Code im Spielskript. Wie ein Skript an einem Node bei Godot oder ein
;; MonoBehaviour bei Unity; die Felder deklariert das Makro component, sie stehen in der Szene.
;;
;;   (import-macros {: component} :types-macros)
;;   (local {: Thing} (require :things))
;;   (component TorZone Thing "Öffnet beim Betreten ein Tor."
;;     [tor :entity nil "Das Tor"]
;;     [besuche :runtime "Wie oft betreten"])          ; je Entity eigen, steht nie in einer Datei
;;   {:ready (fn [self scene] (set self.besuche 0))    ; einmal, wenn die ganze Szene steht
;;    :update (fn [self dt] nil)                       ; je Schritt (1/60 s), nach dem update des Spielskripts
;;    :enter (fn [self who] nil)                       ; Zone an derselben Entity: who kam herein (zones.fnl, watch)
;;    :leave (fn [self who] nil)                       ; … ging hinaus
;;    :touch (fn [self other] nil)}                    ; je Schritt, solange die Berührungskugeln sich überlappen
;;
;; Haken der Schichten an derselben Entity (zusammensetzen statt beerben): (moved self mover event) aus movers,
;; (arrived self npc) aus npcs. Eine Schicht liefert sie mit (deliver entity name …); eigene Schichten eines Spiels
;; melden weitere mit (add-hook name) an.
;;
;; self ist das konkrete Exemplar der Komponente, self.entity ihre Kennung. who und other sind das Thing der
;; anderen Entity, sonst ihre Kennung; (by-key self schlüssel) löst ein Feld der Art entity in der Szene des Skripts auf.
;;
;; Pause eines Spiels (engine.set-paused true): update, touch, enter, leave und die Schichten (Mover, Npc, effect,
;; Wegnetz folgen) ruhen; ready läuft. Zonenereignisse kommen nach dem Fortsetzen, genau einmal (die Engine ordnet in
;; der Pause niemanden neu ein).
;;
;; Fehler: Ein Fehler in einer dieser Funktionen legt nur dieses Skript an dieser Entity still, bis zum nächsten Laden
;; (F5); die Meldung nennt Datei, Zeile, Funktion und Entity. Andere Entities und das Spiel laufen weiter.
;; F5: Die Dateien werden im ersten Schritt nach dem Laden neu gelesen, self bleibt mit allen Werten, ready kommt nicht
;; noch einmal. Der Editor führt Skripte nicht aus (set-editing).
(local engine (require :engine))
(local things (require :things))
(local entity-audio (require :entity_audio))
(local ct (require :component_types))
(local types (require :types))
(local {: sorted-keys} (require :keys))
(local {: thing-of} things)


;; Die Haken stehen in component_types (eine Quelle für Laufzeit und Editor: eine Art mit Haken ist ein Verhalten
;; und darf mehrfach stehen).
(local HOOKS ct.hooks)

;; Überlebt F5, nicht das Weltleeren (außer files, errors, along, always und in-pause): instances in Anlegefolge,
;; by-entity, zones nach Nummer der Zone, pending wartet auf ready. files nach Komponentenname: {:path :hooks :component :problem}.
(local registry (or (rawget _G :__engine-entity-scripts)
                    (let [fresh {:instances [] :by-entity {} :zones {} :pending [] :files {} :along {} :along-order []
                                 :always {} :always-order [] :in-pause {} :errors {} :repeats 0 :waiting [] :layouts {} :editing false :holes false}]
                      (rawset _G :__engine-entity-scripts fresh)
                      fresh)))

;; always (step-always) kam nach dem ersten Laden dazu: ein Stand von davor (F5) bekommt es hier.
(when (not registry.always)
  (set registry.always {})
  (set registry.always-order []))
(when (not registry.in-pause) (set registry.in-pause {}))
;; claimed: Schichten, deren öffentlichen Schritt ein Spielskript seit dem letzten Weltleeren selbst gerufen hat (claim);
;; ihr Selbstlauf über Zeilen einer Szene ruht. F5 behält es, das Weltleeren (ein neues Level) gibt den Schritt der
;; Engine zurück. claimed-ever: je gerufen, über den ganzen Lauf (step-along der Mover schreitet auch Mover aus dem Code).
(when (not registry.claimed) (set registry.claimed {}))
(when (not registry.claimed-ever) (set registry.claimed-ever {}))
;; steps zählt die Schritte von step; claimed-at nennt je Schicht den Schritt ihres letzten claim. Ein Spiel, das im
;; update erst selbst schreitet und dann die Welt leert (Laden), verliert den Anspruch, hat aber in diesem Schritt
;; schon geschritten: Der Selbstlauf lässt den Schritt dann aus (nie doppelt). Überleben F5 und Weltleeren.
(when (not registry.steps) (set registry.steps 0))
(when (not registry.claimed-at) (set registry.claimed-at {}))
;; always-later: Läufer, die während der Läufer angemeldet wurden (stepping), kommen danach in die Folge.
(when (not registry.always-later) (set registry.always-later []))
(set registry.stepping false)
;; Läufer früherer Namen aus einem Stand von davor (F5): sie liefen sonst doppelt.
(each [_ old (ipairs [:movers-alone :npcs-alone :items-alone])]
  (when (. registry.always old)
    (tset registry.always old nil)
    (for [index (length registry.always-order) 1 -1]
      (when (= (. registry.always-order index) old) (table.remove registry.always-order index)))))

;; Ein zweites Mal geladenes Modul heißt: F5. Die Dateien lesen wir im nächsten Schritt nach, wenn das Spielskript steht.
(when registry.started (set registry.stale true))
(set registry.started true)

(fn empty [list]
  (for [index (length list) 1 -1] (tset list index nil)))

(engine.on-clear :entity-scripts
                 (fn []
                   (empty registry.instances)
                   (empty registry.pending)
                   (set registry.by-entity {})
                   (set registry.zones {})
                   ;; Ein neues Level: Wer weiter selbst schreitet, ruft step-npcs/step-movers gleich wieder (claim).
                   (set registry.claimed {})))

(fn set-editing [on]
  "Im Editor: Szenen stellen auf, aber Skripte laufen nicht (der Editor führt Skripte des Spiels nicht aus)."
  (set registry.editing (and on true)))

(fn running? [] (not registry.editing))

;;; Dateien

(local files (require :behavior_files))

(fn file-for [name] (files.file-for name))

(fn module-of [path]
  (path:match "([^/]+)%.fnl$"))

(fn require-script [name]
  (let [handler (rawget _G :engine_error_handler)]
    (var ok nil)
    (var result nil)
    (if handler
        (set (ok result) (xpcall require handler name))
        (set (ok result) (pcall require name)))
    (values ok result)))

(fn module-stem [origin]
  "Der Modulname einer Quelldatei (ohne .fnl/.lua), sonst der letzte Pfadteil."
  (and origin (or (origin:match "([^/]+)%.fnl$") (origin:match "([^/]+)%.lua$") (origin:match "([^/]+)$"))))

(fn loaded-origin [name]
  "Woher das schon geladene Modul stammt: der von diesem Lader gemerkte Projektpfad, sonst die Quelle einer seiner
  Funktionen (debug). nil, wenn sich das nicht feststellen lässt."
  (or (and registry.module-paths (. registry.module-paths name))
      (let [module (. package.loaded name)]
        (when (= (type module) :table)
          (var found nil)
          (each [_ value (pairs module) &until found]
            (when (= (type value) :function)
              (let [info (debug.getinfo value "S")]
                (when (and info info.source (= (info.source:sub 1 1) "@"))
                  (set found (info.source:sub 2))))))
          found))))

(fn loaded-from-file? [name path]
  "Ob das schon geladene Modul aus der Verhaltensdatei dieses Namens stammt (Pfadvergleich). Ist der
  Ursprung nicht feststellbar, gilt die gefundene Datei als Quelle: Sie ist die einzige dieses Namens im Projekt,
  und der Lader lädt sie."
  (let [recorded (and registry.module-paths (. registry.module-paths name))
        origin (or recorded (loaded-origin name))]
    (if recorded
        (= recorded path)
        (if origin
            (= (module-stem origin) (and path (path:match "([^/]+)%.fnl$")))
            (not= nil path)))))

(fn has-hooks? [result]
  "Ob die Tabelle einen Haken aus ct.hooks mit einer Funktion nennt (dieselbe Liste wie der Editor, eine Quelle der
  Hakennamen). Ein Schlüssel mit anderem Wert ist kein Verhalten ({:update false} ist eine Datenart)."
  (accumulate [found false key value (pairs result) &until found]
    (and (= (type key) :string) (. HOOKS key) (= (type value) :function))))

(fn only-functions? [result]
  "Ob die Tabelle nicht leer ist und nur Funktionen unter Namen trägt: So sieht eine Hakentabelle aus, auch wenn jeder
  Name vertippt ist ({:arived (fn …)}). Eine Datenart liefert keine Tabelle dieser Form."
  (and (not= nil (next result))
       (accumulate [only true key value (pairs result) &until (not only)]
         (and (= (type key) :string) (= (type value) :function)))))

(fn distance [a b]
  "Wie viele Zeichen einzufügen, zu löschen oder zu ersetzen sind (Levenshtein); nur beim Laden gerufen."
  (var row (fcollect [j 0 (length b)] j))
  (for [i 1 (length a)]
    (let [next-row [i]]
      (for [j 1 (length b)]
        (tset next-row (+ j 1)
              (math.min (+ (. row (+ j 1)) 1) (+ (. next-row j) 1)
                        (+ (. row j) (if (= (a:sub i i) (b:sub j j)) 0 1)))))
      (set row next-row)))
  (. row (+ (length b) 1)))

(fn nearest-hook [name]
  "Der angemeldete Haken mit dem kleinsten Abstand zu name (bei Gleichstand der erste nach dem Alphabet), oder nil."
  (var best nil)
  (var least math.huge)
  (each [_ known (ipairs (sorted-keys HOOKS))]
    (let [d (distance name known)]
      (when (< d least) (set best known) (set least d))))
  (when (and best (<= least (math.max 2 (math.floor (/ (length name) 3))))) best))

(fn hooks-problem [result]
  "Warum das Ergebnis einer Skriptdatei keine Tabelle von Funktionen ist, oder nil."
  (if (not= (type result) :table)
      (.. "die Datei liefert keine Tabelle (" (type result) "), sondern muss mit {:update (fn [self dt] …)} enden")
      (do
        (var problem nil)
        (each [_ key (ipairs (sorted-keys result)) &until problem]
          (if (not (. HOOKS key))
              (let [near (and (= (type key) :string) (nearest-hook key))]
                (set problem (.. (tostring key) " gibt es nicht" (if near (.. ", gemeint ist wohl " near) "")
                                 " (" (table.concat (sorted-keys HOOKS) ", ") "; eigene meldet add-hook an)")))
              (not= (type (. result key)) :function) (set problem (.. (tostring key) " ist keine Funktion"))))
        problem)))

(fn remember-layout [name]
  "Merkt die Folge der Felder einer Art: Structs liegen nach Stellen im Speicher."
  (let [the-type (types.find-type name)]
    (when (and the-type the-type.fields)
      (tset registry.layouts name (icollect [_ field (ipairs the-type.fields)] field)))))

(fn read-file [file where]
  "Lädt die gefundene Datei. Die Art darf ein eingebundenes anderes Modul erklären."
  (set file.hooks nil)
  (set file.problem nil)
  (let [first? file.first
        _ (set file.first false)
        path file.path
        name (if path (module-of path) (files.stem-of file.component))
        directory (and path (path:match "^(.*)/[^/]+$"))
        resolved (and path (engine.asset-file path))
        add-directory (rawget _G :engine_add_script_directory)]
    (if (not path)
        (set file.problem (.. "kein Skript hat diesen Typ als Struct angelegt: " file.component
                             " (keine Datei " (files.stem-of file.component) ".fnl im Projekt)"))
        ;; Ein schon geladenes Modul ist nur dann eine Kollision, wenn es nicht aus dieser Verhaltensdatei stammt:
        ;; Hat das Spielskript oder ein anderes Verhalten das Modul per require geholt, läuft dieses Verhalten.
        (and first? (or (. files.LUA_MODULES name)
                        (and (. package.loaded name) (not (loaded-from-file? name path)))))
        (set file.problem (.. "der Name " name " verdeckt ein " (if (. files.LUA_MODULES name) "Lua-Standardmodul"
                                                                                   "schon geladenes Modul")
                             "; ein Verhalten braucht einen eigenen Namen"))
        (do
          ;; Der normale require-Weg merkt das Modul auch für F5. Verschachtelte Quellen ergänzen seinen Suchpfad.
          (when (and add-directory resolved)
            (local source-directory (resolved:match "^(.*)/[^/]+$"))
            (set registry.paths (or registry.paths {}))
            (when (not (. registry.paths source-directory))
              (add-directory source-directory)
              (tset registry.paths source-directory true)))
          (when (and (not add-directory) (engine.game-directory) directory)
            (let [pattern (.. "build/" (engine.game-directory) "/" directory "/?.lua;")]
              (when (not (package.path:find pattern 1 true)) (set package.path (.. pattern package.path)))))
          (let [(ok result) (require-script name)]
            ;; Für F5 und eine spätere Kollisionsprüfung: dieser Lader hat den Namen aus diesem Projektpfad geladen.
            (when ok
              (set registry.module-paths (or registry.module-paths {}))
              (tset registry.module-paths name path))
            (if (not ok) (set file.problem (: (tostring result) :match "^[^\n]*"))
                (not (types.find-type file.component))
                (set file.problem (.. "kein Skript hat diesen Typ als Struct angelegt: " file.component
                                     " (erwartet in " path ")"))
                (and (= (type result) :table) (has-hooks? result))
                (let [problem (hooks-problem result)]
                  (if problem (set file.problem problem)
                      (do (set file.hooks result)
                          (tset (ct.members file.component) :multiple true)
                          (when (not (. registry.layouts file.component)) (remember-layout file.component)))))
                ;; Nur Funktionen und kein bekannter Haken: jeder Name vertippt; eine Datenart sähe anders aus.
                (and (= (type result) :table) (only-functions? result))
                (set file.problem (hooks-problem result)))))))
  (when file.problem
    (print (.. "Skript " (or file.path file.component) (if where (.. " (" where ")") "") ": " file.problem))
    (io.flush))
  file)

(fn file-of [name where path]
  (or (. registry.files name)
      (let [file {:path (or path (file-for name)) :component name :first true}]
        (tset registry.files name file)
        (read-file file where))))

(fn behavior? [name]
  (let [file (. registry.files name)] (and file (or file.hooks file.problem) true)))

(fn has-game-component? [document]
  "Ob die Szene überhaupt eine Spielkomponente nennt; ohne sie lohnt keine Dateisuche."
  (var found false)
  (each [_ entity (ipairs document.entities) &until found]
    (each [_ component (ipairs (or entity.components [])) &until found]
      (when component.game (set found true)))
    (each [_ override (ipairs (or entity.overrides [])) &until found]
      (when override.component.game (set found true))))
  found)

(fn load-behaviors-of [document source]
  "Lädt jede benannte Art einmal; Spielskript und bereits bekannte reine Datentypen bleiben unangetastet."
  (var fresh false)
  (when (and (not registry.editing) (has-game-component? document))
    ;; Die Laufzeit schlägt über die gehaltene Tabelle nach (`file-for` ohne Pfadliste); fehlt eine genannte Datei
    ;; zum ersten Mal, bildet der Lader die Liste einmal neu.
    (let [main (or (files.game-script) (engine.project-setting "script"))]
      (each [_ entity (ipairs document.entities)]
        (let [components []]
          (each [_ component (ipairs entity.components)] (table.insert components component))
          (each [_ override (ipairs (or entity.overrides []))] (table.insert components override.component))
          (each [_ component (ipairs components)]
            (when component.game
              (let [name component.name
                    path (files.file-for name)
                    known (types.find-type name)
                    loaded (. registry.files name)]
                ;; Auch bekannte Arten prüfen die Dateisuche: F6 bemerkt Verschieben und neue Namenskonflikte.
                (when (and loaded path) (set loaded.path path))
                ;; Auch ein bekannter Typ darf Hooks aus einer dünnen Datei erhalten. Ein Projekt ohne
                ;; Spielskript (keine Zeile script) hat kein main, das ausgenommen wäre.
                (when (and (not loaded) (not (and main (= path main))) (or path (not known)))
                  (file-of name (.. "Szene " (or source "?")) path)
                  (set fresh true)))))))))
  fresh)

;;; Exemplare

(fn self-for [entity file node scene arrivals]
  "Fallback nach einem geheilten Ladefehler; regulär liefert die Szene das konkrete Exemplar."
  (or (ct.component-of entity file.component)
      (let [made (ct.add entity file.component {})]
        (when scene (ct.set-owner entity scene))
        (when arrivals (table.insert arrivals [made node]))
        made)))

(fn attach [entity name node scene arrivals own]
  "Hängt das Verhalten nach Komponentenname und konkretem Exemplar an."
  (when (not registry.editing)
    (let [file (file-of name (.. "Entity '" (tostring node.name) "'"))
          it {: entity :path file.path : file : scene :name node.name :key (or node.key node.name)
              :self own :gone false :failed false}
          list (or (. registry.by-entity entity) [])]
      (when file.hooks
        (set it.self (or own (self-for entity file node scene arrivals)))
        (table.insert registry.pending it))
      (table.insert registry.instances it)
      (table.insert list it)
      (tset registry.by-entity entity list)
      it)))

(fn keep [it entity node scene own]
  "F6: Das konkrete Exemplar bleibt mit seinem Zustand."
  (set it.scene scene)
  (set it.name node.name)
  (set it.self (or own it.self))
  it)

(fn detach [it]
  "Nimmt ein Verhalten ab; andere Verhalten derselben Entity oder Zone bleiben."
  (set it.gone true)
  (set registry.holes true))

(fn order-entity [entity ordered]
  "Nach F6: Hooks auch nach Umsortieren in der Zeilenfolge, übrige Entities behalten ihren Rang. Ohne Verhalten
  entsteht kein Eintrag (sonst eine leere Liste je Szene-Entity)."
  (when (> (length ordered) 0)
    (var first (+ (length registry.instances) 1))
    (for [index (length registry.instances) 1 -1]
      (when (= (. registry.instances index :entity) entity)
        (set first index)
        (table.remove registry.instances index)))
    (for [index (length ordered) 1 -1] (table.insert registry.instances first (. ordered index)))
    (tset registry.by-entity entity ordered)))

(fn bind-zones [nodes]
  "Die Verhalten einer Zone empfangen Ereignisse in Zeilenfolge; eine Zone ohne Verhalten bekommt keinen Eintrag."
  (each [_ node (ipairs nodes)]
    (when (and node.zone-id (> (length (or node.behaviors [])) 0))
      (tset registry.zones node.zone-id node.behaviors))))

(fn by-key [self key]
  "Löst eine Dateikennung in der Szene des Komponentenbesitzers auf."
  (let [scene (and self key (ct.owner-of self.entity))]
    (and scene (. scene.by-id key))))

;;; Fehler

(fn first-line [text]
  (or (text:match "^[^\n]*") text))

(fn note-error [it hook problem]
  "Legt das Skript an dieser Entity still und merkt die Meldung für das Ende des Schritts (dann gibt sie die Engine aus
  wie jeden Skriptfehler); dieselbe Stelle an weiteren Entities wird nur gezählt."
  (set it.failed true)
  (let [text (tostring problem)
        key (.. it.path "\0" hook "\0" (first-line text))]
    (if (. registry.errors key)
        (set registry.repeats (+ registry.repeats 1))
        (do
          (tset registry.errors key true)
          (table.insert registry.waiting
                        (.. "Skript " it.path ", " hook " der Entity '" (tostring it.name) "' (" (tostring it.key) "), ruht dort bis"
                            " zum nächsten Laden: " text))))))

(fn call-hook [it name hook a b c]
  (let [handler (rawget _G :engine_error_handler)]
    (var ok nil)
    (var problem nil)
    (if handler
        (set (ok problem) (xpcall hook handler it.self a b c))
        (set (ok problem) (pcall hook it.self a b c)))
    (when (not ok) (note-error it name problem))))

(fn live? [it]
  "Ob das Skript noch gerufen wird: Eine entfernte Entity ruft es nicht mehr; das gilt auch für ein gescheitertes
  Exemplar und eines, dessen Datei sich nicht laden ließ (dessen Träger wird dabei abgeräumt). Ein Exemplar ohne
  Zustand oder mit Ladefehler, dessen Träger noch lebt, ruht dagegen bis F5."
  (if (not (engine.alive? it.entity))
      (do (detach it) false)
      (and (not it.gone) (not it.failed) it.self it.file.hooks true)))

(fn run-ready []
  "Ruft ready für neu angehängte Skripte: nachdem die ganze Szene steht (und arrive durch ist)."
  (when (> (length registry.pending) 0)
    (let [waiting registry.pending]
      (set registry.pending [])
      (each [_ it (ipairs waiting)]
        (let [hook (and it.file.hooks it.file.hooks.ready)]
          (when (and hook (live? it)) (call-hook it :ready hook it.scene)))))))

;;; Schritt

(fn fill-defaults [it]
  "Ein neues Feld nach F5 bekommt seine Vorgabe; alle anderen behalten ihre Werte."
  (let [schema (and it.self (ct.schema-of (. (types.type-of it.self) :name)))
        full (and schema (ct.complete schema.name {}))]
    (when schema
      (each [_ field (ipairs schema.fields)]
        (when (= (. it.self field.name) nil)
          (tset it.self field.name (. full field.name)))))))

(fn same-layout? [a b]
  (and (= (length a) (length b))
       (accumulate [same true index field (ipairs a) &until (not same)] (= field (. b index)))))

(fn move-fields [name]
  "Hat F5 Felder eingefügt oder umgestellt, ziehen die Werte bestehender Komponenten nach ihrem Namen um: Sonst läge der
  Wert eines Felds danach unter dem Namen seines Nachbarn."
  (let [before (. registry.layouts name)
        the-type (types.find-type name)]
    (when (and before the-type the-type.fields (not (same-layout? before the-type.fields)))
      (let [list (ct.members name)]
        (for [index 1 list.count]
          (let [item (. list index)]
            (when item
              (let [values-by-name {}]
                (each [slot field (ipairs before)] (tset values-by-name field (rawget item slot)))
                (for [slot 1 (math.max (length before) (length the-type.fields))] (rawset item slot nil))
                (each [slot field (ipairs the-type.fields)] (rawset item slot (. values-by-name field)))))))))
    (remember-layout name)))

(fn reload-all []
  "Nach F5: Dateien neu lesen, Pfade neu auflösen (eine verschobene Datei wird gefunden), stillgelegte Skripte
  dürfen wieder, ein Skript ohne Zustand (die Datei ging nicht) bekommt jetzt einen und sein ready."
  (set registry.stale false)
  ;; Die gehaltene Dateiliste neu bilden; danach je Art den Pfad aus derselben Tabelle nachschlagen.
  (files.refresh)
  (each [_ name (ipairs (sorted-keys registry.files))]
    (let [file (. registry.files name)
          found (files.file-for name)]
      (when found
        (set file.path found)
        (each [_ it (ipairs registry.instances)]
          (when (= it.file file) (set it.path found))))))
  (each [_ path (ipairs (sorted-keys registry.files))]
    (let [file (. registry.files path)
          before file.component]
      (read-file file)
      (when before (move-fields before))
      (when (and file.component (not= before file.component)) (remember-layout file.component))))
  (each [_ it (ipairs registry.instances)]
    (set it.failed false)
    (when (and (not it.gone) it.file.hooks (engine.alive? it.entity))
      (let [before it.self]
        (set it.self (or it.self (self-for it.entity it.file it it.scene nil)))
        (when (not before) (table.insert registry.pending it)))
      (fill-defaults it))))

(fn deliver-zones []
  (for [index 0 (- (engine.zone-event-count) 1)]
    (let [entity (. engine.zone-events (* 3 index))
          list (. registry.zones (. engine.zone-events (+ (* 3 index) 1)))]
      (when list
        (each [_ it (ipairs list)]
          (when (live? it)
            (let [enter? (= (. engine.zone-events (+ (* 3 index) 2)) 1)
                  hook (if enter? it.file.hooks.enter it.file.hooks.leave)]
              (when hook (call-hook it (if enter? :enter :leave) hook (or (thing-of entity) entity))))))))))

(fn touch-side [entity other]
  (let [list (. registry.by-entity entity)]
    (when list
      (each [_ it (ipairs list)]
        (when (and (live? it) it.file.hooks.touch)
          (call-hook it :touch it.file.hooks.touch (or (thing-of other) other)))))))

(fn deliver-touches []
  (for [index 0 (- (engine.contact-count) 1)]
    (let [a (. engine.contact-a index)
          b (. engine.contact-b index)]
      (touch-side a b)
      (touch-side b a))))

(fn run-updates [dt]
  ;; Was dabei dazukommt, läuft ab dem nächsten Schritt; was entfernt wird, kommt nicht mehr dran.
  (for [index 1 (length registry.instances)]
    (let [it (. registry.instances index)]
      (when it
        (when (live? it)
          (let [hook it.file.hooks.update]
            (when hook (call-hook it :update hook dt))))))))

(fn sweep []
  "Schließt die Lücken entfernter Skripte, in Folge."
  (let [list registry.instances]
    (var kept 0)
    (for [index 1 (length list)]
      (let [it (. list index)]
        (when (not it.gone)
          (set kept (+ kept 1))
          (tset list kept it))))
    (for [index (length list) (+ kept 1) -1] (tset list index nil))
    (each [entity own (pairs registry.by-entity)]
      (for [index (length own) 1 -1] (when (. own index :gone) (table.remove own index)))
      (when (= (length own) 0) (tset registry.by-entity entity nil)))
    (each [zone own (pairs registry.zones)]
      (for [index (length own) 1 -1] (when (. own index :gone) (table.remove own index)))
      (when (= (length own) 0) (tset registry.zones zone nil)))
    (set registry.holes false)))

;; Feste Folge der Selbstläufer der mitgelieferten Komponenten: Mover (Träger vor den Getragenen; so stehen Npc auf
;; einer Plattform auf dem Stand des Schritts), Npc, navigation, effect, timeline (nach Spielfigur und Mover, damit
;; ihre Kamera gilt), Graphen aus Szenen (nach den Zeitleisten: ein Streifen mit slot= stößt sein Einmal an, dann
;; rückt der Graph vor wie nach einem Spielskript), gleich welche Schicht zuerst geladen wurde; danach alle übrigen in
;; der Folge ihrer Anmeldung (eigene Schichten). Ohne feste Folge hinge sie davon ab, ob ein Spiel npcs vor movers lädt.
(local SHIPPED-ORDER {:movers 1 :npcs 2 :navigation 3 :entity-effects 4 :timelines 5 :animation-graphs 6})

(fn insert-runner [name]
  "Stellt den Läufer name in die Folge: mit Rang (SHIPPED-ORDER) vor den ersten ohne oder mit größerem Rang, sonst ans Ende."
  (let [rank (. SHIPPED-ORDER name)
        order registry.always-order]
    (if rank
        (do
          (var at (+ (length order) 1))
          (each [index other (ipairs order) &until (<= at (length order))]
            (let [other-rank (. SHIPPED-ORDER other)]
              (when (or (not other-rank) (> other-rank rank)) (set at index))))
          (table.insert order at name))
        (table.insert order name))))

(fn step [dt]
  "Ein Schritt aller Skripte; ruft die Engine nach dem update des Spielskripts. Liefert die gesammelten Meldungen als
  Text, oder nil: So gibt sie die Engine aus wie jeden Skriptfehler (auch in den Editor, der ein Spiel einbettet)."
  ;; Pause eines Spiels: ready ja (Godot: _ready auch in der Pause), alles Übrige an Entities nicht; von den
  ;; Selbstläufern nur die mit in-pause (Gespräche). Klänge der Komponente audio stehen.
  (set registry.steps (+ registry.steps 1))
  (let [halted (engine.paused?)]
    ;; Klänge der Komponente audio laufen auch ohne Skript an einer Entity: Ihr Schritt gehört in denselben Schritt.
    (entity-audio.step halted)
    (when registry.stale (reload-all))
    (when (> (length registry.instances) 0)
      (run-ready)
      (when (not halted)
        (deliver-zones)
        (deliver-touches)
        (run-updates dt)
        (each [_ name (ipairs registry.along-order)]
          ((. registry.along name) dt)))
      (when registry.holes (sweep)))
    (set registry.stepping true)
    (each [_ name (ipairs registry.always-order)]
      (when (or (not halted) (. registry.in-pause name))
        ((. registry.always name) dt)))
    (set registry.stepping false)
    (when (> (length registry.always-later) 0)
      (each [_ name (ipairs registry.always-later)] (insert-runner name))
      (empty registry.always-later)))
  (when (> (length registry.waiting) 0)
    (let [text (table.concat registry.waiting "\n")]
      (empty registry.waiting)
      text)))

(fn step-always [name each-step options]
  "Läuft je Schritt mit, auch ohne Skripte an Entities, nach allem Übrigen dieses Schritts: Schichten, die ohne Aufruf
  im Spielskript schreiten (Gespräche samt Abfolgen und Sprechern). In der Pause eines Spiels ruht der Läufer,
  außer mit {:in-pause true} (nur intern: Gespräche, die ein Spiel während der Pause führt). Ein Name ersetzt seine
  frühere Anmeldung samt dieser Angabe. Die Läufer der mitgelieferten Komponenten stehen in fester Folge vorn
  (SHIPPED-ORDER)."
  (when (not (. registry.always name))
    ;; Während die Läufer laufen (eine Schicht wird erst in einem Läufer geladen), kommt der neue erst danach in die
    ;; Folge: Ein Einfügen vorn ließe den laufenden im selben Schritt noch einmal laufen.
    (if registry.stepping
        (table.insert registry.always-later name)
        (insert-runner name)))
  (tset registry.always name each-step)
  (tset registry.in-pause name (and options options.in-pause true)))

(fn claim [name]
  "Ein Spielskript ruft den öffentlichen Schritt der Schicht name selbst (step-movers, step-npcs, step-timelines,
  step-animation-graphs): Ihr Selbstlauf ruht von da an bis zum nächsten Weltleeren, auch über F5 und Schritte ohne
  Aufruf (ein eigenes Pausenmenü), nie doppelt. Nach dem Weltleeren schreitet die Engine die Zeilen des neuen Levels
  wieder selbst, bis das Spiel erneut ruft; im Schritt des Aufrufs selbst nie (Laden nach dem eigenen Schritt)."
  ;; Der Aufruf kommt im update vor step: Der Schritt, in dem die Läufer laufen, ist der nächste.
  (tset registry.claimed-at name (+ registry.steps 1))
  (tset registry.claimed name true)
  (tset registry.claimed-ever name true))

(fn claimed? [name]
  "Ob ein Spielskript den Schritt der Schicht name seit dem letzten Weltleeren selbst gerufen hat."
  (= (. registry.claimed name) true))

(fn claimed-ever? [name]
  "Ob ein Spielskript den Schritt der Schicht name in diesem Lauf je selbst gerufen hat (auch vor einem Weltleeren)."
  (= (. registry.claimed-ever name) true))

(fn self-step [name each-step]
  "Selbstlauf einer mitgelieferten Schicht (Mover, Npc, Zeitleiste, Graph aus einer Szene): ein Läufer wie
  step-always, der je Schritt each-step ruft, solange kein Spielskript seit dem letzten Weltleeren den öffentlichen
  Schritt der Schicht gerufen hat (claim name), es nicht in diesem Schritt tat und kein Editor läuft. Ob es etwas zu
  schreiten gibt, prüft each-step selbst."
  (step-always name (fn [dt] (when (and (not (. registry.claimed name)) (not= (. registry.claimed-at name) registry.steps)
                                        (running?))
                               (each-step dt)))))

(fn step-along [name each-step]
  "Läuft je Schritt mit, sobald es Skripte an Entities gibt: Schichten, die ein Spielskript sonst in update ruft
  (movers: step-movers), damit eine Szene ohne Code im Spielskript läuft."
  (when (not (. registry.along name)) (table.insert registry.along-order name))
  (tset registry.along name each-step))

(fn add-hook [name]
  "Meldet einen Haken an, den eine Schicht an die Verhalten einer Entity liefert (deliver): Eine Verhaltensdatei darf
  ihn danach in ihrer Tabelle nennen. Die Haken der mitgelieferten Schichten (moved, arrived, timeline-marker) stehen
  schon in component_types; add-hook ist für eigene Schichten eines Spiels. Vor dem Laden der Verhaltensdateien rufen,
  die ihn nennen (oben in der Schicht, die sie per require holen). Liefert den Namen."
  (when (or (not= (type name) :string) (not (name:match "^[a-z][a-z0-9-]*$")))
    (error (.. "add-hook: Ein Haken heißt klein mit Buchstaben, Ziffern und -, bekommen: " (tostring name)) 2))
  (tset HOOKS name true)
  name)

(fn deliver [entity name a b c]
  "Ruft den Haken name an allen Verhalten der Entity (Kennung oder Thing) in Zeilenfolge, mit self und bis zu drei
  Werten; ein Fehler legt nur das betroffene Verhalten still wie bei update. Ohne Verhalten an der Entity kostet es ein
  Nachschlagen und legt nichts an. Ein nicht angemeldeter Name ist ein Fehler (add-hook)."
  (when (not (. HOOKS name))
    (error (.. "deliver: Der Haken " (tostring name) " ist nicht angemeldet (add-hook)") 2))
  (let [list (. registry.by-entity (if (= (type entity) :table) entity.entity entity))]
    (when list
      ;; Zählschleife über die Länge beim Eintritt: Was ein Haken anhängt, bekommt dieses Ereignis nicht mehr.
      (for [index 1 (length list)]
        (let [it (. list index)]
          (when (and it (live? it))
            (let [hook (. it.file.hooks name)]
              (when hook (call-hook it name hook a b c)))))))))

(fn note-unheard [entity name instead why]
  "Ein Verhalten an der Entity nennt den Haken name, aber nicht instead, den diese Schicht hier ruft: einmal je Datei
  ein Hinweis (kein Skriptfehler; das Verhalten läuft weiter). Für Ereignisse, die zwei Schichten verschieden
  liefern (eine Tür meldet :arrived im Haken moved, nie als Haken arrived)."
  (let [list (. registry.by-entity (if (= (type entity) :table) entity.entity entity))]
    (when list
      (each [_ it (ipairs list)]
        (let [hooks (and (live? it) it.file.hooks)
              key (.. (tostring it.path) "\0unheard\0" name)]
          (when (and hooks (. hooks name) (not (. hooks instead)) (not (. registry.errors key)))
            (tset registry.errors key true)
            (print (.. "Skript " (tostring it.path) ": " name " kommt an der Entity '" (tostring it.name) "' nie; " why))
            (io.flush)))))))

(fn errors-report []
  (when (> registry.repeats 0)
    (print (.. "Skriptfehler: dieselbe Stelle an " registry.repeats " weiteren Entities (dort ebenso stillgelegt)"))
    (set registry.repeats 0)))

(rawset _G :engine_entity_scripts_step step)
(rawset _G :engine_entity_scripts_report errors-report)

{: file-for : behavior? : set-editing : running? : load-behaviors-of : attach : keep : detach : order-entity : bind-zones : by-key : run-ready
 : step : step-along : step-always : self-step : claim : claimed? : claimed-ever? : add-hook : deliver : note-unheard}
