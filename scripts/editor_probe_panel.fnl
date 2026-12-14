;; Backen der Reflexionsproben aus dem Editor: eine Zeile „Backen“ im Inspektor der Komponente
;; reflection-probe, der Befehl „Licht backen“ im Menü Szene und der Stand des Würfels („Gebacken“, „Veraltet – neu
;; backen“, „Noch nicht gebacken“). Der Auftrag ist ein kopfloser Lauf derselben Engine (job-start, kein Embed, kein
;; GPU-Platz); ein Auftrag zur Zeit, Ausgabe in die Konsole, nach dem Ende „Proben neu lesen“ (bind-reflection-probes).
;; Ein schmutziges Dokument wird vorher gespeichert. Ein neues Dokument ohne Pfad lehnt ab. Ohne Entwicklungsmodus
;; (--release) gibt es keine Aufträge: Befehl und Knopf melden es, der Befehl ist ausgegraut.
;;
;;   (probe-ui.install callbacks {: message : update-inspector})   ; aus editor_scene.install
;;   (probe-ui.plan f data unit)                                  ; Abschnitt für ui_widgets_editor (:extra-plan)
;;   (probe-ui.mark f data unit)                                  ; Zeichen am Feld (field-mark)
;;   (probe-ui.run f unit)                                        ; Knopf und Befehl „Licht backen“
;;   (probe-ui.info record row)                                   ; Text der Zeile je Schritt
;;   (probe-ui.step f)                                            ; Ende des Auftrags abwarten
(local engine (require :engine))
(local {: t} (require :lang))
(local console-log (require :ui_widgets_editor_console))
(local scene-edit (require :scene_edit))
(local session-lib (require :editor_session))
(local model (require :ui_widgets_editor_model))
(local bindings (require :scene_bindings))
(local {: make-directories} (require :atomic_write))
(local slot (require :editor_job_slot))

;; Zeilen je Schritt; ein Lauf mit 32 Proben bei 128² kann Minuten dauern.
(local BAKE_LIMIT-MS (* 30 60 1000))
;; Ein Stopp, den die Engine abweist (job-stop liefert nil und Grund), wird nach dieser Zeit wiederholt.
(local STOP-RETRY-MS 1000)
;; Unter der Schreibwurzel statt build/: In einer Installation ist build/ schreibgeschützt.
(local LOG-FOLDER (.. (or (?. package.loaded :engine_paths :root) "build/") "tmp/bake"))

(var deps {})
(fn message [text] (deps.message text))
(fn update-inspector [f unit] (deps.update-inspector f unit))
(fn frame-state [] (deps.frame-state))
(fn log [f text]
  "Hängt eine Zeile an die Konsole und an die Sammlung, aus der ein Neubau sie nachspielt (wie der Editor es tut;
  hier ohne editor_app_state, das über editor_scene einen Ladekreis ergäbe)."
  (when f
    (let [text (tostring text)]
      (table.insert f.messages text)
      (when (> (length f.messages) 4096) (table.remove f.messages 1))
      (when f.console (console-log.append f.console text)))))

;; Stand je Pfad und Einheit, höchstens einmal je Schritt gelesen (die Würfeldatei und baked.txt liegen auf der Platte).
(local cache {:step -1 :values {}})

(fn now-ms [] (/ (engine.monotonic-ns) 1e6))

(fn probe-entry [data unit]
  "Die Komponentenzeile reflection-probe der Einheit, sonst nil (Kinder einer Vorlage und Knoten einer glb haben keine)."
  (let [(block inner) (model.block-of data unit)]
    (and block (not inner) (. block.by-component :reflection-probe))))

(fn entry-value [entry name default]
  (let [given (and entry entry.values (. entry.values name))]
    (if (= given nil) default given)))

(fn transform-values [data unit]
  "Lage, Drehung und Größe aus dem Dokument (Vorgaben wie die Komponente transform)."
  (let [(block _) (model.block-of data unit)
        entry (and block (. block.by-component :transform))
        fields (or (and entry entry.values) {})]
    [(or (. fields :position) [0 0 0]) (or (. fields :rotation) [0 0 0]) (or (. fields :scale) [1 1 1])]))

(fn instance-node [unit]
  "Der Knoten der aufgestellten Szene zur Kennung (Rahmen des Modells), sonst nil."
  (let [record (scene-edit.current)]
    (var found nil)
    (each [_ node (ipairs (or (and record record.instance record.instance.nodes) [])) &until found]
      (when (= node.key unit) (set found node)))
    found))

(fn probe-node-from-document [data unit entry found]
  (let [[position rotation scale] (transform-values data unit)
        node {:key unit :id unit :position position :rotation rotation :scale scale
              :bounds-half (or (and found found.bounds-half) [0.5 0.5 0.5])
              :properties {:reflection-probe true
                           :reflection-probe-offset (entry-value entry :offset [0 0 0])
                           :reflection-probe-blend (entry-value entry :blend 0.25)
                           :reflection-probe-weight (entry-value entry :weight 1)
                           :reflection-probe-resolution (entry-value entry :resolution 128)}}]
    (when (and found found.center found.position)
      (set node.bounds-center (or found.bounds-center [0 0 0]))
      (set node.center [(+ (. position 1) (- (. found.center 1) (. found.position 1)))
                        (+ (. position 2) (- (. found.center 2) (. found.position 2)))
                        (+ (. position 3) (- (. found.center 3) (. found.position 3)))]))
    node))

(fn probe-node [data unit entry]
  "Der Knoten, den der Bind zum Vergleichen mit baked.txt sieht. Steht die Probe in der aufgestellten Szene, ist es
  deren Knoten: Weltlage (auch unter versetzten Eltern; Das Dokument nennt die lokale Lage, baked.txt
  Weltkoordinaten) und Rahmen des Modells; die Szene folgt jedem Dokumentschritt, ungespeicherte Änderungen zählen
  also. Sonst Lage und Größe aus dem Dokument (Näherung ohne Eltern)."
  (let [found (instance-node unit)]
    (if (and found found.properties found.properties.reflection-probe)
        found
        (probe-node-from-document data unit entry found))))

(fn compute-status [f data unit]
  "Der Stand des Würfels dieser Probe (:current, :stale, :missing oder nil); ohne aufgestellte Szene nil."
  (when (probe-entry data unit)
    (let [record (scene-edit.current)
          path (and record record.path)]
      (when path
        (bindings.probe-bake-status path [(probe-node data unit (probe-entry data unit))] unit)))))

(fn status-of [f data unit]
  "compute-status mit Zwischenspeicher je Schritt; :none merkt sich „kein Stand“."
  (let [step (engine.raw.engine_step_number)]
    (when (not= step cache.step)
      (set cache.step step)
      (set cache.values {}))
    (let [key (.. (tostring (or (and (scene-edit.current) (. (scene-edit.current) :path)) "")) "|" (tostring unit))
          cached (. cache.values key)]
      (if cached
          (if (= cached :none) nil cached)
          (let [status (compute-status f data unit)]
            (tset cache.values key (or status :none))
            status)))))

(fn status-text [status]
  (case status
    :current (t :app.scene.probe_bake_status)
    :stale (t :app.scene.probe_bake_stale)
    :missing (t :app.scene.probe_bake_missing)
    _ ""))

(fn pending [] (or (. engine.state :editor-bake) nil))

(fn running? []
  "Läuft gerade der Backauftrag dieses Editors?"
  (and (pending) (slot.mine? :bake) (= (engine.job-state) :running)))

;;; Abschnitt und Zeichen im Inspektor

(fn plan [f data unit]
  "Der zusätzliche Abschnitt für den Inspektor: eine Zeile „Backen“ mit Stand, wenn die Entity die Komponente
  reflection-probe hat."
  (when (probe-entry data unit)
    [{:component "reflection-probe"
      :fields [{:name :bake :type :action :label (t :app.scene.probe_bake_label)
                :button (t :app.scene.probe_bake_button)
                :status (if (engine.eval-available?)
                            (status-text (status-of f data unit))
                            (t :app.scene.probe_bake_not_development))
                :hint (t :app.scene.probe_bake_hint)}]}]))

(fn mark [f data unit]
  "Das Zeichen am Feld: eine Warnung, solange der Würfel fehlt oder veraltet ist; sonst nil."
  (let [status (status-of f data unit)]
    (if (= status :stale) {:symbol "warning" :hint (t :app.scene.probe_bake_stale_hint)}
        (= status :missing) {:symbol "warning" :hint (t :app.scene.probe_bake_missing_hint)})))

;;; Auftrag

(fn log-path [path]
  (let [name (or (and (= (type path) :string) (path:match "([^/]+)%.[^./]+$")) "scene")]
    (.. LOG-FOLDER "/" (pick-values 1 (name:gsub "[^%w%-_]" "_")) ".log")))

(fn bake-arguments [project path record]
  "Der Backlauf als kopfloser Lauf des Hauptprogramms: --bake-light, wenn das erste Lichtgitter der Szene (Eigenschaft
  probes) gebacken wird (probes-mode weder off noch dynamic), --bake-reflections, wenn sie Reflexionsproben hat,
  --bake-lightmaps, wenn eine Entity Lichtkarten nennt (Komponente lightmaps; die Engine schreibt die Liste als
  lightmaps.lightmaps in deren Ordner, den der Editor anlegt); nil, wenn es nichts zu backen gibt. Ohne --script
  nimmt --bake-scene den Backeinstieg der Engine (ein scripts/bake_light.fnl des Projekts verdrängt ihn nicht)."
  (let [scene (if (= (path:sub 1 1) "/") path (.. project "/" path))
        nodes (or (and record.instance record.instance.nodes) [])
        grid-node (accumulate [first nil _ node (ipairs nodes) &until first] (and (?. node :properties :probes) node))
        mode (and grid-node (?. grid-node :properties :probes-mode))
        grid (and grid-node (not= mode "off") (not= mode "dynamic"))
        cubes (accumulate [found false _ node (ipairs nodes) &until found]
                (not= nil (?. node :properties :reflection-probe)))
        list (bindings.lightmaps-of nodes)
        maps (and list (= (list:match "[^/]+$") "lightmaps.lightmaps")
                  (.. project "/" (or (list:match "^(.*)/[^/]+$") ".")))
        arguments ["--headless" "--frames" "3" "--game" project "--bake-scene" scene]]
    (when grid
      (table.insert arguments "--bake-light")
      (table.insert arguments (.. (pick-values 1 (scene:gsub "%.[^./]*$" "")) ".probes")))
    (when cubes (table.insert arguments "--bake-reflections"))
    (when (and maps (make-directories maps))
      (table.insert arguments "--bake-lightmaps")
      (table.insert arguments maps))
    (when (or grid cubes maps) arguments)))

(fn save-scene [f entry]
  "Speichert die Szene, wenn sie schmutzig ist. true oder nil und der Grund."
  (if (or (not entry) (not (session-lib.dirty? entry)))
      true
      (let [(saved reason) (session-lib.save f.session entry)]
        (if saved
            (do (log f (t :app.frame.saved {:path (session-lib.path entry)})) true)
            (values nil (tostring reason))))))

(fn start [f unit]
  "Startet den Backlauf für die Szene der Einheit (Menü und Knopf). Melden statt scheitern."
  (let [record (scene-edit.current)
        path (and record record.path)
        entry (and path f.session (session-lib.find-entry f.session path))
        project (engine.workspace-directory)]
    (if
      (not (engine.eval-available?)) (message (t :app.scene.probe_bake_not_development))
      ;; Belegt ist der Platz auch, solange ein beendeter Auftrag (Export, Neues Projekt, Backen) sein Ergebnis noch
      ;; nicht abgeholt hat (editor_job_slot).
      (slot.busy?) (message (t :app.scene.probe_bake_busy))
      (not (and record path)) (message (t :app.scene.probe_bake_save_first))
      (not project) (message (t :app.scene.probe_bake_no_project))
      (let [(saved reason) (save-scene f entry)]
        (if (not saved)
            (message (t :app.scene.probe_bake_not_saved {:reason reason}))
            (let [(made folder-reason) (make-directories LOG-FOLDER)]
              (if (not made)
                  (message (t :app.scene.probe_bake_failed {:reason folder-reason}))
                  (let [(program cause) (engine.process-program)]
                    (if (not program)
                        (message (t :app.scene.probe_bake_failed {:reason (tostring cause)}))
                        (let [logpath (log-path path)
                              arguments (bake-arguments project path record)
                              (started start-cause) (if arguments
                                                        (engine.job-start program arguments logpath)
                                                        (values nil (t :app.scene.probe_bake_nothing)))]
                          (if started
                              (do (slot.claim :bake)
                                  (tset engine.state :editor-bake {:path path :document record.doc :project project :unit unit :log logpath
                                                                   :started (now-ms) :stopped false
                                                                   :step (engine.raw.engine_step_number)})
                                  (message (t :app.scene.probe_bake_running {:seconds 0})))
                              (message (t :app.scene.probe_bake_failed {:reason (tostring start-cause)})))))))))))))

(fn run [f unit]
  "Der Knopf im Inspektor und „Licht backen“ im Menü."
  (when ((. (require :editor_timeline_preview) :restore-now) f)
    (start f (or unit (and (scene-edit.current) (. (scene-edit.current) :selected))))))

(fn rebind [f p]
  "Proben neu lesen: die Tabelle der aufgestellten Szene neu binden und den Inspektor bauen. Die Würfel sind neu, ihre
  Signatur (Größe, Zeit in Sekunden) kann aber gleich sein: Der Bind liest deshalb erzwungen (:force) und merkt die
  neue Signatur am Exemplar. Nur, wenn die gebackene Szene noch vorn ist; der Inspektor zeigt dann
  deren jetzige Auswahl, nicht die beim Start."
  (let [record (scene-edit.current)
        nodes (and record record.instance record.instance.nodes)
        same (and record (= record.doc p.document) (= record.path p.path) (= (engine.workspace-directory) p.project))]
    (when (and same nodes (> (length nodes) 0))
      (bindings.bind-reflection-probes record.instance record.path nodes {:force true})
      ((. (require :scenes) :prepare-light) record.path nodes
       (and record.doc.data.imports (. record.doc.data.imports 1) (. record.doc.data.imports 1 :path))
       record.instance {:force true :placed true}))
    (set cache.step -1)
    (when same (update-inspector f record.selected))))

(fn count-baked [lines]
  "Gebackene Dateien nach der Ausgabe des Hauptprogramms: die .probes-Datei des Lichtgitters und je Reflexionsprobe ein
  Würfel. nil, wenn keine der Zeilen kam."
  (var count nil)
  (each [_ line (ipairs (or lines []))]
    (let [cubes (line:match "^Reflexionsproben gebacken: (%d+) Proben")]
      (when (line:match "^Licht vorberechnet: .*geschrieben: ") (set count (+ (or count 0) 1)))
      (when cubes (set count (+ (or count 0) (tonumber cubes))))))
  count)

(fn finish [f p]
  (let [code (engine.job-exit-code)
        lines (engine.job-output 40)]
    (engine.job-forget)
    (slot.release :bake)
    (tset engine.state :editor-bake nil)
    (for [i (math.max 1 (- (length (or lines [])) 4)) (length (or lines []))] (log f (. lines i)))
    (if (and (= code 0) (not p.stopped))
        (let [count (count-baked lines)]
          (rebind f p)
          (message (if count (t :app.scene.probe_bake_done {:count count})
                       (t :app.scene.probe_bake_status))))
        (message (t :app.scene.probe_bake_failed
                    {:reason (if p.stopped (t :app.scene.probe_bake_timeout) (.. "Code " (tostring code)))})))))

(fn info [_record row]
  "Der Text der Aktionszeile je Schritt: Fortschritt, solange der Auftrag läuft; sonst der Stand des Würfels."
  (let [p (pending)]
    (if (and p (= (engine.job-state) :running))
        (t :app.scene.probe_bake_running {:seconds (math.max 0 (math.floor (/ (- (now-ms) p.started) 1000)))})
        (let [f (frame-state)]
          (if (engine.eval-available?)
              (status-text (status-of f row.doc.data row.unit))
              (t :app.scene.probe_bake_not_development))))))

(fn try-stop [p]
  "Beendet den Backauftrag nach der Frist. Weist die Engine den Stopp ab (job-stop nil und Grund), nennt die
  Statuszeile den Grund und der Stopp wird nach STOP-RETRY-MS wiederholt, statt als geschehen zu
  gelten."
  (when (or (not p.stop-tried)
            (>= (- (now-ms) p.stop-tried) (or (. engine.state :editor-bake-retry-ms) STOP-RETRY-MS)))
    (set p.stop-tried (now-ms))
    (let [(stopped reason) (engine.job-stop true)]
      (if stopped
          (set p.stopped true)
          (message (t :app.scene.probe_bake_stop_failed {:reason (tostring reason)}))))))

(fn step [f]
  "Je Schritt nach dem Dokument: Ende des Auftrags abwarten (ohne zu blockieren), Frist beenden. Zustand und Stopp
  gelten nur dem eigenen Auftrag (editor_job_slot)."
  (let [p (pending)]
    (when p
      (if (not (slot.mine? :bake))
          ;; Der Platz gehört einem anderen (etwa nach einem fremden job-forget): nichts von dessen Auftrag anfassen.
          (do (tset engine.state :editor-bake nil)
              (message (t :app.scene.probe_bake_failed {:reason (t :app.scene.probe_bake_lost)})))
          (let [state (engine.job-state)
                limit (or (. engine.state :editor-bake-limit-ms) BAKE_LIMIT-MS)]
            (if
              (= state :finished) (finish f p)
              (= state :none) (do (slot.release :bake)
                                  (tset engine.state :editor-bake nil)
                                  (message (t :app.scene.probe_bake_failed {:reason (t :app.scene.probe_bake_lost)})))
              (and (= state :running) (not p.stopped) (> (- (now-ms) p.started) limit))
              (try-stop p)))))))

(fn install [_callbacks given]
  (each [key value (pairs given)] (tset deps key value)))

{: install : plan : mark : run : info : step : running?}
