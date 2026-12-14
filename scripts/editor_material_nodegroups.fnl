;; Knotengruppen im Materialreiter: Ebenen im selben Reiter, Pfadleiste, Öffnen einer Gruppe (Doppelklick,
;; Eingabe, Symbol im Titel), verborgene Dokumente, Gruppenreiter mit Hüllmaterial und „Vorschau in“.
;;
;; Wie Blender (Tab in die Gruppe, Pfadleiste darüber) und Godot 4.7 (Stift im Titel, an Ort und Stelle): Die Gruppe ist
;; ein eigenes Dokument, das die Sitzung verborgen öffnet (`session.open-companion`, kein eigener Reiter); dieselbe
;; Datei ist in jeder Ebene und jedem Reiter dasselbe Dokument. Die Ebenen stehen am Eintrag des Reiters
;; (`entry.material-levels`, Liste {:call :path :entry :back}), nicht in der Sitzungsdatei: Wiederöffnen stellt sie nicht
;; her. Die Vorschau zeigt immer das Material der Wurzel mit der offenen Gruppenfassung; ein Gruppenreiter (eine
;; `.nodegroup` als Wurzel) zeigt das Hüllmaterial (gewählter Ausgang als Eigenleuchten) oder ein Material, das die
;; Gruppe ruft (`entry.preview-in`). Fehler, Klassen und Kleinbilder einer Ebene rechnen im Zusammenhang dieses
;; Materials (`material_groups.compile` mit :level).
;;
;;   (local nodegroups (require :editor_material_nodegroups))
;;   (nodegroups.install {…})                     ; Helfer aus editor_material (beim Laden)
;;   (nodegroups.shown-entry f root)  (nodegroups.level-entry f)  (nodegroups.enter f id)  (nodegroups.leave-to f depth)
;;   (nodegroups.graph-of document s)  (nodegroups.preview-document f s root)  (nodegroups.level-prefix f s root)
(local engine (require :engine))
(local basic (require :ui_widgets_basic))
(local window (require :ui_widgets_window))
(local window-bar (require :ui_widgets_window_bar))
(local ui (require :ui))
(local metrics (require :ui_metrics))
(local session-lib (require :editor_session))
(local mt (require :material_text))
(local mg (require :material_graph))
(local faults (require :editor_material_faults))
(local groups (require :material_groups))
(local lookup (require :material_lookup))
(local catalog (require :material_nodes))
(local base-lib (require :editor_material_base))
(local project-files (require :editor_project_files))
(local {: encode} (require :text_lines))
(local {: t} (require :lang))

;; Von install gesetzt (editor_material): Zustand, Rahmen, Wurzel des Reiters, Meldezeile und die Bausteine der Fläche.
(local deps {})
(fn install [given] (each [key value (pairs given)] (tset deps key value)))

;; Name des Aufrufs im Hüllmaterial eines Gruppenreiters.
(local HULL-CALL "g")

;;; Wurzel, Ebenen, gezeigtes Dokument

(fn group-root? [root]
  (and root (= root.doc.format :nodegroup)))

(fn line-target [line]
  "Der Projektpfad der Gruppe, die die Zeile eines Knotens ruft, oder nil (kein gültiger Aufruf)."
  (let [part (and line (= line.name "node") line.key (not line.bad) (= line.node-kind "nodegroup") (mt.field-of line "path"))]
    (and part (lookup.project-path part.value))))

(fn call-path [document id]
  "Der Projektpfad der Gruppe, die der Knoten id ruft, oder nil (kein gültiger Aufruf). Wer ohnehin alle Zeilen durchgeht,
  nimmt line-target: Hier sucht jeder Aufruf die Zeile."
  (line-target (and document id (mt.line-of document (.. "node " id)))))

(fn call-document [f entry]
  "Der Aufruf, der eine Ebene öffnet, kann zum übernommenen Graphen eines Elternmaterials gehören."
  (let [doc entry.doc.data
        s (deps.state f)]
    (if (and (= doc.format :material) (mt.parent-path doc) (not (mg.has-graph? doc)))
        (if (and (= s.root-doc entry.doc) (= s.root-revision entry.doc.revision) s.effective) s.effective
            ((. (require :editor_material_base) :effective) f entry.path))
        doc)))

(local NO-LEVELS [])

(fn levels [f root]
  "Die Ebenen des Reiters root, geprüft: Eine Ebene fällt (samt allen darunter), wenn ihr Dokument nicht mehr offen
  ist oder der Aufruf in der Ebene darüber fehlt oder eine andere Datei ruft (etwa nach Rückgängig). Läuft je Schritt
  (active-entry): ohne Ebenen eine gemeinsame leere Liste, nie eine neue Tabelle (nur lesen)."
  (let [list (or root.material-levels NO-LEVELS)]
    (var cut nil)
    (var above root)
    (each [index item (ipairs list) &until cut]
      ;; Der Pfad ist der des Eintrags (Umbenennen hängt ihn um, `move-entry`); der Aufruf darüber
      ;; wird nur nach einem neuen Stand seines Dokuments nachgesehen (`call-path` legt Texte und Tabellen an, und
      ;; das hier läuft je Schritt).
      (let [entry item.entry]
        (when entry (set item.path entry.path))
        (if (or (not entry) entry.closed (not= entry.doc.format :nodegroup)
                (not (accumulate [hit false _ open (ipairs (session-lib.entries f.session)) &until hit] (= open entry)))
                (and (not (and (= item.seen-effective (and (= above root) (?. f :material :effective)))
                               (= item.seen-doc above.doc) (= item.seen-revision above.doc.revision)
                               (= item.seen-path entry.path)))
                     (do (set item.seen-effective (and (= above root) (?. f :material :effective)))
                         (set item.seen-doc above.doc)
                         (set item.seen-revision above.doc.revision)
                         (set item.seen-path entry.path)
                         (set item.seen-call (call-path (call-document f above) item.call))
                         false))
                (not= item.seen-call entry.path))
            (set cut index)
            (set above entry))))
    (when cut
      (for [index (length list) cut -1] (table.remove list index)))
    list))

(fn shown-entry [f root]
  "Der Eintrag, dessen Dokument die Fläche zeigt: die tiefste Ebene, sonst die Wurzel."
  (when root
    (let [list (levels f root)]
      (if (> (length list) 0) (. list (length list) :entry) root))))

(fn level-entry [f]
  "Das Dokument der gezeigten Ebene, wenn der Materialreiter vorn eine Knotengruppe als Ebene zeigt (Strg+Z gilt ihm),
  sonst nil."
  (let [root (and deps.root-entry (deps.root-entry f))
        list (and root (levels f root))]
    (when (and list (> (length list) 0)) (. list (length list) :entry))))

;;; Gruppenreiter: Hüllmaterial und „Vorschau in“

(fn group-title [document path]
  "Anzeigename einer Gruppe: Zeile title, sonst der Dateistamm."
  (let [line (and document (mt.line-of document "title"))
        word (and line (not line.bad) (. line.parts 2))]
    (if (and word (not word.key) (= (type word.value) :string) (not= word.value "")) word.value
        (or (and path (path:match "([^/]+)%.[^./]*$")) path ""))))

;;; Aufrufe ohne Kreis

(fn missing? [path]
  "Ob es die Datei im Arbeitsbereich nicht gibt: Sie ruft nichts. Alles andere, was der Leser nicht liest, ist ungewiss.
  Ohne offenes Projekt gibt es dort keine."
  (let [(file) (engine.workspace-file path)]
    (if file (not (engine.file-info file))
        (= nil (engine.workspace-directory)))))

(fn explore [f read from to parents]
  "Alles, was die Gruppe from erreicht, jede einmal gelesen (read ist der Leser „offen vor Platte“): :hit, wenn to dabei ist;
  :held ein Pfad, an dem gerade eine Befehlsgruppe offen ist (sein Inhalt ist ein Zwischenstand); :unread und :reason eine
  vorhandene Datei, die sich nicht lesen lässt."
  (let [found {}
        seen {}
        waiting [from]]
    (while (> (length waiting) 0)
      (let [path (table.remove waiting)]
        (when (not (. seen path))
          (tset seen path true)
          (if (= path to)
              (set found.hit true)
              (let [entry (session-lib.find-entry f.session path)
                    (document reason) (read path)]
                (when (and entry entry.doc.group) (set found.held path))
                (when (and (not document) (not found.unread) (not (missing? path)))
                  (set found.unread path)
                  (set found.reason reason))
                (each [_ line (ipairs (or (and document document.lines) []))]
                  (let [target (line-target line)]
                    (when target
                      (when (and parents (not= target from) (not (. parents target)))
                        (tset parents target path))
                      (table.insert waiting target)))))))))
    found))

(local GUARD-ACTIONS {:undo :app.frame.cmd_undo :redo :app.frame.cmd_redo :rename :app.files.rename_ok
                      :duplicate :app.scene.cmd_duplicate :save-as :app.frame.cmd_save_as
                      :discard :ed.documents.discard :reload :ed.documents.reload})

(fn new-cycle [f way path document from before after origins]
  (let [prior (and from (before from))]
    (accumulate [reason nil _ line (ipairs (or (and document document.lines) [])) &until reason]
      (let [target (line-target line)]
        (when target
          (let [parents {}
                found (explore f after target path parents)]
            (when found.hit
              (let [old (call-path prior line.key)]
                (when (not (and old (= old (or (. origins target) target)) (. (explore f before old from) :hit)))
                  ;; Von der eigenen Datei über die Vorgänger zurück zum aufgerufenen Ziel.
                  (let [route [path]]
                    (var at path)
                    (while (not= at target)
                      (set at (. parents at))
                      (table.insert route 1 at))
                    (table.insert route 1 path)
                    ;; Der Menütitel „Speichern unter …“ ohne seine Auslassungspunkte.
                    (t :app.material.history_cycle {:action (pick-values 1 (: (t (. GUARD-ACTIONS way)) :gsub "%s*…$" ""))
                                                    :route (table.concat route " → ") :path target})))))))))))

(fn planned-cycle [f way changes]
  "Ein Schritt kann mehrere Gruppen gleichzeitig ändern. Der neue Leser nimmt alle geplanten Stände,
  der alte weiterhin die offenen Dokumente vor der Platte. Kopien haben keinen bisherigen Ort."
  (when (and (> (length changes) 0) (engine.workspace-directory))
    (let [before (base-lib.link-reader f)
          disk (groups.text-reader (. (require :materials) :project-text))
          planned {}
          origins {}
          paths []]
      (each [_ item (ipairs changes)]
        (let [path (lookup.project-path item.path)
              from (lookup.project-path item.from)]
          (when path
            (when (and from (not= path from)) (tset planned from false))
            (tset origins path from)
            (tset planned path (or item.document
                                   (if item.text (mt.read-text item.text path {:format :nodegroup})
                                       item.disk (disk item.disk)
                                       from (before from))
                                   false))
            (table.insert paths path))))
      (fn after [path] (if (not= nil (. planned path)) (. planned path) (before path)))
      (accumulate [reason nil _ path (ipairs paths) &until reason]
        (new-cycle f way path (after path) (. origins path) before after origins)))))

(fn cycle-problem [f entry path given]
  "Der Grund, warum ein Aufruf von path im Dokument entry nicht gilt, sonst nil: Er schlösse einen Kreis, eine Gruppe auf
  dem Weg lässt sich nicht lesen (dann wäre ein Kreis nicht auszuschließen; beides nur in einer Knotengruppe, keine Gruppe
  ruft ein Material), oder an einem beteiligten Dokument ist eine Befehlsgruppe offen. Ein Farbwähler wird zuvor geschlossen."
  (session-lib.settle f.session :run)
  (let [own (and entry (= entry.doc.format :nodegroup) (lookup.project-path entry.path))
        path (lookup.project-path path)
        found (when path (explore f (or given (base-lib.link-reader f)) path own))
        held (and found (if entry.doc.group entry.path found.held))]
    (if (not found) nil
        held (t :app.material.change_open {:path held})
        (not own) nil
        found.hit (t :app.material.group_call_cycle {:path path})
        found.unread (t :app.material.group_unreadable {:path found.unread :reason (tostring (or found.reason ""))}))))

(fn workspace-file? [path]
  "Ob path im Arbeitsbereich eine Datei ist (nicht nur im Spiel oder in der Engine, kein Ordner); sonst false und der Grund.
  Ob ihr Inhalt lesbar ist, sagt der Leser: Ein offener Reiter gilt vor der Platte."
  (let [(file outside) (engine.workspace-file path)
        (info gone) (if file (engine.file-info file) (values nil outside))]
    (if (and info (= info.kind :file)) true
        (values false (or gone (t :app.material.unreadable {: path}))))))

(fn call-problem [f entry path]
  "Der Grund, warum path nicht als Aufruf in entry eingefügt werden kann, sonst nil: nicht (mehr) da, nicht lesbar oder
  ein Kreis. Immer mit neuem Leser: Ein offenes Menü, die Suche und die Liste können veraltet sein. Der Inhalt ist der
  offene vor der Platte; da sein muss die Datei im Arbeitsbereich. Liefert als zweiten Wert das gelesene Dokument."
  (session-lib.settle f.session :run)
  (let [read (base-lib.link-reader f)
        clean (or (lookup.project-path path) path)
        (on-disk gone) (workspace-file? clean)
        (document reason) (if on-disk (read clean) (values nil gone))]
    (if document (values (cycle-problem f entry path read) document)
        (t :app.material.group_unreadable {:path path :reason (tostring (or reason ""))}))))

(fn interface [document path]
  "Titel und gültige Anschlüsse in Zeilenfolge, für Aufrufknoten und Menüangebot."
  (let [inputs []
        outputs []]
    (each [_ line (ipairs document.lines)]
      (when (and (= line.name "node") line.key (not line.bad))
        (case line.node-kind
          "group-input" (let [value (fn [name] (let [field (mt.field-of line name)]
                                                 (and field (mt.typed field.value))))]
                          (table.insert inputs {:id line.key :type (or (value "type") "number")
                                                :default (value "default") :min (value "min") :max (value "max")}))
          "group-output" (table.insert outputs line.key))))
    {: path :title (group-title document path) : inputs : outputs}))

(fn group-files [f]
  "Die .nodegroup-Dateien des Projekts; project-files beginnt in den Unterordnern, die der Wurzel kommen dazu."
  (let [files (project-files.project-files (or f.project-settings {}))]
    (each [_ item (ipairs (or (engine.list-directory ".") []))]
      (when (= item.kind :file) (table.insert files item.name)))
    (icollect [_ path (ipairs files)] (when (path:match "%.nodegroup$") path))))

(fn reaching [read files to]
  "Die Gruppen, die to oder eine vorhandene, aber unlesbare Gruppe erreichen (to selbst dabei), als
  Menge: von files aus jedes erreichbare Ziel einmal gelesen, auch
  eines, das die Projektliste nicht nennt; dann die Kanten rückwärts. Jede Kante wird je Richtung einmal begangen."
  (let [callers {}
        seen {}
        unread []
        waiting (icollect [_ path (ipairs files)] path)]
    (while (> (length waiting) 0)
      (let [path (table.remove waiting)
            new (not (. seen path))
            document (when new (read path))]
        (tset seen path true)
        (when (and new (not document) (not (missing? path))) (table.insert unread path))
        (each [_ line (ipairs (or (and document document.lines) []))]
          (let [target (line-target line)]
            (when target
              (when (not (. callers target)) (tset callers target []))
              (table.insert (. callers target) path)
              (when (not (. seen target)) (table.insert waiting target)))))))
    (let [found {to true}
          open [to]]
      (each [_ path (ipairs unread)]
        (tset found path true)
        (table.insert open path))
      (while (> (length open) 0)
        (each [_ caller (ipairs (or (. callers (table.remove open)) []))]
          (when (not (. found caller))
            (tset found caller true)
            (table.insert open caller))))
      found)))

(fn held? [f]
  "Ob an einer offenen Knotengruppe eine Befehlsgruppe offen ist (Zug): Ihr Inhalt ist dann ein Zwischenstand."
  (accumulate [held false _ entry (ipairs (session-lib.entries f.session)) &until held]
    (and (= entry.doc.format :nodegroup) (not= nil entry.doc.group))))

(fn insertable [f entry]
  "Die Knotengruppen, die entry rufen kann: [{:path :title :inputs :outputs}], ohne die eigene und alle, die sie erreichen;
  eine unlesbare fehlt, ebenso, was im Arbeitsbereich keine Datei ist. Liest jede Gruppe einmal. Ist an einer
  Knotengruppe eine Befehlsgruppe offen, liest es nichts: Es gilt das letzte Angebot für entry, ohne eines keines."
  (let [s (deps.state f)
        key (.. (or (engine.workspace-directory) "") "\n" entry.path)]
    (when (not s.offers) (set s.offers {}))
    (when (not (held? f))
      (let [read (base-lib.link-reader f)
            files (icollect [_ path (ipairs (group-files f))] (when (workspace-file? path) path))
            own (and (= entry.doc.format :nodegroup) (lookup.project-path entry.path))
            blocked (if own (reaching read files own) {})]
        (tset s.offers key
              (icollect [_ path (ipairs files)]
                (let [document (and (not (. blocked path)) (read path))]
                  (when document (interface document path)))))))
    (or (. s.offers key) [])))

(fn outputs-of [document]
  (icollect [_ line (ipairs document.lines)]
    (when (and (= line.name "node") line.key (= line.node-kind "group-output") (not line.bad)) line.key)))

(fn inputs-of [document]
  (icollect [_ line (ipairs document.lines)]
    (when (and (= line.name "node") line.key (= line.node-kind "group-input")) line.key)))

(fn choose-output [document selected shown]
  "Der Ausgang, den das Hüllmaterial zeigt: der gewählte group-output, sonst der zuletzt gezeigte, sonst der erste. Dazu, ob
  es der gewählte ist. Dieselbe Wahl für die Fläche (hull-output) und für einen Plan (context-with)."
  (let [names (outputs-of document)
        known (collect [_ name (ipairs names)] name true)]
    (if (and selected (. known selected)) (values selected true)
        (and shown (. known shown)) (values shown false)
        (values (. names 1) false))))

(fn hull-output [f s root]
  (let [;; In einer Ebene darüber gilt die Wahl deren Knoten, nicht den Ausgängen der Wurzel.
        (output chosen) (choose-output root.doc.data (and (= (shown-entry f root) root) s.selected) root.hull-output)]
    (when chosen (set root.hull-output output))
    output))

(fn hull-document [path output]
  "Das Hüllmaterial eines Gruppenreiters: ein Aufruf der Gruppe mit ihren Vorgaben, der gewählte
  Ausgang als Eigenleuchten auf schwarzem Grund."
  ;; Der Pfad steht wie jeder geschriebene Wert (Leerzeichen in Anführungszeichen, text_lines.encode).
  (let [text (.. "material 1\nsurface base=0,0,0\nnode " HULL-CALL " nodegroup path=" (encode path) "\n"
                 (if output (.. "wire " HULL-CALL "." output " surface.emission\n") ""))
        (document) (mt.read-text text "hull.material")]
    document))

(fn context-with [f s path document selected]
  "Das Material, in dem die Gruppe path mit dem Inhalt document rechnet, wenn danach selected gewählt ist: s.effective, oder
  das Hüllmaterial ihres Reiters mit dem Ausgang, den es dann zeigt."
  (let [root (deps.root-entry f)
        hull? (and (group-root? root) (= (lookup.project-path root.path) path) (not (?. s :context :material)))]
    (if (not hull?) s.effective
        (hull-document root.path (pick-values 1 (choose-output document selected root.hull-output))))))

(fn first-call [document path]
  "Der erste Aufruf der Gruppe path im Graphen eines Materials, oder nil."
  (accumulate [found nil _ line (ipairs (or (and document document.lines) [])) &until found]
    (when (and (= line.name "node") line.key (= line.node-kind "nodegroup") (not line.bad))
      (let [part (mt.field-of line "path")]
        (when (and part (= (lookup.project-path part.value) path)) line.key)))))

(fn users-of [f path]
  "Die Materialien des Projekts, deren Graph die Gruppe path direkt ruft: [{:path :title :thumb :group}]."
  (let [parts (require :editor_material_parts)
        base (require :editor_material_base)]
    (icollect [_ item (ipairs (parts.entries-of f))]
      (let [(document) (base.effective f item.path)]
        (when (and document (first-call document path)) item)))))

(fn context-of [f s root]
  "Das Material, in dessen Zusammenhang die Wurzel eines Gruppenreiters rechnet, und der Vorsatz seines Aufrufs:
  „Vorschau in“ (erster Aufruf der Gruppe im gewählten Material), sonst das Hüllmaterial."
  (let [base (require :editor_material_base)
        chosen root.preview-in
        (merged reason visited) (when chosen (base.effective f chosen))
        call (and merged (first-call merged root.path))]
    ;; Was „Vorschau in“ berührt (das Material und seine Elternmaterialien); ändert sich eines, rechnet der
    ;; Gruppenreiter neu (editor_material.sync). Ohne Wahl nil. Auch eine abgelehnte Kette (fehlendes
    ;; Elternmaterial) nennt ihre besuchten Glieder; legt man das fehlende an, folgt die Vorschau.
    (set s.context-chain (when chosen {:paths (or (and merged (= (type reason) :table) reason.paths)
                                                  (and (not merged) visited (> (length visited) 0) visited)
                                                  [chosen])}))
    ;; Eine wiederhergestellte Kette kann später erneut ausfallen.
    (when call (set s.lost-reported nil))
    (when (and chosen (not call) (not= s.lost-reported chosen))
      (set s.lost-reported chosen)
      (deps.message (t :app.material.preview_in_lost {:path chosen :reason (tostring (or reason ""))})))
    (if call (let [model (base.of f chosen)]
               {:document merged :prefix (.. call "/") :material chosen :base model :link (base.link model)})
        {:document (hull-document root.path (hull-output f s root)) :prefix (.. HULL-CALL "/")})))

(fn hull-follows? [f s]
  "Ob die Wahl eines anderen group-output im Gruppenreiter (ohne „Vorschau in“) das Hüllmaterial ändert."
  (let [root (deps.root-entry f)]
    (and (group-root? root) (not (?. s :context :material)) (= (shown-entry f root) root) s.selected
         (let [line (mt.line-of root.doc.data (.. "node " s.selected))]
           (and line (= line.node-kind "group-output") (not= s.selected root.hull-output))))))

(fn preview-document [f s root]
  "Was die Vorschau eines Gruppenreiters zeigt (s.effective): das Material von „Vorschau in“ oder das Hüllmaterial."
  (let [context (context-of f s root)]
    (set s.context context)
    context.document))

(fn level-prefix [f s root]
  "Vorsatz der gezeigten Gruppe im eingebetteten Material (s.effective), wenn die Fläche eine Gruppe zeigt, sonst nil:
  im Material die Aufrufe der Ebenen (`v/`, `v/b1/`), im Gruppenreiter dazu der Aufruf des Zusammenhangs."
  (let [list (levels f root)
        calls (table.concat (icollect [_ item (ipairs list)] (.. item.call "/")))]
    (if (group-root? root)
        (.. (if s.context s.context.prefix (.. HULL-CALL "/")) calls)
        (> (length list) 0) calls
        nil)))

;;; Öffnen und zurück

(fn view-of [s]
  (let [record s.surface
        m (and record record.model)]
    (when m {:zoom-index m.zoom-index :zoom m.zoom :pan-x m.pan-x :pan-y m.pan-y :selected s.selected})))

(fn enter [f id]
  "Öffnet die Gruppe des Aufrufs id der gezeigten Ebene als neue Ebene im selben Reiter (Doppelklick, Eingabe, Symbol
  im Titel). Ein Kreis (die Datei ist schon Wurzel oder Ebene) und eine unlesbare Gruppe melden sich und öffnen nichts."
  (let [s (deps.state f)
        root (deps.root-entry f)
        list (and root (levels f root))
        shown (and root (shown-entry f root))
        path (and shown (call-path (call-document f shown) id))]
    (if (not path) false
        (or (= (lookup.project-path root.path) path)
            (accumulate [hit false _ item (ipairs list) &until hit] (= item.path path)))
        (do (deps.message (t :app.material.group_cycle {:path path})) false)
        (>= (length list) groups.MAX-DEPTH)
        (do (deps.message (t :app.material.group_deep {:n groups.MAX-DEPTH})) false)
        (let [(entry cause) (session-lib.open-companion f.session root path :nodegroup)]
          (if (or (not entry) (not= entry.doc.format :nodegroup))
              (do ;; Als Text geöffnet (unlesbar) bleibt sie nicht verborgen offen.
                  (when (and entry entry.hidden (not (session-lib.dirty? entry))) (session-lib.close f.session entry))
                  (deps.message (t :app.material.group_unreadable {:path path :reason (tostring (or cause ""))}))
                  false)
              (let [own (or root.material-levels [])]
                  (set root.material-levels own)
                  (table.insert own {:call id : path : entry :back (view-of s)})
                  (set s.selected nil)
                  (set f.revision (+ f.revision 1))
                  true))))))

(fn leave-to [f depth]
  "Zurück auf die Ebene depth (0: die Wurzel) über ein Glied der Pfadleiste; Ansicht und Wahl der Ebene kommen wieder."
  (let [s (deps.state f)
        root (deps.root-entry f)
        list (and root (levels f root))]
    (when (and list (< depth (length list)))
      (let [back (. list (+ depth 1) :back)]
        (for [index (length list) (+ depth 1) -1] (table.remove list index))
        (set s.restore back)
        (set s.selected (and back back.selected))
        (set f.revision (+ f.revision 1))
        true))))

(fn restore-view [s]
  "Nach dem Aufbau einer Ebene, aus der man zurückkam: Ansicht und Wahl wie beim Hineingehen."
  (let [back s.restore]
    (set s.restore nil)
    (when (and back s.surface back.zoom-index)
      ((. (require :ui_widgets_graph) :set-view) s.surface back.zoom-index back.pan-x back.pan-y back.zoom)
      true)))

(fn open-preview-material [f]
  "Glied „Material“ der Pfadleiste eines Gruppenreiters mit „Vorschau in“: öffnet das Material und darin die Gruppe als
  Ebene (wie aus dem Material hineingegangen)."
  (let [root (deps.root-entry f)
        chosen (and root root.preview-in)
        open (. (. (require :editor_app_state) :callbacks) "document-open")]
    (when (and chosen open)
      (open chosen)
      (let [material (session-lib.find-entry f.session chosen)
            call (and material (first-call (call-document f material) root.path))]
        (when (and material call (= (session-lib.active f.session) material))
          (set material.material-levels [])
          (enter f call))))))

;;; Pfadleiste

(fn material-name [f path]
  "Anzeigename eines Materials: Zeile title, sonst der Dateistamm (wie das Feld „Elternmaterial“)."
  (let [parts (require :editor_material_parts)
        title (parts.title-of f path)
        file (or (path:match "([^/]+)$") path)]
    (if (= title file) (or (file:match "^(.-)%.[^.]*$") file) title)))

(fn bar-items [f root]
  "Die Glieder der Pfadleiste: [{:text :depth}] (depth 0 die Wurzel; -1 das Material von „Vorschau in“). Leer, wenn
  der Reiter keine Ebene zeigt und kein Zusammenhang gewählt ist."
  (let [list (levels f root)
        items []]
    (when (or (> (length list) 0) (and (group-root? root) root.preview-in))
      (when (and (group-root? root) root.preview-in)
        (table.insert items {:text (material-name f root.preview-in) :depth -1 :path root.preview-in}))
      (table.insert items {:text (group-title root.doc.data root.path) :depth 0 :path root.path})
      (each [index item (ipairs list)]
        (table.insert items {:text (group-title item.entry.doc.data item.path) :depth index :path item.path})))
    items))

(fn bar-height [f root]
  (if (> (length (bar-items f root)) 0) (metrics.get :toolbar-height) 0))

(fn remove-bar [s]
  (when (and s.path-bar (engine.element? s.path-bar.root)) (engine.remove-element s.path-bar.root))
  (set s.path-bar nil))

(fn build-bar [f parent rect]
  "„Holz › Verwitterung › Rand“ über der Fläche (wie die Pfadleiste des Animationsgraphen); ein Glied führt hinaus."
  (let [s (deps.state f)
        root (deps.root-entry f)
        items (bar-items f root)]
    (remove-bar s)
    (when (> (length items) 0)
      (let [[x y w h] rect
            size (metrics.get :font-body)
            font (. f.fonts :body)
            gap (metrics.get :gap)
            pad (metrics.get :padding)
            bh (metrics.get :button-height)
            by (+ y (math.floor (/ (- h bh) 2)))
            root-box (engine.element :box parent)
            bar {:root root-box :links []}]
        (engine.set-element-style root-box (window.role-of :toolbar))
        (engine.set-element-rect root-box x y w h)
        (engine.set-element-clip root-box true)
        (ui.note-name root-box "material.path")
        (var cx (+ x pad))
        (each [index item (ipairs items)]
          (let [bw (+ (engine.text-width item.text size font) (* 2 pad))]
            (when (> index 1)
              (let [sw (+ (engine.text-width "›" size font) gap)] ; lang-ok
                (basic.label {:parent root-box :rect [cx by (- sw gap) bh] :text "›" :role :dim}) ; lang-ok
                (set cx (+ cx sw))))
            (let [link (basic.toggle {:parent root-box :rect [cx by bw bh] :text item.text
                                      :selected (= index (length items)) :on-click "material-path"})]
              (window-bar.flat-style link)
              (set link.material-depth item.depth)
              (set link.material-text item.text)
              ;; Der Hinweis nennt die Datei des Glieds (welche Datei man bearbeitet).
              (basic.hint link item.path)
              (ui.note-name link.root (.. "material.path." (- index 1)))
              (table.insert bar.links link))
            (set cx (+ cx bw gap))))
        (let [hint (t :app.material.level_group)
              hw (+ (engine.text-width hint size font) pad)]
          (basic.label {:parent root-box :rect [(- (+ x w) pad hw) by hw bh] :text hint :role :dim}))
        (set s.path-bar bar)))))

(fn place-bar [f rect]
  (let [s (deps.state f)]
    (when (and s.path-bar (engine.element? s.path-bar.root))
      (let [[x y w h] rect]
        (engine.set-element-rect s.path-bar.root x y w h)))))

;;; Fläche einer Gruppe

(fn type-label [kind]
  (t (.. "app.material.group_type." (tostring kind))))

(fn input-value [node]
  "Die Wertzeile der Vorgabe eines group-input (Zahl, Farbe) oder nil."
  (let [value (fn [name] (let [part (mt.field-of node.line name)] (and part (mt.typed part.value))))
        kind (or (value "type") "number")
        given (value "default")]
    (case kind
      "number" (let [v (if (= (type given) :number) given 0)]
                 {:kind :number :value v :min (or (value "min") (math.min 0 v)) :max (or (value "max") (math.max 1 v))
                  :step 0.01})
      "color" {:kind :color :value (if (and (= (type given) :table) (= (length given) 3)) given [0 0 0])}
      _ nil)))

(fn input-kind [node]
  (let [part (mt.field-of node.line "type")]
    (or (and part part.value) "number")))

(fn display-node [node class fault wired read calls source]
  (case node.kind
    "group-input"
    (let [value (and (not node.bad) (input-value node))]
      {:id node.id :title (.. (deps.label-of "kind" node.kind) ": " node.id) : fault
       :badge (type-label (input-kind node))
       :inputs [{:id "default" :label (deps.label-of "field" "default") :value value
                 :state (when value (if (mt.field-of node.line "default") :overridden :inherited))}]
       :outputs [{:id "out" :label ""}]
       :error (when node.bad (t :app.material.unknown_kind))})
    "group-output"
    {:id node.id :title (.. (deps.label-of "kind" node.kind) ": " node.id) :sink true : fault
     :inputs [{:id "value" :label (deps.label-of "field" "value")}] :outputs []
     :rows (when (not (. wired (.. node.id ".value")))
             [{:text (t :app.material.group_output_empty) :symbol "warning"}])}
    _
    (let [(group reason) (when (= node.kind "nodegroup") (deps.call-group node read))]
      (when group (tset calls node.id group))
      (deps.display-node node class fault group reason source))))

(fn graph-of [document s]
  "Die Knoten einer Knotengruppe (Ebene oder Gruppenreiter): Eingänge (group-input, Vorgabe als Wertzeile), Ausgänge
  (group-output, ohne Kabel eine Warnung), Katalogknoten und Aufrufe wie im Material, dazu das Vorschaufenster. Fehler,
  Klassen und Kleinbilder aus der Übersetzung des Zusammenhangs (s.compiled.level, Vorsatz s.level-prefix)."
  (let [level (or (and s.compiled s.compiled.level) {:errors [] :classes {}})
        source (mg.read-graph document)
        read s.group-read
        nodes []
        edges []
        calls {}
        wired (collect [_ line (ipairs source.wire-list)] (values line.key true))
        errors (faults.of level.errors)]
    (each [_ node (ipairs source.nodes)]
      (table.insert nodes (display-node node (. level.classes node.id) (. errors.by-node node.id) wired read calls source)))
    (each [_ line (ipairs source.wire-list)]
      (let [(to port) (line.key:match "^(.-)%.(.+)$")
            reason (. errors.by-wire line.key)
            from (. source.by-id line.from)
            call (. calls line.from)]
        (table.insert edges {:from line.from
                             :from-port (if call (or line.from-port (. call.outputs 1) "out")
                                            (and from (= from.kind "group-input")) "out"
                                            (let [output (and from (catalog.output-of from.kind line.from-port))]
                                              (if output output.id "out")))
                             : to :to-port port :id line.key :error (and reason true) :label reason})))
    ;; Das Vorschaufenster: Material der Wurzel (Ebene) oder Hüllmaterial bzw. „Vorschau in“ (Gruppenreiter).
    (table.insert nodes
                  (let [size (deps.list-value document "layout" "output-size")]
                    {:id deps.OUTPUT :title (t :app.material.group_preview) :sink true :inputs [] :fault errors.material
                     :strip (deps.strip-of s)
                     :window {:w (if size (. size 1) deps.WINDOW-W) :h (if size (. size 2) deps.WINDOW-H)}}))
    {: nodes : edges}))

(fn structure-key [s]
  "Was in einer Gruppe zusätzlich einen neuen Graphen verlangt: Fehler und Klassen der Ebene."
  (let [level (and s.compiled s.compiled.level)]
    (if level (.. (mg.signature level.classes) (mg.signature level.errors)) "")))

;;; Werte und Kabel in einer Gruppe

(fn value-command [node data]
  "Der Befehl zur Wertzeile `default` eines group-input, sonst nil."
  (when (and (= node.kind "group-input") (= data.port "default"))
    (let [value data.value]
      {:do :set-field :line (.. "node " data.node) :field "default"
       :value (if (and (= (type value) :table) (> (length value) 3)) [(. value 1) (. value 2) (. value 3)] value)})))

;;; Inspektor einer Gruppe

(fn summary [document]
  "Kurzzeile im Kopf einer Gruppe: „Knotengruppe · Eingänge 2 · Ausgänge 1“."
  (t :app.material.group_summary {:inputs (length (inputs-of document)) :outputs (length (outputs-of document))}))

(fn input-fields [node label-of]
  "Felder eines group-input im Inspektor: Art (Zahl, Farbe, Vektor, Bild), Vorgabe nach der Art, bei Zahlen Grenzen."
  (let [kind (input-kind node)
        fields [{:name "type" :type :enum :choices ["number" "color" "vector" "image"]
                 :labels (collect [_ id (ipairs ["number" "color" "vector" "image"])] id (type-label id))
                 :default "number" :label (label-of "field" "type")}]]
    (case kind
      "number" (do (table.insert fields {:name "default" :type :number :step 0.01 :default 0
                                         :label (label-of "field" "default")})
                   (table.insert fields {:name "min" :type :number :step 0.01 :default 0 :label (label-of "field" "min")})
                   (table.insert fields {:name "max" :type :number :step 0.01 :default 1 :label (label-of "field" "max")}))
      "color" (table.insert fields {:name "default" :type :color :default [0 0 0] :label (label-of "field" "default")})
      "vector" (table.insert fields {:name "default" :type :vector3 :default [0 0 0] :label (label-of "field" "default")})
      _ nil)
    fields))

(fn preview-field [f root]
  "„Vorschau in: ‹Material›“: Pfeil öffnet die Nutzer der Gruppe, „Öffnen“ das gewählte Material."
  {:name "preview-in" :type :material :asset :material :label (t :app.material.preview_in)
   :open-symbol "file" :open-hint (t :app.material.preview_in_open) :pick-hint (t :app.material.preview_in_choose)
   :material {:parent root.preview-in
              :shown (if root.preview-in (material-name f root.preview-in) (t :app.material.preview_in_none))}})

(fn plan [f s data]
  "Inspektorplan einer Gruppe ohne gewählten Knoten: im Gruppenreiter „Vorschau in“, in einer Ebene nur der Kopf."
  (let [root (deps.root-entry f)]
    (if (and (group-root? root) (= root.doc.data data))
        [{:component "group" :fields [(preview-field f root)]}]
        [])))

(fn choose-preview [f id]
  "Die Wahl im Suchmenü „Vorschau in“: Hüllmaterial oder ein Material, das die Gruppe ruft. Kein Schritt der
  Geschichte (wie die Körper der Vorschau)."
  (let [root (deps.root-entry f)
        s (deps.state f)]
    (when (group-root? root)
      (if (= id "none") (set root.preview-in nil)
          (and (= (type id) :string) (= (id:sub 1 5) "path:")) (set root.preview-in (id:sub 6)))
      ;; Neu aufbauen: Pfadleiste, Zusammenhang, Vorschau.
      (set s.doc nil)
      (set f.revision (+ f.revision 1)))))

(fn open-preview-picker [f row]
  (let [root (deps.root-entry f)
        parts (require :editor_material_parts)
        found (users-of f root.path)
        items [{:id "none" :label (t :app.material.preview_in_none) :symbol "sphere" :checked (not root.preview-in)}
               {:separator true}]]
    (each [_ item (ipairs found)]
      (table.insert items {:id (.. "path:" item.path) :label (or item.title (item.path:match "([^/]+)$"))
                           :shortcut item.group :checked (= item.path root.preview-in)
                           :image-slot true :image item.thumb :symbol (and (not item.thumb) "image")}))
    (when (and row row.material-box)
      (parts.material-picker f row.material-box items found (fn [id] (choose-preview f id))))))

(fn install-callbacks [callbacks frame-state]
  (let [f (frame-state)]
    (when (and f f.session)
      (set f.session.guards (or f.session.guards {}))
      (tset f.session.guards :nodegroup (fn [way changes] (planned-cycle f way changes)))))
  (tset callbacks "material-path"
        (fn [button _action]
          (let [f (frame-state)]
            (if (= button.material-depth -1) (open-preview-material f) (leave-to f button.material-depth)))))
  (tset callbacks "material-preview-in" (fn [row] (open-preview-picker (frame-state) row)))
  (tset callbacks "material-preview-in-open" (fn [_row] (open-preview-material (frame-state))))
  callbacks)

(fn label-keys []
  "Die Sprachschlüssel, die dieses Modul zusammensetzt (für die Prüfung auf fehlende Schlüssel)."
  (icollect [_ id (ipairs ["number" "color" "vector" "image"])] (.. "app.material.group_type." id)))

{: install : install-callbacks : choose-preview : group-root? : levels : shown-entry : level-entry : enter : leave-to : restore-view
 : preview-document : hull-follows? : level-prefix : graph-of : display-node : input-value : structure-key : value-command : bar-height : build-bar
 : place-bar : remove-bar : summary : input-fields : plan : group-title : call-problem : cycle-problem : interface : insertable : held? : context-with : users-of : call-path : HULL-CALL : hull-document : outputs-of
 : label-keys}
