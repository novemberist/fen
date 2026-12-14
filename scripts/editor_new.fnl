;; Anlegen im Editor. „Datei → Neu ▸“ (Szene, Material, Knotengruppe, Umgebung, Skript, Dialog), „Neu ▸“ im Kontextmenü des
;; Projektbaums (im gewählten Ordner), „Szene → Als Vorlage speichern …“ (Teilbaum nach prefabs/, in der Szene das
;; Exemplar) und „Datei → Neues Projekt …“ (Ordner und Name wie in Godots Projektverwaltung; legt die Dateien direkt
;; an, ohne offenes Projekt öffnet es danach, sonst meldet es nur den Pfad).
;; Vorbilder: Godot (Scene → New Scene, FileSystem → New, Save Branch as Scene, Projektverwaltung), Unity
;; (Create-Menü im Project-Fenster, Prefab durch Ziehen), Unreal (Content Browser → Add).
;;
;; Ablauf beim Anlegen: Name abfragen, Datei schreiben (Vorhandenes nie überschreiben), ein Schritt der Geschichte
;; (editor_session.note-file-action; Rückgängig entfernt die Datei und schließt ihren Reiter, solange sie unverändert
;; ist), öffnen. Namen, Pfade und Vorlagentexte stehen ohne Engine in scripts/editor_project_new.fnl, das Herauslösen
;; der Vorlage in scripts/scene_text_prefab.fnl. Vertrag: `docs/intern/editor-rahmen.md`.
;;
;;   (new-ui.register-commands)                       ; aus editor_app_commands.register-commands
;;   (new-ui.handle-command f id)                     ; true, wenn der Befehl hierher gehört
;;   (new-ui.install callbacks frame-state helpers)   ; beim Laden (aus editor_files.install)
(local engine (require :engine))
(local {: t} (require :lang))
(local metrics (require :ui_metrics))
(local commands (require :editor_commands))
(local session-lib (require :editor_session))
(local documents (require :documents))
(local ask (require :editor_dialogs))
(local {: encode} (require :text_lines))
(local new (require :editor_project_new))
(local prefab (require :scene_text_prefab))
(local scene-edit (require :scene_edit))
(local pui (require :editor_project_ui))
(local atomic (require :atomic_write))
(local behavior-files (require :behavior_files))

(local PREFAB-FOLDER "prefabs")

;; Befehle der Arten (Kennung, Art); die Folge ist die des Menüs.
(local KIND-COMMANDS [["file.new-scene" :scene] ["file.new-material" :material]
                      ["file.new-nodegroup" :nodegroup]
                      ["file.new-environment" :environment] ["file.new-script" :script]])

(var helpers {})
(var frame-state (fn [] nil))

(fn store []
  (when (not engine.state.editor-new)
    (set engine.state.editor-new {:pending nil}))
  engine.state.editor-new)

(fn message [f text] (helpers.message f text))

(fn kind-of-command [id]
  (var found nil)
  (each [_ pair (ipairs KIND-COMMANDS) &until found]
    (when (= (. pair 1) id) (set found (. pair 2))))
  found)

(fn file-of [path]
  "Pfad im Dateisystem zu einem Projektpfad, sonst nil."
  (let [(file _) (engine.workspace-file path)] file))

(fn shell-word [text]
  (.. "'" (pick-values 1 (string.gsub text "'" "'\\''")) "'"))

(fn present? [file]
  "Ob es den Eintrag gibt, ohne ihn zu lesen (io.open hielte eine unlesbare Datei für fehlend, und
  das Schreiben ersetzte sie): stat über die Engine, dazu das Umbenennen auf sich selbst für eine Verknüpfung ins
  Leere."
  (or (not= nil (engine.file-info-absolute file)) (not= nil (os.rename file file))))

(fn exists? [path]
  (let [file (file-of path)]
    (if file (present? file) false)))

(fn real-path [path]
  "Der Pfad mit aufgelösten Verknüpfungen (realpath -m: auch für Teile, die es noch nicht gibt), sonst nil."
  (let [handle (io.popen (.. "realpath -m -- " (shell-word path) " 2>/dev/null"))
        text (and handle (handle:read "*l"))]
    (when handle (handle:close))
    (and text (not= text "") text)))

(fn inside-project? [file]
  "Ob die Datei nach dem Auflösen aller Verknüpfungen unter der Projektwurzel liegt (ein Ordner
  prefabs als Verknüpfung nach draußen ließe das Anlegen dort schreiben und Rückgängig dort löschen)."
  (let [root (real-path (or (engine.workspace-directory) ""))
        target (real-path file)]
    (and root target (= (target:sub 1 (+ (length root) 1)) (.. root "/")))))

(fn ensure-folder [file]
  (let [folder (file:match "^(.*)/[^/]*$")]
    (when folder (os.execute (.. "mkdir -p " (shell-word folder))))))

(fn write-new [files]
  "Schreibt die Dateien [{:path :text} …] neu; scheitert eine, werden die schon geschriebenen wieder entfernt.
  Liefert [{:path <Datei> :before nil :after <Text>} …] oder nil und den Grund."
  (let [written []]
    (var reason nil)
    (each [_ item (ipairs files) &until reason]
      (let [file (file-of item.path)]
        (if (not file) (set reason (t :app.new.not_in_project {:path item.path}))
            (not (inside-project? file)) (set reason (t :app.new.outside {:path item.path}))
            (present? file) (set reason (t :app.new.exists {:path item.path}))
            (do (ensure-folder file)
                (let [(ok cause) (atomic.write-file file item.text)]
                  (if ok (table.insert written {:path file :before nil :after item.text})
                      (set reason (tostring cause))))))))
    (if reason
        (do (each [_ item (ipairs written)] (os.remove item.path)) (values nil reason))
        written)))

(fn missing-folders [file]
  "Die Ordner über der Datei, die es noch nicht gibt, der tiefste zuerst."
  (let [missing []]
    (var folder (file:match "^(.*)/[^/]*$"))
    (while (and folder (not= folder "") (not (present? folder)))
      (table.insert missing folder)
      (set folder (folder:match "^(.*)/[^/]*$")))
    missing))

(fn create-only [path text]
  "Legt genau diese neue Datei an („In Knotengruppe umwandeln“) und überschreibt nie, auch nicht, was zwischen
  Prüfen und Schreiben entsteht. Liefert {:file :folders :text} (folders: dabei neu entstandene Ordner), sonst nil, den
  Grund und ob der Name inzwischen vergeben ist; dann bleibt kein neuer leerer Ordner zurück."
  (let [file (file-of path)]
    (if (not file) (values nil (t :app.new.not_in_project {:path path}))
        (not (inside-project? file)) (values nil (t :app.new.outside {:path path}))
        (let [folders (missing-folders file)
              (ready cause) (atomic.make-directories (file:match "^(.*)/[^/]*$"))
              (ok reason) (if ready (atomic.create-file file text) (values nil cause))]
          (if ok {: file : folders : text}
              ;; Erst fragen, dann räumen: Ein Ordner mit der fremden Datei bleibt ohnehin stehen.
              (let [taken (present? file)]
                (each [_ folder (ipairs folders)] (os.remove folder))
                (values nil (tostring reason) taken)))))))

(fn discard-created [made]
  "Nimmt create-only zurück: die Datei, wenn ihr Text noch der geschriebene ist, dann die neuen Ordner, die leer sind."
  (let [handle (io.open made.file "rb")
        text (and handle (handle:read "*a"))]
    (when handle (handle:close))
    (when (= text made.text) (os.remove made.file))
    (each [_ folder (ipairs made.folders)] (os.remove folder))))

(fn refresh-project [f shown]
  "Liest den Projektbrowser neu; mit shown (Pfad einer neuen Datei) zeigt der Ordnerbaum ihren Ordner."
  (when f.tree (pui.tree-refresh f.tree shown)))

(fn dialog [f options]
  "Öffnet den Namensdialog sofort. Kommt der Befehl aus einem Kontext- oder Menüpopup, schließt dieses im selben
  Schritt; der Dialogbereich bleibt über dem geschlossenen Menübereich stehen, das Feld behält den Fokus."
  (ask.text {:title options.title :message options.message :text (or options.text "") :ok (t :app.new.ok)
             :placeholder options.placeholder
             :done options.done :area [f.width f.height] :font (. f.fonts :body) :size (metrics.get :font-body)}))

;;; Neue Dateien

;; Die Beschriftung nennt Ordner und Endung in Worten statt eines Musterpfads
;; („Name der neuen Datei: scenes/….scene“), das Feld zeigt ein Beispiel als Platzhalter (wie „Scene Name“ und „Path“
;; im Dialog „New Scene“ von Godot).
(fn where-text [folder extension]
  (if (= (or folder "") "")
      (t :app.new.where_root {:ext extension})
      (t :app.new.where {:folder (.. folder "/") :ext extension})))

(fn ask-name [f kind folder problem text then open? extra]
  "Fragt den Namen einer neuen Datei der Art; folder nil heißt der Ordner der Art. then wird nach
  dem Anlegen mit dem Pfad gerufen („Neues Material …“ an einer Teilzeile weist sofort zu), :open false lässt den
  Reiter der neuen Datei zu (die Teilzeile bleibt sichtbar). extra: {:content Text statt der Vorlage der
  Art, :title Titel des Dialogs}. Alles gilt auch für einen zweiten Anlauf."
  (let [folder (or folder (. (new.kind-of kind) :folder))]
    (tset (store) :pending {: kind : folder : then :open open? : extra})
    (dialog f {:title (or (and extra extra.title) (t (.. "app.new.title_" kind)))
               :message (.. (where-text folder (. (new.kind-of kind) :extension))
                            (if problem (.. "\n" problem) ""))
               :placeholder (t (.. "app.new.example_" kind))
               : text :done "new-file-name"})))

(fn ask-new [f kind folder then open? extra]
  "Fragt den Namen einer neuen Datei der Art und ruft nach dem Anlegen then mit ihrem Pfad (sofort zuweisen).
  open? false lässt den Reiter der neuen Datei zu. extra: {:text vorbelegter Name, :content Text der Datei
  statt der Vorlage der Art, :title Titel des Dialogs}."
  (ask-name f kind folder nil (and extra extra.text) then open? extra))

(fn create-file [f kind folder name open? then extra]
  "Legt die Datei der Art an (eine Szene samt Umgebung), ein Schritt der Geschichte, und öffnet sie; open? false lässt
  den Reiter zu („Neues Material …“ an einer Teilzeile bleibt in der Szene). extra.content ersetzt die Vorlage der
  Art (eine Materialinstanz trägt nur `parent`)."
  (let [problem (or (new.name-problem kind name)
                    (and (= kind :script)
                         (behavior-files.name-problem (new.script-component-name name))))
        path (and (not problem) (new.path-of kind folder name))]
    (if problem (ask-name f kind folder problem name then open? extra)
        (exists? path) (ask-name f kind folder (t :app.new.exists {:path path}) name then open? extra)
        (let [(written reason) (write-new (if (and extra extra.content) [{: path :text extra.content}]
                                              (new.files-of kind path exists?)))]
          (if (not written) (message f (t :app.new.not_created {:reason reason}))
              (do
                (session-lib.note-file-action f.session
                                              {:files written :open (and (not= open? false) path) :title path
                                               :label (t :app.new.label_created {:path path})})
                (refresh-project f path)
                ;; Eine neue Verhaltensdatei: die gehaltene Suche der Engine neu bilden.
                (when (= kind :script) (behavior-files.refresh))
                (when (not= open? false) (helpers.open-document f path))
                (message f (if (> (length written) 1)
                               (t :app.new.created_with {:path path :other (. written 2 :path)})
                               (t :app.new.created {:path path})))
                path))))))

;;; Materialinstanz anlegen

(fn instance-name [folder stem]
  "Vorschlag für den Namen einer Materialinstanz: `<Stamm>_inst`, belegt `<Stamm>_inst_2`, `_inst_3` … nach der
  Zählung von `duplicate-name` (Duplizieren im Projektbrowser)."
  (let [wanted (.. stem "_inst")
        taken? (fn [name] (exists? (new.path-of :material folder name)))]
    (if (not (taken? wanted)) wanted
        (let [file ((. (require :editor_project) :duplicate-name) (.. wanted ".material")
                    (fn [candidate] (exists? (if (= folder "") candidate (.. folder "/" candidate)))))]
          (file:sub 1 (- (length file) (length ".material")))))))

(fn instance-text [parent]
  "Der Text einer neuen Materialinstanz: nur die Kopfzeile und das Elternmaterial (kein title; der Name ist der der
  Datei). Was sie nicht nennt, erbt sie."
  (.. "material 1\nparent path=" (encode parent) "\n"))

(fn ask-instance [f path]
  "Kontextmenü einer .material im Projekt-Dock: „Materialinstanz anlegen“ (Unreal „Create Material Instance“, Unity
  „Material Variant“). Fragt den Namen im Dialog von „Neu ▸“, vorbelegt mit `<Stamm>_inst`, und legt im Ordner der
  Datei eine neue an, die nur `parent path=<Original>` nennt. Ein Schritt der Geschichte (Rückgängig entfernt sie); der
  Reiter öffnet sich nicht, die neue Datei ist im Dock gewählt. Ein Original, das sich nicht lesen lässt: Meldung,
  nichts angelegt."
  (let [clean (and path ((. (require :material_lookup) :project-path) path))
        text (and clean (clean:match "%.material$") ((. (require :materials) :project-text) clean))]
    (if (not text)
        (message f (t :app.new.instance_unreadable {:path (tostring path)}))
        (let [folder (or (clean:match "^(.*)/[^/]+$") "")
              stem (or (clean:match "([^/]+)%.material$") "material")]
          (ask-new f :material folder nil false
                   {:text (instance-name folder stem) :content (instance-text clean)
                    :title (t :app.new.title_instance)})))))

;;; Als Vorlage speichern

(fn scene-target [f]
  "Szenendokument, Datensatz der Vorschau und gewählte Kennung, oder nil und der Grund."
  (let [scene-ui (require :editor_scene)
        s (scene-ui.state f)
        record (scene-edit.current)
        entry (and f.session record (session-lib.find-entry f.session record.path))
        key (and record record.selected)]
    (if (not (and record entry (= entry.doc.format :scene))) (values nil (t :app.new.no_scene))
        (not key) (values nil (t :app.new.no_selection))
        (values entry record key s))))

(fn ask-prefab [f problem text]
  (let [(entry record key) (scene-target f)]
    (if (not entry) (message f record)
        (let [reason (prefab.problem entry.doc.data key)]
          (if reason (message f (t :app.new.prefab_problem {:reason reason}))
              (let [block (. entry.doc.data.by-key key)]
                (tset (store) :pending {:kind :prefab :key key :path record.path})
                (dialog f {:title (t :app.new.title_prefab)
                           :message (.. (where-text PREFAB-FOLDER ".scene")
                                        (if problem (.. "\n" problem) ""))
                           :text (or text (new.prefab-name block.name key)) :done "new-prefab-name"})))))))

(fn save-as-prefab [f name]
  "Schreibt prefabs/<name>.scene aus dem Teilbaum der Auswahl und macht den Block in der Szene zum Exemplar: ein
  Schritt der Geschichte für beides (Rückgängig nimmt die Szene zurück und entfernt die Datei)."
  (let [(entry record key s) (scene-target f)
        pending (. (store) :pending)
        problem (new.name-problem :scene name)
        path (and (not problem) (new.path-of :scene PREFAB-FOLDER name))]
    (if (not entry) (message f record)
        (not (and pending (= pending.key key) (= pending.path record.path))) (message f (t :app.new.selection_changed))
        problem (ask-prefab f problem name)
        (exists? path) (ask-prefab f (t :app.new.exists {:path path}) name)
        entry.doc.group (message f (t :app.new.busy))
        (let [doc entry.doc
              (text reason) (prefab.template-text doc.data key)
              (written cause) (if text (write-new [{: path : text}]) (values nil reason))]
          (if (not written) (message f (t :app.new.prefab_problem {:reason (tostring cause)}))
              (let [before doc.at
                    (units why) (documents.run doc {:do :make-exemplar :entity key :prefab path})]
                (if (not units)
                    (do (os.remove (. written 1 :path))
                        (message f (t :app.new.prefab_problem {:reason (tostring why)})))
                    (do
                      (session-lib.note-file-action f.session
                                                    {:files written :doc doc :doc-before before :doc-after doc.at
                                                     :title entry.title
                                                     :label (t :app.new.label_prefab {:key key :path path})})
                      ;; Die Szene verbucht diese Änderung nicht noch einmal (note-change).
                      (set s.at doc.at)
                      (scene-edit.follow-record record)
                      ((. (require :editor_scene) :select-key) f key)
                      (refresh-project f)
                      (message f (t :app.new.prefab_saved {:key key :path path}))
                      path))))))))

;;; Neues Projekt

(fn exists-path? [path]
  "Ob es den Pfad (Datei oder Ordner, relativ zum Projektverzeichnis der Engine) gibt."
  (not= nil (os.rename path path)))

(fn suggested-folder []
  "Vorschlag im Feld: der Ordner neben dem offenen Projekt, sonst das Benutzerverzeichnis (wie Godot), mit / am Ende."
  (let [workspace (engine.workspace-directory)
        beside (and workspace (workspace:match "^(.*)/[^/]+$"))]
    (.. (or beside (os.getenv "HOME") ".") "/")))

(fn ask-project [f problem text]
  (tset (store) :pending {:kind :project})
  (dialog f {:title (t :app.new.title_project)
             :message (.. (t :app.new.project_message) (if problem (.. "\n" problem) ""))
             :text (or text (suggested-folder)) :done "new-project-name"}))

(fn write-project [target name]
  "Legt das Projekt name im Ordner target an (Ordner und Dateien aus editor_project_new). true oder nil und der
  Grund; was bis zum Fehler entstand, bleibt zum Nachsehen stehen."
  (var reason nil)
  (each [_ folder (ipairs new.PROJECT-FOLDERS) &until reason]
    (when (not (os.execute (.. "mkdir -p " (shell-word (.. target "/" folder)))))
      (set reason (t :ed.project_files.no_folder {:path (.. target "/" folder)}))))
  (each [_ item (ipairs (new.project-files name)) &until reason]
    (let [(ok cause) (atomic.write-file (.. target "/" item.path) item.text)]
      (when (not ok) (set reason (tostring cause)))))
  (if reason (values nil reason) true))

(fn create-project [f text]
  "Legt das Projekt aus „ordner/name“ an (~/ ist das Benutzerverzeichnis); ohne offenes Projekt öffnet es der Editor danach, sonst nennt er den Pfad
  (ein Prozess, ein Projekt)."
  (let [home (os.getenv "HOME")
        expanded (if (and home (= (text:sub 1 2) "~/")) (.. home (text:sub 2)) text)
        (parent name) (new.project-target expanded)
        target (and parent (.. parent "/" name))]
    (if (not parent) (ask-project f name text)
        (exists-path? target) (ask-project f (t :app.new.exists {:path target}) text)
        (let [(ok cause) (write-project target name)]
          (if (not ok) (message f (t :app.new.project_failed {:reason (tostring cause)}))
              (engine.workspace-directory) (message f (t :app.new.project_created {:path target}))
              (do (helpers.log f (t :app.new.project_created {:path target}))
                  (helpers.request-open f target)))))))

;;; Befehle und Rückrufe

(fn own-block? [key]
  (and (= (type key) :string) (not (key:find "/" 1 true)) (not= (key:sub 1 1) "@")))

(fn register-commands []
  (let [group (t :app.frame.group_file)]
    (commands.register {:id "file.new-project" :label (t :app.new.cmd_project) :group group :callback "command"
                        :order 0.1})
    (each [index pair (ipairs KIND-COMMANDS)]
      (commands.register {:id (. pair 1) :label (t (.. "app.new.cmd_" (. pair 2))) :group group :callback "command"
                          :order (+ 0.2 (* 0.01 index)) :enabled (fn [ctx] (and ctx.project true))})))
  (commands.register {:id "scene.as-prefab" :label (t :app.new.cmd_prefab) :group (t :app.scene.group_scene)
                      :callback "command" :order 3.9
                      :enabled (fn [ctx] (and ctx.scene (own-block? ctx.scene-key) true))}))

(fn handle-command [f id]
  (let [kind (kind-of-command id)]
    (if kind (do (ask-name f kind nil) true)
        (= id "file.new-project") (do (ask-project f) true)
        (= id "scene.as-prefab") (do (ask-prefab f) true)
        false)))

(fn trim [text] (string.match (or text "") "^%s*(.-)%s*$"))

(fn install [callbacks state given]
  (set frame-state state)
  (set helpers given)
  (tset callbacks "new-file-name"
        (fn [ok text _data]
          (let [pending (. (store) :pending)]
            (tset (store) :pending nil)
            (when (and ok pending pending.kind (new.kind-of pending.kind))
              (let [path (create-file (frame-state) pending.kind pending.folder (trim text) pending.open pending.then
                                      pending.extra)]
                ;; „Neues Material …“ an einer Teilzeile weist die neue Datei sofort zu.
                (when (and path pending.then) (pending.then path)))))))
  (tset callbacks "new-prefab-name"
        (fn [ok text _data] (when ok (save-as-prefab (frame-state) (trim text)))))
  (tset callbacks "new-project-name"
        (fn [ok text _data] (when ok (create-project (frame-state) (trim text)))))
  ;; Projektbaum: „Neu ▸ <Art>“ im Ordner des Eintrags; Startseite: „Neues Projekt …“.
  (tset callbacks pui.NEW-REQUEST-CALLBACK (fn [kind folder] (ask-name (frame-state) kind folder)))
  (tset callbacks pui.NEW-PROJECT-CALLBACK (fn [] (ask-project (frame-state))))
  ;; „Materialinstanz anlegen“ im Kontextmenü einer .material.
  (tset callbacks pui.INSTANCE-REQUEST-CALLBACK (fn [path] (ask-instance (frame-state) path)))
  true)

(fn label-keys []
  "Die Sprachschlüssel, die dieses Modul zusammensetzt (für die Prüfung auf fehlende Schlüssel)."
  (icollect [_ pair (ipairs KIND-COMMANDS)] (.. "app.new.cmd_" (. pair 2))))

{: register-commands : handle-command : install : create-file : save-as-prefab : create-project
 : ask-new : ask-instance : instance-name : KIND-COMMANDS
 : exists? : create-only : discard-created : refresh-project : label-keys}
