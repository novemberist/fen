;; Dateien im Projektbaum umbenennen und löschen. Umbenennen schreibt jeden
;; Verweis mit um: Szenendateien über den Befehl :rename-asset des Dokumentmodells (nur die
;; Zeile mit dem Verweis ändert sich), Materialdateien ebenso über jedes Paar aus material_lookup.rename-pairs (die
;; Datei und der Materials-Ordner eines umbenannten Modells), in der Projektdatei die Schlüssel script, convert,
;; start-scene und scenes; Pfade in Anführungszeichen in Skripten werden nur genannt (Datei und Zeile), nicht
;; angefasst. Offene Dokumente folgen. Löschen legt die Datei in den Papierkorb des Systems nach der
;; Freedesktop-Ablage (Trash/files und Trash/info mit .trashinfo); endgültig löscht der Editor nie. Beides nur unter
;; der Projektwurzel, nie die Projektdatei selbst.
;;
;;   (local files (require :editor_project_files))
;;   (files.rename session settings "assets/a.png" "b.png")    ; true, Bericht oder nil, Grund
;;   (files.usages session settings "assets/a.png")            ; Liste „datei:zeile“ der Verweise
;;   (files.parent-materials session settings "materials/x.material")  ; Materialdateien, die davon erben
;;   (files.trash session "assets/a.png")                      ; true, Ziel im Papierkorb oder nil, Grund
;;   (files.binding-warning "materials/Wood.material" models to) ; Satz zur Namensbindung oder nil
;;
;; Ladearbeit nur auf Verlangen, nie je Schritt.
(local engine (require :engine))
(local {: t} (require :lang))
(local documents (require :documents))
(local session-lib (require :editor_session))
(local st (require :scene_text))
(local mt (require :material_text))
(local lookup (require :material_lookup))
(local project (require :editor_project))
(local {: setting} (require :switches))
(require :scene_document)
(require :material_document)

;; Endungen, deren Text Pfade in Anführungszeichen nennen kann (gemeldet, nicht umgeschrieben; wie rename_asset.py).
(local TEXT-SUFFIXES [".fnl" ".lua" ".json" ".toml"])
;; Die Projektdatei; sie bleibt (Umbenennen und Löschen lehnen sie ab).
;; Schutz gegen sehr tiefe Verzeichnisbäume beim Durchsuchen.
(local MAX-DEPTH 16)

;;; Reine Rechnung

(fn sidecars [from to]
  "Begleitdateien eines Modells: <stem>.model und der Ordner <stem>.materials gehen mit, wenn
  beide Pfade Modelle sind (Endung .glb, .gltf, .obj, Groß und klein gleich). Liste [alt neu]."
  (let [stem-of (fn [path]
                  (let [(stem extension) (path:match "^(.*)%.([^./]+)$")
                        lower (and extension (string.lower extension))]
                    (when (or (= lower "glb") (= lower "gltf") (= lower "obj")) stem)))
        old (stem-of from)
        new (stem-of to)]
    (if (and old new)
        [[(.. old ".model") (.. new ".model")] [(.. old ".materials") (.. new ".materials")]]
        [])))

(fn move-sidecars [from to]
  "Verschiebt die Begleitdateien, die es gibt und deren Ziel frei ist; offene Dokumente darunter folgen mit den übrigen."
  (each [_ [old new] (ipairs (sidecars from to))]
    (let [(old-file _) (engine.workspace-file old)
          (new-file _) (engine.workspace-file new)]
      (when (and old-file new-file (not (engine.file-info new-file)))
        ;; Fehlt die Begleitdatei, scheitert rename still; einen Ordner (.materials) nennt file-info nicht immer.
        (os.rename old-file new-file)))))

(fn moved [path from to]
  "Der neue Pfad, wenn path die Datei from ist oder darunter liegt, sonst nil."
  (if (= path from) to
      (= (path:sub 1 (+ (length from) 1)) (.. from "/")) (.. to (path:sub (+ (length from) 1)))
      nil))

(fn moved-any [path from to]
  "Der neue Pfad nach dem Umbenennen: die Datei selbst oder eine ihrer Begleitdateien (der Materials-Ordner eines
  Modells geht mit)."
  (or (moved path from to)
      (accumulate [found nil _ [old new] (ipairs (sidecars from to)) &until found]
        (moved path old new))))

(fn parent-of [path] (or (path:match "^(.*)/[^/]+$") ""))
(fn name-of [path] (or (path:match "([^/]+)$") path))

(fn name-problem [name]
  "Grund, warum name kein neuer Dateiname sein kann (ein Name, kein Pfad), sonst nil."
  (let [name (or name "")]
    (if (= name "") (t :ed.project_files.name_missing)
        (or (= name ".") (= name "..")) (t :ed.project_files.name_dots)
        (name:find "/" 1 true) (t :ed.project_files.name_path)
        (name:find "[%c]") (t :ed.project_files.name_control)
        ;; Dieselbe Grenze wie „Neu“ (ed.new.name_long); sonst käme die rohe Meldung
        ;; des Systems („File name too long“).
        (> (length name) 100) (t :ed.project_files.name_long)
        nil)))

(fn path-problem [path]
  "Grund, warum path nicht umbenannt oder gelöscht werden darf, sonst nil (nur unter der Wurzel, nie die Projektdatei)."
  (if (or (not path) (= path "")) (t :ed.project_files.no_path)
      (project.project-file? path) (t :ed.project_files.keep_project_file)
      (project.path-problem path)))

(fn rewrite-config [text from to]
  "Die Projektdatei mit umgeschriebenen Werten der Schlüssel script, convert, start-scene, scenes: (Text Änderungen). Alles
  andere, auch Kommentare, Leerraum und Zeilenenden, bleibt Byte für Byte."
  (let [lines []
        changes []]
    (var rest (or text ""))
    (while (> (length rest) 0)
      (let [stop (rest:find "\n" 1 true)
            line (if stop (rest:sub 1 stop) rest)]
        (table.insert lines line)
        (set rest (if stop (rest:sub (+ stop 1)) ""))))
    (each [index line (ipairs lines)]
      (let [body (line:gsub "[\r\n]+$" "")
            ending (line:sub (+ (length body) 1))
            (lead key sep value tail) (body:match "^(%s*)([%w_%-]+)(%s*=%s*)(.-)(%s*)$")]
        (when (and key (not (body:match "^%s*#"))
                   (or (= key "script") (= key "convert") (= key "start-scene") (= key "scenes")))
          (let [words (if (= key "scenes")
                          (icollect [word (value:gmatch "%S+")] word)
                          [value])
                changed (icollect [_ word (ipairs words)] (or (moved word from to) word))
                differs (do (var any false)
                          (each [i word (ipairs words)] (when (not= word (. changed i)) (set any true)))
                          any)]
            (when differs
              (let [new-value (table.concat changed " ")]
                (tset lines index (.. lead key sep new-value tail ending))
                (table.insert changes (.. (project.project-file-name) ":" index ": " key " " value " -> " new-value))))))))
    (values (table.concat lines) changes)))

(fn mentions [text from file]
  "Zeilen eines Skripts, die from in Anführungszeichen nennen (auch mit #Knoten oder darunter): „datei:zeile“."
  (let [found []
        quoted (.. "[\"']" (from:gsub "[%^%$%(%)%%%.%[%]%*%+%-%?]" "%%%0") "[\"'#/]")]
    (var number 0)
    (each [line (string.gmatch (.. (or text "") "\n") "([^\n]*)\n")]
      (set number (+ number 1))
      (when (line:find quoted) (table.insert found (.. file ":" number))))
    found))

(fn trash-info [absolute date]
  "Inhalt einer .trashinfo (Freedesktop): Pfad prozentkodiert, Datum als Ortszeit ohne Zone."
  (let [encoded (absolute:gsub "[^%w/%-%._~]" (fn [c] (string.format "%%%02X" (string.byte c))))]
    (.. "[Trash Info]\nPath=" encoded "\nDeletionDate=" date "\n")))

;;; Dateien des Projekts

(fn read-text [file]
  (let [handle (io.open file "rb")]
    (when handle
      (let [text (handle:read "*a")] (handle:close) text))))

(fn write-text [file text]
  "Wie das Speichern eines Dokuments: Scheitert das Schreiben, bleibt die alte Datei stehen, und es kommt nil und der Grund."
  (documents.write-file file text))

(fn project-info [path]
  "Art eines Pfads, der nur im Projekt liegt (nicht in Anwendung oder Engine)."
  (let [(file _) (engine.workspace-file path)]
    (when file (engine.file-info file))))

(fn in-project? [path]
  "Ob path als Datei oder Ordner im Projekt liegt (nicht nur in Anwendung oder Engine)."
  (not= nil (project-info path)))

;; Erste Zeile von MANIFEST.txt in einem Paket der Engine.
(local PACKAGE-MARKER "Fen Package 1")

(fn package-folder? [directory entries]
  "Ob directory ein exportiertes Paket ist (MANIFEST.txt mit der Paketmarke in der ersten Zeile). Der Export
  kann ins Projekt packen; die Kopien darin gehören nicht in Schnellöffnen, „In Dateien suchen“ und die Suche nach
  Verweisen. Der Projektbaum zeigt Pakete weiter (er liest die Ordner selbst, nicht über walk): Dort sieht und
  löscht man sie, wie Godot den Exportordner zeigt."
  (when (accumulate [found false _ item (ipairs entries)]
          (or found (and (= item.name "MANIFEST.txt") (= item.kind :file))))
    (let [(file _) (engine.workspace-file (.. directory "/MANIFEST.txt"))
          handle (and file (io.open file "rb"))
          ;; Nur der Anfang: eine fremde MANIFEST.txt kann eine lange erste Zeile haben.
          head (when handle (let [text (handle:read (+ (length PACKAGE-MARKER) 1))] (handle:close) text))]
      (or (= head PACKAGE-MARKER) (= head (.. PACKAGE-MARKER "\n"))))))

(fn walk [directory depth result]
  "Alle Dateien unter directory im Projekt (Pfade im Projekt), Ordner zuerst nach Namen wie die Verzeichnisliste;
  ohne Pakete (package-folder?) und ohne Nebendateien nach dem Muster `.<zahl>.new`."
  (let [info (project-info directory)]
    (when (and info (= info.kind :directory) (< depth MAX-DEPTH))
      (let [(listed _) (engine.list-directory directory)
            entries (if (and listed (package-folder? directory listed)) [] (or listed []))]
        (each [_ item (ipairs entries)]
          (let [path (.. directory "/" item.name)]
            ;; Nebendateien (Muster `.<zahl>.new`: Austausch, Sicherungen, Sperre) gehören nicht zum Projekt.
            (if (= item.kind :directory) (walk path (+ depth 1) result)
                (and (= item.kind :file) (not (item.name:match "%.%d+%.new$"))) (table.insert result path)))))))
  result)

(fn project-directories [settings]
  "Die Ordner der obersten Ebene, die es im Projekt gibt (nicht nur in Anwendung oder Engine), in der Folge des
  Projektbaums (project.ordered-directories); auch umbenannte und eigene Ordner."
  (let [(entries _) (engine.list-directory ".")
        names (icollect [_ item (ipairs (or entries []))]
                (when (and (= item.kind :directory) (let [info (project-info item.name)]
                                                      (and info (= info.kind :directory))))
                  item.name))]
    (project.ordered-directories settings names)))

(fn project-files [settings]
  "Dateien aller Ordner des Projekts (project-directories)."
  (let [result []]
    (each [_ name (ipairs (project-directories settings))]
      (walk name 0 result))
    result))

(fn suffix? [path suffix] (= (path:sub (- (length suffix))) suffix))

(fn format-of [file]
  "Das Dokumentformat einer Datei, deren Verweise mitgehen: :material für Materialdateien, :nodegroup für
  Knotengruppen, :scene für Szenendateien, sonst nil."
  (or (and (suffix? file ".material") :material)
      (and (suffix? file ".nodegroup") :nodegroup)
      (and (suffix? file ".scene") :scene)))

(fn current-text [s path]
  "Text einer Datei: das offene Dokument, sonst die Platte."
  (let [entry (and s (session-lib.find-entry s path))]
    (if entry (session-lib.text entry)
        (let [(file _) (engine.workspace-file path)] (and file (read-text file))))))

(fn usages [s settings path]
  "Wo path verwendet wird: Szenendateien (Verweise), Materialdateien (Pfadfelder, auch `parent path=`), Projektdatei
  (Schlüssel mit Pfaden), Skripte (Pfade in Anführungszeichen). Liste „datei:zeile“."
  (let [found []
        wanted? (fn [candidate] (and (not= nil (moved candidate path "")) (in-project? candidate)))]
    (each [_ file (ipairs (project-files settings))]
      (when (not= file path)
        (if (suffix? file ".scene")
            (let [text (current-text s file)
                  (document _) (and text (st.read-scene text file))]
              (when document
                (each [_ ref (ipairs (st.references document wanted?))]
                  (table.insert found (.. file ":" ref.line)))))
            (or (suffix? file ".material") (suffix? file ".nodegroup"))
            (let [text (current-text s file)
                  (document _) (and text (mt.read-text text file (if (suffix? file ".nodegroup")
                                                                     {:format :nodegroup} {})))]
              (when document
                (each [_ ref (ipairs (mt.references document))]
                  (when (wanted? ref.path)
                    (table.insert found (.. file ":" ref.number))))))
            (do
              (var script false)
              (each [_ suffix (ipairs TEXT-SUFFIXES)] (when (suffix? file suffix) (set script true)))
              (when script
                (each [_ line (ipairs (mentions (current-text s file) path file))]
                  (table.insert found line)))))))
    (let [(_ changes) (rewrite-config (or (current-text s (project.project-file-name)) "") path (.. path ".x"))]
      (each [_ change (ipairs changes)]
        (table.insert found (or (change:match "^([%w%.]+:%d+)") change))))
    found))

(fn parent-materials [s settings path]
  "Die Materialdateien des Projekts, die path in ihrer Zeile `parent path=` nennen: Liste „datei:zeile“. Sie erben von
  path; ein Löschen nimmt ihnen ihr Elternmaterial (Warnung vor dem Papierkorb)."
  (let [found []]
    (each [_ file (ipairs (project-files settings))]
      (when (and (suffix? file ".material") (not= file path))
        (let [text (current-text s file)
              (document _) (and text (mt.read-text text file))
              parent (and document (mt.parent-path document))]
          (when (and parent (= (lookup.project-path parent) path))
            (table.insert found (.. file ":" (let [line (mt.line-of document "parent")] (or (and line line.number) 1))))))))
    found))

;;; Namensgebundene Materialdateien

(local MODEL-EXTENSIONS ["glb" "gltf" "obj"])

(fn bound-model [folder]
  "Das Modell zum Ordner `<Stamm>.materials`: die vorhandene Datei `<Stamm>.glb`, `.gltf` oder `.obj` im Projekt,
  sonst der Stamm mit `.glb` (der Ordner allein belegt die Bindung)."
  (let [stem (folder:match "^(.*)%.materials$")]
    (or (accumulate [found nil _ extension (ipairs MODEL-EXTENSIONS) &until found]
          (let [candidate (.. stem "." extension)]
            (when (in-project? candidate) candidate)))
        (.. stem ".glb"))))

(fn binding-of [path]
  "Ob eine Materialdatei über ihren Namen gilt (Suche nach Namen): {:kind :model :name :model}
  im Ordner `<Modell>.materials/`, {:kind :shared :name} im gemeinsamen Ordner `materials/` (ohne Unterordner), sonst
  nil. Der Name ist der des glTF-Materials (Dateiname ohne `.material`); einer, den kein glTF-Material tragen kann
  (lookup.file-name), bindet nicht."
  (let [clean (lookup.project-path path)
        (folder file) (if clean (clean:match "^(.*)/([^/]+)$") (values nil nil))
        name (and file (file:match "^(.+)%.material$"))]
    (when (and name (= (lookup.file-name name) file))
      (if (folder:match "%.materials$")
          {:kind :model : name :model (bound-model folder)}
          (accumulate [found nil _ shared (ipairs (lookup.shared-folders)) &until found]
            (when (= folder shared) {:kind :shared : name}))))))

(fn folder-binding-of [path]
  "Ob ein Ordner Materialdateien über ihre Namen zuordnet: {:kind :model-folder :model} für `<Modell>.materials`,
  {:kind :shared-folder} für den gemeinsamen Ordner `materials`, sonst nil. Nur nach dem Namen (auch für ein Ziel, das
  es noch nicht gibt)."
  (let [clean (lookup.project-path path)]
    (when clean
      (if (clean:match "%.materials$") {:kind :model-folder :model (bound-model clean)}
          (accumulate [found nil _ shared (ipairs (lookup.shared-folders)) &until found]
            (when (= clean shared) {:kind :shared-folder}))))))

(fn folder? [path]
  (let [info (project-info path)] (and info (= info.kind :directory))))

(fn file-warning [path models]
  "Satz zu einer gebundenen Datei path (vorhanden), sonst nil."
  (let [binding (binding-of path)
        file (and binding (path:match "([^/]+)$"))]
    (when binding
      (if (= binding.kind :model)
          ;; Danach gilt die nächste Fundstelle: ein gemeinsames Material gleichen Namens, sonst die glb.
          (let [shared (accumulate [found nil _ folder (ipairs (lookup.shared-folders)) &until found]
                         (let [candidate (.. folder "/" (lookup.file-name binding.name))]
                           (when (in-project? candidate) candidate)))]
            (if shared
                (t :ed.project_files.binding_model_shared {: file :name binding.name :model binding.model : shared})
                (t :ed.project_files.binding_model {: file :name binding.name :model binding.model})))
          (> (length (or models [])) 0)
          (t :ed.project_files.binding_shared {: file :name binding.name
                                               :models (table.concat models ", " 1 (math.min 6 (length models)))})
          (t :ed.project_files.binding_shared_none {: file :name binding.name})))))

(fn folder-warning [path]
  "Satz zu einem Ordner path, der Materialdateien über ihre Namen zuordnet, sonst nil."
  (let [binding (folder-binding-of path)]
    (when binding
      (if (= binding.kind :model-folder)
          (t :ed.project_files.binding_folder_model {:folder path :model binding.model})
          (t :ed.project_files.binding_folder_shared {:folder path})))))

(fn target-warning [path to]
  "Satz zum neuen Namen to, wenn erst er bindet (eine Datei gilt dann über ihren Namen, ein Ordner ordnet zu), sonst nil."
  (if (folder? path)
      (when (and (not (folder-binding-of path)) (folder-binding-of to))
        (t :ed.project_files.binding_target_folder {:folder to}))
      (let [binding (binding-of to)
            before (binding-of path)]
        (when (and binding (not (and before (= before.name binding.name) (= before.kind binding.kind))))
          (t :ed.project_files.binding_target_file {:file (or (to:match "([^/]+)$") to) :name binding.name})))))

(fn binding-warning [path models to]
  "Der Satz zur Namensbindung vor Umbenennen (to: der neue Pfad) und Löschen (to nil), sonst nil. Eine Datei in
  `<Modell>.materials/` gilt immer für den Teil ihres Namens; eine in `materials/` für jeden Teil dieses Namens; die
  Ordner selbst ordnen ihre Dateien zu. models nennt die gefundenen Modelle (der Aufrufer: geladene Modelle der offenen
  Szenen mit einem Teil dieses Namens); die Liste gilt nie als vollständig, weil glb-Dateien nicht alle gelesen werden,
  darum stets „möglicherweise“. Danach gilt dort die glb, bei einer Datei im Ordner des Modells ein gemeinsames
  Material gleichen Namens, wenn es eines gibt (der nächste Rang). Bindet erst der neue Name, sagt es ein eigener Satz."
  (let [lines []]
    (let [own (if (folder? path) (folder-warning path) (file-warning path models))]
      (when own (table.insert lines own)))
    (when to
      (let [target (target-warning path to)]
        (when target (table.insert lines target))))
    (when (> (length lines) 0) (table.concat lines "\n"))))

;;; Umbenennen

(fn plan-commands [document from to]
  "Befehle :rename-asset je verwiesener Datei, die im Projekt unter from liegt (ein Verweis auf eine Datei der Engine
  mit gleichem Pfad bleibt, wie bei der Suche Projekt → Engine)."
  (let [commands []
        seen {}]
    (each [_ ref (ipairs (st.references document.data (fn [p] (and (not= nil (moved p from to)) (in-project? p)))))]
      (when (and (not= ref.kind :loose) (not (. seen ref.path)))
        (tset seen ref.path true)
        (table.insert commands {:do :rename-asset :from ref.path :to (moved ref.path from to)})))
    commands))

(fn material-commands [document from to]
  "Befehle :rename-asset einer Materialdatei: je Paar aus material_lookup.rename-pairs (die Datei und der
  Materials-Ordner eines umbenannten Modells), soweit die Datei auf das Paar verweist."
  (let [refs (mt.references document)
        commands []]
    (each [_ pair (ipairs (lookup.rename-pairs from to))]
      (let [has (accumulate [found false _ ref (ipairs refs) &until found]
                  (and (= (type ref.path) :string) (not= nil (mt.moved ref.path (. pair 1) (. pair 2)))))]
        (when has (table.insert commands {:do :rename-asset :from (. pair 1) :to (. pair 2)}))))
    commands))

(fn plan-files [s settings from to]
  "Neue Texte aller Szenen- und Materialdateien mit Verweisen: Liste {:path :text :entry :commands} oder nil und Grund
  (dann ändert sich nichts). Ein offenes Dokument mit ungespeicherten Änderungen hält das Umbenennen an."
  (let [plan []
        loose []]
    (var problem nil)
    (each [_ file (ipairs (project-files settings)) &until problem]
      (when (format-of file)
        (let [entry (and s (session-lib.find-entry s file))
              text (current-text s file)
              (document _) (and text (documents.open (format-of file) text file))
              commands (if document
                           (if (or (= (format-of file) :material) (= (format-of file) :nodegroup))
                               ;; document.data ist das gelesene Material- oder Gruppendokument (documents.open liefert
                               ;; die Hülle mit Text und Stufen; material_text.references liest die Zeilen).
                               (material-commands document.data from to)
                               (plan-commands document from to))
                           [])]
          (when (and document (= (format-of file) :scene))
            (each [_ ref (ipairs (st.references document.data (fn [p] (not= nil (moved p from to)))))]
              (when (= ref.kind :loose) (table.insert loose (.. file ":" ref.line)))))
          (when (> (length commands) 0)
            (if (and entry (session-lib.dirty? entry))
                (set problem (t :ed.project_files.dirty {:file file}))
                (do
                  (each [_ command (ipairs commands) &until problem]
                    (let [(units reason) (documents.run document command)]
                      (when (not units) (set problem (.. file ": " reason)))))
                  (table.insert plan {:path file :text (documents.text document) :entry entry
                                      :commands commands})))))))
    (if problem (values nil problem) (values plan loose))))

(fn target-documents [s from to]
  "Geschlossene, noch registrierte Dokumente an den Zielpfaden der offenen Einträge, die mit umziehen; nil und Grund,
  wenn ein Ziel einem offenen Dokument gehört."
  (let [closed []]
    (var problem nil)
    (each [_ entry (ipairs (or (and s (session-lib.entries s)) [])) &until problem]
      (let [path (moved-any entry.path from to)
            open (and path (session-lib.find-entry s path))
            other (and path (documents.document-at path))]
        (if (and open (not= open entry)) (set problem (t :ed.session.already_open {:path path}))
            (and other (not= other entry.doc)) (table.insert closed other))))
    (if problem (values nil problem) closed)))

(fn move-entry [s entry path]
  "Ein offenes Dokument folgt seiner Datei (Name, Pfad, Reiter); sein Stand und seine Geschichte bleiben. Liefert true
  oder nil und den Grund."
  (let [(file _) (engine.workspace-file path)
        doc entry.doc
        clean (not (session-lib.dirty? entry))
        (moved cause) (documents.rehang doc path file (and clean (documents.text doc)))]
    (if (not moved) (values nil cause)
        (do
          (set entry.path path)
          (set entry.title (name-of path))
          (set entry.stamp (let [info (engine.file-info file)] (and info {:size info.size :modified info.modified})))
          (set s.revision (+ s.revision 1))
          true))))

(fn rename-target [from name]
  "Ziel eines Umbenennens im selben Ordner und der Grund, warum es nicht geht (nil, wenn es geht); dieselbe Prüfung
  wie rename, vor jeder Rückfrage (erst gültig und frei, dann fragen)."
  (let [problem (or (path-problem from) (name-problem name))
        folder (parent-of from)
        to (if (= folder "") name (.. folder "/" name))]
    (values to (if problem problem
                   (= to from) (t :ed.project_files.same_name)
                   (project-info to) (t :ed.project_files.exists {:path to})
                   (not (project-info from)) (t :ed.project_files.not_in_project {:path from})
                   nil))))

(fn rename-problem [s from to plan]
  (let [guard (?. s :guards :nodegroup)]
    (when guard
      (let [changes []
            rewritten {}
            seen {}]
        (fn add [source target]
          (when (and (not (. seen source)) (suffix? target ".nodegroup"))
            (tset seen source true)
            (let [item (. rewritten source)
                  entry (?. item :entry)
                  copy (and entry (= entry.doc.format :nodegroup) (documents.copy entry.doc))]
              ;; Ein offener Reiter führt die geplanten Befehle aus. Sein Ergebnis trägt auch
              ;; Merker und überlange Zeilen, die im neu gelesenen Plattentext fehlen können.
              (when copy
                (each [_ command (ipairs item.commands)] (documents.run copy command)))
              (table.insert changes {:path target :from source :document (?. copy :data)
                                     :text (and item (not entry) item.text)}))))
        ;; Auch Gruppen, deren Text gleich bleibt, ziehen mit. Der Projektindex lässt Pakete,
        ;; Wurzeldateien und tiefe Unterordner aus, das Umbenennen eines Ordners nimmt sie mit.
        (fn visit [source target kind ancestors]
          (if (= kind :directory)
              (let [real (engine.asset-canonical source)]
                (when (and real (not (. ancestors real)) (not ((. (require :materials) :outside-project?) source)))
                  (tset ancestors real true)
                  (each [_ item (ipairs (or (engine.list-directory source) []))]
                    (visit (.. source "/" item.name) (.. target "/" item.name) item.kind ancestors))
                  (tset ancestors real nil)))
              (= kind :file) (add source target)))
        (each [_ item (ipairs plan)]
          (tset rewritten item.path item)
          (add item.path (or (moved-any item.path from to) item.path)))
        (visit from to (?. (project-info from) :kind) {})
        (each [_ [old new] (ipairs (sidecars from to))]
          (when (not (project-info new)) (visit old new (?. (project-info old) :kind) {})))
        (each [_ entry (ipairs (session-lib.entries s))]
          (let [target (moved-any entry.path from to)]
            (when target (add entry.path target))))
        (when (> (length changes) 0) (guard :rename changes))))))

(fn rename [s settings from name]
  "Benennt die Datei (oder den Ordner) from in name um (im selben Ordner) und schreibt die Verweise um. Liefert true
  und einen Bericht {:to :changed [Pfade] :config [Zeilen] :mentions [„datei:zeile“] :loose […]} oder nil und Grund;
  bei einem Grund ist nichts geändert."
  (let [(to problem) (rename-target from name)]
    (if problem (values nil problem)
        (let [(plan loose) (plan-files s settings from to)]
          (if (not plan) (values nil loose)
              (let [config-text (current-text s (project.project-file-name))
                    (new-config changes) (rewrite-config (or config-text "") from to)
                    config-entry (and s (session-lib.find-entry s (project.project-file-name)))
                    found-mentions []]
                (each [_ file (ipairs (project-files settings))]
                  (each [_ suffix (ipairs TEXT-SUFFIXES)]
                    (when (and (suffix? file suffix) (not= file from))
                      (each [_ line (ipairs (mentions (current-text s file) from file))]
                        (table.insert found-mentions line)))))
                (local (closed taken) (target-documents s from to))
                (local cycle (rename-problem s from to plan))
                (if (and config-entry (> (length changes) 0) (session-lib.dirty? config-entry))
                    (values nil (t :ed.project_files.dirty {:file (project.project-file-name)}))
                    (not closed) (values nil taken)
                    cycle (values nil cycle)
                    (let [(old-file _) (engine.workspace-file from)
                          (new-file _) (engine.workspace-file to)
                          (ok cause) (os.rename old-file new-file)]
                      (when ok (move-sidecars from to))
                      (if (not ok) (values nil (tostring cause))
                          (let [changed []]
                            ;; Ein geschlossenes Dokument am Zielpfad fällt samt seinen Aktionen (wie beim Öffnen einer
                            ;; inzwischen anderen Datei, editor_session.open); sonst bliebe der Reiter am alten Pfad.
                            (each [_ other (ipairs closed)] (session-lib.drop-actions s other))
                            (var failure nil)
                            (fn note-failure [ok cause]
                              (when (and (not ok) (not failure)) (set failure cause)))
                            ;; Erst verschieben, dann die Verweise: Scheitert das Verschieben, ist nichts geändert.
                            (each [_ item (ipairs plan)]
                              (let [path (or (moved-any item.path from to) item.path)]
                                (if item.entry
                                    (do
                                      (when (not= path item.path) (note-failure (move-entry s item.entry path)))
                                      (each [_ command (ipairs item.commands)]
                                        (session-lib.run s item.entry command))
                                      (note-failure (session-lib.save s item.entry true)))
                                    (let [(file _) (engine.workspace-file path)]
                                      (note-failure (write-text file item.text))))
                                (table.insert changed path)))
                            (when (> (length changes) 0)
                              (let [(file _) (engine.workspace-file (project.project-file-name))]
                                (if config-entry
                                    (session-lib.run s config-entry {:do :set :text new-config})
                                    (note-failure (write-text file new-config)))
                                (when config-entry (note-failure (session-lib.save s config-entry true)))))
                            ;; Offene Dokumente unter dem alten Pfad folgen der Datei.
                            (when s
                              (each [_ entry (ipairs (session-lib.entries s))]
                                (let [path (moved-any entry.path from to)]
                                  (when path (note-failure (move-entry s entry path))))))
                            ;; Die Datei ist verschoben, ein Verweis aber nicht nachgezogen: Das sagt der Grund.
                            (if failure
                                (values nil failure)
                                (values true {:to to :changed changed :config changes :mentions found-mentions
                                              :loose loose}))))))))))))

;;; Duplizieren

;; Größe eines Blocks beim Kopieren (keine ganze Datei im Speicher).
(local COPY-BLOCK (* 1024 1024))
;; Zähler der Nebendateien dieses Prozesses (eigener Name je Kopie).
(var copy-counter 0)

(fn shell-word [text]
  (.. "'" (text:gsub "'" "'\\''") "'"))

(fn make-directory [file]
  "Legt einen Ordner an (wie das Speichern neuer Dokumente, editor_session: SDL hat keine Funktion dafür); true, wenn er
  danach da ist."
  (os.execute (.. "mkdir " (shell-word file) " 2>/dev/null"))
  (let [info (engine.file-info file)] (and info (= info.kind :directory) true)))

(fn copy-blocks [from side]
  "Kopiert from blockweise nach side; true oder nil und Grund. Wirft nie (pcall um die Ein- und Ausgabe)."
  (let [(input in-cause) (io.open from "rb")]
    (if (not input) (values nil (t :ed.project_files.not_read {:path from}))
        (let [(output out-cause) (io.open side "wb")]
          (if (not output)
              (do (input:close) (values nil (tostring out-cause)))
              (let [(ran result why)
                    (pcall (fn []
                             (var failure nil)
                             (var block (input:read COPY-BLOCK))
                             (while (and block (not failure))
                               (let [(ok cause) (output:write block)]
                                 (if ok (set block (input:read COPY-BLOCK)) (set failure (tostring cause)))))
                             (when (not failure)
                               (let [(ok cause) (output:flush)] (when (not ok) (set failure (tostring cause)))))
                             (if failure (values nil failure) true)))]
                (input:close)
                (let [(closed close-cause) (output:close)]
                  (if (not ran) (values nil (tostring result))
                      (not result) (values nil why)
                      (not closed) (values nil (tostring close-cause))
                      true))))))))

(fn copy-file [from to]
  "Kopiert die Bytes einer Datei: blockweise in eine eigene Nebendatei neben dem Ziel, erst nach
  vollständigem Schreiben umbenannt; scheitert etwas (volle Platte, Rechte), bleibt kein halbes Ziel stehen. Ein
  vorhandenes Ziel wird nicht ersetzt. true oder nil und Grund."
  (set copy-counter (+ copy-counter 1))
  (let [side (.. to "." copy-counter ".new")]
    (if (engine.file-info to) (values nil (t :ed.project_files.exists {:path to}))
        (let [(ok why) (copy-blocks from side)]
          (if (not ok) (do (os.remove side) (values nil why))
              (let [(moved cause) (os.rename side to)]
                (if moved true (do (os.remove side) (values nil (tostring cause))))))))))

(fn plan-tree [from to depth plan others]
  "Plant die Kopie des Ordners from nach to (Pfade im Projekt) vorab: Ordner und Dateien in der Folge des Anlegens;
  Einträge der Art :other (Geräteknoten, Sockel) kommen nach others. nil und Grund, wenn der Baum zu tief ist oder ein
  Ordner sich nicht lesen lässt: Dann wird nichts angelegt (Tiefe vorab prüfen)."
  (if (> depth MAX-DEPTH) (values nil (t :ed.project_files.too_deep {:path from}))
      (let [(entries cause) (engine.list-directory from)]
        (if (not entries) (values nil (tostring cause))
            (do
              (table.insert plan {:kind :directory :from from :to to})
              (var failure nil)
              (each [_ item (ipairs entries) &until failure]
                (let [source (.. from "/" item.name)
                      goal (.. to "/" item.name)]
                  (if (= item.kind :directory)
                      (let [(ok why) (plan-tree source goal (+ depth 1) plan others)] (when (not ok) (set failure why)))
                      (= item.kind :file) (table.insert plan {:kind :file :from source :to goal})
                      (table.insert others source))))
              (if failure (values nil failure) true))))))

(fn run-plan [plan]
  "Führt den Plan aus; true oder nil, Grund und die Pfade, die nicht mehr kopiert wurden (der Rest ab dem Fehler)."
  (var failure nil)
  (var failed-at nil)
  (each [index step (ipairs plan) &until failure]
    (let [(goal _) (engine.workspace-file step.to)
          (source _) (engine.workspace-file step.from)
          (ok why) (if (not goal) (values nil (t :ed.project_files.no_folder {:path step.to}))
                       (= step.kind :directory)
                       (if (make-directory goal) true (values nil (t :ed.project_files.no_folder {:path step.to})))
                       (copy-file source goal))]
      (when (not ok) (set failure why) (set failed-at index))))
  (if failure
      (values nil failure (fcollect [i failed-at (length plan)] (. plan i :from)))
      true))

(fn sidecar-free? [folder name]
  "Ob es name und seine Begleitdateien (Modell: .model, .materials/) im Ordner nicht gibt."
  (let [path (if (= folder "") name (.. folder "/" name))]
    (and (= nil (project-info path))
         (accumulate [free true _ [_ new] (ipairs (sidecars path path)) &until (not free)]
           (= nil (project-info new))))))

(fn duplicate [s path]
  "Legt eine Kopie der Datei oder des Ordners path im selben Ordner an (Name aus project.duplicate-name). Ein Modell
  nimmt seine Begleitdateien mit (<Stamm>.model, <Stamm>.materials/; wie das Umbenennen). Öffnet nichts und schreibt
  keine Verweise um (die Kopie zeigt, wohin das Original zeigt; wie Godot, Unity und Unreal). Ist die Datei offen und
  ungespeichert, wird der Stand der Platte kopiert (die Meldung sagt es). Liefert true, den neuen Pfad und einen
  Bericht {:dirty :others [Pfade, nicht kopiert]} oder nil, Grund und Bericht {:to :rest [nicht kopierte Pfade]}."
  (let [problem (path-problem path)
        info (and (not problem) (project-info path))]
    (if problem (values nil problem {})
        (not info) (values nil (t :ed.project_files.not_in_project {:path path}) {})
        (let [folder (parent-of path)
              directory? (= info.kind :directory)
              name (project.duplicate-name (name-of path) (fn [candidate] (not (sidecar-free? folder candidate)))
                                           directory?)
              to (if (= folder "") name (.. folder "/" name))
              entry (and s (session-lib.find-entry s path))
              dirty (and entry (session-lib.dirty? entry) true)
              plan []
              others []
              (planned why) (if directory?
                                (plan-tree path to 0 plan others)
                                (let [side-problem []]
                                    (table.insert plan {:kind :file :from path :to to})
                                    ;; Begleitdateien eines Modells, die es gibt (Datei .model, Ordner .materials).
                                    (each [_ [old new] (ipairs (sidecars path to))]
                                      (let [side (project-info old)]
                                        (if (and side (= side.kind :directory))
                                            (let [(ok cause) (plan-tree old new 1 plan others)]
                                              (when (not ok) (table.insert side-problem cause)))
                                            side (table.insert plan {:kind :file :from old :to new}))))
                                    (if (. side-problem 1) (values nil (. side-problem 1)) true)))]
          (local guard (?. s :guards :nodegroup))
          (local cycle
            (and planned guard (or (> (length plan) 1) (suffix? to ".nodegroup"))
                 (let [changes (icollect [_ item (ipairs plan)]
                                 (when (and (= item.kind :file) (suffix? item.to ".nodegroup"))
                                   {:path item.to :disk item.from}))]
                   (when (> (length changes) 0) (guard :duplicate changes)))))
          (if (not planned) (values nil why {:to to :rest []})
              cycle (values nil cycle {:to to :rest []})
              (let [(ok cause rest) (run-plan plan)]
                (if ok (values true to {:dirty dirty :others others})
                    (values nil cause {:to to :rest (or rest []) :others others}))))))))

;;; Löschen (Papierkorb)

(fn absolute [file]
  "Absoluter Pfad einer Datei (der Editor läuft im Projektverzeichnis der Engine)."
  ;; PWD (Arbeitsverzeichnis der Shell) ergänzt relative Pfade für die Ablage im Papierkorb.
  (if (= (file:sub 1 1) "/") file
      (.. (let [pwd (setting :PWD "")] (if (= pwd "") "." pwd)) "/" (if (= (file:sub 1 2) "./") (file:sub 3) file))))

(fn trash-root []
  "Wurzel des Papierkorbs: $XDG_DATA_HOME/Trash, sonst $HOME/.local/share/Trash (Freedesktop-Ablage)."
  ;; Schalter XDG_DATA_HOME: Datenwurzel des Nutzers; der Editor legt gelöschte Dateien unter ihr in Trash ab.
  ;; Ohne XDG_DATA_HOME liegt der Papierkorb unter HOME/.local/share/Trash.
  (let [xdg (setting :XDG_DATA_HOME "")
        home (setting :HOME "")]
    (if (= (xdg:sub 1 1) "/") (.. xdg "/Trash")
        (not= home "") (.. home "/.local/share/Trash")
        nil)))

(fn exists? [file]
  (let [handle (io.open file "rb")]
    (when handle (handle:close) true)))

(fn trash [s path]
  "Legt path in den Papierkorb (Trash/files, dazu Trash/info/<name>.trashinfo). Offene Dokumente dieser Datei oder
  (bei einem Ordner) darunter werden geschlossen; hat eines ungespeicherte Änderungen, lehnt es ab. Fehlt der Papierkorb, geschieht nichts (der Editor
  löscht nie endgültig). Liefert true und den Ort im Papierkorb oder nil und Grund."
  (let [problem (path-problem path)
        root (trash-root)
        ;; Bei einem Ordner zählen alle offenen Dokumente darunter, wie beim Umbenennen
        ;; (`moved`); ein schmutziges hält das Löschen an, die sauberen schließen danach.
        entries (if s (icollect [_ entry (ipairs (session-lib.entries s))]
                        (when (moved entry.path path path) entry))
                    [])
        ;; Bugjagd F4: Ungespeichert zählt mit den Begleitern (Knotengruppen der Ebenen eines Materials); sonst
        ;; verwarf das Schließen mit :discard unten die Änderungen einer nur dort offenen Gruppe.
        dirty (accumulate [found nil _ entry (ipairs entries) &until found]
                (when (session-lib.tab-dirty? s entry) entry))]
    (if problem (values nil problem)
        (not (project-info path)) (values nil (t :ed.project_files.not_in_project {:path path}))
        dirty (values nil (t :ed.project_files.dirty {:file dirty.path}))
        (not root) (values nil (t :ed.project_files.no_trash))
        (not (exists? (.. root "/info/.")))
        (values nil (t :ed.project_files.trash_missing {:root root}))
        (let [(file _) (engine.workspace-file path)
              base (name-of path)]
          (var name base)
          (var counter 1)
          (while (or (exists? (.. root "/files/" name)) (exists? (.. root "/info/" name ".trashinfo")))
            (set counter (+ counter 1))
            (set name (.. base "." counter)))
          (let [(written cause) (write-text (.. root "/info/" name ".trashinfo")
                                            (trash-info (absolute file) (os.date "%Y-%m-%dT%H:%M:%S")))]
            (if (not written) (values nil cause)
                (let [(ok move-cause) (os.rename file (.. root "/files/" name))]
                  (if (not ok)
                      (do (os.remove (.. root "/info/" name ".trashinfo"))
                          (values nil (tostring move-cause)))
                      (do
                        (each [_ entry (ipairs entries)] (session-lib.close s entry :discard))
                        (values true (.. root "/files/" name)))))))))))

{: rename : trash : usages : parent-materials : moved : moved-any : name-problem : path-problem
 : rewrite-config : mentions : trash-info : trash-root : project-files : project-directories
 : duplicate : absolute : in-project? : binding-of : folder-binding-of : binding-warning : rename-target}
