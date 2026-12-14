;; Verhalten im Editor: eine Komponentenlinie, Anlegen und Hinzufügen in einem Schritt der Geschichte.
;; Der Editor liest component aus dem Quelltext und meldet das Schema an, ohne Projektcode auszuführen.
;; Ausgegliedert aus editor_scene.fnl (Grenze von 200 lokalen Namen).
(local engine (require :engine))
(local {: t} (require :lang))
(local ct (require :component_types))
(local choices (require :component_choices))
(local session-lib (require :editor_session))
(local scene-edit (require :scene_edit))
(local files (require :behavior_files))
(local ask (require :editor_dialogs))
(local metrics (require :ui_metrics))

(fn read-file [path]
  (let [(file _) (engine.workspace-file path)
        handle (and file (io.open file "rb"))]
    (when handle
      (let [content (handle:read "*a")]
        (handle:close)
        content))))

(fn script-text [f path]
  "Der Text einer Skriptdatei: offen aus dem Dokument, sonst aus dem Projekt, sonst aus der Engine."
  (let [open (and f.session (session-lib.find-entry f.session path))]
    (if open (session-lib.text open)
        (or (read-file path)
            (let [resolved (engine.asset-file path)
                  handle (and (= (type resolved) :string) (io.open resolved "rb"))]
              (when handle
                (let [content (handle:read "*a")]
                  (handle:close)
                  content)))))))

;; Zuletzt gelesener Text je Datei: Dieselbe Fassung wird nicht noch einmal zerlegt.
(local seen {})

(fn declare-text [path text expected]
  "Meldet die Formen component eines Skripts an und liefert sie; Fehler in einem Feld nennt der zweite Wert."
  (let [known (. seen path)]
    (if (and known (= known.text text) (= known.expected expected)) (values known.declared known.problem)
        (let [(declared parse-problem) (choices.declared-components text)]
          (var problem parse-problem)
          (let [first (. declared 1)]
            (when (and expected first (not= first.name expected))
              (set problem (.. path " erklärt " first.name ", erwartet " expected))))
          (each [_ item (ipairs declared)]
            (let [(ok reason) (ct.declare item.name item.specs item.description item.options path)]
              (when (and (not ok) (not problem)) (set problem reason))))
          (tset seen path {: text : declared : problem : expected})
          (values declared problem)))))

(fn declare-unit [f project-scripts record unit]
  "Vor dem Bau des Inspektors: Meldet das Schema der Spielkomponenten dieser Einheit an, wie sie die Skripte gerade
  nennen. Nichts geschieht ohne Spielkomponente (die Datei eines Projekts wird dann gar nicht gelesen). Liefert den
  ersten Grund, warum ein Schema nicht angeht (fehlerhafter Quelltext), oder nil; der Aufrufer meldet ihn."
  (let [names (scene-edit.components-of record unit)
        wanted []]
    (each [_ name (ipairs (or names []))]
      (when (: (tostring name) :match "^%u") (table.insert wanted (tostring name))))
    (var problem nil)
    (let [tell (fn [path text expected]
                 (let [(_ why) (declare-text path text expected)]
                   (when (and why (not problem)) (set problem why))))]
      (when (> (length wanted) 0)
        (each [_ source (ipairs (project-scripts f))]
          (var used false)
          (each [_ name (ipairs wanted) &until used]
            (when (source.text:find (.. "(component " name) 1 true) (set used true)))
          (when used (tell source.path source.text)))
        (each [_ name (ipairs wanted)]
          (let [(ok path) (pcall files.file-for name)
                text (and ok path (script-text f path))]
            (if (not ok)
                (when (not problem) (set problem (tostring path)))
                (when text
                  (if (text:find "(component " 1 true)
                      (tell path text name)
                      ;; Eine dünne Datei erklärt ihre Art nicht selbst, sondern lädt das Modul, das es tut
                      ;; (scripts/mover.fnl → movers.fnl): dessen Quelle im selben Ordner lesen, nicht ausführen.
                      (each [module (text:gmatch "%(require%s+:([%w_]+)%)")]
                        (let [source (.. (or (path:match "^(.*)/[^/]+$") ".") "/" module ".fnl")
                              inner (script-text f source)]
                          (when (and inner (inner:find (.. "(component " name) 1 true))
                            (tell source inner)))))))))))
    problem))

(fn declare-project [f project-scripts]
  "Meldet vor dem Aufstellen einer Szene das Schema aller Spielkomponenten an, die die Skripte des Projekts mit
  (component …) erklären (gelesen, nicht ausgeführt; je Fassung einmal, declare-text merkt sie). Sonst kennte der Leser
  der Szene ihren Typ erst, wenn der Inspektor eine Entity damit gezeigt hat, und meldete beim Öffnen eine
  Spielkomponente ohne Struct, obwohl der Inspektor sie zeigt. Fehler im Quelltext meldet der Inspektor (scene-components-read), nicht dieser Weg."
  (each [_ source (ipairs (project-scripts f))]
    (when (source.text:find "(component " 1 true)
      (declare-text source.path source.text nil)))
  nil)

(fn component-of-script [f path]
  "Der Name der Komponente, die eine Skriptdatei erklärt (die erste Form), oder nil."
  (let [text (script-text f path)]
    (when text
      (let [(declared problem) (declare-text path text (choices.component-name-of (path:match "([^/]+)%.fnl$")))
            first (and declared (. declared 1))]
        (when problem (error problem 2))
        (and first first.name)))))

(fn default-folder [entry]
  "Der Vorschlag für den Zielordner: neben der offenen Szene oder Vorlage, sonst components/."
  (or (and entry entry.path (entry.path:match "^(.*)/[^/]+$")) "components"))

(fn folder-problem [folder]
  "Warum der Zielordner nicht im Projekt liegen kann, sonst nil. `..` wird wörtlich gesucht; ein ausgenommener
  Ordner (SKIP aus behavior_files: assets, tools, …) oder ein Punktordner wird abgelehnt, weil die Dateisuche und
  der Bau ihn nicht betreten."
  (let [skipped (accumulate [found nil p (folder:gmatch "[^/]+") &until found]
                  (when (or (. files.SKIP p) (= (p:sub 1 1) "."))
                    p))]
    (when (or (= (folder:sub 1 1) "/") (= (folder:sub 1 1) "\\") (folder:find "\\" 1 true)
              (folder:find ".." 1 true) (folder:find "[%z\1-\31\127]") skipped)
      (t :app.scene.script_folder_problem {:folder folder}))))

(fn split-name [text fallback]
  "Name und Zielordner aus der Eingabe: „Name“ nimmt fallback, „ordner/Name“ den genannten Ordner."
  (let [text (or text "")]
    (if (text:find "/")
        (let [(folder name) (text:match "^(.-)/([^/]*)$")]
          (values (if (= folder "") fallback folder) name))
        (values fallback text))))

(fn install [callbacks deps]
  (let [{: frame : state : message : noted : scene-entry : update-inspector : project-scripts : open-document} deps]
    ;; Der zuletzt gemeldete Grund eines Schemas: Derselbe Text steht nicht bei jedem Bau des Inspektors von neuem da.
    (var told nil)
    (fn run [f entry command] (session-lib.run f.session entry command))

    (fn attach-script [f unit path]
      "Fügt genau die Komponentenzeile hinzu; Rückgängig ist ein Schritt."
      (let [entry (scene-entry f)
            name (component-of-script f path)]
        (when (and entry name)
          (let [(ok reason) (run f entry {:do :add-component :entity unit :component name :fields {}})]
            (noted (state f) entry)
            (if ok
                (do (update-inspector f unit) (message (t :app.scene.script_added {:path path})))
                (message (t :app.scene.not_created {:reason (tostring reason)})))))))

    (fn write-new-script [f name folder]
      "Legt die Verhaltensdatei im Zielordner aus der Vorlage an; Vorhandenes bleibt. Liefert den Pfad oder nil und den
      Grund. Den gefundenen Pfad nennt die Meldung; ein doppelter Dateiname wird als Grund gemeldet."
      (let [folder (or folder (default-folder (scene-entry f)))
            path (.. folder "/" (files.stem-of name) ".fnl")
            problem (or (choices.script-name-problem name
                                                     (fn [stem] (files.name-problem (choices.component-name-of stem))))
                        (folder-problem folder))]
        (if problem (values nil problem)
            (let [(ok found) (pcall files.file-for name)]
              (if (not ok)
                  (values nil (tostring found))
                  found
                  (values nil (t :app.scene.script_exists {:path found}))
                  (let [(directory cause) (engine.workspace-file folder)]
                    (if (not directory) (values nil (tostring cause))
                        (do
                          (os.execute (.. "mkdir -p '" (string.gsub directory "'" "'\\''") "'"))
                          ;; Über eine Nebendatei (atomic_write.create-file): bei voller Platte keine halbe Datei, nie
                          ;; überschrieben.
                          (let [(file _) (engine.workspace-file path)
                                (ok reason) (if file
                                                ((. (require :atomic_write) :create-file) file (choices.script-template name))
                                                (values nil path))]
                            (if (not ok)
                                (values nil (.. (t :app.scene.script_not_written {:path path}) " (" (tostring reason) ")"))
                                (do (files.refresh) path)))))))))))

    (tset callbacks "scene-script-new"
          (fn [_inspector unit]
            (let [f (frame)
                  folder (default-folder (scene-entry f))]
              (tset (state f) :pending-script unit)
              (tset (state f) :pending-script-folder folder)
              (ask.text {:title (t :app.scene.script_new_title)
                         :message (t :app.scene.script_new_message {:folder folder})
                         :ok (t :app.scene.script_new_ok) :done "scene-script-name"
                         :area [f.width f.height] :font (. f.fonts :body) :size (metrics.get :font-body)}))))
    (tset callbacks "scene-script-name"
          (fn [ok text _data]
            (when ok
              (let [f (frame) unit (. (state f) :pending-script)
                    fallback (. (state f) :pending-script-folder)
                    (folder name) (split-name (string.match (or text "") "^%s*(.-)%s*$") fallback)
                    (path reason) (write-new-script f name folder)]
                (tset (state f) :pending-script nil)
                (tset (state f) :pending-script-folder nil)
                (if path (attach-script f unit path)
                    (message (t :app.scene.script_problem {:problem (tostring reason)})))))))
    (tset callbacks "scene-components-read"
          (fn [unit]
            (let [record (scene-edit.current)]
              (when (and record unit)
                (let [problem (declare-unit (frame) project-scripts record unit)]
                  ;; Fehlerhafter Quelltext einer Spielkomponente: eine Meldung, kein Lua-Fehler.
                  (if problem
                      (when (not= problem told)
                        (set told problem)
                        (message (t :app.scene.script_problem {:problem problem})))
                      (set told nil)))))))))

{: install : declare-text : declare-project}
