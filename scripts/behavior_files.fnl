;; Dateien der Verhalten: gemeinsamer Namensweg für Laufzeit und Editor, ohne Ausführen von Projektcode.
;;
;; Eine einzige Liste der ausgenommenen Ordner: `assets/`, `tools/`, `docs/`, `dist/`, `generated/` und die Bauausgaben
;; enthalten keine Verhalten; Punktordner und Verweise werden nicht betreten. Gesucht wird je Projekt einmal; `refresh`
;; bildet die Liste neu (F5, neues Skript, Umbenennen im Editor, fehlende Datei).
(local engine (require :engine))
(local atomic (require :atomic_write))
(local cv (require :component_values))

;; Die eine Quelle der Liste.
(local SKIP {"assets" true "tools" true "docs" true "dist" true "generated" true
             "build" true "original" true "convert" true "node_modules" true})

;; Lua-Standardmodule; ein Verhalten darf keinen dieser Namen verdecken.
(local LUA_MODULES {"string" true "table" true "math" true "os" true "io" true "debug" true "bit" true
                    "jit" true "package" true "coroutine" true "ffi" true "utf8" true "arg" true "_G" true})

(fn stem-of [name]
  "PlayerMovement → player_movement; jeder Großbuchstabe beginnt einen Namensteil."
  (let [snake (name:gsub "%u" (fn [letter] (.. "_" (letter:lower))))]
    (if (= (snake:sub 1 1) "_") (snake:sub 2) snake)))

(fn absolute-root []
  "Die Projektwurzel physisch (auch bei relativ geöffnetem Arbeitsbereich)."
  (let [root (or (engine.workspace-directory) (engine.game-directory))]
    (when root
      (if (= (root:sub 1 1) "/") root
          (: (engine.asset-canonical "project.game") :match "^(.*)/[^/]+$")))))

(fn symlink? [physical]
  "Ob der Eintrag selbst ein Verweis ist (nicht nur ein Elternteil)."
  (not= nil (atomic.link-target physical)))

(fn scan [absolute]
  "Alle Fennel-Quellen des Projekts, nach Pfad sortiert; keine Bauausgaben, Umwandler-Quellen, Assets oder Verweise."
  (let [result []
        stack ["."]
        visited {}]
    (while (> (length stack) 0)
      (let [relative (table.remove stack)
            physical (.. absolute "/" relative)
            canonical (engine.asset-canonical relative)]
        (when (and canonical (not (. visited canonical)))
          (tset visited canonical true)
          (let [(entries reason) (engine.list-directory-absolute physical)]
            (assert entries reason)
            (each [_ entry (ipairs entries)]
              (let [path (if (= relative ".") entry.name (.. relative "/" entry.name))]
                (if (= entry.kind :directory)
                    (when (and (not (. SKIP entry.name)) (not= (entry.name:sub 1 1) ".")
                               (not (symlink? (.. absolute "/" path))))
                      (table.insert stack path))
                    (and (= entry.kind :file) (entry.name:match "%.fnl$")
                         (not (symlink? (.. absolute "/" path))))
                    (table.insert result path))))))))
    (table.sort result)
    result))

(fn release-files []
  "Im Paket ohne Fennel-Quellen: die erzeugte Dateiliste der Verhalten."
  (let [(ok paths) (pcall require :_project_behaviors)]
    (if (and ok (= (type paths) :table))
        (let [result []]
          (each [_ path (ipairs paths)] (table.insert result path))
          (table.sort result)
          result)
        [])))

(fn build-index [paths]
  "Dateiname → Pfad; zwei Dateien gleichen Namens stehen als Liste (file-for meldet sie)."
  (let [by-name {}]
    (each [_ path (ipairs paths)]
      (let [name (path:match "([^/]+)$")
            known (. by-name name)]
        (tset by-name name (if known (if (= (type known) :table) (doto known (table.insert path)) [known path])
                                  path))))
    by-name))

(var cache nil)
(var scans 0)

(fn scan-count []
  "Wie oft die Projektliste gebildet wurde (Prüfung: 0 ohne Spielkomponente, höchstens 1 je Laden)."
  scans)

(fn packaged? []
  (and (not (rawget _G :engine_add_script_directory)) (not (engine.workspace-directory))))

(fn build-list []
  (set scans (+ scans 1))
  (let [absolute (absolute-root)
        paths (if (and absolute (not (packaged?))) (scan absolute) (release-files))]
    (set cache {:root absolute :paths paths :by-name (build-index paths) :checked {}})
    paths))

(fn project-files [force]
  "Alle Fennel-Quellen des Projekts, gehalten bis refresh; mit force neu gebildet."
  (let [absolute (absolute-root)]
    (if (or force (not cache) (not= cache.root absolute))
        (build-list)
        cache.paths)))

(fn refresh []
  "Die Liste neu bilden (F5, neues Skript, Umbenennen, fehlende Datei)."
  (build-list))

(fn by-name []
  (or (and cache cache.by-name) (do (project-files) cache.by-name)))

(fn lookup [filename]
  (let [found (. (by-name) filename)]
    (if (= (type found) :table) (values nil found) (values found nil))))

(fn relative-to-project [path]
  "Ein Pfad unter der Projektwurzel als Projektpfad (der Lader bekommt den Startpfad je nach Start absolut oder mit
  dem Spielordner davor)."
  (let [strip (fn [root] (and root (= (path:sub 1 (+ (length root) 1)) (.. root "/"))
                                  (path:sub (+ (length root) 2))))]
    (or (strip (or (engine.workspace-directory) (engine.game-directory)))
        (strip (absolute-root))
        path)))

(fn game-script []
  "Das Spielskript: der Pfad, mit dem die Engine das Startskript geladen hat (auch `--script`), sonst die Zeile
  `script` in project.game, sonst scripts/main.fnl. `project-setting` gibt den Schlüssel nicht heraus."
  (or (let [started (rawget _G :__engine_start_script)]
        (when started (relative-to-project started)))
      (let [file (engine.asset-file "project.game")]
        (when file
          (let [handle (io.open file "rb")]
            (when handle
              (let [text (handle:read "*a")
                    _ (handle:close)]
                (var found nil)
                (each [line (text:gmatch "[^\r\n]+")]
                  (let [key (line:match "^%s*([^%s=]+)%s*=")]
                    (when (= key "script")
                      (set found (line:match "^%s*script%s*=%s*(.-)%s*$")))))
                (or found "scripts/main.fnl"))))))))

(fn engine-fallback [name]
  "Die Datei der Engine (scripts/<name>.fnl) oder ihr übersetztes Modul, wenn das Projekt keine hat."
  (let [filename (.. (stem-of name) ".fnl")
        path (.. "scripts/" filename)
        resolved (engine.asset-file path)
        handle (and resolved (io.open resolved "rb"))]
    (if handle (do (handle:close) path)
        (let [compiled (io.open (.. "build/scripts/" (stem-of name) ".lua") "rb")]
          (when compiled (compiled:close) path)))))

(fn file-for [name paths]
  "Datei nach Komponentenname über die gehaltene Tabelle, doppelte Namen sind ein Fehler mit beiden Pfaden. Fehlt eine
  Datei zum ersten Mal, wird die Liste einmal neu gebildet (ein neues Skript, ein Umbenennen). Engine als Rückfall."
  (let [filename (.. (stem-of name) ".fnl")]
    (if paths
        (let [found []]
          (each [_ path (ipairs paths)]
            (when (= (path:match "([^/]+)$") filename) (table.insert found path)))
          (if (> (length found) 1)
              (error (.. "Verhalten " name ": zwei Dateien gleichen Namens: " (. found 1) " und " (. found 2)) 2)
              (or (. found 1) (engine-fallback name))))
        (let [(initial duplicates) (lookup filename)]
          (if duplicates
              (error (.. "Verhalten " name ": zwei Dateien gleichen Namens: " (. duplicates 1) " und "
                         (. duplicates 2)) 2)
              (do
                (var found initial)
                (when (and (not found) (not (. (or cache.checked {}) name)))
                  (refresh)
                  (tset cache.checked name true)
                  (let [(again more) (lookup filename)]
                    (if more
                        (error (.. "Verhalten " name ": zwei Dateien gleichen Namens: " (. more 1) " und "
                                   (. more 2)) 2)
                        (when again (set found again)))))
                (or found (engine-fallback name))))))))

(fn reserved-module? [name]
  "Ob name ein Lua-Standardmodul oder ein Modul der Engine (scripts/ der Engine) verdeckt."
  (or (. LUA_MODULES name)
      (let [finfo (engine.file-info (.. "scripts/" name ".fnl"))
            compiled (engine.file-info (.. "scripts/" name ".lua"))]
        (or (and finfo (= finfo.kind :file)) (and compiled (= compiled.kind :file))))))

(fn name-problem [name]
  "Grund, warum ein Verhaltensname (CamelCase) nicht geht, weil seine Datei ein Lua- oder Engine-Modul verdeckt oder
  wie eine Komponente der Engine heißt; sonst nil."
  (let [stem (stem-of (or name ""))]
    (if (. LUA_MODULES stem) (.. "„" stem "“ ist ein Lua-Standardmodul; das Verhalten braucht einen eigenen Namen")
        (reserved-module? stem) (.. "„" stem "“ ist ein Modul der Engine; das Verhalten braucht einen eigenen Namen")
        (cv.component stem) (.. "„" stem "“ heißt wie eine Komponente der Engine"))))

{: stem-of : project-files : refresh : scan-count : game-script : file-for : reserved-module? : name-problem : LUA_MODULES
 : SKIP}
