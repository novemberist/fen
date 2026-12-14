;; Reine Rechnung des Projektbrowsers — Projektangaben der project.game, Knoten des Projektbaums, Pfadprüfung und
;; die zuletzt geöffneten Projekte. Ohne Engine: Verzeichnisse liest die Oberfläche (editor_project_ui.fnl) über
;; engine.list-directory und gibt die Einträge hier herein; damit läuft dieses Modul unter LuaJIT allein.
;;
;;   (local project (require :editor_project))
;;   (project.settings-of "title = Hof\nstart-scene = scenes/yard.scene\nscenes = scenes prefabs\n")
;;     ; => {:title "Hof" :start-scene "scenes/yard.scene" :scenes "scenes prefabs"}
;;   (project.root-nodes {:name "hof" :settings settings :directories ["scenes" "prefabs" "scripts"]})
;;   (project.children-nodes entries "scenes" 2 "scenes/yard.scene")
;;   (project.recent-add ["a"] "b")                  ; => ["b" "a"]
;;
;; Keine festen Maße und keine Engine-Aufrufe; jede Funktion legt nur an, wo der Aufrufer neu aufbaut (Baum nach dem
;; Lesen eines Verzeichnisses, Liste beim Öffnen und Aktualisieren).
(local editor-model (require :ui_widgets_editor_model))
(local {: t} (require :lang))

;; Höchstzahl der zuletzt geöffneten Projekte in der Startseite.
(local RECENT-LIMIT 8)

(fn trim [text]
  (or (string.match text "^%s*(.-)%s*$") ""))

;;; Projektangaben

(fn settings-of [text]
  "Die Schlüssel der Projektdatei als Tabelle. Kommentare (# bis Zeilenende) und Leerzeilen bleiben weg; ein Schlüssel
  ohne Wert fehlt. Die Engine deutet nichts, dieses Modul auch nicht: die Angaben bleiben Text."
  (let [settings {}]
    (when text
      (each [line (string.gmatch text "[^\r\n]+")]
        (let [clean (or (string.match line "^([^#]*)") "")]
          (let [(key value) (string.match clean "^%s*([%w%-_]+)%s*=%s*(.-)%s*$")]
            (when (and key (not= value "")) (tset settings key value))))))
    settings))

(fn project-name [path]
  "Der letzte Pfadteil eines Projektverzeichnisses (ohne Schrägstrich am Ende)."
  (let [clean (or (string.match (or path "") "^(.-)/*$") "")]
    (or (string.match clean "([^/]+)$") clean)))

(fn directory-names [settings]
  "Die Verzeichnisse des Projektbaums in fester Folge: die scenes-Angabe (durch Leerraum getrennt, Vorgabe scenes),
  danach prefabs, materials (Ziel von „Neues Material“), scripts und assets, ohne Doppelte."
  (let [names []]
    (each [name (string.gmatch (or (and settings (. settings :scenes)) "scenes") "%S+")]
      (var found false)
      (each [_ other (ipairs names) &until found]
        (when (= other name) (set found true)))
      (when (not found) (table.insert names name)))
    (each [_ name (ipairs ["prefabs" "materials" "scripts" "assets"])]
      (var found false)
      (each [_ other (ipairs names) &until found]
        (when (= other name) (set found true)))
      (when (not found) (table.insert names name)))
    names))

;; Der Projektbrowser zeigt die echten Ordner des Projekts (wie Godot, Unity, Unreal), nicht
;; nur die feste Liste; sonst verschwände ein umbenannter Ordner `scenes`. Die feste Liste bestimmt nur die Folge vorn.
(fn ordered-directories [settings names]
  "Die Ordner der obersten Ebene in der Folge des Projektbaums: zuerst die aus directory-names, die es gibt, dann die
  übrigen byteweise nach Namen. Versteckte (mit „.“ am Anfang) bleiben weg. names: vorhandene Ordnernamen."
  (let [present {}
        result []
        taken {}]
    (each [_ name (ipairs (or names []))]
      (when (not= (name:sub 1 1) ".") (tset present name true)))
    (each [_ name (ipairs (directory-names settings))]
      (when (and (. present name) (not (. taken name)))
        (tset taken name true)
        (table.insert result name)))
    (let [rest (icollect [name (pairs present)] (when (not (. taken name)) name))]
      (table.sort rest)
      (each [_ name (ipairs rest)] (table.insert result name)))
    result))

;;; Baum

(fn symbol-for [kind path]
  "Symbol einer Dateizeile nach ihrer Art (Szene, Skript, Oberfläche, Modell, Bild, Text, Klang/Video);
  Unbekanntes bleibt das Blatt. Die Endung entscheidet (bei :other etwa zwischen Textdatei und Blatt)."
  (if path
      (editor-model.file-symbol path)
      (case kind
        :model "cube" :image "image" :scene "scene" :script "script" :ui "ui" :material "material"
        :audio "speaker" :video "play" _ "file")))

(fn file-node [id label depth kind start-scene]
  (let [symbol (symbol-for kind id)]
    {:id id :label label :depth depth :kind kind :folder false
     :symbol symbol :marked (= id start-scene)}))

(fn folder-node [id label depth]
  {:id id :label label :depth depth :kind :directory :folder true :expanded false :symbol "folder"})

(local PROJECT-FILE "project.game")

(fn project-file? [path]
  "Ob path der Name der Projektdatei ist (project.game)."
  (= path PROJECT-FILE))

(fn project-file-name []
  "Der Name der Projektdatei im Arbeitsbereich (project.game, auch ohne Engine)."
  PROJECT-FILE)

(fn root-nodes [options]
  "Die oberste Ebene des Projektbaums: die Projektdatei (project.game) und die vorhandenen Verzeichnisse. Der Projektname steht als
  feste Kopfzeile über dem Baum, nicht als einklappbarer Wurzelknoten; damit ist immer genau ein Projekt offen.
  options: :name :settings :directories (vorhandene Verzeichnisse in der Folge von directory-names)."
  (let [settings (or options.settings {})
        start-scene (. settings :start-scene)
        file-name (or options.project-file (project-file-name))
        nodes [(file-node file-name file-name 0 :other start-scene)]]
    (each [_ name (ipairs (or options.directories []))]
      (table.insert nodes (folder-node name name 0)))
    nodes))

(fn children-nodes [entries parent depth start-scene]
  "Knoten unter einem Verzeichnis aus seiner Verzeichnisliste; Ordner zuerst, dann Namen byteweise. Einträge der Art
  :other (etwa Geräteknoten) bleiben weg."
  (let [sorted (editor-model.sort-entries entries)
        result []]
    (each [_ entry (ipairs sorted)]
      ;; Nebendateien und -ordner nach dem Muster `.<zahl>.new` (atomic_write, Nachbarordner von „Als Bild speichern“)
      ;; zeigt das Dock nicht.
      (when (and (or (= entry.kind :directory) (= entry.kind :file)) (not (entry.name:match "%.%d+%.new$")))
        (let [id (.. parent "/" entry.name)]
          (if (= entry.kind :directory)
              (table.insert result (folder-node id entry.name depth))
              (table.insert result (file-node id entry.name depth (editor-model.kind-of id) start-scene))))))
    result))

(fn insert-children [nodes at children]
  "Fügt Kindknoten hinter den Unterknoten des Knotens at (Index ab 1) ein; at ist der Knotenindex des Verzeichnisses."
  (let [base (. nodes at)
        depth (or (and base base.depth) 0)
        count (length nodes)]
    (var position (+ at 1))
    (while (and (<= position count) (> (or (. nodes position :depth) 0) depth))
      (set position (+ position 1)))
    (for [offset (length children) 1 -1]
      (table.insert nodes position (. children offset)))
    position))

(fn index-of [nodes id]
  "Knotenindex (ab 1) einer Kennung oder nil."
  (var found nil)
  (each [index node (ipairs nodes) &until found]
    (when (= node.id id) (set found index)))
  found)

(fn node-depth [nodes index]
  (or (and (. nodes index) (. nodes index :depth)) 0))

(fn openable? [node]
  "Ob ein Doppelklick die Datei als Dokument (Reiter mit Text) öffnet. Modelle öffnen statt dessen die Modellansicht
  (editor_project_ui.open-node, Rückruf project-model; Schnellöffnen ebenso); Bilder, Klänge und Videos
  erscheinen nur als Eintrag, bis sie eine Ansicht haben; Verzeichnisse öffnen nichts."
  (and node (not node.folder)
       (not (or (= node.kind :model) (= node.kind :image) (= node.kind :audio) (= node.kind :video)))))

;;; Pfade

(fn dot-part [path]
  "Ein Glied . oder .. eines Pfads, sonst nil. Ohne gmatch: ein Iterator je Aufruf wäre eine Closure."
  (if (or (= path "..") (string.find path "^%.%./") (string.find path "/%.%.$")
          (string.find path "/%.%./"))
      ".."
      (if (or (= path ".") (string.find path "^%./") (string.find path "/%.$")
              (string.find path "/%./"))
          "."
          nil)))

(fn path-problem [path]
  "Warum ein projektrelativer Pfad nicht zulässig ist, oder nil: nicht leer, nicht absolut, kein Rückwärtsschrägstrich,
  kein Glied . oder .. . Die Engine prüft beim Öffnen zusätzlich über workspace-file."
  (if (not= (type path) :string) (t :ed.project.not_a_path {:path (tostring path)})
      (= path "") (t :ed.project.empty_path)
      (= (path:sub 1 1) "/") (t :ed.project.absolute {:path path})
      (= (path:sub 1 1) "\\") (t :ed.project.absolute {:path path})
      (not= nil (path:find "\\" 1 true)) (t :ed.project.backslash {:path path})
      (dot-part path) (t :ed.project.dot_part {:path path :part (dot-part path)})
      nil))

(fn workspace-problem [path]
  "Warum ein Projektverzeichnis für die Startseite nicht zulässig ist, oder nil. Ein absoluter Pfad ist hier erlaubt
  (die ausdrückliche Wurzel von --editor); abgelehnt werden ein leerer Pfad, ein Glied . oder .. und ein
  Rückwärtsschrägstrich."
  (if (not= (type path) :string) (t :ed.project.not_a_path {:path (tostring path)})
      (= path "") (t :ed.project.empty_path)
      (= (path:sub 1 1) "\\") (t :ed.project.absolute {:path path})
      (not= nil (path:find "\\" 1 true)) (t :ed.project.backslash {:path path})
      (dot-part path) (t :ed.project.dot_part {:path path :part (dot-part path)})
      nil))

(fn duplicate-name [name taken? folder]
  "Der erste freie Name für die Kopie von name im selben Ordner: `<Stamm>_2<Endung>`, endet der Stamm schon auf
  `_<Zahl>`, zählt die Zahl weiter (`yard_2.scene` → `yard_3.scene`), wie Unreal; führende Nullen behalten ihre Breite
  (`walk_0001` → `walk_0002`), eine Ziffernfolge ab zehn Stellen gilt nicht als Zahl (eine Kennung oder ein Datum, kein
  Zähler: `x_2`). Kein Leerzeichen wie bei Unity („yard 1“): `scenes` in project.game ist eine Liste mit Leerzeichen
  als Trenner, und Werkzeuge der Kette (Umwandler, Pakete) nehmen Pfade als Wörter. taken? ist eine Funktion Name → ob
  es ihn (oder eine seiner Begleitdateien) im Ordner gibt. Ein Ordner (folder true) hat keine Endung."
  (let [(stem extension) (if (and (not folder) (name:match "^.+%.[^./]+$")) (name:match "^(.+)(%.[^./]+)$")
                             (values name ""))
        (base digits) (let [(b n) (stem:match "^(.-)_(%d+)$")]
                        (if (and b (> (length b) 0) (< (length n) 10)) (values b n) (values stem nil)))
        width (if digits (length digits) 0)
        number (if digits (tonumber digits) 1)]
    (var count (+ number 1))
    (fn candidate-of [n] (.. base "_" (if (> width 0) (string.format (.. "%0" width "d") n) (tostring n)) extension))
    (var candidate (candidate-of count))
    (while (taken? candidate)
      (set count (+ count 1))
      (set candidate (candidate-of count)))
    candidate))

;;; Zuletzt geöffnete Projekte

(fn recent-line [path]
  "Die Zeile eines Projektpfads: wörtlich; ein Pfad, der mit # oder \\ beginnt oder einen Zeilenumbruch enthält, mit
  einem \\ davor und den Zeichen \\, Zeilenvorschub und Wagenrücklauf als \\\\, \\n und \\r."
  (if (or (path:find "^[#\\]") (path:find "[\r\n]"))
      (.. "\\" (pick-values 1 (path:gsub "[\\\r\n]" {"\\" "\\\\" "\n" "\\n" "\r" "\\r"})))
      path))

;; Erste Zeile der Listendatei in der heutigen Fassung; ohne sie gilt die ältere Regel (recent-old).
(local RECENT-HEAD "# recent 2: zuletzt geöffnete Projekte des Editors, eines je Zeile, Pfade wörtlich (zuletzt geöffnet zuerst).")

(fn recent-old [text]
  "Listen ohne Kopfzeile: # schneidet überall ab, Leerraum am Rand fällt."
  (let [result []]
    (each [line (string.gmatch text "[^\r\n]+")]
      (let [clean (trim (or (string.match line "^([^#]*)") ""))]
        (when (not= clean "") (table.insert result clean))))
    result))

(fn recent-parse [text]
  "Die zuletzt geöffneten Projekte aus dem Text der Listendatei: eine Zeile je Projekt, wörtlich (auch Leerraum und #
  im Pfad); Zeilen, die mit # beginnen, sind Kommentare, mit \\ beginnende schreibt recent-line. Ohne die Kopfzeile
  gilt die ältere Regel."
  (if (not text) []
      (not= (string.match text "^[^\r\n]*") RECENT-HEAD) (recent-old text)
      (icollect [line (string.gmatch text "[^\r\n]+")]
        (if (= (line:sub 1 1) "#") nil
            (= (line:sub 1 1) "\\")
            (pick-values 1 (string.gsub (line:sub 2) "\\([\\nr])" {"\\" "\\" "n" "\n" "r" "\r"}))
            line))))

(fn recent-format [paths]
  "Text der Listendatei: Kopfzeile, danach ein Pfad je Zeile (zuletzt geöffnet zuerst)."
  (let [lines [RECENT-HEAD "# Löschen leert die Startseite."]]
    (each [_ path (ipairs (or paths []))]
      (when (not= path "") (table.insert lines (recent-line path))))
    (.. (table.concat lines "\n") "\n")))

(fn recent-add [paths path limit]
  "Neue Liste mit path vorn; ein schon vorhandener Pfad wandert nach vorn, die Liste bleibt bei limit Einträgen."
  (let [maximum (or limit RECENT-LIMIT)
        result [path]]
    (when (> maximum 0)
      (each [_ other (ipairs (or paths []))]
        (when (and (not= other path) (< (length result) maximum))
          (table.insert result other))))
    result))

(fn example-path? [path examples]
  "Ob path ein Beispielprojekt der Engine ist: genau ein Eintrag von examples (relativ zur Engine, „examples/x“) oder ein
  absoluter Pfad, der damit endet. Beispiele öffnen an Ort und Stelle (ohne Kopie) und stehen nur unter „Beispiele“,
  nie unter „Zuletzt geöffnet“."
  (let [clean (string.match (tostring (or path "")) "^(.-)/*$")]
    (var found false)
    (each [_ example (ipairs (or examples [])) &until found]
      (when (or (= clean example)
                (and (> (length clean) (+ (length example) 1))
                     (= (clean:sub (- (length example))) example)
                     (= (clean:sub (- (+ (length example) 1)) (- (+ (length example) 1))) "/")))
        (set found true)))
    found))

(fn display-path [path home]
  "Pfad für die Startseite: das Benutzerverzeichnis als „~“ (wie Godot und VS Code), sonst unverändert."
  (let [text (tostring (or path ""))]
    (if (and home (> (length home) 0) (= (text:sub 1 (length home)) home)
             (let [rest (text:sub (+ (length home) 1))] (or (= rest "") (= (rest:sub 1 1) "/"))))
        (.. "~" (text:sub (+ (length home) 1)))
        text)))

(fn date-text [modified now]
  "Datum einer Änderung für die Startseite: „heute“, „gestern“, sonst TT.MM.JJJJ (Ortszeit); nil ohne Zeit."
  (when (and modified (> modified 0))
    (let [day (os.date "*t" modified)
          today (os.date "*t" now)
          yesterday (os.date "*t" (- now 86400))
          same? (fn [a b] (and (= a.year b.year) (= a.month b.month) (= a.day b.day)))]
      (if (same? day today) (t :ed.project_ui.date_today)
          (same? day yesterday) (t :ed.project_ui.date_yesterday)
          (os.date "%d.%m.%Y" modified)))))

{:RECENT-LIMIT RECENT-LIMIT :display-path display-path :date-text date-text
 :settings-of settings-of :project-name project-name :directory-names directory-names :ordered-directories ordered-directories
 :symbol-for symbol-for :project-file? project-file? :project-file-name project-file-name :root-nodes root-nodes :children-nodes children-nodes :insert-children insert-children
 :index-of index-of :node-depth node-depth :openable? openable? :path-problem path-problem
 :workspace-problem workspace-problem :duplicate-name duplicate-name
 :recent-parse recent-parse :recent-format recent-format :recent-add recent-add :example-path? example-path?}
