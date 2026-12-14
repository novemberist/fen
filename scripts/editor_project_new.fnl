;; Anlegen im Editor: Arten neuer Dateien, Namen, Pfade und Vorlagentexte für „Datei → Neu ▸ …“, das
;; Kontextmenü „Neu ▸“ des Projektbaums, „Als Vorlage speichern“ und „Neues Projekt …“. Ohne Engine; die
;; Anwendung schreibt die Dateien (editor_new.fnl).
;;
;;   (local new (require :editor_project_new))
;;   (new.name-problem :scene "hof")              ; nil oder der Grund
;;   (new.path-of :scene "scenes" "hof")          ; "scenes/yard.scene"
;;   (new.files-of :scene "scenes/yard.scene" exists?)   ; [{:path :text} …], Szene samt Umgebung
;;   (new.project-target "/home/a/wald")          ; "/home/a" "wald" oder nil und der Grund
;;   (new.project-files "wald")                   ; [{:path :text} …] eines neuen Projekts
(local choices (require :component_choices))
(local {: t} (require :lang))
;; Wörter mit Leerzeichen oder Anführungszeichen schreibt der Zeilenschreiber der Szenen- und Materialdateien
;; in Anführungszeichen (sonst ergäbe „Mein Hof“ zwei Wörter).
(local {: encode : quoted} (require :text_lines))

;; Je Art: Ordner, in den „Datei → Neu“ legt (im Projektbaum der gewählte), und Endung. Die Folge ist die der Menüs.
(local KINDS {:scene {:folder "scenes" :extension ".scene"}
              :material {:folder "materials" :extension ".material"}
              :nodegroup {:folder "materials/groups" :extension ".nodegroup"}
              :environment {:folder "scenes" :extension ".environment"}
              :script {:folder "scripts" :extension ".fnl"}})
(local ORDER [:scene :material :nodegroup :environment :script])

(fn kind-of [kind] (. KINDS kind))

(fn control? [text]
  (not= nil (text:find "[%z\1-\31\127]")))

(fn script-name-problem [name]
  "Ein Skriptname muss nach der Komponentenregel eindeutig zurückführen (tor_zone → TorZone → tor_zone); „tor_2x“ und
  „a__b“ ergäben einen Namen, den der Lader unter einem anderen Dateinamen sucht."
  (if (not (name:match "^[a-z][a-z0-9_]*$")) (t :ed.new.script_name)
      (let [component (choices.component-name-of name)
            snake (let [snake (component:gsub "%u" (fn [letter] (.. "_" (letter:lower))))]
                    (if (= (snake:sub 1 1) "_") (snake:sub 2) snake))]
        (when (or (not (component:match "^[A-Z][A-Za-z0-9]*$")) (not= snake name))
          (t :ed.new.script_name_roundtrip {:name name :component component})))))

(fn name-problem [kind name]
  "Warum name kein Name einer neuen Datei dieser Art sein kann (ohne Ordner und Endung), sonst nil. Ein Skript
  folgt der Regel der Skriptkomponente (der Name wird die Komponente); ein Material trägt den glTF-Namen genau, der
  Groß- und Kleinschreibung und Leerzeichen kennt."
  (let [name (or name "")]
    (if (not (kind-of kind)) (t :ed.new.unknown_kind {:kind (tostring kind)})
        (= kind :script) (script-name-problem name)
        (= name "") (t :ed.new.name_missing)
        (control? name) (t :ed.new.name_control)
        (name:find "[/\\]") (t :ed.new.name_slash)
        (= (name:sub 1 1) ".") (t :ed.new.name_dot)
        (> (length name) 100) (t :ed.new.name_long)
        nil)))

(fn script-component-name [name]
  "Der Komponentenname einer neuen Skriptdatei (tor_zone → TorZone)."
  (choices.component-name-of name))

(fn path-of [kind folder name]
  "Projektpfad der neuen Datei: Ordner (leer = Wurzel des Projekts), Name und Endung der Art."
  (let [folder (or folder (. (kind-of kind) :folder))
        file (.. name (. (kind-of kind) :extension))]
    (if (= folder "") file (.. folder "/" file))))

(fn folder-of [id folder?]
  "Ordner eines Eintrags im Projektbaum: der Ordner selbst oder der, in dem die Datei liegt (Wurzel: \"\")."
  (if folder? id (or (id:match "^(.*)/[^/]*$") "")))

(fn without-extension [path extension]
  (if (= (path:sub (- (length extension))) extension) (path:sub 1 (- (length path) (length extension))) path))

;;; Vorlagentexte

(fn environment-text []
  "Eine neue Umgebung: Himmel an, Sonne schräg von vorn."
  (.. "environment 1\n"
      "# Umgebung: was die Datei nicht nennt, hat seine Vorgabe.\n"
      "sky on=true\n"
      "sun direction=0.4,0.8,0.5 color=1,1,1\n"))

(fn scene-text [environment]
  "Eine neue Szene: die Umgebung als Entity und eine Kamera (wie Unity „Basic“; das Licht ist die Sonne der
  Umgebung)."
  (.. "scene 1\n\n"
      "entity environment \"Umgebung\"\n"
      "  environment path=" (encode environment) "\n\n"
      "entity camera \"Kamera\"\n"
      "  transform position=0,4,8 rotation=-25,0,0\n"
      "  camera\n"))

(fn material-text [name]
  "Ein neues Material: hellgraue, mittelraue Oberfläche, der Titel ist der Name."
  (.. "material 1\n"
      "title " (quoted name) "\n\n"
      "surface base=0.8,0.8,0.8 rough=0.5 metal=0\n"))

(fn nodegroup-text []
  "Eine neue Knotengruppe: ein Eingang, direkt am Ausgang (ohne Ausgang gälte sie als fehlerhaft). Ohne title:
  Sie heißt wie ihre Datei."
  (.. "nodegroup 1\n"
      "node value group-input\n"
      "node out group-output\n"
      "wire value out.value\n"))

(fn files-of [kind path exists?]
  "Die Dateien, die „Neu“ für die Art anlegt: [{:path :text} …]. Eine Szene nennt ihre Umgebung neben sich
  (<Name>.environment); gibt es die schon (exists?), nimmt sie die vorhandene, statt sie zu überschreiben."
  (let [name (or (path:match "([^/]+)$") path)]
    (if (= kind :scene)
        (let [environment (.. (without-extension path ".scene") ".environment")
              scene {: path :text (scene-text environment)}]
          (if (exists? environment) [scene] [scene {:path environment :text (environment-text)}]))
        (= kind :material) [{: path :text (material-text (without-extension name ".material"))}]
        (= kind :nodegroup) [{: path :text (nodegroup-text)}]
        (= kind :environment) [{: path :text (environment-text)}]
        (= kind :script) [{: path :text (choices.script-template (choices.component-name-of (without-extension name ".fnl")))}]
        [])))

;;; Vorlage aus der Auswahl

(fn prefab-name [title key]
  "Vorschlag für den Dateinamen einer Vorlage aus Name oder Kennung: klein, Umlaute umschrieben, sonst - ."
  (let [base (string.lower (or title key ""))
        spelled (-> base (: :gsub "ä" "ae") (: :gsub "ö" "oe") (: :gsub "ü" "ue") (: :gsub "Ä" "ae")
                    (: :gsub "Ö" "oe") (: :gsub "Ü" "ue") (: :gsub "ß" "ss"))
        slug (-> spelled (: :gsub "[^a-z0-9_-]+" "-") (: :gsub "^-+" "") (: :gsub "-+$" ""))]
    (if (= slug "") (or key "prefab") slug)))

;;; Neues Projekt

(fn project-target [text]
  "Wohin „Neues Projekt …“ das Projekt legt: Ordner und Name aus „ordner/name“ (absolut oder relativ zum Verzeichnis
  der Engine), wie Godot Pfad und Namen erfragt. Der Name folgt den Regeln für Projektnamen (Kleinbuchstaben,
  Ziffern, - und _, nicht - vorn). nil und der Grund, wenn nicht. Ob es das Ziel schon gibt, prüft der Aufrufer."
  (let [text (string.match (or text "") "^%s*(.-)/*%s*$")
        (parent name) (text:match "^(.*)/([^/]*)$")]
    (if (not parent) (values nil (t :ed.new.project_folder))
        (= name "") (values nil (t :ed.new.name_missing))
        (or (not (name:match "^[a-z0-9_-]+$")) (= (name:sub 1 1) "-")) (values nil (t :ed.new.project_name))
        (parent:find "%.%.") (values nil (t :ed.new.project_folder))
        (values parent name))))

;; Ordner eines neuen Projekts (wie die Beispiele); leere bekommen keine Datei.
(local PROJECT-FOLDERS ["scenes" "scripts" "materials" "assets"])

(fn project-files [name]
  "Die Dateien eines neuen Projekts name: project.game, die Startszene samt Umgebung und das Skript, das sie aufstellt
  ([{:path :text} …], relativ zum Projekt). Gestartet zeigt es den Himmel aus der Kamera der Szene."
  (let [script (.. "scripts/" name ".fnl")
        files [{:path "project.game"
                :text (.. "title = " name "\n"
                          "script = " script "\n"
                          "# Die Szene, mit der das Spiel beginnt: Das Skript stellt sie mit start-scene auf, der Editor\n"
                          "# öffnet sie mit dem Projekt.\n"
                          "start-scene = scenes/main.scene\n")}
               {:path script
                :text (.. ";; " name ": Einstieg des Spiels. init stellt die Startszene auf (start-scene in project.game).\n"
                          "(fn _G.init []\n"
                          "  (assert (start-scene) \"Startszene nicht ladbar (start-scene in project.game)\"))\n\n"
                          "(fn _G.update [_dt _time] nil)\n")}]]
    (each [_ file (ipairs (files-of :scene "scenes/main.scene" (fn [] false)))]
      (table.insert files file))
    files))

{: KINDS : ORDER : PROJECT-FOLDERS : project-files : kind-of : name-problem : script-component-name : path-of : folder-of : files-of : environment-text : scene-text
 : material-text : prefab-name : project-target}
