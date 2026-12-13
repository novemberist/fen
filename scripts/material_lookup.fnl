;; Welches Material gehört zu einem Teil? Die eine Auflösung nach Namen, ohne Engine: dieselbe Rechnung für das
;; Anwenden in der Engine (materials.fnl) und die Prüfwerkzeuge.
;;
;; Das glTF-Material „Holz“ des Modells assets/models/kiste.glb sucht in dieser Folge, der nächste gewinnt:
;;   1. assets/models/kiste.materials/Holz.material     Ordner des Modells
;;   2. materials/Holz.material                         gemeinsamer Ordner des Projekts
;; Der Name ist der des glTF-Materials, genau so geschrieben (Groß und klein zählen).

(local SHARED-FOLDER "materials")

(fn shared-folders []
  "Die gemeinsamen Ordner, in denen Materialdateien liegen: einer, `materials` im Projekt. Eine Liste, damit die
  Rangfolge dieselbe Form hat wie der Bestand je Ordner (new-index)."
  [SHARED-FOLDER])

(fn project-path [path]
  "Ein Pfad im Projekt: ohne ./ und leere Glieder. nil, wenn er absolut ist, über die Wurzel hinausführt oder leer
  ist. Der Pfad wird wörtlich genommen: Ein Verweis in einer .material-Datei (parent path=…) meint genau diese
  Stelle. Nur Modellnamen der Engine übersetzt vorher model-project-path."
  (when (and (= (type path) :string) (not= path "") (not= (path:sub 1 1) "/"))
    (let [parts []]
      (var good true)
      (each [part (path:gmatch "[^/]+")]
        (if (= part ".") nil
            (= part "..") (set good false)
            (table.insert parts part)))
      (when (and good (> (length parts) 0)) (table.concat parts "/")))))

(fn model-file [model]
  "Der Dateipfad eines Modellnamens: ohne #Knoten."
  (or (model:match "^(.-)#") model))

(fn translate-model-file [file roots]
  "Die längste Wurzel aus roots ([wurzel präfix]), mit der file beginnt, fällt weg und wird durch ihren präfix
  ersetzt; ohne passende Wurzel gilt file als Projektpfad. Die Prüfung von project-path folgt. Zweiter Wert: die
  passende Wurzel (nil ohne)."
  (var best nil)
  (each [_ pair (ipairs (or roots []))]
    (let [root (. pair 1)
          prefix (or (. pair 2) "")]
      (when (and (= (type root) :string) (> (length root) 0) (not= root "."))
        (let [head (.. root "/")]
          (when (and (= (file:sub 1 (length head)) head)
                     (or (not best) (> (length root) best.length)))
            (set best {:length (length root) : root :prefix prefix :rest (file:sub (+ 1 (length head)))}))))))
  (if best
      (values (project-path (if (= best.prefix "") best.rest (.. best.prefix "/" best.rest))) best.root)
      (project-path file)))

(fn model-project-path [model roots]
  "Der Projektpfad eines Modellnamens, den die Engine beim Aufstellen nennt (scene_source.f90). `asset_path`
  (src/core/project.f90) stellt die Wurzel voran, in der die Datei liegt: das Verzeichnis des Arbeitsbereichs, das des
  Spiels oder – wenn assets auf eine festgehaltene Umwandlergeneration zeigt – deren Pfad, der <Spiel>/assets
  ersetzt (pinned_path). roots nennt je Wurzel den Projektpfad, der an ihre Stelle tritt ([wurzel präfix]); die
  längste passende Wurzel gewinnt. Ein Name ohne passende Wurzel ist schon ein Projektpfad und bleibt, wie er ist;
  der Anhang #Knoten bleibt am Namen. nil, wenn er außerhalb des Projekts liegt (absolut, ..). Zweiter Wert: die
  Wurzel, die der Name trägt (nil ohne), damit der Aufrufer den Ordner des Modells in genau dieser Wurzel liest
  (zwei Wurzeln können denselben Projektpfad tragen)."
  (when (= (type model) :string)
    (let [file (model-file model)
          suffix (or (model:match "^[^#]*(#.*)$") "")
          (clean root) (when file (translate-model-file file roots))]
      (when clean (values (.. clean suffix) root)))))

(fn model-file? [path]
  "Ob path ein Modell ist (Endung .glb, .gltf oder .obj, Groß und klein gleich)."
  (let [extension (and (= (type path) :string) (path:match "%.([^./]+)$"))
        lower (and extension (string.lower extension))]
    (or (= lower "glb") (= lower "gltf") (= lower "obj"))))

(fn model-folder [model]
  "Der Ordner eines Modells: kiste.glb#Deckel → kiste.materials."
  (let [file (model-file model)]
    (.. (or (file:match "^(.*)%.[^./]+$") file) ".materials")))

(local MODEL-EXTENSIONS ["glb" "gltf" "obj"])

(fn folder-model [path exists?]
  "Die Zuordnung des Ordners eines Modells, umgekehrt: <Stamm>.materials/<Name>.material → (<Stamm>.glb, .gltf oder
  .obj, Name), die erste Datei, die es gibt (exists? prüft einen Pfad). nil für eine Datei außerhalb eines solchen
  Ordners (gemeinsame Materialien gelten für viele Modelle). Eine Stelle für den Materialreiter
  (editor_material_base) und die Werkzeuge; das glb-Glied der Kette hängt daran."
  (let [(stem name) (when (= (type path) :string) (path:match "^(.*)%.materials/([^/]+)%.material$"))]
    (when stem
      (let [model (accumulate [found nil _ extension (ipairs MODEL-EXTENSIONS) &until found]
                    (let [candidate (.. stem "." extension)]
                      (when (exists? candidate) candidate)))]
        (when model (values model name))))))

(fn rename-pairs [from to]
  "Die Paare (alt neu), die ein Umbenennen in Materialdateien trifft: die Datei selbst und, wenn ein Modell umbenannt
  wird, sein Begleitordner <Stamm>.materials. Eine Stelle für den Editor und die
  Werkzeuge."
  (let [pairs [[from to]]]
    (when (and (model-file? from) (model-file? to) (not= from to))
      (table.insert pairs [(model-folder from) (model-folder to)]))
    pairs))

(fn file-name [name]
  "Der Dateiname eines glTF-Materials, oder nil, wenn der Name nicht als Dateiname geht (dann gibt es keinen Treffer
  nach Namen)."
  (when (and (= (type name) :string) (not= name "") (not (name:find "/" 1 true)) (not= name ".") (not= name ".."))
    (.. name ".material")))

(fn new-index [folders list-directory]
  "Merkt je gemeinsamem Ordner seine Materialdateien: list-directory liefert zu einem Ordner die Dateinamen oder nil.
  Die Folge von folders ist die Rangfolge."
  (let [index {: folders :names {}}]
    (each [rank folder (ipairs folders)]
      (each [_ name (ipairs (or (list-directory folder) []))]
        (when (= (name:sub -9) ".material")
          (let [hits (or (. index.names name) [])]
            (table.insert hits (.. folder "/" name))
            (tset index.names name hits)))))
    index))

(fn model-names [list-directory model]
  "Die Materialdateien im Ordner eines Modells als Menge."
  (let [names {}]
    (each [_ name (ipairs (or (list-directory (model-folder model)) []))]
      (when (= (name:sub -9) ".material") (tset names name true)))
    names))

(fn find [index model local-names name]
  "Das Material eines Teils: {:path :why (:model oder :shared) :shadows [Pfade, die es verdeckt]} oder nil. local-names
  kommt aus model-names."
  (let [file (file-name name)]
    (when file
      (let [shared (or (. index.names file) [])]
        (if (. local-names file)
            {:path (.. (model-folder model) "/" file) :why :model :shadows shared}
            (> (length shared) 0)
            (let [shadows []]
              (for [rank 2 (length shared)] (table.insert shadows (. shared rank)))
              {:path (. shared 1) :why :shared : shadows})
            nil)))))

{: shared-folders : project-path : model-project-path : model-file : model-file? : model-folder : file-name : new-index : model-names
 : find : rename-pairs : folder-model}
