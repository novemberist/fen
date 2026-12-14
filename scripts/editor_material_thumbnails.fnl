;; Kleinbilder der Materialien — der Kern ohne Oberfläche. Er findet die `.material`-Dateien des Projekts,
;; rechnet je Datei Schlüssel und Stand und backt fehlende Bilder nebenher: eine Kugel auf einer eigenen Bühne der
;; Engine (editor_preview_stage.fnl: eigene Ansicht 96², Licht „Studio“ wie im Materialreiter, die Welt sieht sie
;; nicht), das Material über die Setzer auf sie gelegt, `save-view` (Bild der Ansicht mit durchsichtigem Grund).
;; Abnehmer: das Projekt-Dock (editor_material_dock.fnl, Kacheln und Liste) und die Materialwahl
;; (editor_material_parts.fnl).
;;
;; - **Gebacken** wird die Kette (`material_chain`, offene Fassung vor der Platte), nicht der Text der eigenen Datei:
;;   Eine Materialinstanz zeigt, was sie erbt. Eine abgelehnte Kette (Kreis, fehlendes Glied) bekommt kein Bild,
;;   sondern `:problem` mit dem Grund.
;; - **Schlüssel** = FNV-1a über das zusammengelegte Dokument ohne die Zeilen `title`, `parent` und `layout`, das
;;   Projekt und den Stand aller gelesenen Bilder. Eine leere Instanz und ihr Elternmaterial teilen sich ein Bild;
;;   Umbenennen oder `title` ändern backt nicht neu.
;; - **Stand je Eintrag** über alle Glieder der Kette (Vorbild `chain-stamp` in editor_material_base.fnl): je Glied die
;;   offene Revision samt Ladegeneration, sonst Größe, Zeit und Inhalt auf der Platte, „fehlt“ ohne Datei. Nur bei
;;   geändertem Stand wird ein Eintrag neu gelesen.
;; - **Ordner mit Fassung:** Bilder liegen unter `<Schreibwurzel>screenshots/material_thumbnails/<Fassung>/<Schlüssel>.png`
;;   (dort, wo save-view schreibt); die Fassung hasht, was alle Bilder gleichermaßen ändert (Größe, Kugelmodell, Kamera,
;;   Umgebungsdateien und Licht der Bühne). Beim ersten Gebrauch je Sitzung fallen alle anderen Ordner (und der alte Ort
;;   material_browser) fort, im eigenen bleiben höchstens MAX-IMAGES Bilder (die ältesten nach Änderungszeit fallen
;;   fort; gelesen wird nie berührt).
;;
;; - **Bedarf je Abnehmer**: `want` nennt je Abnehmer (`:dock`, `:picker`) die Pfade, deren Bilder er
;;   zeigt, die sichtbaren zuerst. Gebacken und geprüft wird nur, was ein Abnehmer nennt; ohne Bedarf ruht die
;;   Bühne. Der Prüftakt (alle 60 Schritte, bei neuem Bedarf sofort) rechnet nur die Bedarfsliste nach, keinen
;;   Projektscan; den macht `refresh` (Öffnen der Materialwahl, Zuweisungen der Sitzung).
;; - **Ruhe:** Ändert sich eine offene Materialfassung, backt der Kern erst nach RESTING-STEPS Schritten ohne weitere
;;   Änderung (kein Bild je Griffzug) und prüft dann sofort nach. **Eingabepause** (das Backen hält den Hauptfaden
;;   an): Ein Bild beginnt nur, wenn INPUT-QUIET-STEPS Schritte lang keine Eingabe kam.
;; - **Ankunft:** Ein neues Bild je Pfad sammelt `take-arrivals`; der Abnehmer setzt nur dessen Kachel neu.
;;
;;   (thumbs.state f)            ; {:entries [...] :known {Pfad Eintrag} ...}
;;   (thumbs.refresh f)          ; Projektscan: Dateiliste und geänderte Einträge neu lesen
;;   (thumbs.want f :dock pfade n) ; Bedarf eines Abnehmers, n vorn im Bild (nil oder [] nimmt ihn fort)
;;   (thumbs.step f)             ; je Schritt (Prüftakt und Backen, nur mit Bedarf)
;;   (thumbs.take-arrivals f)    ; {Pfad Bild} seit dem letzten Abholen
;;   (thumbs.known-thumbnail f path)
(local engine (require :engine))
(local ffi (require :ffi))
(local mt (require :material_text))
(local lookup (require :material_lookup))
(local mg (require :material_graph))
(local groups (require :material_groups))
(local chain-lib (require :material_chain))
(local preview (require :material_preview))
(local project (require :editor_project))
(local base (require :editor_material_base))
(local session-lib (require :editor_session))
(local preview-stage (require :editor_preview_stage))
(local {: t} (require :lang))

;; Bühne der Kleinbilder: eine eigene, getrennt von der des Materialreiters und der Welt. Die Kugel ist eine eigene
;; Modellinstanz (eigener Pfad): Sie berührt die Vorschau des Materialreiters nicht, und der Programmbesitzer
;; (Modell|nil) ist ein anderer.
(local STAGE :editor-thumbnails)
(local BODY "assets/editor/models/preview_sphere_thumbnails.glb")
(local THUMB-EDGE 96)
;; Die gemeinsame Vorgabe der Vorschaukamera: Gierung, Neigung und ein Abstand, der die Hüllkugel im
;; Bild der Seitenverhältnisse rahmt. Der Materialreiter nimmt dieselbe Funktion für „Kamera zurücksetzen“, die
;; Kleinbilder für jedes Bild; mit der Sonne an der Gierung der Ansicht (editor_preview_stage) haben beide dasselbe
;; Licht relativ zur Ansicht.
(local DEFAULT-YAW 0.7)
(local DEFAULT-PITCH 0.32)
;; Der Körper füllt das Bild: Anteil der kürzeren Seite. Halber Öffnungswinkel der Kamera (50° senkrecht).
(local CAMERA-FILL 0.92)
(local CAMERA-HALF-TAN (math.tan (math.rad 25)))
;; Halbmesser der Kugel der Kleinbilder (preview_sphere_thumbnails.glb, Mitte im Ursprung).
(local BODY-RADIUS 0.5)
(local CAMERA-LENS [50 0.05 100])
;; Ein Bild nach dem anderen; nach so vielen Schritten ohne Stand :done gilt ein Auftrag als gescheitert.
(local BAKE-TIMEOUT 90)
;; Zwischen zwei Bildern so viele Schritte (nebenher wenige Bilder je Sekunde, nicht je Schritt eins).
(local BAKE-GAP 6)
;; Prüftakt: so viele Schritte zwischen zwei Prüfungen der sichtbaren Einträge des Bedarfs.
(local CHECK-STEPS 60)
;; Der Rest des Bedarfs (nicht sichtbar) wird gestaffelt geprüft: so viele Pfade je Schritt, reihum (alle 200 Pfade
;; eines Ordners in einem Schritt kosteten rund 3,7 ms alle 60 Schritte).
(local STAGGER-PATHS 4)
;; Ruhe nach einer Änderung einer offenen Materialfassung (kein Bild je Griffzug).
(local RESTING-STEPS 30)
;; Eingabepause: so viele Schritte ohne Eingabe (Maustaste, neu gedrückte Taste, Rad), bevor ein Bild beginnt.
(local INPUT-QUIET-STEPS 10)
;; Folge der Abnehmer beim Backen: die offene Materialwahl vor dem Dock, dann die übrigen nach Namen.
(local CONSUMER-ORDER [:picker :dock])
;; So tief liest der Kern Verzeichnisse (ein tiefer Baum ist kein Projekt mehr).
(local MAX-DEPTH 8)
;; save-view schreibt unter das Verzeichnis der Bildschirmfotos der Schreibwurzel (`W/screenshots/`, ohne W
;; `build/screenshots/`); darunter liegt der Zwischenspeicher, je Fassung ein Ordner.
(local FOLDER "material_thumbnails")
;; Ein alter Ort ohne Fassung; fällt beim Aufräumen mit fort.
(local OLD-FOLDER "material_browser")
;; Höchstens so viele Bilder im Ordner der Fassung; darüber fallen beim Start die ältesten fort.
(local MAX-IMAGES 2000)
;; Fassung von Schlüssel und Ordner; zählt hoch, wenn sich ändert, was ein Schlüssel bedeutet.
(local KEY-FORMAT 3)
;; Zeilen ohne Wirkung auf das Bild: Name, Elternverweis (die Kette ist schon zusammengelegt) und Lagen im Editor.
;; textures wirkt nicht: Eine solche Zeile, auch eine geerbte, ändert das Bild nicht.
(local KEY-SKIPPED {:title true :parent true :layout true :textures true})
(local GRAPH-LINES {:node true :wire true :bake true})

(fn message [text]
  (let [callback (. (. (require :editor_app_state) :callbacks) "document-message")]
    (when callback (callback text))))

;;; Hilfen

;; FNV-1a mit 64 Bit: 32 Bit in Doppelgenauigkeit verlören im Produkt die unteren Bits (Zwischenwerte bis 2^56), so
;; träfen sich etwa base=0.296,0.512,0 und base=0.36,0.044,0.124.
;; uint64_t rechnet in LuaJIT modulo 2^64, auch ohne JIT.
(local FNV-OFFSET (+ (* (ffi.new "uint64_t" 0xcbf29ce4) 4294967296) 0x84222325))
(local FNV-PRIME (ffi.new "uint64_t" 1099511628211))

(fn hash-text [text]
  "FNV-1a über die Bytes, 64 Bit als 16 Hexziffern."
  (var hash FNV-OFFSET)
  (for [index 1 (length text)]
    (set hash (* (bit.bxor hash (text:byte index)) FNV-PRIME)))
  (bit.tohex hash 16))

(fn canonical [value]
  "Ein fester Text eines Werts (Tabellen nach Schlüsseln geordnet) für die Fassung."
  (let [kind (type value)]
    (if (= kind :table)
        (let [keys (icollect [key _ (pairs value)] key)]
          (table.sort keys (fn [a b] (< (tostring a) (tostring b))))
          (.. "{" (table.concat (icollect [_ key (ipairs keys)] (.. (tostring key) "=" (canonical (. value key)))) ",")
              "}"))
        (= kind :number) (string.format "%.9g" value)
        (tostring value))))

(local read-at base.read-at)
(local read-file base.read-file)

(fn file? [path]
  (let [file (when path (io.open path "rb"))]
    (when file (file:close) true)))

(fn dirname [path]
  (or (path:match "^(.*)/[^/]+$") ""))

(fn file-part [path]
  (or (path:match "([^/]+)$") path))

;;; Fassung des Ordners

(fn default-view [aspect radius]
  "Die Vorgabe der Vorschaukamera: Gierung 0,7, Neigung 0,32; der Abstand rahmt eine Hüllkugel radius im Bild mit
  Seitenverhältnis aspect (die kürzere Seite, wie im Materialreiter). Kamera 50° senkrecht."
  (let [ratio (if (and aspect (> aspect 0)) aspect 1)
        half (math.atan (* CAMERA-HALF-TAN (math.min 1 ratio)))]
    {:yaw DEFAULT-YAW :pitch DEFAULT-PITCH
     :distance (/ radius (* (math.sin half) CAMERA-FILL))}))

(fn camera-values []
  (let [view (default-view (/ THUMB-EDGE THUMB-EDGE) BODY-RADIUS)
        cp (math.cos view.pitch)]
    (values [(* view.distance cp (math.sin view.yaw))
             (* view.distance (math.sin view.pitch))
             (* view.distance cp (math.cos view.yaw))]
            [0 0 0])))

(fn version-inputs []
  "Was alle Bilder gleichermaßen ändert: Fassung, Bildgröße, Kugelmodell (Pfad und Inhalt), die Vorgabe der Kamera,
  Inhalt aller Umgebungsdateien der Bühne und ihre Lichtwerte (Sonne der Bühne, Vorgabelicht). Kommentare der
  Umgebungsdateien zählen mit (Inhalt). Eine Lichtfassung von Hand gibt es nicht."
  (let [environments {}]
    ;; Gelesen wird die Datei, die auch die Bühne liest (asset-file, wie set-view-environment).
    (each [name path (pairs preview-stage.ENVIRONMENTS)]
      (tset environments name (or (read-at (engine.asset-file path)) "missing")))
    {:format KEY-FORMAT :edge THUMB-EDGE :body BODY :body-content (hash-text (or (read-file BODY) "missing"))
     :view (default-view 1 BODY-RADIUS) :lens CAMERA-LENS
     : environments :sun preview-stage.SUN :default-light preview-stage.DEFAULT-LIGHT}))

(fn version-of [inputs]
  "Der Name des Ordners zu den Eingaben (FNV-1a über ihren festen Text)."
  (hash-text (canonical inputs)))

(fn write-root []
  "Die Schreibwurzel wie save-view sie nimmt: `W/` oder `build/` (engine_paths)."
  (or (?. package.loaded :engine_paths :root) "build/"))

(fn cache-root [] (.. (write-root) "screenshots/" FOLDER))

(fn absolute [path]
  "path als absoluter Pfad: relative Pfade gelten gegen die Engine-Wurzel R (das Arbeitsverzeichnis des Laufs;
  FEN_ROOT, sonst PWD; ein leeres FEN_ROOT gilt als nicht gesetzt). nil, wenn sich R nicht absolut
  nennen lässt: Dann räumt der Kern nicht auf (ein relativer Pfad ginge über die Suchfolge von list-directory und träfe
  womöglich das Projekt)."
  (if (= (path:sub 1 1) "/")
      path
      (let [given (os.getenv "FEN_ROOT")
            root (if (and given (not= given "")) given (os.getenv "PWD"))]
        (when (and root (= (root:sub 1 1) "/"))
          (.. (pick-values 1 (root:gsub "/+$" "")) "/" (pick-values 1 (path:gsub "^%./" "")))))))

(fn remove-tree [path depth]
  "Löscht einen Ordner (absoluter Pfad) samt Inhalt (höchstens zwei Ebenen tief, mehr legt der Kern nie an)."
  (each [_ row (ipairs (or (engine.list-directory-absolute path) []))]
    (let [child (.. path "/" row.name)]
      (if (and (= row.kind :directory) (< depth 2))
          (remove-tree child (+ depth 1))
          (os.remove child))))
  (os.remove path))

(fn trim [folder limit]
  "Lässt im Ordner (relativ zu R oder absolut) höchstens limit Bilder; darüber fallen die ältesten (Änderungszeit beim
  Schreiben, bei gleicher Zeit nach Namen) fort. Liefert die Zahl der gelöschten."
  (let [where (absolute folder)
        names (icollect [_ row (ipairs (or (and where (engine.list-directory-absolute where)) []))]
                (when (and (= row.kind :file) (row.name:match "%.png$")) row.name))
        surplus (- (length names) limit)]
    (if (<= surplus 0)
        0
        (let [dated (icollect [_ name (ipairs names)]
                      (let [info (engine.file-info-absolute (.. where "/" name))]
                        {: name :modified (or (and info info.modified) 0)}))]
          (table.sort dated (fn [a b] (if (= a.modified b.modified) (< a.name b.name) (< a.modified b.modified))))
          (for [index 1 surplus]
            (os.remove (.. where "/" (. (. dated index) :name))))
          surplus))))

(fn clean [version limit]
  "Beim ersten Gebrauch je Sitzung: alle Ordner unter material_thumbnails außer dem der Fassung fort, dazu der alte Ort
  material_browser, im eigenen höchstens limit Bilder. Liefert die Zahl der entfernten Ordner."
  (let [root (absolute (cache-root))
        old (absolute (.. (write-root) "screenshots/" OLD-FOLDER))
        rows (and root (engine.list-directory-absolute root))]
    (var removed 0)
    (when (and old (engine.list-directory-absolute old))
      (remove-tree old 1)
      (set removed (+ removed 1)))
    (each [_ row (ipairs (or rows []))]
      (when (not= row.name version)
        (remove-tree (.. root "/" row.name) 1)
        (set removed (+ removed 1))))
    (when rows (trim (.. root "/" version) (or limit MAX-IMAGES)))
    removed))

;;; Zustand

;; Einmal je Laden des Moduls (F5 lädt es neu): alte Einträge des übernommenen Zustands sind geprüft.
(var sets-adopted false)

(fn adopt-sets [s]
  "Ein Zustand vor F5 aus der Zeit von `textures set=` trägt den Ordner unter sources.sets und einen Schlüssel samt der
  Zeile; bei leerem Ordner ist der Bildstand vor und nach F5 gleich, entry-of übernähme den alten Schlüssel. Solche
  Einträge fallen fort; was im Bedarf steht, liest der nächste Schritt neu."
  (when (not sets-adopted)
    (set sets-adopted true)
    (each [path entry (pairs s.known)]
      (when (?. entry :sources :sets 1)
        (tset s.known path nil)))
    (each [_ path (ipairs s.wanted)]
      (when (not (. s.known path)) (table.insert s.fresh-paths path))))
  s)

(fn adopt-format [s]
  "Ein Zustand aus einer Sitzung vor F5 mit anderer Fassung des Schlüssels (KEY-FORMAT) trägt Schlüssel
  nach der alten Rechnung; entry-of übernähme sie, solange Kette und Bilder gleich sind. Dann neue Fassung des Ordners,
  alle Einträge neu lesen (der Bedarf prüft im nächsten Schritt nach), die Bühne fort."
  (when (not= s.format KEY-FORMAT)
    (set s.format KEY-FORMAT)
    (set s.version (version-of (version-inputs)))
    (clean s.version MAX-IMAGES)
    (when (and s.entity (>= s.entity 0))
      (preview.release engine BODY s.holder)
      (engine.despawn s.entity))
    (set s.entity nil)
    (set s.preview (preview-stage.close s.preview))
    (set s.bake nil)
    (set s.known {})
    (set s.entries [])
    (set s.failed {})
    (set s.complete false)
    (set s.fresh-paths (icollect [_ path (ipairs (or s.wanted []))] path)))
  s)

(fn state [f]
  (or (and f.material-thumbnails (adopt-sets (adopt-format f.material-thumbnails)))
      (let [version (version-of (version-inputs))
            fresh {:entries [] :known {} :entity nil :preview nil :bake nil :failed {} :step-count 0
                   :holder {} :file-stamps {} :revision 0 :format KEY-FORMAT
                   :version version :bakes 0 :baked []
                   ;; Bedarf: je Abnehmer die Pfade, zusammen in Folge `wanted`; neue Pfade (`fresh-paths`) prüft der
                   ;; nächste Schritt.
                   :wants {} :wanted [] :wanted-set {} :fresh-paths [] :shown-counts {} :wanted-shown []
                   ;; Nichts fehlt mehr (bis neuer Bedarf, Prüftakt oder Projektscan): Bühne abgebaut.
                   :complete false :held {}
                   ;; Ruhe und Eingabepause: letzte Änderung einer offenen Fassung, letzte Eingabe (Schrittzähler).
                   :open-seen {} :open-count 0 :last-edit nil :recheck false :last-input nil
                   ;; Ankunft: Pfad → Bild seit dem letzten Abholen; `reported`: zuletzt gemeldetes Bild je Pfad.
                   :arrivals {} :reported {}}]
        (clean version MAX-IMAGES)
        (set f.material-thumbnails fresh)
        fresh)))

(fn thumbnail-path [s key]
  (.. (cache-root) "/" s.version "/" key ".png"))

(fn screenshot-name [s key]
  (.. FOLDER "/" s.version "/" key ".png"))

;;; Stand der gelesenen Dateien

;; Frischeregel und Lesen: base.file-stamp. Ein einmal gelesener Inhalt bleibt im Stand, bis sich Größe oder Zeit ändern
;; Das Kennwort des Inhalts ist hier ein FNV-1a, denn es steht im Schlüssel der Bilddatei.

(fn digest [text]
  (hash-text text))

(fn file-stamp [s path]
  "Der Stand einer Datei auf der Platte (base.file-stamp). Je Prüftakt einmal je Pfad (s.memo), nicht je Eintrag, der sie
  liest."
  (or (and s.memo (. s.memo path))
      (let [stamp (base.file-stamp s.file-stamps path digest)]
        (when s.memo (tset s.memo path stamp))
        stamp)))

(fn image-sources [document compiled]
  "Was ein Material an Bildern liest: Pfade der Zeilen environment und maps (je Kanal) und die Karten der sample-Knoten
  (Programmkarten und zur Teilkarte abgesenkte)."
  (let [images []]
    (each [_ pair (ipairs [["environment" "path"] ["maps" "color"] ["maps" "normal"] ["maps" "orm"] ["maps" "rough"]
                           ["maps" "metal"] ["maps" "occlusion"] ["maps" "emission"] ["maps" "height"]])]
      (let [value (and document (mt.value-at document (. pair 1) (. pair 2)))]
        (when (= (type value) :string) (table.insert images value))))
    ;; Bildnamen aus Rezepten (recipe:…) sind keine Dateien; ihr Inhalt steht über den Dokumenttext schon
    ;; im Schlüssel (kein file-info auf Rezepttexte).
    (each [_ map (ipairs (or (and compiled compiled.maps) []))]
      (when (and map.path (not (mg.image-name? map.path))) (table.insert images map.path)))
    (each [_ channel (ipairs ["color" "normal" "rough" "metal" "emission"])]
      (let [path (and compiled compiled.lowered (. compiled.lowered channel))]
        (when (and path (not (mg.image-name? path))) (table.insert images path))))
    {: images}))

(fn image-signature [s sources]
  "Der Stand aller gelesenen Bilder eines Eintrags; ändert sich eines, gilt der Eintrag als geändert."
  (let [parts (icollect [_ path (ipairs (or (and sources sources.images) []))] (file-stamp s path))]
    (table.concat parts "\u{2}")))

(fn link-stamp [f s path]
  "Der Stand eines Glieds der Kette: die offene Fassung (Revision und Ladegeneration, ein Neuladen ergibt wieder
  Revision 0), sonst der Stand auf der Platte samt Inhalt."
  (let [entry (and f.session (session-lib.find-entry f.session path))]
    (if entry
        (.. path "=r" (tostring entry.doc.revision) "/" (tostring (or entry.doc.generation 0)))
        (.. path "=" (file-stamp s path)))))

(fn chain-state [f s paths]
  "Der Stand der ganzen Kette eines Eintrags (alle Glieder, auch ein fehlendes oder wiederkehrendes)."
  (table.concat (icollect [_ path (ipairs (or paths []))] (link-stamp f s path)) "|"))

;;; Schlüssel

(fn key-text [document]
  "Der Text, über den der Schlüssel geht: die wirksamen Zeilen des zusammengelegten Dokuments ohne title, parent,
  layout und die entfallene Zeile textures, Wertzeilen vor dem Graphen, je Zeile die Wörter mit einem Leerzeichen. So
  gleicht eine leere Instanz ihrem Elternmaterial (dessen Dokument ohne parent ist es selbst, mit Layout und anderer Folge der Graphzeilen)."
  (let [value-lines [] graph []]
    (each [_ line (ipairs document.lines)]
      (when (and (= line.kind :line) (not (. KEY-SKIPPED line.name)))
        (let [graph? (. GRAPH-LINES line.name)]
          ;; Eine ungültige Wertzeile gilt nicht (wie beim Anwenden); Graphzeilen bleiben, ein Fehler zeigt sich.
          (when (or graph? (not line.bad))
            (table.insert (if graph? graph value-lines)
                          (table.concat (icollect [_ part (ipairs line.parts)] part.raw) " "))))))
    (.. (table.concat value-lines "\n") "\n\u{1}\n" (table.concat graph "\n"))))

(fn cache-key [document stamp]
  "FNV-1a über das wirksame Dokument, das Projekt und den Stand der gelesenen Bilder. Zwei Projekte mit gleichem Text,
  aber anderen Bildern unter demselben Pfad teilen sich keins."
  (hash-text (table.concat [(key-text document) (or (engine.workspace-directory) "") stamp] "\u{1}")))

;;; Dateien finden

(fn title-of [text path]
  "Der Anzeigename: die Zeile title (auch eine, die der Leser als Meldung führt), sonst der Dateiname ohne Endung."
  (let [(ok document) (if text (pcall mt.read-text text path) (values false nil))]
    (var title nil)
    (when (and ok (= (type document) :table))
      (let [line (mt.line-of document "title")
            part (and line (. line.parts 2))]
        (when (and part (= (type part.value) :string)) (set title part.value))))
    (if title title
        (let [name (file-part path)] (pick-values 1 (name:gsub "%.material$" ""))))))

(fn skip-folder? [name]
  (or (= name ".git") (= name "build") (= name "node_modules") (= name ".claude")))

(fn scan-folder [folder depth found]
  "Liest ein Verzeichnis des Projekts samt Unterordnern und sammelt die `.material`-Dateien (Projektpfade)."
  (when (<= depth MAX-DEPTH)
    (each [_ row (ipairs (or (engine.list-directory folder) []))]
      (let [path (if (= folder "") row.name (.. folder "/" row.name))]
        (if (= row.kind :directory)
            (when (not (skip-folder? row.name)) (scan-folder path (+ depth 1) found))
            (when (= (row.name:sub -9) ".material") (table.insert found path))))))
  found)

(fn roots [f]
  "Wo Materialien liegen können: die Ordner der Projektdatei und der gemeinsame Ordner `materials`."
  (let [settings (or f.project-settings {})
        names (project.directory-names settings)
        result []]
    (each [_ name (ipairs names)]
      (when (and (not= name "scripts") (engine.list-directory name)) (table.insert result name)))
    (each [_ name (ipairs (lookup.shared-folders))]
      (when (engine.list-directory name) (table.insert result name)))
    (let [seen {} unique []]
      (each [_ name (ipairs result)]
        (when (not (or (. seen name) (= name ".") (= name "..") (= (name:sub 1 1) "/")))
          (tset seen name true)
          (table.insert unique name)))
      unique)))

(fn scan [f]
  "Alle Materialien des Projekts, nach Pfad geordnet (die Folge des Dateisystems entscheidet nichts)."
  (let [found []]
    (each [_ folder (ipairs (roots f))] (scan-folder folder 0 found))
    (table.sort found)
    found))

(fn read-entry [f s path]
  "Liest den Eintrag einer Datei neu: Kette (offene Fassung vor der Platte), wirksames Dokument, Bilder, Schlüssel.
  Eine abgelehnte Kette bekommt keinen Schlüssel, sondern :problem mit dem Grund."
  (let [(chain reason visited) (chain-lib.resolve path (base.reader f))
        document (and chain chain.merged)
        ;; Das glb-Glied des Orts, nur aus dem Ordner des Modells (base.folder-of, kein gemerkter Anlass: ein
        ;; gemeinsames Material bleibt deckend). Es bestimmt die Mischart der Übersetzung und
        ;; am Körper Mischart, Schwelle und Alpha-Faktor.
        origin (and document (base.folder-of path))
        link (base.link origin)
        compiled (and document (groups.compile document (base.group-reader f)
                                               {:blend (. (chain-lib.mixing document link) :blend)}))
        ;; Das Glied steht im Schlüssel, die glb unter den beobachteten Pfaden (eine andere Mischart der glb ist ein
        ;; anderes Bild); ohne Glied bleibt beides aus.
        link-text (when link (.. "glb=" origin.model "|" link.blend "|" (tostring link.alpha) "|"
                                 (tostring link.cutoff)))
        ;; Knotengruppen: Ihre Pfade (samt fehlendem Glied) gehören zum Stand des Eintrags, ihre Texte zum Schlüssel;
        ;; ohne Aufruf bleibt beides aus (Schlüssel unverändert).
        group-paths (or (and compiled compiled.groups) [])
        paths (let [list (if chain (icollect [_ item (ipairs chain.paths)] item)
                             (and visited (> (length visited) 0)) visited
                             [path])]
                (each [_ item (ipairs group-paths)] (table.insert list item))
                ;; Die glb wird beobachtet, sobald es den Ort gibt, auch ohne lesbares Glied.
                (when origin (table.insert list origin.model))
                list)
        chain-state (chain-state f s paths)
        sources (image-sources document compiled)
        stamp (image-signature s sources)
        group-text (when (> (length group-paths) 0)
                     (table.concat (icollect [_ item (ipairs group-paths)]
                                     (.. item "=" (let [text (base.read-text f item)] (if text (hash-text text) "-"))))
                                   "\u{4}"))
        stamped (if group-text (.. stamp "\u{4}" group-text) stamp)
        key (and document (cache-key document (if link-text (.. stamped "\u{5}" link-text) stamped)))
        thumb (and key (thumbnail-path s key))]
    {: path :group (dirname path) : key : document : link : paths : chain-state : sources : stamp
     :problem (when (not chain) reason)
     :title (title-of (base.read-text f path) path)
     :thumb (and thumb (file? thumb) thumb)}))

(fn entry-of [f s path]
  "Eintrag einer Datei; gelesen und gerechnet wird nur, wenn sich der Stand der Kette oder der gelesenen Bilder
  geändert hat (oder der Eintrag unbekannt ist)."
  (let [info (engine.file-info path)]
    (when (and info (= info.kind :file))
      (let [known (. s.known path)]
        (if (and known (= known.chain-state (chain-state f s known.paths))
                 (= known.stamp (image-signature s known.sources)))
            known
            (let [entry (read-entry f s path)]
              (tset s.known path entry)
              entry))))))

(fn refresh [f]
  "Liest die Dateiliste und die geänderten Einträge neu; vorhandene Kleinbilder gelten sofort."
  (let [s (state f)
        entries []]
    (set s.memo {})
    (each [_ path (ipairs (scan f))]
      (let [entry (entry-of f s path)]
        (when entry
          (when (and entry.thumb (not (file? entry.thumb))) (set entry.thumb nil))
          ;; Ein inzwischen gebackenes Bild gilt auch für einen Eintrag, den `entry-of` unverändert aus dem Bestand
          ;; liefert (etwa eine inhaltsgleiche zweite Datei, deren Kachel noch leer war).
          (when (and entry.key (not entry.thumb))
            (let [thumb (thumbnail-path s entry.key)]
              (when (file? thumb) (set entry.thumb thumb))))
          (table.insert entries entry))))
    (set s.memo nil)
    (set s.entries entries)
    (set s.complete false)
    (set s.revision (+ s.revision 1))
    entries))

;;; Kleinbilder backen

(fn stage-entity [f]
  "Die Kugel der Kleinbilder auf ihrer Bühne, einmal je Bedarf, mit Ansicht 96² und dem Licht „Studio“. Die Ansicht
  ist nur an, solange ein Bild entsteht."
  (let [s (state f)]
    (when (not s.preview)
      (set s.preview (preview-stage.open STAGE {:size [THUMB-EDGE THUMB-EDGE]}))
      (preview-stage.set-environment s.preview :studio)
      (preview-stage.set-visible s.preview false)
      (let [(eye target) (camera-values)
            [fov near far] CAMERA-LENS]
        (preview-stage.set-camera s.preview eye target fov near far)))
    (when (not (and s.entity (>= s.entity 0) (engine.alive? s.entity)))
      (set s.entity (engine.spawn BODY))
      (when (>= s.entity 0)
        (preview-stage.add s.preview s.entity)
        (engine.set-position s.entity 0 0 0)))
    (and s.preview s.entity (>= s.entity 0))))

(fn remove-stage [f]
  (let [s (state f)]
    (when (and s.entity (>= s.entity 0))
      (preview.release engine BODY s.holder)
      (engine.despawn s.entity))
    (set s.entity nil)
    (set s.preview (preview-stage.close s.preview))
    (set s.bake nil)))

(fn start-bake [f entry]
  "Legt das wirksame Dokument der Kette auf die Bühnenkugel und verlangt das Bild. Die folgenden Schritte fragen den
  Stand ab (save-view wartet nicht auf die Karte, die Datei kommt einige Bilder später)."
  (let [s (state f)]
    (if (not entry.document)
        (do (tset s.failed entry.key true) (message (t :app.material.thumbnail_no_material {:path entry.path})))
        (do
          (preview.apply engine BODY entry.document s.holder nil (base.group-reader f) entry.link true)
          ;; Die Ansicht zeichnet im Bild dieses Schritts, save-view reicht danach das Rücklesen ein.
          (preview-stage.set-visible s.preview true)
          (let [ticket (engine.save-view s.preview.view (screenshot-name s entry.key))]
            (engine.request-redraw)
            (set s.bakes (+ s.bakes 1))
            (table.insert s.baked entry.path)
            (set s.bake {: entry :target (thumbnail-path s entry.key) :started s.step-count : ticket}))))))

(fn note-thumb [s path thumb]
  "Meldet ein Bild eines Pfads als Ankunft, wenn es ein anderes ist als das zuletzt gemeldete (auch eines, das schon
  im Zwischenspeicher lag, etwa nach Rückgängig). Ein fehlendes Bild wird nicht gemeldet (bis das neue da ist, bleibt
  das alte an der Kachel), vergisst aber das gemeldete: Kehrt danach das alte Bild zurück (Rückgängig vor dem Backen),
  kommt es wieder als Ankunft."
  (if (not thumb)
      (tset s.reported path nil)
      (not= (. s.reported path) thumb)
      (do (tset s.reported path thumb)
          (tset s.arrivals path thumb))))

(fn missing? [s entry]
  "Ob ein Eintrag noch ein Bild braucht. Einer mit Bild gilt ohne Blick auf die Platte (der Prüftakt prüft es); einer
  ohne sieht einmal nach und übernimmt ein vorhandenes Bild (sonst öffnete jeder Durchgang jede Datei)."
  (and entry entry.key (not entry.thumb) (not (. s.failed entry.key))
       (let [path (thumbnail-path s entry.key)]
         (if (file? path)
             (do (set entry.thumb path)
                 (note-thumb s entry.path path)
                 false)
             true))))

(fn next-to-bake [f]
  "Der erste Eintrag ohne (gültiges) Kleinbild in der Folge des Bedarfs (sichtbare zuerst). Gescheiterte werden nicht
  wiederholt, bis sich der Schlüssel ändert."
  (let [s (state f)]
    (accumulate [found nil _ path (ipairs s.wanted) &until found]
      (let [entry (. s.known path)] (when (missing? s entry) entry)))))

(fn wanted-order [s]
  "Die Pfade aller Abnehmer in einer Folge, jeder einmal: erst nach CONSUMER-ORDER, dann die übrigen nach Namen."
  (let [names (icollect [_ name (ipairs CONSUMER-ORDER)] name)
        seen {}
        result []]
    (each [_ name (ipairs CONSUMER-ORDER)] (tset seen name true))
    (let [others (icollect [name _ (pairs s.wants)] (when (not (. seen name)) name))]
      (table.sort others (fn [a b] (< (tostring a) (tostring b))))
      (each [_ name (ipairs others)] (table.insert names name)))
    (let [paths-seen {}
          shown []
          shown-seen {}]
      (each [_ name (ipairs names)]
        (let [limit (or (. s.shown-counts name) math.huge)]
          (each [index path (ipairs (or (. s.wants name) []))]
            (when (and (<= index limit) (not (. shown-seen path)))
              (tset shown-seen path true)
              (table.insert shown path))
            (when (not (. paths-seen path))
              (tset paths-seen path true)
              (table.insert result path)))))
      ;; Die sichtbaren Pfade aller Abnehmer: Nur sie prüft der Takt; den Rest prüft check-staggered reihum.
      (set s.wanted-shown shown))
    result))

(fn same-list? [a b]
  (and (= (length a) (length b))
       (accumulate [same true index value (ipairs a) &until (not same)] (= value (. b index)))))

(fn want-into [f consumer paths shown]
  "Bedarf eines Abnehmers: die Pfade (Projektpfade der .material-Dateien), deren Kleinbilder er zeigt, die sichtbaren
  zuerst; shown nennt, wie viele vorn im Bild stehen (nil: alle). nil oder eine leere Liste nimmt den Bedarf fort. Neue
  Pfade prüft der nächste Schritt (Ordnerwechsel, Suche), eine reine Umordnung (Bildlauf) nichts; dieselbe Liste noch
  einmal kostet nichts."
  (let [s (state f)
        list (if (and paths (> (length paths) 0)) paths nil)
        before (. s.wants consumer)]
    (when (not= (. s.shown-counts consumer) shown)
      (tset s.shown-counts consumer shown)
      (when (and list before (same-list? list before)) (set s.wanted (wanted-order s))))
    (when (not (if (and list before) (same-list? list before) (= list before)))
      (tset s.wants consumer list)
      (set s.wanted (wanted-order s))
      ;; Eine reine Umordnung (Bildlauf) prüft nichts sofort; neue Pfade (Ordnerwechsel, Suche) prüft der nächste
      ;; Schritt, nur sie (sonst rechnete jeder Reihenwechsel alle Pfade nach).
      (let [known-set (or s.wanted-set {})
            fresh {}]
        (each [_ path (ipairs s.wanted)]
          (when (not (. known-set path)) (table.insert s.fresh-paths path))
          (tset fresh path true))
        (set s.wanted-set fresh))
      (set s.complete false))
    (> (length s.wanted) 0)))

(fn want [f consumer paths shown]
  "Bedarf eines Abnehmers (want-into; shown: Zahl der Pfade vorn, die im Bild stehen, nil: alle). Ohne Bedarf und ohne
  Zustand legt es nichts an (kein Aufräumen beim Start)."
  (if (and (not (and paths (> (length paths) 0))) (not f.material-thumbnails))
      false
      (want-into f consumer paths shown)))

(local NO-ARRIVALS {})

(fn take-arrivals [f]
  "Die Bilder, die seit dem letzten Abholen fertig wurden oder neu gelten: {Pfad Bild} (leer: nichts Neues). Ohne
  Zustand legt es keinen an (kein Aufräumen beim Start ohne Bedarf)."
  (let [s f.material-thumbnails]
    (if (not s)
        NO-ARRIVALS
        (next s.arrivals)
        (let [arrived s.arrivals]
          (set s.arrivals {})
          arrived)
        s.arrivals)))

(fn check-wanted [f paths quiet?]
  "Prüftakt über Pfade des Bedarfs: je Pfad Kettenstand und Bildstand (gelesen wird nur, was sich geändert hat), kein
  Projektscan. Den Stand einer Datei rechnet ein Aufruf einmal (s.memo), nicht je Eintrag. quiet?: Nur wenn sich ein
  Eintrag oder sein Bild änderte, sucht der Kern wieder nach Fehlendem (der gestaffelte Teil läuft je Schritt und darf
  die abgebaute Bühne nicht wecken); sonst immer."
  (let [s (state f)]
    (set s.memo {})
    (var changed (not quiet?))
    (each [_ path (ipairs paths)]
      (let [before (. s.known path)
            thumb-before (and before before.thumb)
            entry (entry-of f s path)]
        (when entry
          (when (and entry.thumb (not (file? entry.thumb))) (set entry.thumb nil))
          (when (and entry.key (not entry.thumb))
            (let [thumb (thumbnail-path s entry.key)]
              (when (file? thumb) (set entry.thumb thumb))))
          (when (or (not= entry before) (not= entry.thumb thumb-before)) (set changed true))
          (note-thumb s path entry.thumb))))
    (set s.memo nil)
    (when changed (set s.complete false))
    true))

(fn check-staggered [f s]
  "Der Rest des Bedarfs (nicht im Bild) reihum, STAGGER-PATHS Pfade je Schritt: Jeder Pfad kommt bei n Pfaden alle
  n / STAGGER-PATHS Schritte dran, ohne Spitze im Takt."
  (let [wanted s.wanted
        count (length wanted)]
    (when (> count (length (or s.wanted-shown [])))
      (let [batch []]
        (for [_ 1 (math.min STAGGER-PATHS count)]
          (set s.check-cursor (+ 1 (% (or s.check-cursor 0) count)))
          (table.insert batch (. wanted s.check-cursor)))
        (check-wanted f batch true)))))

(fn track-edits [f s]
  "Ruhe: Merkt den Schritt der letzten Änderung einer offenen Materialfassung (Revision, Ladegeneration, Zahl der
  offenen Materialien). Kostet je Schritt einen Durchlauf über die offenen Dokumente, ohne etwas anzulegen."
  (var count 0)
  (var changed false)
  (each [_ entry (ipairs (or (and f.session (session-lib.entries f.session)) []))]
    (when (and entry.path entry.doc (or (= (entry.path:sub -9) ".material") (= (entry.path:sub -10) ".nodegroup")))
      (set count (+ count 1))
      (let [seen (. s.open-seen entry.path)
            revision entry.doc.revision
            generation (or entry.doc.generation 0)]
        (if (not seen)
            (tset s.open-seen entry.path {: revision : generation})
            (when (or (not= seen.revision revision) (not= seen.generation generation))
              (set seen.revision revision)
              (set seen.generation generation)
              (set changed true))))))
  (when (not= count s.open-count)
    ;; Geschlossen (auch verworfen): die Platte gilt wieder. Neu geöffnet: noch unverändert, aber gleich behandelt.
    (when (< count s.open-count) (set changed true))
    (set s.open-count count)
    (when (< count (length (icollect [_ _ (pairs s.open-seen)] true)))
      (let [open {}]
        (each [_ entry (ipairs (session-lib.entries f.session))] (when entry.path (tset open entry.path true)))
        (each [path _ (pairs s.open-seen)] (when (not (. open path)) (tset s.open-seen path nil))))))
  (when changed
    (set s.last-edit s.step-count)
    (set s.recheck true)))

;; Eingabepause: Eine Gamepad-Achse über diesem Betrag zählt als Eingabe (Stick, Abzug), die Ruhelage nicht.
(local AXIS-INPUT 0.25)

(fn input-now? [s]
  "Eingabe in diesem Schritt: eine Maustaste unten, eine neu gedrückte oder noch gehaltene Taste (auch des
  Gamepads; Gehen mit WASD hält Tasten), eine ausgelenkte Achse oder das Rad. Gehaltene Tasten merkt
  `s.held` ab ihrem Druck (Tasten mit ihrem Scancode, Gamepad-Tasten mit 1000 dazu); so fragt der Schritt nur sie
  ab, nicht alle Tasten."
  (var any false)
  (var index 1)
  (var more true)
  (while more
    (let [(kind id) (engine.last-pressed index)]
      (if (not kind)
          (set more false)
          (do (set any true)
              (set index (+ index 1))
              (when (or (= kind :key) (= kind :pad))
                (let [code (engine.input-code kind id)]
                  (when code (tset s.held (+ (if (= kind :key) 0 1000) code) true))))))))
  (each [held _ (pairs s.held)]
    (if (if (>= held 1000)
            (engine.raw.engine_gamepad_down (- held 1000))
            (engine.raw.engine_key_down held))
        (set any true)
        (tset s.held held nil)))
  (for [axis 0 5]
    (when (> (math.abs (engine.raw.engine_gamepad_axis axis)) AXIS-INPUT) (set any true)))
  (or any
      (engine.mouse-down? :left) (engine.mouse-down? :right) (engine.mouse-down? :middle)
      (not= 0 (or (engine.mouse-wheel) 0))))

(fn resting? [s]
  "Ruhe nach einer Änderung einer offenen Fassung: RESTING-STEPS Schritte ohne weitere Änderung."
  (or (not s.last-edit) (>= (- s.step-count s.last-edit) RESTING-STEPS)))

(fn may-start? [f s]
  "Ob ein neues Bild beginnen darf: Ruhe nach der offenen Fassung und keine Eingabe seit INPUT-QUIET-STEPS Schritten."
  (and (resting? s)
       (or (not s.last-input) (>= (- s.step-count s.last-input) INPUT-QUIET-STEPS))))

(fn bake-state [s]
  "Stand des laufenden Bilds: :queued, :pending, :done oder :failed. Ohne Nummer (save-view lehnte ab) und für eine
  vergessene Nummer :failed."
  (or (and s.bake.ticket (engine.view-save-state s.bake.ticket)) :failed))

(fn bake-step [f]
  (let [s (state f)
        bake-state (and s.bake (bake-state s))]
    ;; Ist das Rücklesen unterwegs, steht das Bild schon fest: Die Ansicht zeichnet nicht weiter.
    (when (and (= bake-state :pending) (not s.bake.hidden))
      (set s.bake.hidden true)
      (preview-stage.set-visible s.preview false))
    (if s.bake
        (if (= bake-state :done)
            (do
              ;; Inhaltsgleiche Dateien teilen sich das Bild; alle Einträge desselben Schlüssels bekommen es.
              (each [_ entry (pairs s.known)]
                (when (= entry.key s.bake.entry.key)
                  (set entry.thumb s.bake.target)
                  (note-thumb s entry.path s.bake.target)))
              ;; Die Pause zählt ab dem Beginn des Bilds: Ohne Warten kommt es einen Schritt später an, der Takt bleibt
              ;; ein Bild je BAKE-GAP + 1 Schritte.
              (set s.next-bake (+ s.bake.started BAKE-GAP 1))
              (set s.bake nil)
              (preview-stage.set-visible s.preview false)
              (set s.revision (+ s.revision 1)))
            (when (or (= bake-state :failed) (> (- s.step-count s.bake.started) BAKE-TIMEOUT))
              (tset s.failed s.bake.entry.key true)
              (set s.bake nil)
              (preview-stage.set-visible s.preview false)
              (set s.next-bake (+ s.step-count BAKE-GAP))))
        (when (and (not s.complete) (>= s.step-count (or s.next-bake 0)) (may-start? f s))
          (let [entry (next-to-bake f)]
            (if (not entry)
                ;; Nichts fehlt: bis zum nächsten Bedarf, Prüftakt oder Projektscan nicht wieder suchen.
                (set s.complete true)
                (stage-entity f)
                (start-bake f entry)
                (do (tset s.failed entry.key true)
                    (set s.next-bake (+ s.step-count BAKE-GAP)))))))
    ;; Die Bühne steht nur, solange ein Bild entsteht oder eins fehlt.
    (when (and s.complete (not s.bake) (or s.preview s.entity))
      (remove-stage f))))

(fn environment-stamp [s]
  "Stand der drei Umgebungsdateien der Bühne (Größe, Zeit, bei frischer Zeit Inhalt; file-stamp), nach Namen. Billig:
  je Datei ein file-info; den Inhalt liest erst eine Änderung."
  (let [names (icollect [name (pairs preview-stage.ENVIRONMENTS)] name)]
    (table.sort names)
    (table.concat (icollect [_ name (ipairs names)]
                    (file-stamp s (or (engine.asset-file (. preview-stage.ENVIRONMENTS name)) name)))
                  "|")))

(fn follow-environments [f s]
  "Im Prüftakt: Hat sich eine preview_*.environment geändert, rechnet die Fassung neu. Neue Fassung: neuer
  Ordner, der alte fällt fort (clean), alle Einträge verlieren ihr Bild und werden neu gebacken, die Bühne wird
  abgebaut (sie liest das Licht beim Aufbau). Beim ersten Takt (noch kein Stand) rechnet sie einmal nach. Liefert
  true, wenn die Fassung wechselte."
  (let [stamp (environment-stamp s)]
    (when (not= stamp s.environment-stamp)
      (set s.environment-stamp stamp)
      (let [version (version-of (version-inputs))]
        (when (not= version s.version)
          (set s.version version)
          (clean version MAX-IMAGES)
          (each [_ entry (pairs s.known)] (set entry.thumb nil))
          (each [_ entry (ipairs s.entries)] (set entry.thumb nil))
          (set s.failed {})
          (set s.complete false)
          (remove-stage f)
          true)))))

(fn idle? [f]
  "Ob gerade nichts gebacken wird und nichts mehr aussteht."
  (let [s (state f)]
    (and (not s.bake) (not (next-to-bake f)))))

(fn step-active [f]
  (let [s (state f)
        wanted? (> (length s.wanted) 0)
        active? wanted?]
    (when (and active? (not s.was-active))
      ;; Beim Aufwachen alle Tasten einmal abfragen: Was schon vorher gedrückt wurde (Gehen mit WASD), sah
      ;; last-pressed nicht.
      (for [code 0 511] (when (engine.raw.engine_key_down code) (tset s.held code true)))
      (for [button 0 25] (when (engine.raw.engine_gamepad_down button) (tset s.held (+ 1000 button) true))))
    (set s.was-active active?)
    (if (not active?)
        (when (or s.preview s.entity) (remove-stage f))
        (do
          (set s.step-count (+ s.step-count 1))
          (when (input-now? s) (set s.last-input s.step-count))
          (track-edits f s)
          (let [tick? (= 0 (% s.step-count CHECK-STEPS))
                settled? (and s.recheck (resting? s))]
            (when tick? (follow-environments f s))
            (when settled? (set s.recheck false))
            (if settled?
                (check-wanted f s.wanted)
                (and wanted? tick?)
                (do (check-wanted f (or s.wanted-shown s.wanted) true)
                    ;; Neue Pfade außerhalb des Bildes, die auf den Takt fallen, prüft er mit (sonst
                    ;; fielen sie unten aus fresh-paths und warteten auf die Staffel).
                    (when (and s.wanted-shown (> (length s.fresh-paths) 0))
                      (let [shown (collect [_ path (ipairs s.wanted-shown)] path true)
                            rest (icollect [_ path (ipairs s.fresh-paths)] (when (not (. shown path)) path))]
                        (when (> (length rest) 0) (check-wanted f rest)))))
                (> (length s.fresh-paths) 0)
                (check-wanted f s.fresh-paths)
                wanted?
                (check-staggered f s))
            (when (> (length s.fresh-paths) 0) (set s.fresh-paths [])))
          (bake-step f)))))

(fn step [f]
  "Je Schritt: mit Bedarf alle CHECK-STEPS Schritte (bei neuem Bedarf sofort) die Bedarfsliste prüfen; nach Ruhe
  einer geänderten offenen Fassung sofort nachprüfen; ein Kleinbild nach dem anderen backen. Ohne Bedarf ruht die
  Bühne."
  (when f.material-thumbnails
    (step-active f)))

(fn remove [f]
  (remove-stage f)
  true)

(fn forget [f]
  "Öffnen des Projekts: Der Zustand gehört zum alten Projekt. Einträge und Dateistände je Pfad ohne Wurzel
  (`:known`, `:file-stamps`) träfen im neuen Projekt dieselben Pfade, und die Bühne fiele mit clear-world. Darum vor
  clear-world die Bühne abbauen und den Zustand verwerfen; der nächste Bedarf legt einen neuen an."
  (when f.material-thumbnails
    (remove-stage f)
    (set f.material-thumbnails nil))
  true)

(fn thumbnail-of [f path]
  "Das Kleinbild, das der Kern einem Pfad zuletzt zuschrieb, ohne auf der Platte nachzusehen (je Schritt billig; die
  Materialwahl fragt so für jede Zeile)."
  (let [entry (?. f.material-thumbnails :known path)]
    (and entry entry.thumb)))

(fn known-thumbnail [f path]
  "Das schon gebackene Kleinbild eines Materials (nur was der Kern in dieser Sitzung kennt und auf der Platte liegt;
  gebacken oder gelesen wird dafür nichts). Der Projektbrowser zeigt es in den Kacheln, die Materialwahl in
  ihren Zeilen."
  (let [entry (?. f.material-thumbnails :known path)]
    (and entry entry.thumb (file? entry.thumb) entry.thumb)))

{: state : refresh : want : take-arrivals : thumbnail-of : step : remove : forget : known-thumbnail : roots : scan : idle?
 : version-inputs : version-of : clean : trim : key-text : cache-key : thumbnail-path : cache-root : default-view
 : MAX-IMAGES : FOLDER : RESTING-STEPS : INPUT-QUIET-STEPS : CHECK-STEPS}
