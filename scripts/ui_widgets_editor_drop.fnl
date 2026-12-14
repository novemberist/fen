;; Datei aus dem Projekt-Dock auf ein Asset-Feld des Inspektors ziehen, wie Godot (Ressource aus dem Dateisystem-Dock auf ein Ressourcenfeld), Unity (Objektfeld) und Unreal (Asset-Feld).
;;
;; Option :file-drop des Inspektors (ui_widgets_editor): true schreibt den Pfad wie Getipptes (row-write, ein Befehl,
;; ein Schritt der Geschichte); eine Funktion (Zeile Pfad → {:ok true} | {:ok false :reason} | nil) darf das Schreiben
;; übernehmen, nil heißt der gewohnte Weg. Ohne die Option entsteht kein Element und jedes Bild bleibt gleich.
;;
;; Angenommen wird ein Zug aus einer Kachelansicht (`ui_widgets_data_tiles`, das Projekt-Dock liefert
;; {:path :title}) über einer sichtbaren Zeile der Art :asset, die nicht schreibgeschützt ist, und nur, wenn das
;; oberste Element unter dem Zeiger im Inspektor liegt (ein Fenster des Editors darüber verdeckt das Feld). Die
;; Datei muss zur Art des Felds passen (`field.asset`, dieselbe Tabelle wie der Artfilter des Docks:
;; `ui_widgets_editor_model.kind-of`; eine Höhenkarte ist ein Bild); ohne `field.asset` jede Datei, nie ein Ordner.
;; Listen-, Zahl- und Verweisfelder nehmen nichts an. Solange der Zug über einem annehmenden Feld steht, liegt über ihm
;; eine Fläche der Rolle :selection (wie beim Zug aus dem Szenenbaum auf ein Verweisfeld); andere Felder bleiben ohne.
;; Eine Datei der falschen Art schreibt nichts und nennt den Grund in der Statuszeile des Inspektors.
;;
;; Das Ende des Zugs: Die Kachelansicht merkt ihr Zugende (`finished-drag`: Abbruchmarke, Schritt und Zeigerort beim
;; Loslassen). Der Inspektor sieht den laufenden Zug je Schritt; verschwindet er, entscheidet das gemerkte Ende am
;; gemerkten Ort. Die Folge der Wächter im Schritt ist so gleich (kein Zweig je Folge).
(local engine (require :engine))
(local ui (require :ui))
(local basic (require :ui_widgets_basic))
(local tiles (require :ui_widgets_data_tiles))
(local model (require :ui_widgets_editor_model))
(local pointer-units (require :ui_pointer_units))
(local {: t} (require :lang))

;; Rückweg in den Inspektor (row-write), gesetzt über link am Ende von ui_widgets_editor (F5 lädt beide neu).
(local back {})

(fn link [given]
  (each [key value (pairs given)] (tset back key value))
  true)

(fn wanted-kind [row]
  "Die Dateiart, die das Feld erwartet (Art des Docks), oder nil für jede Datei."
  (let [asset (and row.field row.field.asset)
        kind (if (= asset :heightmap) :image asset)]
    (and kind (> (length (model.kind-suffixes kind)) 0) kind)))

(fn read-only? [record row]
  (let [check record.read-only]
    (and check (check row.component row.unit row.occurrence row.name) true)))

(fn accepting? [record row]
  "Ob die Zeile überhaupt einen Dateizug annimmt (Art :asset, sichtbar, beschreibbar). Eine Materialzeile (Art
  :material) nimmt nur an, wenn ihr Feld eine Art nennt (`:asset`, Block 5d: Elternmaterial im Materialinspektor) und
  der Aufrufer einen Haken gibt; die Teilzeilen der Szene nennen keine und bleiben beim Ablegen aus dem Browser."
  (and (or (= row.kind :asset)
           (and (= row.kind :material) row.field row.field.asset (= (type record.file-drop) :function)))
       row.widget row.widget.root (engine.element? row.widget.root)
       (not (engine.element-hidden? row.widget.root))
       (not (read-only? record row))))

(fn row-area [row]
  "Rechteck der Zeile von der Beschriftung bis zum rechten Rand des Felds samt Dateiwahl."
  (let [(x y w h) (engine.element-rect row.widget.root)
        label (and row.label row.label.root (engine.element? row.label.root) row.label.root)
        (lx ly) (if label (engine.element-rect label) (values x y))
        pick (and row.pick row.pick.root (engine.element? row.pick.root)
                  (not (engine.element-hidden? row.pick.root)) row.pick.root)
        right (if pick (let [(px _ pw) (engine.element-rect pick)] (math.max (+ x w) (+ px pw))) (+ x w))
        left (math.min x lx)
        top (math.min y ly)]
    (values left top (- right left) (- (+ y h) top))))

(fn inside? [px py x y w h]
  (and (>= px x) (< px (+ x w)) (>= py y) (< py (+ y h))))

(fn on-root? [root px py]
  "Ob das oberste Element unter dem Ort (Einheiten der Oberfläche) in root liegt: Ein Fenster des Editors
  (Werkzeugfenster) oder ein Menü darüber verdeckt es. Auch für Verweisfelder (editor_scene_reference)."
  (let [hit (engine.ui-hit nil px py)]
    (var element hit)
    (var found false)
    (for [_ 1 64 &until (or found (not element))]
      (if (= element root)
          (set found true)
          (set element (engine.element-parent element))))
    found))

(fn viewport-rect [record]
  (if (and record.viewport (engine.element? record.viewport))
      (engine.element-rect record.viewport)
      (values 0 0 0 0)))

(fn row-under [record px py]
  "Die annehmende Zeile unter dem Zeiger, nur im sichtbaren Rollbereich des Inspektors und nur unverdeckt."
  (let [(vx vy vw vh) (viewport-rect record)]
    (when (and (inside? px py vx vy vw vh) (on-root? record.root px py))
      (accumulate [found nil _ row (ipairs (or record.rows [])) &until found]
        (when (accepting? record row)
          (let [(x y w h) (row-area row)]
            (when (inside? px py x y w h) row)))))))

(fn file-kind [path]
  "Art der Datei nach der Endung; :folder für einen Ordner des Projekts."
  (let [info (engine.file-info path)]
    (if (and info (= info.kind :directory)) :folder (model.kind-of path))))

(fn fits? [row path]
  (let [kind (file-kind path)
        wanted (wanted-kind row)]
    (and (not= kind :folder) (or (= wanted nil) (= kind wanted)))))

(fn drop-box [record]
  "Die Fläche über dem annehmenden Feld (Rolle :selection, durchlässig), einmal je Inspektor angelegt."
  (when (not (and record.drop-box (engine.element? record.drop-box)))
    (set record.drop-box (ui.build-under [:box {:id (.. record.prefix ".drop") :style :selection :hidden true
                                                 :pointer {:ignore true}}]
                                          {:parent record.root})))
  record.drop-box)

(fn hide-box [record]
  (when (and record.drop-box (engine.element? record.drop-box) record.drop-shown)
    (engine.set-element-hidden record.drop-box true))
  (set record.drop-shown false))

(fn show-box [record row]
  ;; Auf den Rollbereich geschnitten: Eine halb hinausgerollte Zeile hebt nur ihren sichtbaren Teil hervor.
  (let [box (drop-box record)
        (x y w h) (row-area row)
        (vx vy vw vh) (viewport-rect record)
        left (math.max x vx)
        top (math.max y vy)
        right (math.min (+ x w) (+ vx vw))
        bottom (math.min (+ y h) (+ vy vh))]
    (engine.set-element-rect box left top (math.max 1 (- right left)) (math.max 1 (- bottom top)))
    (engine.set-element-hidden box false)
    (set record.drop-shown true)))

(fn say [record text]
  (when (and record.status (engine.element? record.status.root))
    (basic.set-text record.status (or text "")))
  (when (and record.scheme record.scheme.on-reject text)
    (record.scheme.on-reject text)))

(fn base-name [path]
  (or (string.match (or path "") "([^/]+)$") (or path "")))

(fn drop [record row path]
  "Legt den Pfad auf die Zeile: falsche Art abgewiesen, sonst Haken oder gewohnter Weg (ein Befehl)."
  (if (= (file-kind path) :folder)
      (say record (t :w.editor.drop_folder {:file (base-name path)}))
      (not (fits? row path))
      (say record (t :w.editor.drop_wrong_kind {:file (base-name path)
                                                 :kind (model.kind-label (or (wanted-kind row) :other))}))
      (let [hook (and (= (type record.file-drop) :function) record.file-drop)
            reply (when hook (hook row path))]
        (if (= reply nil)
            ;; Eine Materialzeile hat keine Bindung: ohne Antwort des Hakens geschieht nichts.
            (when (not= row.kind :material) (back.row-write row path))
            (not reply.ok)
            (say record (or reply.reason ""))
            true))))

(fn step [record]
  "Je Schritt aus dem Schritt des Inspektors (nur mit :file-drop): Hervorhebung unter einem laufenden Zug, Ablegen
  am Ende."
  (when record.file-drop
    (let [payload (tiles.dragged-payload)
          path (and payload payload.path)
          (px py) (pointer-units.pointer-in-units)]
      (if path
          (let [row (row-under record px py)]
            (set record.file-drag {:payload payload})
            (if (and row (fits? row path)) (show-box record row) (hide-box record)))
          record.file-drag
          (let [drag record.file-drag
                finished (tiles.finished-drag)]
            (set record.file-drag nil)
            (hide-box record)
            (when (and finished (= finished.payload drag.payload) (not finished.cancelled)
                       (= (or finished.window 0) 0))
              ;; Ort des Loslassens aus der Kachelansicht: gleich, ob dieser Schritt vor oder nach ihr lief.
              (let [row (row-under record finished.x finished.y)]
                (when row (drop record row drag.payload.path)))))
          (hide-box record)))))

{: link : step : on-root? : row-under : accepting? : wanted-kind : fits? : drop}
