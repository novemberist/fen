;; Das glb-Material als Quelle des Erbes für den Materialeditor (wie eine Material Instance in Unreal über ihrem
;; Elternmaterial): Eine `.material` nennt nur Abweichungen; was sie nicht nennt, kommt aus der glb. Dieses Modul
;; weiß, zu welchem Modell und glTF-Material ein Dokument gehört, und liest die Werte und Karten der glb über die
;; Skript-API (model-part-material, model-part-map, image-preview).
;;
;;   (base.remember f path model name)      ; „Bearbeiten“ an einer Teilzeile: Pfad → (Modell, Material)
;;   (base.of f path)                       ; {:model :name} oder nil (ein gemeinsames Material ohne Anlass)
;;   (base.values b)                        ; {"surface.base" [r g b] …} aus der Datei des Modells, nil ohne Modell
;;   (base.link b)                          ; das glb-Glied {:blend :alpha :cutoff} (materials.link-of), auch ungeladen
;;   (base.maps b)                          ; [{:channel :source :thumb}] je Karte der glb
;;   (base.thumb-of source)                 ; Kleinbild einer Karte oder Bilddatei (48 px), sonst nil
(local engine (require :engine))
(local lookup (require :material_lookup))
(local mt (require :material_text))
(local chain-lib (require :material_chain))
(local groups (require :material_groups))
(local session-lib (require :editor_session))
(local bit (require :bit))
(local {: t} (require :lang))

;; Karten, die der Lader kennt, in der Folge der Anzeige; :port ist der Eingang der Oberfläche, den sie speist.
(local MAPS [{:channel :color :port "surface.base" :label :app.material.map_color}
             {:channel :normal :port "surface.normal" :label :app.material.map_normal}
             {:channel :surface :port "surface.rough" :label :app.material.map_surface}
             {:channel :emission :port "surface.emission" :label :app.material.map_emission}
             {:channel :specular :label :app.material.map_specular}
             {:channel :specular-color :label :app.material.map_specular_color}])
(local THUMB-SIZE 48)

(fn store [f]
  (or f.material-bases
      (let [fresh {}]
        (set f.material-bases fresh)
        fresh)))

(fn remember [f path model name]
  "Merkt, zu welchem Modell und Material ein Dokument gehört (Teilzeile, gemeinsames Material)."
  (tset (store f) path {: model : name})
  true)

(fn exists? [path]
  (let [info (engine.file-info path)]
    (and info (= info.kind :file))))

(fn model-of-folder [path]
  "X.materials/Name.material → (X.glb oder .gltf oder .obj, Name), wenn die Datei des Modells da ist
  (material_lookup.folder-model, dieselbe Zuordnung wie die Werkzeuge)."
  (lookup.folder-model path exists?))

(fn of [f path]
  "Die Quelle des Erbes eines Dokuments: zuerst der Anlass (Teilzeile), sonst der Ordner des Modells. Ein Material in
  `materials/` ohne Anlass hat keine (es gilt für viele Modelle)."
  (when path
    (or (. (store f) path)
        (let [(model name) (model-of-folder path)]
          (when model
            (let [found {: model : name}]
              (tset (store f) path found)
              found))))))

(fn folder-of [path]
  "Die Quelle nur aus dem Ordner des Modells (ohne gemerkten Anlass): {:model :name} oder nil. Die Kleinbilder des
  Docks nehmen sie: Ein gemeinsames Material bleibt dort deckend, gleich an welchem Teil
  es zuletzt bearbeitet wurde."
  (when path
    (let [(model name) (model-of-folder path)]
      (when model {: model : name}))))

(fn part-of [b]
  "Der erste Teil des Modells mit dem Material der Quelle, sonst nil (Modell nicht geladen oder Name fremd)."
  (when (and b (engine.model-valid? b.model))
    (var found nil)
    (for [part 1 (or (engine.model-parts b.model) 0) &until found]
      (when (= (engine.model-part-name b.model part) b.name) (set found part)))
    found))

(fn rgb [list] [(. list 1) (. list 2) (. list 3)])

(fn link [b]
  "Das glb-Glied der Quelle: Mischart, Alpha-Faktor und Schwelle aus dem JSON-Teil der glb, über denselben
  Leser wie das Spiel (materials.link-of); auch ohne geladenes Modell. nil ohne Quelle, für OBJ und Unlesbares."
  (when b ((. (require :materials) :link-of) b.model b.name)))

(fn glb-values [b]
  "Die Werte der glb je Zeile und Feld der Materialdatei (Schlüssel \"row.feld\"), aus den Dateiwerten des Teils
  (vor jedem Setzer). Der Spiegel im Bildraum kommt nicht aus der Datei: Dafür steht nichts drin."
  (let [part (part-of b)
        p (and part (engine.model-part-material b.model part))]
    (when p
      ;; Deckkraft und Maske sind beide das Alpha der Grundfarbe der glb; die Schwelle die der glb, sonst 0,5 (glTF).
      {"surface.base" (rgb p.file-base) "surface.opacity" (. p.file-base 4) "surface.mask" (. p.file-base 4)
       "surface.cutoff" (if (> p.file-alpha-cutoff 0) p.file-alpha-cutoff 0.5)
       "surface.blend" p.file-blend
       "surface.rough" p.file-roughness "surface.metal" p.file-metal
       "surface.normal" p.file-normal-strength "surface.occlusion" p.file-occlusion-strength
       "surface.emission" (rgb p.file-emission)
       "specular.factor" (. p.file-specular 4) "specular.color" (rgb p.file-specular)
       "sheen.color" (rgb p.file-sheen)
       "scatter.amount" (. p.file-scatter 4) "scatter.color" (rgb p.file-scatter)
       "coat.strength" (. p.file-coat 1) "coat.rough" (. p.file-coat 2)
       "grain.strength" (. p.file-coat 3) "grain.turn" (math.deg (. p.file-coat 4))})))

(fn hash [text]
  (var value 2166136261)
  (for [index 1 (length text)]
    (set value (% (* (bit.bxor value (text:byte index)) 16777619) 4294967296)))
  value)

(fn file-stamp [file]
  "Größe und Zeit der Datei, gesucht wie ein Asset (Projekt vor Engine; Teil des Schlüssels eines Kleinbilds: eine
  geänderte glb oder Textur bekommt ein neues). Ein io.open gegen das Arbeitsverzeichnis fände Projektdateien nicht."
  (let [info (engine.file-info file)]
    (if info (.. (tostring info.size) "@" (tostring info.modified)) "")))

(local thumbs {})

(fn thumb-of [source]
  "Das Kleinbild einer Karte (einmal je Quelle und Stand der Datei), sonst nil."
  (let [file (or (source:match "^(.*)#image%d+$") source)
        ;; Das Projekt steht im Schlüssel: Derselbe Pfad in einem anderen Projekt ist eine andere Datei.
        key (.. (or (engine.workspace-directory) "") "|" source "|" (file-stamp file))
        known (. thumbs key)]
    (if (not= known nil)
        (or known nil)
        ;; Unter der Schreibwurzel wie image-preview (engine_paths).
        (let [path (string.format "%sglb_map_%08x.png" (or (?. package.loaded :engine_paths :root) "build/") (hash key))
              made (engine.image-preview source path THUMB-SIZE)]
          (tset thumbs key (if made path false))
          (and made path)))))

(local FILE-CHANNELS {:color true :normal true :surface true :emission true
                      "color" true "normal" true "surface" true "emission" true})

(fn maps [b]
  "Die Karten der glb am Teil: [{:channel :port :label :source :thumb}], nur die vorhandenen."
  (let [part (part-of b)
        out []]
    (when part
      (each [_ spec (ipairs MAPS)]
        ;; Für die vier regelbaren Kanäle die Karte, die die glb selbst nennt (auch unter einer Regel);
        ;; sonst zeigte ein abgesenktes sample oder ein Bildknoten (recipe:…) als Karte der glb.
        (let [source (if (. FILE-CHANNELS spec.channel)
                         (engine.model-part-file-map b.model part spec.channel)
                         (engine.model-part-map b.model part spec.channel))]
          (when source
            (table.insert out {:channel spec.channel :port spec.port :label spec.label :source source
                               :thumb (thumb-of source)})))))
    out))

;;; Elternmaterial

;; Die Felder, die ein Elternmaterial statt der glb liefert; Schlüssel wie glb-values. Die Felder der Zeile `maps`
;; stehen nicht in der glb, ein Elternmaterial kann sie aber nennen (ohne sie zeigte der Inspektor „geerbt 0“ bzw. den
;; Festwert, und ein getippter Wert gälte fälschlich als Abweichung).
(local INHERITED-FIELDS [["surface" "domain"] ["surface" "shading"] ["surface" "blend"] ["surface" "opacity"] ["surface" "mask"]
                         ["surface" "cutoff"] ["surface" "base"] ["surface" "rough"] ["surface" "metal"] ["surface" "normal"]
                         ["surface" "occlusion"] ["surface" "emission"] ["specular" "factor"] ["specular" "color"]
                         ["sheen" "color"] ["scatter" "amount"] ["scatter" "color"]
                         ["coat" "strength"] ["coat" "rough"] ["grain" "strength"] ["grain" "turn"]
                         ["maps" "color"] ["maps" "normal"] ["maps" "orm"] ["maps" "rough"] ["maps" "metal"]
                         ["maps" "occlusion"] ["maps" "emission"] ["maps" "height"]])

(fn read-text [f path]
  "Der Text einer Datei, die offene Fassung vor der Platte. Die Platte liest derselbe Leser wie im Spiel
  (materials.project-text): nur im Projekt und mit derselben physischen Grenze — ein Verweis im Projekt, der nach
  außen zeigt, gilt hier so wenig wie in der Szene und im Spiel (sonst läse io.open eine Datei außerhalb, die die
  Kette danach ablehnt)."
  (let [materials (require :materials)
        entry (and f.session (session-lib.find-entry f.session path))]
    ;; Die Grenze gilt vor dem offenen Reiter: Ein Verweis nach außen, schon als Reiter offen, wird so wenig gelesen
    ;; wie von der Platte.
    (if (materials.outside-project? path)
        nil
        entry
        (session-lib.text entry)
        (materials.project-text path))))

(fn reader [f]
  "Der Leser der Kette: offene Fassung vor der Platte."
  (fn [path]
    (let [text (read-text f path)]
      (if text (mt.read-text text path)
          (values nil (t :app.material.unreadable {: path}))))))

(fn group-reader [f]
  "Der Leser der Knotengruppen für material_groups: offene Fassung vor der Platte, Grenze wie read-text. Je
  Aufruf ein neuer Leser, damit eine Änderung in einem offenen Reiter sofort gilt; innerhalb eines Lesers liest er
  jede Gruppe einmal (wer viele Kleinbilder eines Stands rechnet, nimmt einen Leser für alle)."
  (groups.text-reader (fn [path] (read-text f path))))

(fn link-reader [f]
  "Der Leser der Knotengruppen für die Frage, ob ein Aufruf zulässig ist (Kreis, Angebot): wie group-reader, aber ein
  offener Reiter aus dem Speicher, nur zum Lesen im selben Schritt. Der Text trägt die Merker nicht, und der Leser hat
  Grenzen, die beim Ändern nicht gelten: Ein über sie gewachsener Reiter fiele aus der Kreissuche."
  (let [from-text (group-reader f)]
    (fn [path]
      (let [entry (and f.session (session-lib.find-entry f.session path))]
        (if (and entry (= entry.doc.format :nodegroup) (not ((. (require :materials) :outside-project?) path)))
            entry.doc.data
            (from-text path))))))

(fn named-values [document]
  "Was ein Dokument an erbbaren Feldern nennt, als \"row.feld\" → Wert."
  (let [result {}]
    (each [_ pair (ipairs INHERITED-FIELDS)]
      (let [value (mt.value-at document (. pair 1) (. pair 2))]
        (when (not= value nil) (tset result (.. (. pair 1) "." (. pair 2)) value))))
    result))

(fn parent-of [f document]
  "Das Erbe eines offenen Materials: {:path Elternmaterial :values {…} :paths […]} mit dem, was das Elternmaterial
  (und dessen Eltern) nennt; nil ohne Zeile `parent`. Fehlt das Elternmaterial oder führt die Kette im Kreis, sind
  values leer und :reason nennt den Grund (es gilt dann die glb). :paths nennt jede berührte Datei, auch ein fehlendes
  oder wiederkehrendes Glied."
  (let [parent (mt.parent-path document)]
    (when parent
      ;; resolve nennt die besuchten, normalisierten Projektpfade auch bei Ablehnung (samt fehlendem Glied); ein
      ;; absoluter oder `..`-Pfad, den es abweist, wird nie gelesen.
      (let [(chain reason visited) (chain-lib.resolve parent (reader f))]
        {:path parent
         :values (if chain (named-values chain.merged) {})
         :chain chain :reason reason
         :paths (or (and chain chain.paths) visited [])}))))

(fn disk-stamp [path]
  "Der Stand der Modelldatei (glb): nur Größe und Änderungszeit in ganzen Sekunden, \"fehlt\" ohne Datei; ihr Inhalt wird
  nie je Schritt gelesen. Materialien und Gruppen fragen file-stamp."
  (let [info (engine.file-info path)]
    (if info
        (.. (tostring info.size) "@" (tostring info.modified))
        "missing")))

;; Änderungszeiten nennt die Engine in ganzen Sekunden. Den Inhalt liest der Stand nur, solange die Zeit frisch ist
;; (jünger als CONTENT-TRUST-SECONDS, in der Zukunft oder 0): Nur dann kann dieselbe Sekunde noch eine zweite, gleich große
;; Fassung bringen. Ein einmal gelesener Inhalt bleibt im Stand, bis sich Größe oder Zeit ändern. Ältere Dateien liest
;; er nie ganz (große Texturen kosteten sonst beim ersten Lesen Sekunden).
(local CONTENT-TRUST-SECONDS 2)

(fn read-at [location]
  (let [file (and location (io.open location "rb"))]
    (when file
      (let [text (file:read "*a")]
        (file:close)
        text))))

(fn read-file [path]
  "Der Inhalt einer Datei: erst im Arbeitsbereich (workspace-file nennt den Ort auch, wenn dort keine Datei liegt; ohne
  Projekt nil), dann wie ein Asset (Anwendung, Engine)."
  (or (read-at (engine.workspace-file path)) (read-at (engine.asset-file path))))

(fn file-stamp [known path digest refuse]
  "Der Stand einer Datei auf der Platte: Größe, Änderungszeit und bei frischer Zeit der Inhalt; „fehlt“ ohne Datei. known
  merkt je Pfad, was zuletzt galt. (digest Text Voriges) liefert das Kennwort des Inhalts und, was als :text gemerkt wird,
  solange die Zeit frisch ist. refuse (freiwillig) bekommt vor dem Lesen die Größe; true: jetzt nicht, Ergebnis nil."
  (let [info (engine.file-info path)]
    (if (not (and info (= info.kind :file)))
        (do (tset known path nil) (.. path ":missing"))
        (let [item (. known path)
              same (and item (= item.size info.size) (= item.modified info.modified))
              settled (and (> info.modified 0) (>= (- (os.time) info.modified) CONTENT-TRUST-SECONDS))]
          (if (and same item.trusted)
              (or item.stamp (string.format "%s:%d:%d:%s" path info.size info.modified item.hash))
              (and (not same) settled)
              (let [stamp (string.format "%s:%d:%d:-" path info.size info.modified)]
                (tset known path {:size info.size :modified info.modified :hash "-" :trusted true : stamp})
                stamp)
              (and refuse (refuse info.size))
              nil
              (let [text (read-file path)
                    (hash kept) (if text (digest text item) "-")
                    stamp (string.format "%s:%d:%d:%s" path info.size info.modified hash)]
                (tset known path {:size info.size :modified info.modified : hash :trusted settled
                                  :text (when (not settled) kept) : stamp})
                stamp))))))

(fn file-stamps [f]
  "Die gemerkten Stände der Materialien und Gruppen: am Editor, damit sie F5 überstehen; parts.forget verwirft sie."
  (when (not f.material-file-stamps)
    (let [memory {:known {} :count 0}]
      ;; Gleicher Text, gleiche Nummer: gerechnet wird nichts, auch nicht an einer großen Gruppe.
      (set memory.digest (fn [text item]
                           (if (= text (?. item :text))
                               (values item.hash text)
                               (do (set memory.count (+ memory.count 1))
                                   (values (tostring memory.count) text)))))
      (set f.material-file-stamps memory)))
  f.material-file-stamps)

(fn content-stamp [f path refuse]
  "Der Stand einer Material- oder Gruppendatei auf der Platte (file-stamp), auch wenn sie offen ist."
  (let [memory (file-stamps f)]
    (file-stamp memory.known path memory.digest refuse)))

(fn model-file [model]
  "Dateiname für den Änderungsstand, auch bei einem Teilnetz oder einer Detailstufe."
  ((. (require :glb_materials) :plain-model) (lookup.model-file model)))

(fn open-stamp [entry]
  (.. "r" (tostring entry.doc.revision) "/" (tostring (or entry.doc.generation 0))))

(fn change-stamp [f path]
  "Der Stand einer Materialdatei für den Vergleich: die Revision der offenen Fassung samt ihrer Ladegeneration (ein
  Neuladen ergibt wieder Revision 0), sonst der Stand auf der Platte (content-stamp)."
  (let [entry (and f.session (session-lib.find-entry f.session path))]
    (if entry
        (open-stamp entry)
        (content-stamp f path))))

(fn chain-stamp [f parent]
  "Der Stand der Kette eines Elternmaterials: je berührter Datei die offene Fassung oder der Stand auf der Platte.
  Ändert er sich, folgt die Vorschau des Teils ohne neuen Aufbau. Auch ein fehlendes Glied steht darin, damit die
  Vorschau folgt, sobald es angelegt wird."
  (when parent
    (let [parts []]
      (each [_ path (ipairs parent.paths)]
        (table.insert parts (.. path "=" (change-stamp f path))))
      (table.concat parts "|"))))

;; Das leere Material: Wird die Kette abgelehnt (fehlendes Elternmaterial, Kreis), wirkt die ganze Datei nicht, und es
;; gilt die glb. Einmal gelesen und wiederverwendet.
(var empty-document nil)

(fn empty-effective []
  (or empty-document
      (let [(document) (mt.read-text "material 1\n" "empty")]
        (set empty-document document)
        document)))

(fn effective [f path replacement]
  "Das Dokument, das für Vorschau und Modell gilt: die Kette glb → Elternmaterial → Abweichungen (material_chain),
  die offene Fassung vor der Platte. nil und der Grund, wenn die Kette abgelehnt wird (dann gilt die glb); als dritter
  Wert dann die besuchten Pfade samt fehlendem Glied („Vorschau in“ überwacht sie)."
  (let [read (reader f)
        root (lookup.project-path path)
        (chain reason visited) (chain-lib.resolve path
          (if replacement
              (fn [wanted]
                (if (and (= wanted root) (not ((. (require :materials) :outside-project?) wanted)))
                    replacement (read wanted)))
              read))]
    (if chain (values chain.merged chain)
        (values nil reason visited))))

(fn target-path [model name]
  "Der Ort der Abweichungen eines glTF-Materials: <Modell ohne Endung>.materials/<Name>.material."
  (let [file (lookup.file-name name)]
    (and file (.. (lookup.model-folder model) "/" file))))

{: remember : of : folder-of :values glb-values : link : maps : thumb-of : part-of : target-path : MAPS
 : parent-of : effective : named-values : read-text : reader : group-reader : link-reader : chain-stamp : change-stamp : open-stamp : content-stamp
 : file-stamp : read-at : read-file : disk-stamp : model-file : empty-effective}
