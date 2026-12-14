;; Materialien je Teil im Szeneninspektor — der Abschnitt „Materialien“, die Wahl je Teilzeile, Ziehen aus dem
;; Projekt-Dock, „Bearbeiten“ (auch das glb-Material ohne Datei) und die eine Auflösung nach Ordner und Namen.
;; Die Zuordnung steht in keiner Zuordnungsdatei: Sie ist die Datei
;; `<Modell ohne Endung>.materials/<glTF-Name>.material` im Ordner des Modells (der nächste Rang ist der gemeinsame
;; Ordner `materials` im Projekt).
;;
;; Sie weist **als Erbe** zu: Die Datei des Teils nennt ihr Material mit `parent path=…` und trägt
;; nur ihre Abweichungen (material_text.fnl, material_chain.fnl). Ein Ziehen und die Wahl im Auswahlfeld schreiben
;; dieselbe Zeile; „Auf glb zurücksetzen“ nimmt die Datei des Teils fort. „Bearbeiten“ (und Doppelklick) an einer
;; Zeile ohne Datei öffnet das glb-Material selbst (open-glb, editor_material_base.fnl); Speichern legt die Datei an.
;;
;;   (parts.plan f doc-data unit)      ; zusätzlicher Abschnitt für den Inspektor (ui_widgets_editor :extra-plan)
;;   (parts.open-picker f row)         ; die Wahl je Teilzeile (Suchmenü mit Kleinbildern)
;;   (parts.choose f id)               ; ihre Wahl (Rückruf „material-chosen“)
;;   (parts.step f)                    ; Ablegen aus dem Dock und die offene Wahl (nach ui.step)
;;   (parts.changed f)                 ; Inspektor und Kleinbilder nach einer Zuordnung
(local engine (require :engine))
(local lookup (require :material_lookup))
(local mt (require :material_text))
(local chain-lib (require :material_chain))
(local session-lib (require :editor_session))
(local editor-model (require :ui_widgets_editor_model))
(local scene-edit (require :scene_edit))
(local tiles (require :ui_widgets_data_tiles))
(local editor-drop (require :ui_widgets_editor_drop))
(local thumbs (require :editor_material_thumbnails))
(local panel (require :ui_widgets_menu_panel))
(local search-menu (require :ui_widgets_search_menu))
(local metrics (require :ui_metrics))
(local preview (require :material_preview))
(local atomic (require :atomic_write))
(local base (require :editor_material_base))
(local material-document (require :material_document))
(local mg (require :material_graph))
(local groups (require :material_groups))
(local {: t} (require :lang))

(fn state [f]
  (or (and (?. f :material-parts :places) f.material-parts)
      (let [fresh {:version 0 :index nil :local {} :rows {}
                   :places {} :file-drag nil :holders {} :touched {} :synced {} :picker nil :told {}}]
        (set f.material-parts fresh)
        fresh)))

(fn message [f text]
  (let [callback (. (. (require :editor_app_state) :callbacks) "document-message")]
    (when callback (callback text))))

;;; Modell und Teile

(fn model-of [data unit]
  "Der eingetragene Pfad der Komponente model einer Entity, sonst nil."
  (let [(block inner) (editor-model.block-of data unit)
        component (and block (not inner) (. block.by-component :model))
        value (and component component.values component.values.path)]
    (and (= (type value) :string) (> (length value) 0) value)))

(fn part-count [model]
  (or (and model (engine.model-parts model)) 0))

(fn part-name [model part]
  (or (and model (engine.model-part-name model part)) ""))

;;; Auflösung nach Ordner und Namen

(fn list-names [folder]
  (let [rows (engine.list-directory folder)]
    (when rows (icollect [_ row (ipairs rows)] (when (= row.kind :file) row.name)))))

(fn forget-index [f]
  "Der Bestand des gemeinsamen Ordners gilt neu: Er wird beim nächsten Blick gelesen (wie der Bestand der
  Modellordner, s.local). changed, after-history und sync rufen das bei denselben Anlässen wie das Leeren von s.local."
  (let [s (state f)]
    (set s.index nil))
  true)

(fn index-of [f]
  "Der Bestand des gemeinsamen Ordners (material_lookup: materials im Projekt); einmal je Projekt gebaut, denn zwei
  Projekte haben denselben Ordnernamen und verschiedene Dateien. forget-index lässt ihn neu lesen."
  (let [s (state f)
        directory (engine.workspace-directory)]
    (when (or (not s.index) (not= directory s.index-directory))
      (set s.index-directory directory)
      (set s.index (lookup.new-index (lookup.shared-folders) list-names))
      (set s.local {}) (set s.param-key nil))
    s.index))

(fn open-target [f model name]
  "Das offene Dokument am Ort der Zuordnung, das etwas trägt, wenn dort keine Datei steht: ein glb-Material vor dem
  ersten Speichern (open-glb) oder eines, dessen Datei Speichern ohne Abweichung entfernt hat und das Rückgängig wieder
  füllte (doc.new allein verlöre so die Zuordnung). Sonst nil."
  (let [target (base.target-path model name)
        entry (and target f.session (session-lib.find-entry f.session target))]
    (when (and entry (= entry.doc.format :material) (not (material-document.empty? entry.doc.data)))
      {:path target :why :model :shadows [] :open true})))

(fn os-path [path]
  "Der Pfad im Dateisystem zum Schreiben: im Projekt zuerst, sonst wie ein Asset (Projekt, Anwendung, Engine)."
  (or (engine.workspace-file path) (engine.asset-file path) path))

(fn absolute-of [file]
  (if (= (file:sub 1 1) "/") file (.. "/proc/self/cwd/" file)))

(fn file-exists? [path]
  "Ob am Ort der Zuordnung ein Eintrag liegt — auch einer, den der begrenzte Leser nicht liest (größer als 1 MiB, ein
  Verweis nach außen, ohne Leserecht, ein Verweis ins Leere). Ein solcher Eintrag darf nie überschrieben werden
  io.open allein sieht einen Verweis ins Leere und eine Datei ohne Leserecht
  nicht; die tolerante Liste des Ordners (list-directory-absolute, wie lstat) führt beide."
  (let [file (os-path path)
        handle (io.open file "rb")]
    (if handle
        (do (handle:close) true)
        (let [(folder name) (file:match "^(.*)/([^/]+)$")
              rows (and folder (engine.list-directory-absolute (absolute-of folder)))]
          (accumulate [found false _ row (ipairs (or rows [])) &until found]
            (= row.name name))))))

(fn clean-path [path]
  "Ein Projektpfad ohne ./ und leere Glieder, sonst wie gegeben: Der Merkspeicher und die offene Fassung kennen eine
  Datei unter einem Namen, nicht unter zwei Schreibweisen."
  (or (and path (lookup.project-path path)) path))

(fn read-text [path]
  "Der Text einer Materialdatei auf der Platte: derselbe Leser wie im Spiel (materials.project-text), also nur im
  Projekt und mit derselben Grenze; ein Verweis nach außen gilt hier so wenig wie im Bild."
  ((. (require :materials) :project-text) path))

;; Merkspeicher je Aufbau: Der Inspektorplan liest je Teil dieselben kleinen Dateien
;; mehrmals (Elternzeile, Anzeigename, Kette), und viele Teile teilen ein Elternmaterial. Innerhalb eines Aufbaus
;; (`plan`) wird jede Datei höchstens einmal gelesen; danach wird alles verworfen. Kein Wiederverwenden über Aufbauten
;; hinweg und keine Zeitstempel: Außerhalb eines Aufbaus (memo nil) liest jeder Zugriff die Datei (ein
;; dateiübergreifender Zwischenspeicher nach Größe und Sekundenzeit wäre eine Quelle vieler Fehler).
(var memo nil)

(fn remembered [kind path read]
  "Der Wert zu path: im Aufbau aus dem Merkspeicher (kind :texts oder :documents), sonst frisch gelesen."
  (if (not memo)
      (read)
      (let [known (. memo kind path)]
        (if (not= known nil)
            (if (= known false) nil known)
            (let [value (read)]
              (tset (. memo kind) path (if (= value nil) false value))
              value)))))

(fn file-text [f path]
  "Der Text einer Materialdatei: die offene Fassung im Editor gilt vor der auf der Platte (wie die Szene zeigt auch
  das Material seine ungesicherten Änderungen). Ohne offenes Dokument wird die Datei gelesen, im Aufbau einmal; Pfade
  gelten normalisiert, damit ./materials/x und materials/x dieselbe Fassung und denselben Merkspeicher treffen."
  (let [clean (clean-path path)
        entry (and f.session clean (session-lib.find-entry f.session clean))]
    ;; Ein offener Reiter eines Verweises nach außen gilt so wenig wie die Platte.
    (if (and entry (not ((. (require :materials) :outside-project?) clean)))
        (session-lib.text entry)
        (remembered :texts clean (fn [] (read-text clean))))))

(fn file-document [f path]
  "Das gelesene Dokument einer Materialdatei (offene Fassung vor der Platte); nil, wenn es sich nicht lesen lässt.
  Das Dokument eines offenen Reiters gilt nur, wenn er als Material offen ist: Eine defekte `.material` öffnet die
  Sitzung als Text (Rückfall), deren Daten tragen keine Zeilen; dann wird der Text des Reiters als Material gelesen
  (sonst bräche der Materialleser an `ipairs(nil)` ab)."
  (let [clean (clean-path path)
        entry (and f.session clean (session-lib.find-entry f.session clean)
                   ;; Ein offener Reiter eines Verweises nach außen gilt nicht.
                   (not ((. (require :materials) :outside-project?) clean))
                   (session-lib.find-entry f.session clean))]
    (if (and entry (= entry.doc.format :material))
        entry.doc.data
        (remembered :documents clean
                    (fn []
                      (let [text (file-text f clean)
                            (document _cause) (if text (mt.read-text text clean) (values nil nil))]
                        document))))))

(fn target-path [model name]
  "Der Ort der Zuordnung: <Modell ohne Endung>.materials/<glTF-Name>.material."
  (let [file (lookup.file-name name)]
    (and file (.. (lookup.model-folder model) "/" file))))

(fn chain-of [f path before-read]
  "Die aufgelöste Kette einer Materialdatei (material_chain.fnl), die offene Fassung vor der Platte: {:documents
  :merged :paths} oder nil und der Grund. Kreise, ein fehlendes Elternmaterial und ein Pfad außerhalb des Projekts
  lehnt sie ab; dann gilt die glb. before-read läuft vor dem Lesen jeder Datei."
  (chain-lib.resolve path
                     (fn [p]
                       (when before-read (before-read p))
                       (let [document (file-document f p)]
                         (if document (values document)
                             (values nil (t :app.material.unreadable {:path p})))))))

(fn parent-of [f hit]
  "Das Elternmaterial der Datei eines Teils (Projektpfad), sonst nil."
  (when hit
    (let [document (file-document f hit.path)]
      (when document (mt.parent-path document)))))

(fn title-of [f path]
  "Der Anzeigename einer Materialdatei: die Zeile title, sonst der Dateiname."
  (let [document (and path (file-document f path))
        line (and document (mt.line-of document "title"))
        part (and line (. line.parts 2))]
    (or (and part (= (type part.value) :string) (> (length part.value) 0) part.value)
        (and path (or (path:match "([^/]+)$") path)))))

(fn local-names-of [s model]
  "Die Namen im Ordner des Modells, gemerkt in s.local."
  (or (. s.local model)
      (let [names (lookup.model-names list-names model)]
        (tset s.local model names)
        names)))

(fn assignment [f model name]
  "Die Fundstelle eines Teils: {:path :why :shadows} oder nil (dann gilt die glb). Ein offenes glb-Material ohne Datei,
  das schon Abweichungen trägt, gilt wie eine Datei am Ort der Zuordnung (wie die offene Fassung vor der Platte)."
  (let [s (state f)
        index (index-of f)
        local-names (local-names-of s model)]
    (or (lookup.find index model local-names name)
        (open-target f model name))))

(fn shown-name [f hit]
  "Was die Zeile zeigt: „aus der glb“ ohne Datei, sonst der Name des zugewiesenen Materials (bei einer Zuordnung mit
  `parent` der des Elternmaterials, sonst der Dateiname)."
  (if (not hit)
      (t :app.material.parts_none)
      (let [parent (parent-of f hit)
            name (and parent (title-of f parent))]
        (or name (hit.path:match "([^/]+)$") hit.path))))

;;; Plan für den Inspektor

(fn plan [f data unit]
  "Ein zusätzlicher Abschnitt „Materialien“: je Teil eine Zeile mit glTF-Name und zugeordneter Datei. Ohne Modell
  keine Zeile (kein leerer Abschnitt)."
  (let [model (model-of data unit)
        count (part-count model)]
    (when (and model (> count 0))
      ;; Merkspeicher nur für diesen Aufbau: jede Datei höchstens einmal gelesen, danach verworfen, auch
      ;; wenn der Aufbau abbricht.
      (let [outer memo
            build (fn []
                    (let [fields []]
                      (for [part 1 count]
                        (let [name (part-name model part)
                              hit (assignment f model name)
                              parent (parent-of f hit)
                              target (target-path model name)
                              local? (and hit (= hit.why :model) (= hit.path target) (not hit.open))]
                          (table.insert fields
                                        {:name (.. "part" part) :type :material :label name
                                         :material {:part part :name name :model model :assigned (and hit hit.path)
                                                    :parent parent :local? local? :target target
                                                    :shown (shown-name f hit)}})))
                      [{:component "materials" :extra true :label (t :app.material.parts) :fields fields}]))]
        (set memo {:texts {} :documents {}})
        (let [(ok result) (pcall build)]
          (set memo outer)
          (if ok result (error result 0)))))))

;;; Parameter der Materialien

(fn hit-chain [f hit]
  "Die Kette der Datei einer Zuordnung samt Grund und besuchten Pfaden (alle drei Werte von chain-of), ohne Zuordnung
  nichts."
  (if hit (chain-of f hit.path) (values nil nil nil)))

(fn param-fields [f data unit]
  "Die Felder der Komponente param einer Entity: je Parameter der Materialien ihres Modells (Knoten param und
  param-color, über die Kette mit Elternmaterial) ein Feld Zahl oder Farbe mit dem Wert des Materials als Vorgabe; ein
  Name in mehreren Teilen einmal (der erste Teil gibt Art und Vorgabe). Je Modell, Stand der Zuordnungen und der
  offenen Fassungen gemerkt."
  (let [model (model-of data unit)
        s (state f)
        ;; Der Stand: Zuordnungen (version), die zugeordneten Dateien und jede Datei, die die letzte Rechnung las (alle
        ;; Glieder der Kette und die Knotengruppen, s.param-paths), je Datei die offene Fassung samt Ladegeneration,
        ;; sonst Größe und Zeit auf der Platte (base.chain-stamp). Zählte nur die Revision der
        ;; direkt zugeordneten Datei, bliebe ein neuer Parameter im Elternmaterial oder in einer Knotengruppe ungesehen.
        hits (fcollect [part 1 (part-count model)]
               (let [hit (assignment f model (part-name model part))] (if hit hit.path "-")))
        key (.. (tostring model) "|" s.version "|" (table.concat hits ",") "|"
                (or (base.chain-stamp f {:paths (or s.param-paths [])}) ""))]
    (when (not= s.param-key key)
      (set s.param-paths [])
      (set s.param-fields
           (let [fields []
                 seen {}
                 watched {}
                 watch (fn [path]
                         (when (and path (not (. watched path)))
                           (tset watched path true)
                           (table.insert s.param-paths path)))]
             (for [part 1 (part-count model)]
               (let [hit (assignment f model (part-name model part))
                     (chain _reason visited) (hit-chain f hit)
                     _ (when hit (watch hit.path))
                     _ (each [_ path (ipairs (or (and chain chain.paths) visited []))] (watch path))
                     document (and chain chain.merged)
                     ;; Mit dem glb-Glied des Szenenmodells, wie im Spiel.
                     link ((. (require :materials) :link-of) model (part-name model part))
                     compiled (and document (not (mt.output-off? document)) (mg.has-graph? document)
                                   (groups.compile document (base.group-reader f)
                                                   {:blend (. (chain-lib.mixing document link) :blend)}))]
                 (each [_ path (ipairs (or (and compiled compiled.groups) []))] (watch path))
                 (each [_ param (ipairs (or (and compiled compiled.param-list) []))]
                   (when (not (. seen param.name))
                     (tset seen param.name true)
                     (let [value param.value]
                       (table.insert fields
                                     (if (= param.kind :color)
                                         {:name param.name :type :color :label param.name
                                          :default [(. value 1) (. value 2) (. value 3)]}
                                         {:name param.name :type :number :label param.name :step 0.01
                                          :default (. value 1)})))))))
             fields))
      ;; Der Schlüssel nach der Rechnung, mit den eben gelesenen Pfaden: Der nächste Aufruf vergleicht dieselben.
      (set s.param-key (.. (tostring model) "|" s.version "|" (table.concat hits ",") "|"
                           (or (base.chain-stamp f {:paths s.param-paths}) ""))))
    s.param-fields))

;;; Dateien schreiben und als einen Schritt merken

(fn part-names [model]
  "Die verschiedenen Materialnamen eines Modells."
  (let [names []
        seen {}]
    (for [part 1 (part-count model)]
      (let [name (part-name model part)]
        (when (and (> (length name) 0) (not (. seen name)))
          (tset seen name true)
          (table.insert names name))))
    names))

(fn note-places [f s model]
  "Merkt je Teil des Modells, an welchem seiner Orte (Ordner des Modells, gemeinsamer Ordner) der gelesene Bestand eine
  Datei nennt: Der Takt vergleicht die Platte damit, auch an einem nie berührten Teil."
  (let [places {}
        index (index-of f)
        own (local-names-of s model)]
    (each [_ name (ipairs (part-names model))]
      (let [file (lookup.file-name name)]
        (when file
          (tset places (base.target-path model name) (= true (. own file)))
          (each [_ folder (ipairs index.folders)]
            (let [path (.. folder "/" file)]
              (tset places path (accumulate [there false _ hit (ipairs (or (. index.names file) [])) &until there]
                                  (= hit path))))))))
    (tset s.places model places)))

(fn open-group? [f paths]
  "Ob eine der Dateien (Schlüssel von paths) ein offenes Dokument mit offener Gruppe hat."
  (accumulate [found false _ entry (ipairs (or (?. f :session :entries) [])) &until found]
    (and entry.doc.group
         (accumulate [hit false path _ (pairs paths) &until hit]
           (= (session-lib.find-entry f.session path) entry)))))

(fn refresh-parts [f model wanted skip own hold]
  "Den Stand der Teile am geladenen Modell zeigen — Regel über den Neuaufbau, Werte danach. Ein Neuaufbau des Modells
  baut alle Teile aus der Datei neu auf; deshalb folgt jeder zugewiesene Teil wieder. wanted ist (fn [part-name hit]
  → ob dieser Teil folgt); ohne Datei stellt ein leeres Material den Stand der glb wieder her. Der Halter gehört zu
  (Modell, Materialname): Zwei Teile mit demselben Shader-Material behalten ihren eigenen Programmstand. skip: diesen
  Materialnamen auslassen (der Materialeditor zeigt ihn gerade am Modell selbst; own ist dann sein Auftrag, der im
  selben Neuaufbau mitbaut). Je Materialname ein Auftrag, zusammen höchstens ein Neuaufbau. hold (Takt): Hat eine
  der gelesenen Dateien eine offene Dokumentgruppe, geschieht nichts, auch kein Vergleichsstand rückt nach; Ergebnis false."
  (let [s (state f)
        count (part-count model)
        jobs []
        keys {}
        ;; Der Stand jeder gelesenen Datei, vor dem Lesen genommen: Der Takt (poll) vergleicht damit.
        stamps {}
        stamp-of (fn [path]
                   (when (not (. stamps path)) (tset stamps path (base.change-stamp f path)))
                   (. stamps path))
        read-group (groups.text-reader (fn [path] (stamp-of path) (base.read-text f path)))]
    (when (and model (or own (> count 0)))
      (for [part 1 count]
        (let [part-name (part-name model part)]
          (when (and (> (length part-name) 0) (not= part-name skip) (not (. keys (.. model "|" part-name))))
            (let [hit (assignment f model part-name)]
              ;; Nur zugewiesene Teile und der gerade bearbeitete: Ein Teil ohne Datei behält den Stand, den das
              ;; Spiel ihm gegeben hat, außer die Zuordnung wurde gerade aufgehoben (dann gilt wieder die glb).
              (when (wanted part-name hit)
                (let [own-path (target-path model part-name)
                      _ (when own-path (stamp-of own-path))
                      (chain cause visited) (if hit (chain-of f hit.path stamp-of) nil)
                      ;; Ohne Datei oder mit abgelehnter Kette (fehlendes Elternmaterial, Kreis) gilt die glb: Ein
                      ;; leeres Material nimmt den Vorschaustand zurück (Rückfall, wie der Beschluss es verlangt).
                      (empty _empty-cause) (and (not chain) (mt.read-text "material 1\n" "empty"))
                      chosen (or (and chain chain.merged) empty)
                      key (.. model "|" part-name)
                      holder (or (. s.holders key)
                                 (let [fresh {:program-key nil}]
                                   (tset s.holders key fresh)
                                   fresh))]
                  (when (and cause (not (. s.told (.. hit.path "|" cause))))
                    (tset s.told (.. hit.path "|" cause) true)
                    (message f (t :app.material.parts_chain {:cause cause})))
                  (when chosen
                    (let [job (preview.prepare engine model chosen holder part-name read-group
                                               ((. (require :materials) :link-of) model part-name) false)
                          item {:model model :name part-name :stamps {}}]
                      (each [_ paths (ipairs [(or visited (?. chain :paths) []) (or job.compiled.groups [])])]
                        (each [_ path (ipairs paths)] (tset item.stamps path (stamp-of path))))
                      ;; Auch die eigene Teildatei, wenn gerade eine andere oder keine gilt: Sie kann (wieder)
                      ;; entstehen.
                      (when own-path (tset item.stamps own-path (stamp-of own-path)))
                      (tset keys key item)
                      (table.insert jobs job)))))))))
      ;; Nach prepare sind alle Dateien bekannt, auch eine erst durch die Änderung gerufene Gruppe.
      (if (and hold (open-group? f stamps))
          false
          (do
            ;; apply-all baut das Modell bei einer neuen Regel um und legt die Werte **danach** an; ein zweiter
            ;; Neuaufbau hier nähme sie wieder zurück.
            (preview.apply-all engine model jobs own)
            ;; Auch ein gescheiterter Stand gilt als gesehen: Der Takt versucht ihn nicht wieder, erst die nächste
            ;; Änderung.
            (each [key item (pairs keys)]
              (tset s.touched key item))
            (note-places f s model)
            (set s.watch-list nil)
            (set s.search nil)
            true)))))

(fn refresh-model [f model name skip]
  "Den Stand der zugewiesenen Teile am geladenen Modell zeigen; name nennt den gerade bearbeiteten Teil, der
  auch ohne Datei folgt (nil: keinen)."
  (refresh-parts f model (fn [part-name hit] (or hit (= part-name name))) skip))

(fn watch-list [s]
  "Die Dateien der berührten Teile für den Takt: je Pfad {:path :items {Schlüssel → angewandter Stand}}. Neu gebaut nur
  nach einer Änderung von touched."
  (when (not s.watch-list)
    (let [rows []
          by-path {}]
      (each [key item (pairs s.touched)]
        (each [path stamp (pairs item.stamps)]
          (when (not (. by-path path))
            (tset by-path path {: path :items {}})
            (table.insert rows (. by-path path)))
          (tset (. by-path path :items) key stamp)))
      (set s.watch-list rows)))
  s.watch-list)

(fn each-stale [f s models visit]
  "Ruft visit mit jedem berührten Teil (touched) der Modelle in models, von dem eine Datei anders ist als beim Anwenden: je
  Pfad einmal base.change-stamp. Ein Pfad mit offener Dokumentgruppe wartet und behält seinen Vergleichsstand."
  (each [_ row (ipairs (watch-list s))]
    (var now nil)
    (each [key stamp (pairs row.items)]
      (let [item (. s.touched key)]
        (when (. models item.model)
          (when (= now nil)
            (let [entry (and f.session (session-lib.find-entry f.session row.path))]
              (set now (if (?. entry :doc :group) false (base.change-stamp f row.path)))))
          (when (and now (not= now stamp)) (visit item)))))))

(fn refresh-beside [f model own]
  "Der Materialeditor zeigt den Teil own.name am Modell selbst: Die anderen Teile bauen mit seinem Auftrag zusammen. Ohne
  Regeländerung von own folgen sie nur, wenn sich eine ihrer Dateien geändert hat. Liefert, ob sie folgten."
  (var follow own.changed)
  (when (not follow)
    (each-stale f (state f) {model true} (fn [item] (when (not= item.name own.name) (set follow true)))))
  (when follow
    (let [touched (. (state f) :touched)]
      ;; Auch ein Teil, der seine Zuordnung eben verlor: refresh-touched lässt dieses Modell danach aus.
      (refresh-parts f model (fn [part hit] (or hit (. touched (.. model "|" part)))) own.name own)))
  follow)

(fn open-entry [f path]
  "Der offene Dokumenteintrag zur Datei path (relativer Pfad oder der ihrer Datei), sonst nil."
  (when (and f.session path)
    (let [file (os-path path)]
      (or (session-lib.find-entry f.session path)
          (accumulate [found nil _ entry (ipairs (session-lib.entries f.session)) &until found]
            (when (= (and entry.doc entry.doc.file) file) entry))))))

(fn changed [f]
  "Inspektor und Kleinbilder (Projektscan des Kerns) folgen einer neuen Zuordnung."
  (let [s (state f)]
    (set s.version (+ s.version 1))
    (set s.local {}) (set s.param-key nil)
    (forget-index f)
    (let [rebuild (. (. (require :editor_app_state) :callbacks) "materials-refresh")]
      (when rebuild (rebuild f)))
    (thumbs.refresh f))
  true)

(fn write-action [f path before after label title]
  "Schreibt den Text (after nil: entfernt die Datei) und trägt ihn als einen Schritt ein. Ist die Zieldatei offen mit
  ungesicherten Änderungen, wird nichts geschrieben (nil, :open-dirty); ist sie offen und unverändert, lädt ihr
  Dokument den neuen Text nach, und eine entfernte Datei schließt ihren Reiter (wie das Löschen einer offenen Datei).
  Den Ordner legt `atomic.make-directories` an, ohne Shell. Liefert true
  oder nil und den Grund."
  (let [entry (open-entry f path)]
    (if (and entry (session-lib.dirty? entry))
        (values nil :open-dirty)
        (let [file (os-path path)
              folder (or (file:match "^(.*)/[^/]+$") ".")
              (folder-ok folder-cause) (if (= after nil) (values true nil) (atomic.make-directories folder))
              (ok cause) (if (not folder-ok) (values nil folder-cause)
                              (= after nil)
                              (let [(removed reason) (os.remove file)]
                                (if removed true (values nil (tostring reason))))
                              (atomic.write-file file after))]
          (if ok
              (do
                ;; Eine entfernte Datei hat keinen Stand mehr zum Nachladen: Ihr Reiter schließt sich (sonst legte
                ;; der nächste Aufbau seine Kette wieder an und ein Speichern schriebe die Datei zurück).
                (when entry
                  (if (= after nil)
                      (session-lib.close f.session entry)
                      (session-lib.reload f.session entry true)))
                ;; Rückgängig kann die alte, kaputte Teildatei zurückschreiben: Ihr sauberer Reiter schließt sich
                ;; dann, statt mit dem reparierten Dokument Vorrang zu behalten.
                (session-lib.note-file-action f.session {:path file :before before :after after
                                                         :title title :label label :close-unreadable true})
                (changed f)
                true)
              (values nil cause))))))

(fn open-dirty [f path]
  (message f (t :app.material.parts_open_dirty {:path path}))
  false)

(fn parent-text [before parent target]
  "Der Text der Datei eines Teils mit der Zeile `parent path=<parent>`: legt sie an oder ändert nur ihren Pfad;
  Abweichungen und Kommentare der Datei bleiben. Eine kaputte oder leere Datei (keine Kopfzeile) wird ersetzt statt
  abgewiesen. Liefert den Text oder nil und den Grund."
  (let [(read-document cause) (mt.read-text (or before "material 1\n") target)
        ;; Nur eine unlesbare Datei fällt hierher; eine fehlende hat schon der Aufrufer als `material 1` gelesen.
        (document _) (if read-document (values read-document cause)
                        (mt.read-text "material 1\n" target))]
    (if (not document) (values nil cause)
        (let [(units reason) (mt.commands.set-field document {:do :set-field :line "parent" :field "path"
                                                              :value parent})]
          (if units (values (mt.write-text document))
              (values nil reason))))))

(fn material-path? [path]
  "Ob path eine Materialdatei ist: nur eine .material-Datei lässt sich einem Teil zuweisen. Ein Modell, eine Szene oder
  eine andere Datei ist kein Material; sie würde beim Laden als Elternmaterial gelesen und die Zuordnung wäre kaputt."
  (and (= (type path) :string) (not= nil (path:match "%.material$"))))

(fn parent-problem [f target parent]
  "Grund, warum parent kein Elternmaterial von target sein kann, sonst nil: Die Kette von parent darf target nicht
  enthalten (Kreis über mehrere Stufen). Zweiter Wert: ein Hinweis, wenn die Kette von parent selbst nicht gilt (ein
  fehlendes oder unlesbares Glied tiefer in der Kette, ein Kreis ohne target): Die Wahl gilt trotzdem (wie Unreal
  einen Parent mit kaputter Kette annimmt), bis dahin gilt die glb."
  (let [(chain cause visited) (chain-of f parent)
        through? (fn [paths] (accumulate [found false _ path (ipairs (or paths [])) &until found] (= path target)))]
    (if (and (not chain) (through? visited))
        (t :app.material.parts_cycle {:path parent :cause (t :app.material.leads_in_circle {:path target})})
        (not chain)
        ;; Das letzte besuchte Glied ist das, an dem die Kette scheiterte: lässt es sich nicht lesen, fehlt es.
        (let [last (and visited (. visited (length visited)))]
          (values nil (if (and last (not (file-text f last)))
                          (t :app.material.parts_parent_missing {:path parent :cause cause})
                          (t :app.material.parts_chain_broken {:path parent :cause cause}))))
        (through? chain.paths)
        (t :app.material.parts_cycle {:path parent :cause (t :app.material.leads_in_circle {:path target})})
        nil)))

(fn assign [f model name path]
  "Das Material `path` dem Teil `name` zuweisen: Die Datei am Ort der Zuordnung nennt es mit `parent path=…` und
  erbt von dort; ihre Abweichungen bleiben stehen. Ein Schritt. Ist die Zieldatei offen mit
  ungesicherten Änderungen, wird nicht geschrieben. Andere Dateien als .material werden abgewiesen (ein
  Modell oder eine Vorlage, auf ein Teil gezogen, schriebe ein kaputtes Elternmaterial). Ein Kreis über mehrere Stufen
  wird vor dem Schreiben abgelehnt (sonst fiele das andere Modell still auf die glb)."
  (let [target (target-path model name)
        parent (and path (lookup.project-path path))
        (cycle note) (if (and target parent (not= parent target)) (parent-problem f target parent) (values nil nil))]
    (if (not target)
        (values nil (t :app.material.parts_bad_name {:name name}))
        (not (material-path? path))
        (values nil (t :app.material.parts_not_material {:path (tostring path)}))
        (not (and path (file-text f path)))
        (values nil (t :app.material.parts_unreadable {:path (tostring path)}))
        (not parent)
        (values nil (t :app.material.parts_bad_parent {:path (tostring path)}))
        (= parent target)
        (values nil (t :app.material.parts_self {:path parent}))
        cycle
        (values nil cycle)
        (let [before (read-text target)
              ;; Eine vorhandene Datei, die der begrenzte Leser nicht liest (größer als 1 MiB, Verweis nach außen),
              ;; galt als fehlend: Der neue Text überschrieb sie und die Dateiaktion verbuchte eine Neuanlage, deren
              ;; Rückgängig sie löschte. Meldung statt Schreiben.
              unreadable (and (not before) (file-exists? target))
              (text cause) (if unreadable (values nil nil) (parent-text before parent target))]
          (if unreadable
              ;; Den Grund auch zurückgeben: `assign-and-report` meldet ihn statt seines Rückfalls (der die Meldung
              ;; sonst mit „Zuweisen gescheitert: …“ überschriebe).
              (let [reason (t :app.material.parts_unreadable_target {:path target})]
                (message f reason)
                (values nil reason))
              (not text)
              (do (message f (t :app.material.parts_failed {:cause (tostring cause)})) nil)
              (= text before)
              (do (message f (t :app.material.parts_same {:name name :path parent})) true)
              (let [(ok reason) (write-action f target before text (t :app.material.parts_assign) parent)]
                (if ok
                    (do (refresh-model f model name)
                        ;; Gilt die Kette des Elternmaterials (noch) nicht, sagt es der Hinweis statt „zugewiesen“.
                        (message f (or note (t :app.material.parts_done {:name name :path parent}))) true)
                    (if (= reason :open-dirty)
                        (open-dirty f target)
                        (do (message f (t :app.material.parts_failed {:cause (tostring reason)})) nil)))))))))

(fn reset-part [f model name]
  "„Auf glb zurücksetzen“: Nimmt die Datei des Teils fort (ein Schritt); danach gilt wieder die glb (oder ein
  gemeinsames Material gleichen Namens, das dem Projekt gehört — es wird nicht angefasst)."
  (let [target (target-path model name)
        before (and target (read-text target))]
    (if (not before)
        (do (message f (t :app.material.parts_no_assigned {:name name})) false)
        (let [(ok reason) (write-action f target before nil (t :app.material.parts_reset) target)]
          (if ok
              (do (refresh-model f model name)
                  (message f (t :app.material.parts_reset_done {:name name})) true)
              (if (= reason :open-dirty)
                  (open-dirty f target)
                  (do (message f (t :app.material.parts_failed {:cause (tostring reason)})) false)))))))

(fn unassign [f model name]
  "„aus der glb“: Nimmt nur die Zeile `parent` aus der Datei des Teils; ihre Abweichungen und Kommentare bleiben.
  Trägt sie danach nichts mehr, fällt die Datei fort wie bei „Auf glb zurücksetzen“; eine kaputte Datei wird
  fortgenommen, weil sie nichts tragen kann. Gilt die Zuordnung aus dem gemeinsamen Ordner (`materials/`), sagt die
  Meldung es: Die Datei gehört dem Projekt, nicht dem Teil."
  (let [target (target-path model name)
        before (and target (read-text target))]
    (if (not before)
        ;; Eine vorhandene Datei, die sich nicht lesen lässt, bleibt stehen (wie beim Zuweisen); zuerst geprüft, denn
        ;; ein Verweis ins Leere lässt auch die Liste des Modellordners scheitern, und die Suche fände dann nur das
        ;; gemeinsame Material.
        (if (and target (file-exists? target))
            (do (message f (t :app.material.parts_unreadable_target {:path target})) false)
            (let [hit (assignment f model name)]
              (if (and hit (= hit.why :shared))
                  (do (message f (t :app.material.parts_shared {:name name :path hit.path})) false)
                  ;; Ein offenes glb-Material ohne Datei, das schon Abweichungen trägt, ist die Instanz selbst; sie
                  ;; fällt nur über den Reiter (schließen) oder mit einem Schreibweg fort.
                  (if (open-target f model name)
                      (open-dirty f target)
                      (do (message f (t :app.material.parts_glb_done {:name name})) true)))))
        (let [document (and before (mt.read-text before target))
              ;; Ein Kommentar am Ende der Elternzeile zählt als Inhalt: Er bleibt als eigene Kommentarzeile stehen,
              ;; statt mit der Zeile zu fallen.
              (units _why) (and document (mt.commands.remove-line document {:do :remove-line :line "parent"
                                                                            :keep-comment true}))
              ;; Nach dem Nehmen der Elternzeile: nichts mehr (leer oder kaputt) heißt Datei fort (nil), sonst der
              ;; neue Text. `false` aus einem `and` wäre ein Fehler (`atomic.write-file` scheiterte an der Länge von
              ;; `false`).
              empty? (or (not document) (material-document.empty? document))
              after (if empty? nil (mt.write-text document))
              ;; Nichts zu nehmen und die Datei trägt weiter etwas (nur Abweichungen): kein Schreibweg.
              nothing (and document (not units) (not empty?))
              (ok reason) (if nothing
                              (values true nil)
                              ;; Der Titel der Dateiaktion ist der Pfad: Rückgängig meldet ihn (ohne
                              ;; Titel bräche `describe-action` in der Meldung ab).
                              (write-action f target before after (t :app.material.parts_none) target))]
          (if ok
              (do (when (or (not document) units empty?) (refresh-model f model name))
                  ;; Was danach gilt, sagt die Suche, nicht die Absicht: Fiel die Datei fort und greift nun ein
                  ;; gemeinsames Material gleichen Namens, gilt nicht die glb.
                  (let [now (assignment f model name)]
                    (if (and now (= now.why :shared))
                        (message f (t :app.material.parts_shared {:name name :path now.path}))
                        (message f (t :app.material.parts_glb_done {:name name}))))
                  true)
              (if (= reason :open-dirty)
                  (open-dirty f target)
                  (do (message f (t :app.material.parts_failed {:cause (tostring reason)})) nil)))))))

;;; Die Wahl je Teilzeile

(fn entries-of [f]
  "Die Materialien des Projekts (Pfad, Anzeigename, Ordner, Kleinbild). Der Projektscan läuft einmal beim Öffnen der
  Wahl, nicht im Takt."
  (thumbs.refresh f)
  (. (thumbs.state f) :entries))

(fn picker-items [material entries]
  "Die Einträge der Wahl: „aus der glb“, die Materialien des Projekts mit Kleinbild, „Neues Material …“ und „Auf glb
  zurücksetzen“. Die eigene Datei des Teils steht nicht zur Wahl (sie wäre ihr eigener Elternteil)."
  (let [items [{:id "glb" :label (t :app.material.parts_none) :symbol "cube"
                ;; „aus der glb“ heißt: keine Elternzuordnung. Eine Datei mit eigenen Abweichungen bleibt dabei
                ;; stehen.
                :checked (not material.parent)}
               {:separator true}]]
    (each [_ entry (ipairs entries)]
      (when (not= entry.path material.target)
        (table.insert items
                      {:id (.. "path:" entry.path)
                       :label (or entry.title (entry.path:match "([^/]+)$"))
                       :shortcut entry.group
                       :checked (= entry.path material.parent)
                       :image-slot true :image entry.thumb
                       :symbol (and (not entry.thumb) "image")})))
    (table.insert items {:separator true})
    (table.insert items {:id "new" :label (t :app.material.parts_new) :symbol "plus"})
    (table.insert items {:id "reset" :label (t :app.material.parts_reset) :symbol "undo"
                         :enabled (if material.local? true false)})
    items))

(fn close-picker [f]
  (let [s (state f)]
    (set s.picker nil)
    (thumbs.want f :picker nil))
  true)

(fn picker-paths [record]
  "Die Materialien der Wahl als Bedarf: nur die Zeilen im Bild; nach Bildlauf oder Suche neu genannt."
  (let [shown []]
    (each [_ row (ipairs (or record.rows []))]
      (let [id (and row.item row.item.id)]
        (when (and (= (type id) :string) (= (id:sub 1 5) "path:")
                   row.box (engine.element? row.box) (not (engine.element-hidden? row.box)))
          (table.insert shown (id:sub 6)))))
    shown))

(fn material-picker [f anchor items found choose]
  "Das Suchmenü der Materialwahl: Einträge items am Element anchor; found sind die
  Materialien des Kerns der Kleinbilder, choose bekommt die Kennung der Wahl (`path:<Pfad>` oder eine eigene).
  Solange es offen ist, backt der Kern die fehlenden Kleinbilder im Hintergrund, und die Zeilen nehmen sie auf.
  Abnehmer: Teilzeile der Szene (open-picker) und Feld „Elternmaterial“ des Materialinspektors."
  (let [s (state f)]
    (when (not s.picker)
      (let [entries {}
            _ (each [_ entry (ipairs found)] (tset entries entry.path entry))
            record (search-menu.open {:anchor anchor
                                      :area [f.width f.height] :items items :symbols true :band-under true
                                      :placeholder (t :app.material.parts_search)
                                      :font (. f.fonts :body) :size (metrics.get :font-body)
                                      :on-action "material-chosen"})]
        (set s.picker {: record : entries :images {} : choose :want-offset nil :want-query nil})
        (thumbs.want f :picker (picker-paths record))))
    true))

(fn ask-new [f model name]
  "„Neues Material …“: Name fragen, Datei unter `materials/` über den Weg aus „Datei → Neu“ anlegen, sofort zuweisen."
  (let [new-ui (require :editor_new)]
    ;; Der neue Reiter bleibt zu: Der Teil und seine Zeile sollen im Bild bleiben.
    (new-ui.ask-new f :material "materials" (fn [path] (assign f model name path)) false)))

(fn assign-and-report [f model name path]
  "Weist zu und meldet eine Ablehnung in der Statuszeile (nur .material-Dateien sind Material)."
  (let [(ok reason) (assign f model name path)]
    (if ok true
        (do (message f (tostring (or reason (t :app.material.parts_failed {:cause path})))) false))))

(fn choose-part [f material id]
  "Die Wahl einer Teilzeile: eins der Materialien zuweisen, zur glb zurücksetzen, ein neues Material anlegen."
  (if (= id "glb")
      (when material.assigned (unassign f material.model material.name))
      (= id "reset")
      (reset-part f material.model material.name)
      (= id "new")
      (ask-new f material.model material.name)
      (and (= (type id) :string) (= (id:sub 1 5) "path:"))
      (assign-and-report f material.model material.name (id:sub 6))))

(fn open-picker [f row]
  "Öffnet die Wahl eines Materials an der Teilzeile (Suchmenü mit Kleinbildern)."
  (let [material (and row row.field row.field.material)]
    (when material
      (let [found (entries-of f)]
        (material-picker f row.material-box (picker-items material found) found
                         (fn [id] (choose-part f material id)))))
    true))

(fn choose [f id]
  "Die Wahl im offenen Suchmenü (Rückruf „material-chosen“): an den Abnehmer, der es geöffnet hat."
  (let [s (state f)
        picker s.picker
        _ (set s.picker nil)]
    (thumbs.want f :picker nil)
    (when (and picker picker.choose) (picker.choose id))
    true))

;;; glb-Material bearbeiten

(fn open-glb [f model name]
  "„Bearbeiten“ an einer Zeile „aus der glb“: das glb-Material im Materialeditor, ohne Datei. Das Dokument liegt am
  Ort der Zuordnung (<Modell>.materials/<Name>.material) und trägt nichts als die Kopfzeile; jede Änderung ist eine
  Abweichung, Speichern legt die Datei an. Liegt die Datei schon, wird sie geöffnet."
  (let [target (base.target-path model name)]
    (if (not target)
        (do (message f (t :app.material.parts_bad_name {:name name})) nil)
        (do
          (base.remember f target model name)
          (let [(entry cause) (session-lib.open-new f.session target "material 1\n" :material)]
            (if entry
                (do (message f (t :app.material.parts_glb_opened {:name name :path target})) entry)
                (do (message f (t :app.frame.not_opened {:cause (tostring cause)})) nil)))))))

(fn open-material [f model name assigned]
  "Das Material eines Teils im Materialeditor: die zugeordnete Datei (gemerkt wird, zu welchem Teil sie gehört, damit
  der Editor die Werte der glb zeigt), sonst das glb-Material ohne Datei (open-glb)."
  (if assigned
      (let [open (. (. (require :editor_app_state) :callbacks) "document-open")]
        (base.remember f assigned model name)
        (when open (open assigned)))
      (open-glb f model name)))

(fn reapply-part [f model name]
  "Der Materialeditor hat am Modell selbst gezeigt (Körper „Modell“) und dabei Programm und Werte dieses Teils
  gesetzt: Den Stand der Zuordnung wieder herstellen, mit neuem Programm (der Halter vergisst seine Fassung)."
  (let [s (state f)
        key (.. model "|" name)
        ;; Auch ohne Zuordnung ein Halter: Er lässt refresh-model den Teil einmal neu bauen, ohne die Regeln des
        ;; Materialreiters.
        holder (or (. s.holders key)
                   (let [fresh {:program-key nil}] (tset s.holders key fresh) fresh))]
    (when holder
      (set holder.program-signature nil)
      (set holder.program-key nil)
      (set holder.built nil)
      ;; Karten, Zweiseitig und Mischart: Der Materialreiter hat die Regeln des Teils zurückgenommen; ein Wert,
      ;; den kein Dokument ergibt, lässt material_preview.apply sie wieder setzen.
      (set holder.maps-key :forgotten)
      (set holder.two-sided :forgotten)
      ;; Ebenso die Mischart als Regel (Tiefenausblenden); sonst fehlte sie nach dem Schließen, und die Prüfung der
      ;; Mischart wiese den Neuaufbau auf einer deckenden glb ab.
      (set holder.blend-rule :forgotten))
    (when (engine.model-valid? model)
      (refresh-model f model name))
    true))

(fn refresh-touched [f skip]
  "Alle hier angewandten Teile neu zeigen. Der Materialeditor ruft das beim Verlassen eines Materialdokuments: Eine
  geänderte Datei — auch ein Elternmaterial — wirkt damit beim Wechsel zur Szene auf ihre Teile durch. Je Modell nur
  einmal: Ein Neuaufbau zeigt alle seine Teile zusammen; bei 200 angewandten Teilen wären es sonst 200 Aufbauten über
  alle 200 Teile. skip: dieses Modell auslassen (refresh-beside hat es nachgezogen)."
  (let [s (state f)
        names {}]
    (each [_ item (pairs s.touched)]
      (when (and (not= item.model skip) (engine.model-valid? item.model))
        (let [wanted (or (. names item.model)
                         (let [fresh {}] (tset names item.model fresh) fresh))]
          (tset wanted item.name true))))
    (each [model wanted (pairs names)]
      (refresh-parts f model (fn [part-name hit] (or hit (. wanted part-name))) nil))
    true))

;;; Ablegen aus dem Projekt-Dock

(fn pointer-in [x y w h px py]
  (and (>= px x) (< px (+ x w)) (>= py y) (< py (+ y h))))

(fn row-at [f px py]
  "Die Materialzeile unter dem Zeiger (Einheit und Teil), sonst nil. Nur wenn sie oben liegt: Ein Fenster des Editors
  oder ein Menü darüber verdeckt sie (wie editor_material_drop)."
  (let [record (scene-edit.current)
        ui (and f.scene f.scene.ui)
        inspector (and ui ui.inspector)]
    (accumulate [found nil _ row (ipairs (or (and inspector inspector.rows) [])) &until found]
      (when (and (= row.kind :material) row.material-box (engine.element? row.material-box)
                 (let [(x y w h) (engine.element-rect row.material-box)]
                   (pointer-in x y w h px py))
                 (editor-drop.on-root? row.material-box px py))
        [record.selected row.field.material]))))

(fn viewport-drop [f]
  "Der Teil unter dem Zeiger im 3D-Bild: (values Einheit Teil), sonst nil. Der Strahl kommt aus dem Zeiger wie beim
  Auswählen (engine.pick, aktives Rechteck). `step` läuft nach ui.step, also im Schritt des Loslassens: Der Zeiger ist
  dann der Ort, den `tiles.finished-drag` gemerkt hat."
  (let [record (scene-edit.current)]
    (when record
      (let [(mx my) (engine.mouse-canvas)
            count (engine.pick mx my 1000)]
        (when (> count 0)
          (let [(entity _distance _x _y _z _nx _ny _nz part) (engine.pick-hit 1)
                key (and entity (scene-edit.key-of-entity record entity))]
            (when (and key (> part 0)) [key part])))))))

(fn over-viewport? [f px py]
  "Ob am Ort das 3D-Bild der Szene selbst oben liegt (wie editor_scene.over-viewport): nicht verborgen (ein Skript-
  oder Textreiter vorn), kein Fenster des Editors, kein Menü, keine Leiste darüber (gälte
  der ganze Bereich `:view`, träfe ein Zug über den Texteditor die verdeckte Szene dahinter)."
  (let [viewport (?. f :scene :ui :viewport)]
    (and viewport (engine.element? viewport) (not (engine.element-hidden? viewport))
         (= (engine.ui-hit nil px py) viewport))))

(fn drop-at [f path px py]
  "Weist die Datei path dem Teil am Ort px py zu (Inspektorzeile oder 3D-Bild). Im 3D-Bild gilt der getroffene Teil,
  auch wenn eine andere Entity ausgewählt ist oder keine."
  (let [record (scene-edit.current)]
    (when (and path record)
      (let [row (row-at f px py)
            view (and (not row) (over-viewport? f px py) (viewport-drop f))]
        (if row
            (assign-and-report f (. row 2 :model) (. row 2 :name) path)
            view
            (let [(key part) (table.unpack view)
                  model (and key (model-of record.doc.data key))
                  name (and model (part-name model part))]
              (when (and model name (> (length name) 0))
                (assign-and-report f model name path)))
            nil)))))

(fn show-thumbnails [f]
  "Solange die Wahl offen ist: Der Kern backt die fehlenden Kleinbilder ihrer Materialien (Bedarf `:picker`, die
  Zeilen im Bild zuerst; nach Bildlauf oder Suche neu genannt), und jede Zeile nimmt ihres auf, sobald es da ist. Ist
  die Wahl zu (Escape, Klick daneben), ruht die Bühne wieder."
  (let [s (state f)
        picker s.picker]
    (when picker
      (let [record picker.record
            open? (and record (not record.closed) record.entry record.entry.panel
                       (engine.element? record.entry.panel))]
        (if (not open?)
            (close-picker f)
            (do
              (when (or (not= record.offset picker.want-offset) (not= record.query picker.want-query))
                (set picker.want-offset record.offset)
                (set picker.want-query record.query)
                (thumbs.want f :picker (picker-paths record)))
              (each [_ row (ipairs (or record.rows []))]
                (let [id (and row.item (tostring row.item.id))]
                  (when (and id (= (id:sub 1 5) "path:"))
                    (let [path (id:sub 6)
                          ;; Das Bild des Kerns, nicht das des Eintrags beim Öffnen: Der Prüftakt ersetzt einen
                          ;; geänderten Eintrag durch einen neuen.
                          thumb (thumbs.thumbnail-of f path)]
                      (when (and thumb (not= (. picker.images path) thumb))
                        (tset picker.images path thumb)
                        (panel.set-row-image row thumb)))))))))))
  true)

;;; Takt: Suche nach Änderungen an den Dateien der gezeigten Szene

;; Kosten in Dateien: je Schritt höchstens SEARCH-LIMIT (gemessen unter 0,4 ms), ein Umlauf dauert wenigstens
;; SEARCH-STEPS.
(local SEARCH-STEPS 15)
(local SEARCH-LIMIT 16)

;; Auch der Aufbau der Zeilen kostet je Schritt höchstens SEARCH-LIMIT Einheiten: ein Ort, ein Teil oder eine gelesene
;; Datei.

(fn start-search [models]
  "Eine leere Suche über die Modelle der gezeigten Szene; build-search füllt sie. Die Stelle (model, place, part, name, read)
  sind Werte, keine Funktion: Der Zustand übersteht F5."
  (let [search {:rows [] : models :at 0 :tick 0 :units 0 :used 0 :changed {} :seen {}
                :building {:by-path {} :names {} :part 0 :model (next models)}}]
    ;; Frischer Inhalt zählt mehr als eine Anfrage; passt er nicht mehr in den Schritt, ist er im nächsten als Erster
    ;; dran.
    (set search.refuse
         (fn [size]
           (let [cost (+ 3 (math.floor (/ size 16384)))]
             (if (and (> search.used 0) (> (+ search.used cost) SEARCH-LIMIT)) true
                 (do (set search.used (+ search.used cost)) false)))))
    search))

(fn add-row [search row]
  (table.insert search.rows row)
  (set search.units (+ search.units row.cost))
  row)

(fn row-of [search path]
  (let [by-path search.building.by-path]
    (when (not (. by-path path))
      (tset by-path path (add-row search {: path :missing (.. path ":missing") :items {} :cost 1})))
    (. by-path path)))

(fn add-part [s search model name]
  "Der Teil ist der nächste: Seine gelesenen Dateien folgen einzeln (name)."
  (let [at search.building
        key (.. model "|" name)]
    (when (and (> (length name) 0) (not (. at.names name)))
      (tset at.names name true)
      (set (at.name at.read) (values key nil)))))

(fn build-unit [s search]
  "Eine Einheit des Aufbaus ab der gemerkten Stelle: erst die Orte eines Modells, dann je Teil, was er las."
  (let [at search.building
        model at.model
        valid (and model (engine.model-valid? model))
        places (or (. s.places model) {})
        place (and valid (not at.placed) (next places at.place))
        (read stamp) (if (and valid at.name) (next (or (?. s.touched at.name :stamps) {}) at.read))]
    (if (not model)
        (set search.building nil)
        place
        (let [row (row-of search place)]
          (set at.place place)
          (when (not row.places) (set row.places {}))
          (tset row.places model places))
        read
        (do (set (at.placed at.read) (values true read))
            (tset (. (row-of search read) :items) at.name stamp))
        (and valid (< at.part (part-count model)))
        (do (set (at.placed at.name at.part) (values true nil (+ at.part 1)))
            (add-part s search model (part-name model at.part)))
        (set (at.model at.place at.placed at.part at.name at.names) (values (next search.models model) nil false 0 nil {})))))

(fn visit [f s search row]
  "Vergleicht eine Zeile und merkt die Modelle, an denen sie anders ist als angewandt. false: passt nicht mehr in den Schritt."
  (let [entry (accumulate [found nil _ other (ipairs (or (?. f :session :entries) [])) &until found]
                    (when (= other.path row.path) other))
            disk (when (or row.places (not entry)) (base.content-stamp f row.path search.refuse))]
        (if (and (not disk) (or row.places (not entry)))
            false
            (let [now (if entry (base.open-stamp entry) disk)]
              (each [key stamp (pairs row.items)]
                (when (not= now stamp) (tset search.changed (. s.touched key :model) true)))
              ;; Ob an einem Ort eine Datei liegt, sagt die Platte, auch wenn ein Reiter sie noch offen hat.
              (when row.places
                (let [there (not= disk row.missing)]
                  (each [model places (pairs row.places)]
                    (when (not= there (. places row.path))
                      (tset search.changed model true)
                      (table.insert search.seen [model row.path there])))))
              true))))

(fn settle-search [f s search]
  "Ende eines Umlaufs: je geändertem Modell ein Nachziehen. Was eine offene Dokumentgruppe hält, findet der nächste wieder."
  (when (next search.changed)
    ;; Eine Datei kann fort oder neu sein: Der Bestand der Ordner gilt neu, und ein berührter Teil folgt auch ohne
    ;; Zuordnung (dann gilt wieder das gemeinsame Material oder die glb).
    (set s.local {})
    (set s.param-key nil)
    (forget-index f)
    (let [done {}]
      (each [model (pairs search.changed)]
        (when (and (engine.model-valid? model)
                   (refresh-parts f model (fn [part hit] (or hit (. s.touched (.. model "|" part)))) nil nil true))
          (tset done model true)))
      ;; Nennen Bestand und Platte einen Ort auf Dauer verschieden, gilt er jetzt als gesehen.
      (each [_ [model path there] (ipairs search.seen)]
        (when (. done model)
          (tset (. s.places model) path there)
          (set s.rows-pending true)))))
  (set search.at 0)
  (set search.tick 0)
  (set search.changed {})
  (set search.seen {}))

(fn poll [f s]
  "Die Suche: je Schritt ein Fünfzehntel der Dateien der gezeigten Szene, höchstens SEARCH-LIMIT. Befunde
  sammelt der Umlauf; erst an seinem Ende wird nachgezogen."
  (let [entry (and f.session (session-lib.active f.session))
        models (and (= (?. entry :doc :format) :scene) (?. s.synced entry.path :models))]
    ;; Eine andere Grundlage (s.search nil nach einem Nachziehen und nach sync, eine andere Szene) beginnt den Aufbau
    ;; neu.
    (when (and models (or (not s.search) (not= s.search.models models)))
      (set s.search (start-search models)))
    ;; Ohne Szene vorn ruht die Suche und behält ihre Zeilen. Gesucht wird erst, wenn alle Zeilen stehen.
    (if (not models)
        nil
        s.search.building
        (for [_ 1 SEARCH-LIMIT &until (not s.search.building)]
          (build-unit s s.search))
        (let [search s.search
              rows search.rows
              n (length rows)
              budget (math.min SEARCH-LIMIT (math.ceil (/ search.units SEARCH-STEPS)))]
          (set search.tick (+ search.tick 1))
          (set search.used 0)
          (var going true)
          (while (and going (< search.at n) (< search.used budget))
            (let [row (. rows (+ search.at 1))]
              (if (and (> search.used 0) (> (+ search.used row.cost) SEARCH-LIMIT))
                  (set going false)
                  (not (visit f s search row))
                  (set going false)
                  (do (set search.used (+ search.used row.cost))
                      (set search.at (+ search.at 1))))))
          (when (and (>= search.at n) (>= search.tick SEARCH-STEPS))
            (settle-search f s search))))))

;; Aufbau und Suche laufen im Interpreter: Aufgezeichnete Spuren kosteten in einzelnen Schritten mehr als die Arbeit
;; selbst
;; (nach F5, das alle Spuren verwirft, 0,5 ms).
(let [(there jit) (pcall require :jit)]
  (when there
    (each [_ part (ipairs [add-row row-of add-part build-unit visit poll])] (jit.off part))))

(fn inspector-typing? [f]
  "Ob ein Textfeld des Szeneninspektors den Fokus hat."
  (let [root (?. f :scene :ui :inspector :root)
        focus (engine.focused-element)]
    (when (and root focus (engine.text-edit? focus))
      (var at focus)
      (while (and at (> at 0) (not= at root)) (set at (engine.element-parent at)))
      (= at root))))

(fn show-rows [f s]
  "Eine Datei ist entstanden oder fort: Die Zeilen des Inspektors folgen, sobald dort niemand tippt oder zieht."
  (when (and s.rows-pending (not (inspector-typing? f))
             (not (?. (scene-edit.current) :doc :group)))
    (set s.rows-pending nil)
    (changed f)))

(fn step [f]
  "Ein Loslassen eines Zugs aus dem Projekt-Dock über einer Materialzeile oder dem 3D-Bild weist zu; die offene Wahl
  nimmt neue Kleinbilder auf. Läuft nach ui.step (so im Schritt des Loslassens). Zugewiesen wird erst, wenn der Zug
  geendet hat, am gemerkten Ort des Loslassens (`tiles.finished-drag`, wie editor_material_drop), und nie nach Escape
  (mit `mouse-pressed?`, das nur im Schritt des Drucks gilt, wiese schon der zweite Schritt des Zugs zu, bei gedrückter
  Taste, und Escape nähme nichts mehr zurück)."
  (let [s (state f)
        payload (tiles.dragged-payload)]
    (if payload
        (set s.file-drag payload)
        s.file-drag
        (let [drag s.file-drag
              finished (tiles.finished-drag)]
          (set s.file-drag nil)
          (when (and finished (= finished.payload drag) (not finished.cancelled)
                     (= (or finished.window 0) 0) drag.path)
            (drop-at f drag.path finished.x finished.y))))
    (poll f s)
    (show-rows f s)
    (show-thumbnails f)))

;;; Nach Rückgängig und Wiederholen

(fn after-history [f]
  "Rückgängig oder Wiederholen kann eine Materialdatei geschrieben haben: Inspektor und Kleinbilder lesen neu, und
  die geladenen Modelle zeigen die Zuordnung dieses Stands. Der Bestand der Modellordner wird vorher geleert:
  Sonst fände `refresh-model` noch die eben gelöschte lokale Datei und legte ein leeres Material darüber statt des
  gemeinsamen Materials, das wieder gilt."
  (let [s (state f)]
    (set s.local {}) (set s.param-key nil)
    (forget-index f)
    ;; Je Modell einmal, wie beim Verlassen des Materialreiters. Das Modell, an dem der
    ;; Materialreiter selbst zeigt, zieht er im selben Schritt nach (editor_material.sync), mit einem Neubau.
    (let [m f.material
          beside (and m m.root m.base (= m.model m.base.model) m.model)]
      (when beside (set m.follow-due true))
      (refresh-touched f beside)))
  (changed f)
  true)

(fn models-of [data]
  "Die Modellpfade der Entitäten eines Szenendokuments, in der Folge der Datei."
  (let [models []]
    (each [_ entity (ipairs (or (and data data.entities) []))]
      (let [model (model-of data entity.key)]
        (when model (table.insert models model))))
    models))

(fn sync [f record force?]
  "Jedes Modell der gezeigten Szene zeigt den Stand seiner zugeordneten Materialdateien, auch nach dem Öffnen der
  Szene, nach F6 und für neu aufgestellte Entitäten (nicht nur im Augenblick des Ziehens). Je Exemplar der Szene einmal (force für einen Neuaufbau), die offene Fassung einer
  Materialdatei vor der auf der Platte (file-text)."
  (let [s (state f)
        path (and record record.path)
        data (and record record.doc record.doc.data)]
    (when data
      (var stamp (. s.synced path))
      (when (or force? (not= (and stamp stamp.instance) record.instance))
        (set stamp {:instance record.instance :models {}})
        (tset s.synced path stamp)
        ;; Der Bestand der Modellordner und der gemeinsame Ordner gelten neu (wie bei changed): Eine neue Sitzung
        ;; liest beide Ordner noch einmal; sonst bliebe eine inzwischen angelegte, gelöschte oder umbenannte Datei in
        ;; materials/ ungesehen.
        (set s.local {}) (set s.param-key nil)
        (forget-index f))
      (when stamp
        (each [_ model (ipairs (models-of data))]
          (when (and (not (. stamp.models model)) (engine.model-valid? model))
            (tset stamp.models model true)
            (set s.search nil)
            (refresh-model f model nil)))))
    true))

(fn version [f] (. (state f) :version))

(fn forget [f]
  "Öffnen des Projekts: Bestand der Ordner, Halter, berührte Teile, gemeldete Gründe und der Stand je Szene
  gehören zum alten Projekt (Schlüssel sind Pfade ohne Wurzel). Vor clear-world: Halter über preview.release
  freigeben (Programm, Satz und Eintrag in material_preview; sonst stellte restore-others im neuen Projekt das alte
  Material am gleichnamigen Modell wieder her) und eine offene Materialwahl schließen. Der nächste Zugriff
  legt einen frischen Zustand an."
  (let [s f.material-parts]
    (when s
      (when (and s.picker s.picker.record)
        (search-menu.close s.picker.record (. (require :editor_app_state) :callbacks)))
      (each [key holder (pairs s.holders)]
        (let [item (. s.touched key)
              (model name) (if item (values item.model item.name) (key:match "^(.*)|([^|]*)$"))]
          (when model (preview.release engine model holder name))))))
  (set f.material-parts nil)
  (set f.material-file-stamps nil)
  true)

{: plan : step : changed : assign : unassign : open-glb : open-material : open-picker : material-picker : entries-of
 : parent-problem : models-of : choose : reset-part : ask-new
 : reapply-part : refresh-touched : after-history : model-of : part-name : assignment : version : state : drop-at
 : refresh-beside : sync : forget : file-text : chain-of : parent-of : title-of : param-fields}
