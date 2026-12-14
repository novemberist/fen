;; Listen für die Wahl im Editor — Dateien eines Projekts nach Art (Modelle, Szenen, Bilder), Symbole des Sets,
;; Einträge von „+ Komponente“ mit Abhängigkeiten, und die Angaben der Spielkomponenten aus den Skripten des Projekts.
;; Ohne Oberfläche; die Wahl selbst öffnet die Anwendung als Suchmenü (ui_widgets_search_menu).
;;
;;   (local pick (require :component_pick))
;;   (pick.asset-items :model)                          ; [{:id "assets/models/a.glb" :label … :symbol "cube"}]
;;   (pick.symbol-items)                                ; [{:id "cube" :label "cube" :symbol "cube"}] aus assets/icons/
;;   (pick.add-items entries present)                   ; „+ Komponente“: gesperrt, was fehlt oder schon da ist
;;                                                      ; (repeatable am Eintrag: ein weiteres Exemplar eines Verhaltens)
;;   (pick.dependents "model" ["transform" "model" "body"])    ; ["body"]
;;   (pick.infos sources)                               ; Name → {:label :icon :description} der Spielkomponenten
(local engine (require :engine))
(local {: t} (require :lang))
(local model (require :ui_widgets_editor_model))
(local cv (require :component_values))
(local choices (require :component_choices))
(local icon-names (require :icon_names))

;; Ordner, in die die Dateiwahl nicht hinabsteigt (Bauausgaben, Versionsverwaltung); Punktordner ebenso.
(local SKIP {:build true :node_modules true :original true})
(local LIMIT 800)
(local DEPTH 6)

(fn asset-kind [field]
  "Die Dateiart zu einem Feld der Art asset: model, scene und image; eine Höhenkarte ist ein Bild."
  (let [name (and field field.asset)]
    (if (= name :heightmap) :image (or name :model))))

(fn asset-files [kind]
  "Alle Dateien dieser Art im Projekt (Arbeitsbereich → Anwendung → Engine, wie die Verzeichnislisten sie liefern),
  Pfade relativ, byteweise sortiert; höchstens LIMIT, Tiefe DEPTH."
  (let [result []
        stack [{:path "." :depth 0}]]
    (while (and (> (length stack) 0) (< (length result) LIMIT))
      (let [item (table.remove stack)
            (entries _) (engine.list-directory item.path)]
        (each [_ entry (ipairs (or entries []))]
          (let [path (if (= item.path ".") entry.name (.. item.path "/" entry.name))]
            (if (= entry.kind :directory)
                (when (and (< item.depth DEPTH) (not (. SKIP entry.name)) (not= (entry.name:sub 1 1) "."))
                  (table.insert stack {:path path :depth (+ item.depth 1)}))
                (and (= entry.kind :file) (= (model.kind-of path) kind))
                (table.insert result path))))))
    (table.sort result)
    result))

(fn asset-items [kind]
  "Einträge des Suchmenüs für eine Dateiart; die Beschriftung ist der Pfad (der Filter sucht darin)."
  (let [symbol (model.file-symbol (case kind :model "x.glb" :scene "x.scene" :image "x.png"
                                        :environment "x.environment" :audio "x.wav"
                                        :animgraph "x.animgraph" :lightmaps "x.lightmaps" :material "x.material"
                                        :timeline "x.timeline" _ "x"))]
    (icollect [_ path (ipairs (asset-files kind))]
      {:id path :label path : symbol})))

(fn symbol-items []
  "Die Symbole des Sets (Namen aus assets/icons/ ohne Endung)."
  (let [names []
        (entries _) (engine.list-directory "assets/icons")]
    (each [_ entry (ipairs (or entries []))]
      (when (and (= entry.kind :file) (entry.name:match "%.svg$"))
        (table.insert names (entry.name:sub 1 (- (length entry.name) 4)))))
    (table.sort names)
    (icollect [_ name (ipairs names)]
      {:id name :label name :symbol name})))

(fn has? [names name]
  (var found false)
  (each [_ other (ipairs names) &until found] (when (= (tostring other) (tostring name)) (set found true)))
  found)

(fn missing-requirements [present name]
  "Die Komponenten, die name voraussetzt und die in present (Namen) fehlen."
  (icollect [_ need (ipairs (cv.requires name))]
    (when (not (has? present need)) need)))

(fn dependents [name present]
  "Die Komponenten in present (Namen), die name voraussetzen: Sie hindern das Entfernen."
  (icollect [_ other (ipairs present)]
    (when (has? (cv.requires other) name) (tostring other))))

(fn add-items [entries present]
  "Einträge von „+ Komponente“ aus den Einträgen der Engine und des Projekts (component_choices): schon vorhandene
  gesperrt mit Grund, fehlende Voraussetzungen gesperrt mit dem Namen („braucht model“). repeatable am Eintrag (ein
  Verhalten des Projekts, aus dem Quelltext erkannt) lässt ein weiteres Exemplar derselben Art zu; eine Datenart —
  der Engine wie des Projekts — bleibt einmalig."
  (icollect [_ item (ipairs entries)]
    (let [missing (missing-requirements present item.name)
          taken (and (not item.repeatable) (has? present item.name))]
      {:id (.. (if item.path "project:" "engine:") (tostring item.name))
       :label (if taken
                    (t :component_pick.taken {:label item.label})
                    ;; Pflichtfeld ohne Vorgabe (component_choices, :needs): derselbe Text wie eine fehlende Komponente.
                    item.needs
                    (t :component_pick.needs {:label item.label :missing (table.concat item.needs ", ")})
                    (and item.enabled (> (length missing) 0))
                    (t :component_pick.needs {:label item.label :missing (table.concat missing ", ")})
                    item.label)
       ;; Eine Komponente des Projekts ohne eigenes :icon (oder mit unbekanntem) trägt das Symbol
       ;; der Logik (braces, wie die Komponente script), wie Godot eine Skriptklasse ohne eigenes Symbol mit dem
       ;; Skriptsymbol zeigt; sonst bliebe die Spalte leer.
       :symbol (or (icon-names.known item.icon) (and item.path "braces"))
       ;; Name der Datei bzw. Quelle gedämpft rechts (Spalte der Kürzel), die Suche findet ihn mit.
       :shortcut item.detail :keywords item.keywords
       ;; Beschreibung für die Zeile unter der Liste (Projekt: aus dem Kopf von component).
       :description item.description
       :enabled (and item.enabled (not taken) (= (length missing) 0))})))

(fn infos [sources]
  "Tabelle Name → {:label :icon :description} der mit component erklärten Komponenten in den Quellen ({:path :text}, oder
  eine Funktion, die sie liefert und erst beim ersten Nachschlagen läuft); eine Komponente wird erst beim Nachschlagen
  gesucht (Textsuche ohne Zerlegen), nur Namen mit großem Anfangsbuchstaben."
  (let [cache {}]
    (var loaded nil)
    (fn sources-now []
      (when (= loaded nil) (set loaded (if (= (type sources) :function) (sources) (or sources []))))
      loaded)
    (setmetatable {}
                  {:__index (fn [_ name]
                              (let [name (tostring name)]
                                (when (name:match "^%u")
                                  (let [known (. cache name)]
                                    (if (not= known nil) (or known nil)
                                        (let [info (choices.info-of (sources-now) name)]
                                          (tset cache name (or info false))
                                          info))))))})))

(fn icons-of [project]
  "Tabelle Name → Symbol der Spielkomponenten aus infos (für den Szenenbaum)."
  (setmetatable {} {:__index (fn [_ name] (let [info (. project name)] (and info info.icon)))}))

{: asset-kind : asset-files : asset-items : symbol-items : missing-requirements : dependents : add-items : infos
 :icons-of icons-of}
