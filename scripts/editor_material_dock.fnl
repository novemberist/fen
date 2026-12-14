;; Kugeln der Materialien im Projekt-Dock (ein Browser wie in Godot). Das Dock nennt dem
;; Kern der Kleinbilder (`editor_material_thumbnails.fnl`) als Abnehmer `:dock` die Materialien, die es zeigt: die
;; Einträge im Bild zuerst (`tiles.visible-keys`), dann den Rest des gezeigten Ordners bzw. der Suchtreffer; kein
;; Projektscan. Ein fertiges Bild setzt nur seine Kachel oder Zeile neu (`tiles.set-thumbnail`). Bedarf besteht in
;; Kacheln und Liste (in der Liste steht dieselbe Datei verkleinert im Symbolplatz), solange das Dock sichtbar ist.
;; Dazu Symbol und Hinweis eines Materials: abgelehnte Kette → Symbol `warning` und der Grund, sonst der Titel des
;; Materials (die Kachel nennt den Dateinamen wie für alle Dateien), bei Teildateien „ohne Werte der glb“.
;;
;;   (dock.step f)              ; je Schritt vor dem Kern (editor_app_start)
;;   (dock.symbol-of f path)    ; Ersatz des Symbols (warning) oder nil
;;   (dock.hint-of f path)      ; Hinweis eines Materials oder nil
(local engine (require :engine))
(local tiles (require :ui_widgets_data_tiles))
(local thumbs (require :editor_material_thumbnails))
(local {: t} (require :lang))

(fn material-path? [path]
  (and (= (type path) :string) (= (path:sub -9) ".material")))

(fn material? [entry]
  (and entry (not entry.folder) (material-path? entry.id)))

(fn known-entry [f path]
  (?. f.material-thumbnails :known path))

(fn symbol-of [f path]
  "Das Warnsymbol für ein Material, dessen Kette der Kern abgelehnt hat (Kreis, fehlendes Glied, außerhalb); sonst nil
  (das Symbol der Art, bis das Bild da ist)."
  (let [entry (and (material-path? path) (known-entry f path))]
    (when (and entry entry.problem) "warning")))

(fn file-stem [path]
  (or (path:match "([^/]+)%.material$") path))

(fn hint-of [f path]
  "Hinweis eines Materials: bei abgelehnter Kette der Grund, sonst der Titel, wenn er vom Dateinamen abweicht; eine
  Teildatei (`<Modell>.materials/<Teil>.material`) zeigt die Kette ohne die Werte der glb und sagt es."
  (let [entry (and (material-path? path) (known-entry f path))]
    (when entry
      (let [part? (not= nil (path:find "%.materials/[^/]+$"))
            title (and entry.title (not= (tostring entry.title) (file-stem path)) (tostring entry.title))
            text (if entry.problem (t :app.material_dock.broken {:reason entry.problem}) title)]
        (if (and part? (not entry.problem))
            (if text (.. text " – " (t :app.material_dock.part)) (t :app.material_dock.part))
            text)))))

(fn dock-paths [record visible]
  "Die Materialien des Docks: erst die im Bild (visible, Folge des Bildes), dann die übrigen des Ordners oder der Suche.
  Zweiter Wert: wie viele vorn im Bild stehen (der Kern prüft nur sie im Takt, den Rest gestaffelt)."
  (let [result [] seen {}]
    (each [_ key (ipairs visible)]
      (when (and (material-path? key) (not (. seen key)))
        (tset seen key true)
        (table.insert result key)))
    (let [shown (length result)]
      (each [_ entry (ipairs (or record.entries []))]
        (when (and (material? entry) (not (. seen entry.id)))
          (tset seen entry.id true)
          (table.insert result entry.id)))
      (values result shown))))

(fn same-keys? [a b]
  (and a b (= (length a) (length b))
       (accumulate [same true index value (ipairs a) &until (not same)] (= value (. b index)))))

(fn follow-entries [f grid]
  "Liest der Kern einen Eintrag im Bild neu (erstes Lesen, geänderte Kette), setzt die Kachel ihn neu, wenn sich
  Symbol oder Hinweis ändern können. Vergleicht nur Tabellen (der Kern legt bei jedem Neulesen einen neuen Eintrag an):
  je Schritt keine Tabelle und kein Text."
  (let [known (?. f.material-thumbnails :known)
        seen f.dock-thumbnail-seen]
    (when (and known seen)
      (each [_ path (ipairs (or f.dock-thumbnail-visible []))]
        (let [entry (. known path)]
          (when (and entry (not= entry (. seen path)))
            (let [before (. seen path)]
              (tset seen path entry)
              (when (or (not before) (not= before.problem entry.problem) (not= before.title entry.title))
                ;; Geht die Kette während der Anzeige kaputt (Elternmaterial fehlt, Kreis), muss ein schon gesetztes
                ;; Bild weichen: Das Raster zieht ein mit set-thumbnail gesetztes Bild dem der Art vor.
                (when entry.problem (tiles.set-thumbnail grid path nil))
                (tiles.update-key grid path)))))))))

(fn step [f]
  "Bedarf nachführen, wenn das Dock neu verteilt hat (`layout-count` des Rasters) und sich dabei die Einträge im Bild
  oder der Inhalt geändert haben (ein Bildlauf innerhalb einer Reihe ändert nichts), und neue Bilder an ihre Kachel
  geben. Verdeckt ein anderer Reiter das Dock (Konsole, Zeitleiste) oder ist der Bereich zu, fällt der Bedarf fort."
  (let [record f.tree
        grid (and record record.grid)
        shown? (and grid grid.root (engine.element? grid.root)
                    record.root (engine.element? record.root) (not (engine.element-hidden? record.root)))]
    (if shown?
        (when (or (not= grid.layout-count f.dock-thumbnail-layout) (not= grid f.dock-thumbnail-grid))
          (set f.dock-thumbnail-layout grid.layout-count)
          (let [visible (tiles.visible-keys grid)]
            (when (or (not= grid f.dock-thumbnail-grid) (not= record.entries f.dock-thumbnail-entries)
                      (not (same-keys? visible f.dock-thumbnail-visible)))
              ;; Ein neues Raster (Wechsel Kacheln ↔ Liste legt die Plätze neu an) setzt Symbol und Hinweis selbst.
              (when (not= grid f.dock-thumbnail-grid) (set f.dock-thumbnail-seen {}))
              (set f.dock-thumbnail-grid grid)
              (set f.dock-thumbnail-entries record.entries)
              (set f.dock-thumbnail-visible visible)
              (let [(paths shown) (dock-paths record visible)]
                (thumbs.want f :dock paths shown)))))
        (when f.dock-thumbnail-layout
          (set f.dock-thumbnail-layout nil)
          (set f.dock-thumbnail-grid nil)
          (set f.dock-thumbnail-entries nil)
          (set f.dock-thumbnail-visible nil)
          (set f.dock-thumbnail-seen nil)
          (thumbs.want f :dock nil)))
    ;; Abgeholt wird nur mit sichtbarem Dock; was verdeckt ankommt, wartet (je Pfad das letzte Bild).
    (when shown?
      (follow-entries f grid)
      (each [path thumb (pairs (thumbs.take-arrivals f))]
        (tiles.set-thumbnail grid path thumb))))
  true)

{: step : dock-paths : symbol-of : hint-of}
