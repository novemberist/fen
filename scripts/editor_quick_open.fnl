;; Schnellöffnen statt Pfadfeld. „Datei → Öffnen …“ (Strg+O, wie Strg+P in
;; VS Code auch Strg+P) und „Szene öffnen …“ im leeren Szenenbereich zeigen eine Suchliste der Projektdateien wie
;; VS Code (Strg+P) und Godot (Schnellöffnen, Umschalt+Alt+O): Symbol der Dateiart, Name, gedämpft der Ordner; Tippen
;; sucht unscharf über Name und Pfad (alle Zeichen in Folge, Wortanfänge und zusammenhängende Treffer zuerst),
;; Pfeiltasten wählen, Eingabe oder Klick öffnet, Escape schließt. Vorher stand dort ein Dialog, in den man den Pfad
;; tippen musste (`editor_documents` behält ihn nur für „Speichern unter“).
;;
;; Der Aufbau ist das Suchmenü der Befehlspalette (ui_widgets_search_menu: :match :fuzzy, :rank, :detail), keine zweite
;; Liste. Die Dateien liest editor_project_files.project-files beim Öffnen (Bauarbeit, nicht je Schritt).
(local engine (require :engine))
(local {: t} (require :lang))
(local search (require :ui_widgets_search_menu))
(local metrics (require :ui_metrics))
(local project (require :editor_project))
(local project-files (require :editor_project_files))
(local editor-model (require :ui_widgets_editor_model))

(local ACTION "quick-open")
(local WIDTH 560)

(fn store []
  (when (not engine.state.editor-quick-open)
    (set engine.state.editor-quick-open {:record nil}))
  engine.state.editor-quick-open)

(fn entries [settings scenes-only kind]
  "Einträge der Liste: alle Dateien, die der Editor als Dokument öffnet (project.openable?), und Modelle (sie
  öffnen die Modellansicht wie ein Doppelklick im Projektbrowser; Unity und Unreal finden jedes Asset), in der Folge des
  Projektbaums; die Projektdatei vorn. scenes-only: nur Szenen (wie „Szene öffnen“ in Godot). kind: nur Dateien dieser
  Art („Zeitleiste öffnen …“)."
  (let [result []
        add (fn [path]
              (let [kind-of-path (editor-model.kind-of path)]
                (when (and (or (project.openable? {:folder false :kind kind-of-path}) (= kind-of-path :model))
                           (or (not scenes-only) (= kind-of-path :scene))
                           (or (not kind) (= kind-of-path kind)))
                  (let [folder (or (path:match "^(.*)/[^/]+$") "")]
                    (table.insert result {:id path :keywords path :label (or (path:match "([^/]+)$") path)
                                          :detail folder :symbol (editor-model.file-symbol path)})))))
        file-name (project.project-file-name)
        (absolute _) (engine.workspace-file file-name)]
    (when (and (not scenes-only) (not kind) absolute (engine.file-info absolute)) (add file-name))
    (each [_ path (ipairs (project-files.project-files settings))] (add path))
    result))

(fn close [f]
  (let [state (store)
        record state.record]
    (when (and record (not record.closed) record.entry record.entry.open)
      ((. (require :ui_widgets_popups) :close) record.entry nil))
    (set state.record nil)
    f))

(fn open [f options]
  "Öffnet die Suchliste. options: :scenes true nur Szenen (Titel „Szene öffnen“); :kind eine Dateiart (etwa
  `:timeline`, Titel „Zeitleiste öffnen“). Liefert den Eintrag des Suchmenüs oder nil ohne Projekt."
  (when f.project
    (close f)
    (let [opts (or options {})
          items (entries (or f.project-settings {}) opts.scenes opts.kind)
          width (math.min WIDTH (- f.width 32))
          record (search.open {:area [f.width f.height]
                               :rect [(math.max 0 (math.floor (/ (- f.width width) 2))) (math.floor (* f.height 0.16)) 0 0]
                               :movable true :title (t (if opts.scenes :app.quick_open.title_scene
                                                          (= opts.kind :timeline) :app.quick_open.title_timeline
                                                          :app.quick_open.title))
                               :items items :symbols true :match :fuzzy :rank true
                               :min-width width :max-rows 12 :visible-rows 12
                               :font (. f.fonts :body) :size (metrics.get :font-body) :on-action ACTION
                               :band-under true :field-box true :backdrop-dim (metrics.get :scrim-alpha)
                               :placeholder (t :app.quick_open.placeholder)
                               :empty-text (t (if (= (length items) 0) :app.quick_open.none :app.quick_open.empty))})]
      (tset (store) :record record)
      record)))

(fn install-callbacks [callbacks open-document]
  "Rückruf der Liste (Name, F5): öffnet die gewählte Datei wie ein Doppelklick im Projektbrowser; ein Modell in der
  Modellansicht (Rückruf project-model des Projektbrowsers, editor_model)."
  (tset callbacks ACTION
        (fn [id _node]
          (tset (store) :record nil)
          (let [model-view (. callbacks "project-model")]
            (if (and model-view (= (editor-model.kind-of id) :model))
                (model-view id)
                (open-document id)))))
  callbacks)

{: open : close : entries : install-callbacks : store :ACTION ACTION}
