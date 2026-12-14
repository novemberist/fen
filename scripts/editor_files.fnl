;; Dateioperationen des Projektbaums in der Anwendung (Umbenennen mit Verweisen, Löschen in den Papierkorb mit
;; Rückfrage) und die Auswahl im Skripteditor nach dem Anlegen einer Komponentenvorlage. Ausgelagert aus editor.fnl
;; (Grenze der lokalen Namen); die Arbeit selbst steht in scripts/editor_project_files.fnl.
;;
;;   (files-ui.install callbacks frame-state {:log log :message document-message :ui-size ui-size})   ; beim Laden
;;   (files-ui.step f)                                                                                 ; je Schritt
;;
;; Duplizieren (Kopie im selben Ordner, editor_project_files.duplicate) und „Im
;; Dateimanager zeigen“ (D-Bus ShowItems oder xdg-open, abgekoppelt über die Shell; ohne Fenster nichts).
(local pui (require :editor_project_ui))
(local {: t} (require :lang))
(local code-ui (require :editor_code))
(local code-lib (require :ui_widgets_code))
(local ask (require :editor_dialogs))
(local project-files (require :editor_project_files))
(local parts (require :editor_material_parts))
(local new-ui (require :editor_new))
(local engine (require :engine))
(local {: switch?} (require :switches))
(local session-lib (require :editor_session))
(local lookup (require :material_lookup))

;; Hilfen der Anwendung (Konsole, Meldung, Schriftgröße); beim Laden gesetzt (F5).
(var helpers {})
(fn log [f text] (helpers.log f text))
(fn document-message [f text] (helpers.message f text))
(fn ui-size [] (helpers.ui-size))

(fn follow-materials [f]
  "Modell und Inspektor nach einem Umbenennen oder Löschen nachziehen: Die
  geschriebenen `parent path=`-Zeilen und eine fortgenommene Datei gelten sofort. Der Bestand der Modellordner und des
  gemeinsamen Ordners wird vorher geleert, damit eine eben gelöschte Datei nicht mehr gefunden wird."
  (when f
    (parts.after-history f)))

(fn rename-file [f path name]
  "Projektbaum, Umbenennen: Datei und Verweise; Bericht in der Konsole, Baum neu gelesen."
  (let [(ok report) (project-files.rename f.session f.project-settings path name)]
    (if (not ok)
        (document-message f (t :app.files.not_renamed {:cause (tostring report)}))
        (do
          (document-message f (if (> (length report.changed) 0)
                                  (t :app.files.renamed_refs {:from path :to report.to
                                                              :files (table.concat report.changed ", ")})
                                  (t :app.files.renamed {:from path :to report.to})))
          (each [_ line (ipairs report.config)] (log f line))
          (when (> (length report.mentions) 0)
            (log f (t :app.files.scripts_not_rewritten {:files (table.concat report.mentions ", ")})))
          (when (> (length report.loose) 0)
            (log f (t :app.files.untyped_not_rewritten {:files (table.concat report.loose ", ")})))
          (when f.tree (pui.tree-refresh f.tree))
          ;; Eine umbenannte Verhaltensdatei: die gehaltene Dateiliste neu bilden, sonst zeigt der Inspektor und das
          ;; Spiel auf den alten Pfad.
          ((. (require :behavior_files) :refresh))
          (follow-materials f)
          true))))

(fn has-part? [model name]
  (var found false)
  (for [part 1 (or (engine.model-parts model) 0) &until found]
    (when (= (engine.model-part-name model part) name) (set found true)))
  found)

(fn bound-models [f path]
  "Die gefundenen Modelle, für die eine gemeinsame Materialdatei `materials/X.material` über ihren Namen gilt
  — geladene Modelle der offenen Szenen mit einem Teil X, ohne eigene Datei X.material in ihrem Ordner (die ginge
  vor). Die Liste ist nie vollständig (glb-Dateien außerhalb der offenen Szenen werden nicht gelesen)."
  (let [binding (project-files.binding-of path)
        found []
        seen {}]
    (when (and binding (= binding.kind :shared) f.session)
      (each [_ entry (ipairs (session-lib.entries f.session))]
        (when (and entry.doc (= entry.doc.format :scene))
          (each [_ model (ipairs (parts.models-of entry.doc.data))]
            (when (and (not (. seen model)) (engine.model-valid? model))
              (tset seen model true)
              (when (and (has-part? model binding.name)
                         (not (project-files.in-project? (.. (lookup.model-folder model) "/" binding.name ".material"))))
                (table.insert found model)))))))
    found))

(fn ask-rename [f path name]
  "Gilt die Datei über ihren Namen (Materialdatei in `<Modell>.materials/` oder `materials/`, auch der Ordner
  selbst oder erst der neue Name), fragt vor dem Umbenennen eine Rückfrage mit der Folge („Umbenennen“/„Abbrechen“);
  sonst wird gleich umbenannt. Erst gültig und frei prüfen (rename-target), dann fragen: Ein falscher oder belegter
  Name meldet seinen Grund ohne Rückfrage."
  (let [(to problem) (project-files.rename-target path name)
        warning (and (not problem) (project-files.binding-warning path (bound-models f path) to))]
    (if warning
        (ask.confirm {:title (t :app.files.rename_title) :message (.. (t :app.files.rename_message {: path : name}) "\n" warning)
                      :ok (t :app.files.rename_ok) :done "project-rename-answer" :data {: path : name}
                      :area [f.width f.height] :font (. f.fonts :body) :size (ui-size)})
        (rename-file f path name))))

(fn ask-delete-file [f path]
  "Projektbaum, Löschen: Rückfrage, mit Warnung, wenn die Datei noch verwendet wird; Materialien, die von ihr
  erben, nennt die Warnung mit ihrer Zahl."
  (let [found (project-files.usages f.session f.project-settings path)
        parents (project-files.parent-materials f.session f.project-settings path)
        usages (if (> (length found) 0)
                   (if (> (length found) 6)
                       (t :app.files.in_use_more {:files (table.concat found ", " 1 6) :n (- (length found) 6)})
                       (t :app.files.in_use {:files (table.concat found ", " 1 (length found))}))
                   "")
        warning (.. usages
                    (if (> (length parents) 0)
                        (if (= (length parents) 1)
                            (t :app.files.parent_use_one {:files (table.concat parents ", ")})
                            (t :app.files.parent_use {:n (length parents) :files (table.concat parents ", " 1 (math.min 6 (length parents)))}))
                        "")
                    ;; Dieselbe Zeile wie vor dem Umbenennen, wenn die Datei über ihren Namen gilt.
                    (let [binding (project-files.binding-warning path (bound-models f path))]
                      (if binding (.. "\n" binding) "")))]
    (ask.confirm {:title (t :app.files.delete_title) :message (.. (t :app.files.delete_message {:path path}) warning)
                  :ok (t :app.files.delete_ok) :done "project-delete-answer" :data path
                  :area [f.width f.height] :font (. f.fonts :body) :size (ui-size)})))

(fn delete-file [f path]
  (let [(ok where) (project-files.trash f.session path)]
    (document-message f (if ok (t :app.files.trashed {:path path}) (t :app.files.not_deleted {:cause (tostring where)})))
    (when (and ok f.tree) (pui.tree-refresh f.tree))
    (when ok ((. (require :behavior_files) :refresh)))
    (when ok (follow-materials f))
    ok))

(fn list-text [paths]
  "Die ersten sechs Pfade, dazu die Zahl der übrigen."
  (if (> (length paths) 6)
      (t :app.files.list_more {:files (table.concat paths ", " 1 6) :n (- (length paths) 6)})
      (table.concat paths ", ")))

(fn duplicate-file [f path]
  "Projektbrowser, Duplizieren: Kopie im selben Ordner, gewählt und ins Bild gerollt; öffnet nichts (wie Godot und
  Unreal; Unity wählt die Kopie ebenso). Meldung mit dem neuen Pfad. Scheitert es mitten in einem Ordner, frischt der
  Browser trotzdem auf und die Meldung nennt den Grund und den Rest, der fehlt; Einträge, die keine Datei
  und kein Ordner sind, nennt die Konsole."
  (let [(ok to report) (project-files.duplicate f.session path)
        report (or report {})]
    (when (> (length (or report.others [])) 0)
      (log f (t :app.files.duplicate_skipped {:files (list-text report.others)})))
    (if (not ok)
        (do
          (document-message f (if (> (length (or report.rest [])) 0)
                                  (t :app.files.duplicated_partly {:cause (tostring to) :files (list-text report.rest)})
                                  (t :app.files.not_duplicated {:cause (tostring to)})))
          (when (and f.tree report.to (project-files.in-project? report.to)) (pui.tree-refresh f.tree report.to))
          nil)
        (do
          (document-message f (t (if report.dirty :app.files.duplicated_disk :app.files.duplicated) {:from path :to to}))
          (when f.tree (pui.tree-refresh f.tree to))
          ((. (require :behavior_files) :refresh))
          to))))

(fn windowless? []
  "Prüfweiche: ohne Fenster (offscreen, dummy) oder ohne Aufsicht (jeder Prüflauf) startet der Editor kein Programm des
  Systems; die Meldung nennt dann den Ordner, und engine.state.editor-file-manager hält ihn für die Drehbücher fest."
  ;; Schalter FEN_UNATTENDED: gesetzt (Prüfläufe), öffnet „Im Dateimanager zeigen“ nichts, sondern meldet nur den Ordner.
  ;; SDL_VIDEODRIVER offscreen oder dummy (ohne Fenster) wirkt ebenso.
  (let [driver (os.getenv "SDL_VIDEODRIVER")]
    ;; Wie jeder Schalter (switches.fnl): leer, 0, false, off, no heißen aus.
    (or (switch? :FEN_UNATTENDED) (= driver "offscreen") (= driver "dummy"))))

(fn shell-word [text]
  (.. "'" (text:gsub "'" "'\\''") "'"))

(fn file-uri [absolute]
  (.. "file://" (absolute:gsub "[^%w/%-%._~]" (fn [c] (string.format "%%%02X" (string.byte c))))))

(fn file-manager-command [folder file]
  "Der Befehl für die Shell, abgekoppelt (`&`, eigene Sitzung über setsid): Mit einer Datei erst D-Bus
  org.freedesktop.FileManager1.ShowItems (Nautilus, Dolphin, Nemo markieren die Datei), sonst oder wenn das scheitert
  xdg-open auf den Ordner. Nicht über engine.process-start: Dessen einziger Platz gehört „Spielen“, und
  er gilt nur im Entwicklungsmodus."
  (.. "setsid sh -c "
      (shell-word (.. (if file
                          (.. "dbus-send --session --print-reply --dest=org.freedesktop.FileManager1 "
                              "--type=method_call /org/freedesktop/FileManager1 "
                              "org.freedesktop.FileManager1.ShowItems array:string:"
                              (shell-word (file-uri file)) " string:'' || ")
                          "")
                      "xdg-open " (shell-word folder)))
      " </dev/null >/dev/null 2>&1 &"))

(fn show-in-file-manager [f path file]
  "Projektbrowser, Im Dateimanager zeigen: öffnet den Ordner path (absolut) im Dateimanager des Systems, abgekoppelt;
  mit file (Pfad einer Datei im Projekt) markiert er sie, wo der Dateimanager das über D-Bus kann. Spielen und Stoppen
  bleiben unberührt; geht auch mit --release."
  (let [absolute-of (fn [p] (let [(found _) (and p (engine.workspace-file p))]
                              (and found (project-files.absolute found))))
        folder (if (or (not path) (= path "")) (let [root (engine.workspace-directory)]
                                                 (and root (project-files.absolute root)))
                   (absolute-of path))
        file-path (and file (absolute-of file))]
    (if (not folder)
        (document-message f (t :app.files.no_file_manager {:cause (tostring path)}))
        (windowless?)
        (do (set engine.state.editor-file-manager folder)
            (document-message f (t :app.files.file_manager_skipped {:path folder})))
        (do
          (set engine.state.editor-file-manager folder)
          (os.execute (file-manager-command folder file-path))
          (document-message f (t :app.files.file_manager_opened {:path folder}))))))

(fn install [callbacks frame-state given]
  (set helpers given)
  (ask.install-callbacks callbacks)
  (tset callbacks pui.RENAME-REQUEST-CALLBACK (fn [path name] (ask-rename (frame-state) path name)))
  (tset callbacks "project-rename-answer"
        (fn [ok _text data] (when ok (rename-file (frame-state) data.path data.name))))
  (tset callbacks pui.DELETE-REQUEST-CALLBACK (fn [path] (ask-delete-file (frame-state) path)))
  (tset callbacks "project-delete-answer"
        (fn [ok _text path] (when ok (delete-file (frame-state) path))))
  (tset callbacks pui.DUPLICATE-REQUEST-CALLBACK (fn [path] (duplicate-file (frame-state) path)))
  (tset callbacks pui.SHOW-REQUEST-CALLBACK (fn [path file] (show-in-file-manager (frame-state) path file)))
  (tset callbacks "script-selection" (fn [path from to] (tset (frame-state) :pending-select [path from to])))
  ;; Anlegen (Datei → Neu ▸, Neu ▸ im Projektbaum, Als Vorlage speichern, Neues Projekt).
  (new-ui.install callbacks frame-state given)
  ;; Datei → Exportieren … (Fenster, Packer als Auftrag).
  ((. (require :editor_export_ui) :install) callbacks frame-state given)
  true)

(fn inside? [element root]
  (var current element)
  (var found false)
  (for [_ 1 64 &until (or found (not current))]
    (if (= current root) (set found true) (set current (engine.element-parent current))))
  found)

(fn track-browser [f]
  "Welche Fläche zuletzt bedient wurde. Ein Druck im Projektbrowser merkt die Seite
  (Ordnerbaum oder Inhalt), ein Druck in der Ansicht oder im Szenenbaum (die Ansicht ist kein Fokusziel) oder auf keine
  Oberfläche gibt sie frei; Menüs, Dialoge und andere Flächen lassen sie stehen (ein Kontextmenü des Browsers, dann F2)."
  (when f.tree
    (for [index 1 (engine.ui-event-count)]
      (let [(kind target) (engine.ui-event index)]
        (when (= kind :press)
          (let [part (pui.part-of f.tree target)
                ids (or f.pane-ids {})]
            (if part (set f.browser-part part)
                (or (not target) (not (engine.element? target))
                    (and ids.view (inside? target ids.view))
                    (and ids.scene-tree (inside? target ids.scene-tree)))
                (set f.browser-part nil))))))))

(fn step [f]
  "Eine gemerkte Auswahl im Skripteditor gilt, sobald sein Editor steht (er entsteht beim ersten Zeigen); dazu der
  Ablauf eines Exports."
  ((. (require :editor_export_ui) :step) f)
  (track-browser f)
  (let [pending f.pending-select
        editor (and pending (code-ui.editor-at f (. pending 1)))]
    (when editor
      (set f.pending-select nil)
      (code-lib.select editor (. pending 2) (. pending 3)))))

{: install : step : rename-file : ask-rename : bound-models : ask-delete-file : delete-file : duplicate-file : show-in-file-manager}
