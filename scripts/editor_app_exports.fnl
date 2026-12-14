;; Teil von editor.fnl: was Drehbücher und Werkzeuge über `(require :editor)` sehen (Dokumente,
;; Sitzung, Rahmen, Ansichten, Andocken, Einstellungen). Geteilt wegen der Grenze von 200 lokalen Namen.

(local layout (require :ui_widgets_window_layout))
(local frame (require :editor_frame))
(local session-lib (require :editor_session))
(local docs-ui (require :editor_documents))
(local panes (require :editor_panes))
(local code-ui (require :editor_code))
(local play (require :editor_play))
(local scene-ui (require :editor_scene))
(local dock (require :editor_dock))
(local areas (require :editor_areas))
(local side (require :editor_side))
(local settings-ui (require :editor_settings_ui))
(local {:frame-state frame-state :settings-name settings-name :callbacks callbacks :surface-size surface-size :set-message set-message} (require :editor_app_state))
(local {:apply-layout apply-layout} (require :editor_app_shell))
(local {:open-document open-document :close-active-with close-active-with :active-entry active-entry :save-active save-active :undo-active undo-active :redo-active redo-active} (require :editor_app_documents))
(local {:invoke invoke :select-bottom select-bottom} (require :editor_app_commands))
(local {:apply-editor-settings apply-editor-settings :rebuild-ui rebuild-ui} (require :editor_app_project))

(fn dock-exports []
  "Was Drehbücher und Werkzeuge vom Andocken und Lösen sehen."
  {:dock (fn [] (. (frame-state) :dock))
   :dock-state (fn [] (dock.context (frame-state)))
   :dock-detach (fn [id] (dock.detach (frame-state) id))
   :dock-attach (fn [id] (dock.attach (frame-state) id))
   :dock-extras (fn [] (dock.extras (frame-state)))})

(let [exports {:callbacks (fn [] callbacks)
 :frame (fn [] (frame-state))
 :invoke (fn [id] (invoke (frame-state) id))
 :session (fn [] (. (frame-state) :session))
 :documents (fn [] (. (frame-state) :docs))
 :play (fn [] (. (frame-state) :play))
 :open-document (fn [path] (open-document (frame-state) path))
 :close-document (fn [path]
                   (let [f (frame-state)
                         entry (and f.session (session-lib.find-entry f.session path))]
                     (close-active-with f entry)))
 :save (fn [] (save-active (frame-state)))
 :save-as (fn [path]
            (let [f (frame-state)
                  entry (active-entry f)]
              (and f.session entry (session-lib.save-as f.session entry path))))
 :undo (fn [] (undo-active (frame-state)))
 :redo (fn [] (redo-active (frame-state)))
 :request-close (fn [path]
                   (let [f (frame-state)
                         entry (and f.session (session-lib.find-entry f.session path))]
                     (when (and f.docs entry) (docs-ui.request-close f.docs entry callbacks))))
 :open-overflow (fn []
                  (let [f (frame-state)] (when f.docs (docs-ui.open-overflow f.docs callbacks))))
 :pane (fn [] (. (frame-state) :pane))
 :panes (fn [] panes)
 ;; Linker Bereich (nur der Baum des offenen Dokuments) und unterer Bereich (Projekt/Konsole)
 :side-view (fn [] (. (frame-state) :side-view))
 :bottom-open (fn [] (areas.visible? (. (frame-state) :settings) :bottom))
 :bottom-tab (fn [] (. (frame-state) :settings :bottom-tab))
 :bottom-select (fn [tab] (select-bottom (frame-state) tab))
 :selection (fn [] (panes.selection))
 :select (fn [text] (panes.set-selection text))
 ;; Skripteditoren und Gliederung (Drehbücher und Werkzeuge)
 :code-editor (fn [path] (code-ui.editor-at (frame-state) path))
 :code-active (fn [] (code-ui.visible-editor (frame-state)))
 :code-state (fn [] (. (frame-state) :code))
 :focus (fn [] (code-ui.focus-record (frame-state)))
 :show-component (fn [name file] (code-ui.show-component (frame-state) name file))
 :show-unit (fn [doc unit explicit] (code-ui.show-unit (frame-state) doc unit explicit))
 :finish (fn [] (code-ui.finish (frame-state)))
 :scene-state (fn [] (scene-ui.state (frame-state)))
 :scene-select (fn [key] (scene-ui.select-key (frame-state) key))
 :scene-select-component (fn [key component] (scene-ui.select-component (frame-state) key component))
 :scene-pick-at (fn [x y] (scene-ui.pick-at (frame-state) x y))
 :scene-camera (fn [] (scene-ui.camera (frame-state)))
 :scene-nav (fn [] (scene-ui.nav (frame-state)))
 :scene-set-camera (fn [eye target fov near far]
                     (scene-ui.set-camera (frame-state) eye target fov near far))
 :scene-finish (fn [] (scene-ui.finish-drag (frame-state)))
 ;; Einträge des Kontextmenüs der Ansicht (Prüfungen: „Vorlage öffnen“, „Szene öffnen“).
 :menu-items (fn [] (scene-ui.menu-items (frame-state)))
 :settings-name settings-name
 ;; Einstellungsfenster (Drehbücher und Werkzeuge)
 :settings-ui (fn [] (settings-ui.store))
 :settings-open? (fn [] (settings-ui.is-open (frame-state)))
 :settings-open (fn [] (settings-ui.open (frame-state) callbacks))
 :settings-close (fn [] (settings-ui.close (settings-ui.store)))
 :settings-apply (fn [key value] (apply-editor-settings (frame-state) key value))
 :rebuild-ui (fn [] (rebuild-ui (frame-state)))
 :layout (fn [preserve] (apply-layout (frame-state) preserve))
 :surface surface-size}]
  (each [key value (pairs (dock-exports))]
    (tset exports key value))
  exports)
