;; Dateien der Auswahl in der Szenenansicht: Öffnen einer Datei als Reiter, die Pfade von Vorlage und eingebetteter
;; Szene einer Entity und die Materialzeilen des Inspektors. Aus editor_scene.fnl ausgegliedert (Grenze von 200
;; lokalen Namen je Lua-Datei). editor_scene ruft install (beim Laden) und die Funktionen der Tabelle am Ende.
;;
;;   (files-ui.install callbacks {: state : message : update-inspector})
(local {: t} (require :lang))
(local session-lib (require :editor_session))
(local scene-edit (require :scene_edit))
(local model (require :ui_widgets_editor_model))
(local parts-ui (require :editor_material_parts))

;; Von install gesetzt (editor_scene): Rückrufe der Anwendung und die Helfer der Szenenansicht. F5 lädt beide Module
;; neu und ruft install wieder.
(var callbacks {})
(local deps {})
(fn state [f] (deps.state f))
(fn message [text] (deps.message text))
(fn update-inspector [f key] (deps.update-inspector f key))

(fn open-document [f path]
  "Öffnet eine Datei als Reiter der Sitzung (über den Rückruf der Anwendung)."
  (let [callback (. callbacks "document-open")]
    (if callback
        (callback path)
        (let [(entry cause) (and f.session (session-lib.open f.session path))]
          (if entry (message (t :app.frame.opened {:path path}))
              (message (t :app.frame.not_opened {:cause (tostring (or cause path))})))))))

(fn refresh-materials [f]
  "Der Abschnitt „Materialien“ liest die Zuordnung neu (nach Zuweisen, Rückgängig, neuer Datei); der Inspektor
  baut seine Abschnitte dafür einmal neu."
  (let [s (state f)
        current (scene-edit.current)]
    (when (and s.ui s.ui.inspector current)
      (set s.ui.inspector.structure nil)
      (update-inspector f current.selected)))
  true)

(fn open-material [f row]
  "„Bearbeiten“ oder Doppelklick in einer Materialzeile: die zugeordnete Datei als Reiter; ohne Zuordnung das
  glb-Material selbst (editor_material_parts.open-material)."
  (let [material (and row row.field row.field.material)]
    (when material
      (parts-ui.open-material f material.model material.name material.assigned))
    true))

(fn prefab-path-of [record unit]
  "Der Pfad der Vorlage, zu deren Exemplar die Einheit gehört (wie die Pfadleiste: geschachtelt die innerste), sonst nil."
  (and record unit (scene-edit.exemplar-path record unit)))

(fn scene-path-of [record unit]
  "Der eingetragene Pfad der Komponente scene einer Entity (eingebettete Szene), sonst nil."
  (let [(block inner) (and record record.doc (model.block-of record.doc.data unit))
        component (and block (not inner) (. block.by-component :scene))
        value (and component component.values component.values.path)]
    (and (= (type value) :string) (> (length value) 0) value)))

(fn install [callback-table given]
  (set callbacks callback-table)
  (each [key value (pairs given)] (tset deps key value)))

{: install : open-document : refresh-materials : open-material : prefab-path-of : scene-path-of}
