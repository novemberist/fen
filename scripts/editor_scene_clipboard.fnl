;; Kopieren, Ausschneiden, Einfügen von Entities als Szenentext in der Zwischenablage
;; des Systems, Kennung kopieren, Hoch/Runter schieben im Szenenbaum und F2 zum Umbenennen. Teil von editor_scene.fnl
;; (ausgegliedert wegen der Grenze von 200 lokalen Namen); editor_scene ruft register-commands, bind-keys und für
;; seine Befehle handle mit seinen Helfern (ops: :state :record :entry :session :choose-key :message :noted).
;;
;; Einfügen wie Godot: Strg+V hängt das Eingefügte als letztes Kind unter die Auswahl (Godot „Paste“), „Als Geschwister
;; einfügen“ daneben (Godot Strg+Umschalt+V; das Kürzel trägt hier „Ansicht“, deshalb nur Menü). Unity fügt als
;; Geschwister ein, Unreal neben der Auswahl; Godot passt am besten zum Baum, in dem man ein Ziel wählt und Kinder
;; darunter sammelt, und als Geschwister bleibt ein Eintrag. Ein Befehl im Verlauf je Aktion.
;; Szenentext und Kennungen: scene_clipboard.fnl; Verschieben: ui_widgets_editor_tree.move-sibling (Befehl move-entity).
(local engine (require :engine))
(local {: t} (require :lang))
(local commands (require :editor_commands))
(local keys (require :editor_keys))
(local scene-edit (require :scene_edit))
(local scene-tree (require :ui_widgets_editor_tree))
(local model (require :ui_widgets_editor_model))

(local OWN ["edit.cut" "edit.copy" "edit.paste" "edit.paste-sibling" "scene.copy-id" "scene.move-up"
            "scene.move-down" "edit.rename"])
(local owned (collect [_ id (ipairs OWN)] (values id true)))

(fn owns? [id] (= (. owned id) true))

(fn usable [ctx] (and ctx.scene (not ctx.typing) true))
(fn own-selection [ctx] (and (usable ctx) ctx.scene-key ctx.scene-own true))

(fn register-commands []
  (let [group (t :app.scene.group_scene)]
    (commands.register {:id "edit.cut" :label (t :app.scene.cmd_cut) :group group :callback "command" :order 1.81
                        :enabled own-selection})
    (commands.register {:id "edit.copy" :label (t :app.scene.cmd_copy) :group group :callback "command" :order 1.82
                        :enabled own-selection})
    (commands.register {:id "edit.paste" :label (t :app.scene.cmd_paste) :group group :callback "command" :order 1.83
                        :enabled usable})
    (commands.register {:id "edit.paste-sibling" :label (t :app.scene.cmd_paste_sibling) :group group
                        :callback "command" :order 1.84 :enabled own-selection})
    (commands.register {:id "scene.copy-id" :label (t :app.scene.cmd_copy_id) :group group :callback "command"
                        :order 1.85 :enabled (fn [ctx] (and ctx.scene ctx.scene-key true))})
    ;; F2 benennt auch im Projektbrowser um, wenn er den Fokus hat (editor_app_commands).
    (commands.register {:id "edit.rename" :label (t :app.scene.cmd_rename) :group group :callback "command"
                        :order 3.1 :enabled (fn [ctx] (or (own-selection ctx)
                                                          (and ctx.browser-focus (not ctx.typing) true)))})
    (commands.register {:id "scene.move-up" :label (t :app.scene.cmd_move_up) :group group :callback "command"
                        :order 3.5 :enabled (fn [ctx] (and (own-selection ctx) ctx.tree-focus true))})
    (commands.register {:id "scene.move-down" :label (t :app.scene.cmd_move_down) :group group :callback "command"
                        :order 3.55 :enabled (fn [ctx] (and (own-selection ctx) ctx.tree-focus true))})))

(fn bind-keys []
  ;; Register der Kürzel (editor_keys.conflicts): Strg+C/X/V und Alt+↑/↓ waren frei; F2 gehört im Entwicklungsmodus
  ;; nur mit Strg+Umschalt der Engine (project.game `dev-keys = ctrl+shift`), allein dem Editor.
  (keys.bind-as "edit.cut" :editor-edit-cut [:char "x" :ctrl])
  (keys.bind-as "edit.copy" :editor-edit-copy [:char "c" :ctrl])
  (keys.bind-as "edit.paste" :editor-edit-paste [:char "v" :ctrl])
  (keys.bind-as "edit.rename" :editor-edit-rename [:key :f2])
  (keys.bind-as "scene.move-up" :editor-scene-move-up [:key :up :alt])
  (keys.bind-as "scene.move-down" :editor-scene-move-down [:key :down :alt]))

(fn name-of [record key]
  (or (model.block-name record.doc.data key) key))

(fn count-of [text]
  (var n 0)
  (each [_ (text:gmatch "\nentity ")] (set n (+ n 1)))
  n)

(fn handle [f id ops]
  "Führt einen Befehl dieses Teils aus; true, wenn er hierher gehört."
  (let [{: record : entry : session : message} ops
        s ops.state
        tree (and s.ui s.ui.tree)]
    (when (owns? id)
      (if (not (and record entry))
          (message (t :app.scene.msg_no_scene))
          (= id "edit.copy")
          (let [(text reason) (scene-edit.copy-text entry record)]
            (if text
                (do (engine.set-clipboard-text text)
                    (message (t :app.scene.msg_copied {:name (name-of record record.selected) :n (count-of text)})))
                (message (t :app.scene.msg_not_copied {:reason (tostring reason)}))))
          (= id "edit.cut")
          (let [name (and record.selected (name-of record record.selected))
                (text reason) (scene-edit.cut session entry record)]
            (if text
                (do (engine.set-clipboard-text text)
                    (ops.choose-key f nil)
                    (message (if (> (length reason) 0)
                                 (t :app.scene.msg_cut_refs {:name name :n (count-of text)
                                                             :refs (scene-edit.referrers-text reason)})
                                 (t :app.scene.msg_cut {:name name :n (count-of text)}))))
                (message (t :app.scene.msg_not_copied {:reason (tostring reason)})))
            (ops.noted s entry))
          (or (= id "edit.paste") (= id "edit.paste-sibling"))
          (let [(key more) (scene-edit.paste session entry record (engine.clipboard-text) (= id "edit.paste-sibling"))]
            (if key
                (do (ops.choose-key f key)
                    (message (if (> more 1)
                                 (t :app.scene.msg_pasted_many {:name (name-of record key) :more (- more 1)})
                                 (t :app.scene.msg_pasted {:name (name-of record key)}))))
                (message (t :app.scene.msg_not_pasted {:reason (tostring more)})))
            (ops.noted s entry))
          (= id "scene.copy-id")
          (if record.selected
              (do (engine.set-clipboard-text record.selected)
                  (message (t :app.scene.msg_id_copied {:key record.selected})))
              (message (t :app.scene.msg_no_selection)))
          (or (= id "scene.move-up") (= id "scene.move-down"))
          (if (not (and tree record.selected))
              (message (t :app.scene.msg_no_selection))
              (let [(units reason) (scene-tree.move-sibling tree record.selected (if (= id "scene.move-up") -1 1))]
                (message (if units (t :app.scene.msg_moved {:name (name-of record record.selected)})
                             (t :app.scene.msg_not_moved {:reason (tostring reason)})))))
          (= id "edit.rename")
          (if (not (and tree record.selected))
              (message (t :app.scene.msg_no_selection))
              ;; Liegt die Zeile unter einem zugeklappten Zweig oder hinter dem Filter, wird sie erst sichtbar.
              (let [index (scene-tree.reveal tree record.selected)]
                (if (> index 0)
                    (scene-tree.begin-rename tree index)
                    (message (t :app.scene.msg_rename_hidden))))))
      true)))

{: register-commands : bind-keys : handle : owns? :ids OWN}
