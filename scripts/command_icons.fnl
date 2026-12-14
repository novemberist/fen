;; Symbole der Befehle an einer Stelle: Hauptmenü, Kontextmenüs (Szenenbaum,
;; Projektbrowser) und Befehlspalette zeigen für dieselbe Sache dasselbe Symbol, wie in Blender (ein Operator, ein
;; Symbol). Die Zuordnung geht über den **Begriff** (neu, kopieren, löschen, …), die Kennungen der Befehle
;; (`file.*`, `scene.*`, `tree.*` des Szenenbaums, die Wörter des Projektbrowsers) zeigen auf ihn; was für
;; denselben Begriff steht, kann so nicht auseinanderlaufen. Regel: Ein Befehl trägt ein Symbol, wenn der Satz
;; (`assets/icons/`) ein Motiv dafür hat und es in der Leiste, der 3D-Ansicht, dem Baum oder dem Komponentenkopf
;; schon für dasselbe steht; die übrigen lassen die Spalte frei (Neu ▸ Szene …, Speichern unter, Beenden). Angehakte
;; Einträge behalten den Haken (Haken und Symbol teilen sich die Spalte).
;;
;;   (local command-icons (require :command_icons))
;;   (command-icons.symbol-of "tree.duplicate")   ; => "copy"
;;   (command-icons.decorate items)                  ; setzt :symbol an Einträge ohne eines, rekursiv

(local CONCEPT-SYMBOL
  {:new "plus" :new-scene "scene" :new-material "material" :new-environment "environment" :new-script "script"
   :new-nodegroup "material"
   :open "folder" :save "save" :reload "reload" :undo "undo" :redo "redo" :search "search" :settings "preferences-gui"
   :copy "copy" :cut "cut" :paste "paste" :move-up "arrow-up" :move-down "arrow-down" :delete "delete" :rename "browser-rename" :unparent "detach" :to-parent "attach" :reset "reset"
   ;; Pfad kopieren wie Godots „Pfad kopieren“ (ActionCopy), Dateimanager wie dessen Ordnersymbol.
   :copy-path "copy" :file-manager "folder"
   :add-component "plus" :remove-component "delete"
   :open-scene "scene" :open-prefab "prefab" :as-prefab "prefab" :open-environment "environment"
   ;; „Diese Szene spielen“ als Klappe wie Godots PlayScene; bis dahin
   ;; `play-selection` (Rahmen mit Dreieck, ähnlich dem Kameramenü der Ansichtsleiste).
   :play "play" :play-scene "play-scene" :stop "stop"
   ;; Duplizieren eigenes Symbol (wie Godots Duplicate),
   ;; Isolieren eigenes Symbol.
   :duplicate "duplicate" :isolate "isolate"
   ;; Pause und Einzelschritt (▶| wie Unitys Step).
   :pause "pause" :step "skip-forward"})

(local ID-CONCEPT
  {;; Hauptmenü, Leiste, Palette
   "file.new-scene" :new-scene "file.new-material" :new-material "file.new-environment" :new-environment
   "file.new-nodegroup" :new-nodegroup
   "file.new-script" :new-script "file.open" :open "file.save" :save "file.refresh" :reload
   "edit.undo" :undo "edit.redo" :redo "edit.find" :search "edit.find-in-files" :search
   "edit.settings" :settings
   "scene.new" :new "scene.new-child" :new "scene.duplicate" :duplicate "scene.delete" :delete
   "scene.unparent" :unparent "scene.to-parent" :to-parent
   ;; Bearbeiten
   "edit.cut" :cut "edit.copy" :copy "edit.paste" :paste "edit.paste-sibling" :paste "edit.rename" :rename
   ;; Kennung kopieren wie Godots „Knotenpfad kopieren“ (ActionCopy), im Menü und im Baum.
   "scene.copy-id" :copy-path
   "scene.move-up" :move-up "scene.move-down" :move-down
   "scene.add-component" :add-component "scene.remove-component" :remove-component
   "scene.open-scene" :open-scene "scene.open-prefab" :open-prefab "scene.as-prefab" :as-prefab
   "scene.open-environment" :open-environment "scene.isolate" :isolate
   "scene.play" :play "scene.play-scene" :play-scene "scene.stop" :stop
   "play.pause" :pause "play.step" :step
   ;; Systeminformationen kopieren wie Godot (ActionCopy).
   "help.copy-system-info" :copy
   ;; Kontextmenü des Szenenbaums (ui_widgets_editor_tree, Kennungen des Baums und der Anwendung)
   "tree.new" :new "tree.new-child" :new "tree.duplicate" :duplicate "tree.remove" :delete
   "tree.rename" :rename "tree.unparent" :unparent "tree.reset" :reset
   "tree.cut" :cut "tree.copy" :copy "tree.paste" :paste "tree.paste-sibling" :paste
   "tree.move-up" :move-up "tree.move-down" :move-down "tree.copy-id" :copy-path
   "tree.open-scene" :open-scene "tree.open-prefab" :open-prefab "tree.as-prefab" :as-prefab
   "tree.isolate" :isolate
   ;; Kontextmenü des Projektbrowsers (editor_project_ui)
   "open" :open "rename" :rename "delete" :delete "duplicate" :duplicate
   "copy-path" :copy-path "file-manager" :file-manager
   "new-scene" :new-scene "new-material" :new-material "new-environment" :new-environment "new-script" :new-script
   "new-nodegroup" :new-nodegroup})

(fn symbol-of [id]
  "Das Symbol zur Kennung eines Befehls oder Menüeintrags, nil ohne Zuordnung."
  (let [concept (and (= (type id) :string) (. ID-CONCEPT id))]
    (and concept (. CONCEPT-SYMBOL concept))))

(fn decorate [items]
  "Trägt die Symbole in die Einträge einer Menüfolge ein (rekursiv in Untermenüs): nur Einträge mit Kennung, ohne
  eigenes :symbol und ohne Haken. Ein Untermenü „Neu ▸“ trägt das Symbol seiner Einträge nicht; es bleibt frei. Liefert
  dieselbe Folge."
  (each [_ item (ipairs (or items []))]
    (when (= (type item) :table)
      (if item.items
          (decorate item.items)
          (let [symbol (and (not item.symbol) (not item.checked) (symbol-of item.id))]
            (when symbol (set item.symbol symbol))))))
  items)

{: symbol-of : decorate}
