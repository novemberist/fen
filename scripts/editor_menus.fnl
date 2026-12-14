;; Menüleiste des Editors an einer Stelle: Titel, Folge, Trenner und Untermenüs
;; als Beschreibung für editor_commands.items (:layout). Die Befehle selbst (Beschriftung, Zustand, Rückruf) stehen im
;; Register (editor_app_commands.fnl, editor_scene.fnl), die Kürzel in editor_keys; hier steht nur, wo ein Befehl im
;; Menü erscheint. Aufbau nach Godot, Unity und Unreal: Datei, Bearbeiten, Szene, Ansicht, Spielen, Fenster, Hilfe.
;;
;; Was nicht hier steht, erscheint nur in der Befehlspalette und dort, wo der Aufrufer es zeigt: Navigation (Kreisen,
;; Fliegen, Gehen, Schwerkraft), Kamera (Ansichten, Einpassen), Teilung und Projektion, Raster und Anzeigen gehören
;; der Leiste der 3D-Ansicht (editor_viewbar.fnl), wie in Godot das Menü des Viewports.
;; `commands.unplaced` nennt sie.
;;
;; Die Beschreibung entsteht bei jedem Aufruf neu (Sprachwechsel: nichts beim Laden festhalten).
;; Befehle, die nicht angemeldet sind (Fennel-Eingabe ohne Entwicklungsmodus), fallen still weg.
(local {: t} (require :lang))
(local command-icons (require :command_icons))
(local recent-files (require :editor_recent))

(fn layout []
  "Die Menüleiste als Liste von Menüs {:label :items}; Einträge sind Befehlskennungen, :separator oder Untermenüs."
  [{:label (t :app.menu.file)
    ;; Anlegen wie Godot (Szene → Neue Szene) und Unity (Create): Neu ▸ vorn, dann Projekte.
    :items [{:label (t :app.new.menu)
             :items ["file.new-scene" "file.new-material" "file.new-nodegroup" "file.new-environment" "file.new-script"]}
            ;; „Zuletzt geöffnet ▸“ mit „Geschlossenen Reiter wieder öffnen“ obenan (wie VS
            ;; Code „Open Recent ▸ Reopen Closed Editor“; Godot hat beides einzeln im Menü „Szene“). So bleibt das Menü
            ;; bei 16 Zeilen (Regel in test_editor_frame); „Aktualisieren“ steht bei den Projektbefehlen.
            "file.open" {:label (t :app.frame.recent_menu) :items (recent-files.menu-items)} :separator
            ;; „Exportieren …“ in einem eigenen Abschnitt nach den Projektbefehlen (Godot: Projekt → Exportieren …;
            ;; Unity: File → Build Profiles).
            "file.new-project" "file.refresh" :separator
            "file.export" :separator
            "file.save" "file.save-as" "file.save-all" :separator
            "file.close" "file.close-all" :separator
            "file.quit"]}
   {:label (t :app.menu.edit)
    ;; Ausschneiden, Kopieren, Einfügen, Kennung kopieren wie in Godot (Szenendock) und Unity.
    :items ["edit.undo" "edit.redo" :separator
            ;; „In Dateien suchen“ neben „Suchen“ (wie VS Code, Bearbeiten); die Gruppen bleiben wie
            ;; in Unity (Kopieren/Einfügen, dann Duplizieren/Löschen/Umbenennen). „Kennung
            ;; kopieren“ steht hinter den Einfügen-Befehlen (mit 15
            ;; Einträgen bleibt das Menü unter der Grenze von 16), wie es zu Kopieren gehört.
            "edit.cut" "edit.copy" "edit.paste" "edit.paste-sibling" "scene.copy-id" :separator
            "scene.duplicate" "scene.delete" "edit.rename" "material.group-nodes" :separator
            "edit.find" "edit.find-in-files" :separator
            ;; Befehle des Skripteditors (Godot: Menü „Bearbeiten“ und „Gehe zu“ im Skript).
            "edit.go-to-line" "edit.toggle-comment" :separator
            "edit.settings"]}
   {:label (t :app.menu.scene)
    ;; Hierarchie in einer Gruppe, Hoch/Runter als Untermenü (höchstens 16 Zeilen je Menü).
    :items ["scene.new" "scene.new-child" "scene.reflection-probe" "scene.unparent" "scene.to-parent"
            {:label (t :app.menu.order) :items ["scene.move-up" "scene.move-down"]} :separator
            "scene.add-component" "scene.remove-component" :separator
            {:label (t :app.menu.isolate)
             :items ["scene.isolate" "scene.isolate-leave" "scene.isolate-context"]}
            {:label (t :app.menu.tool)
             :items ["tool.select" "tool.move" "tool.rotate" "tool.scale" :separator
                     "tool.local" "tool.root" "tool.snap"]}
            :separator
            ;; „Licht backen“ (Lichtgitter und Reflexionsproben).
            "scene.bake-light" :separator
            "scene.as-prefab" "scene.open-scene" "scene.open-prefab" "scene.open-environment"]}
   {:label (t :app.menu.view)
    :items ["view.palette" :separator
            "view.area-sidebar" "view.area-view" "view.area-inspector" "view.console"
            "view.repl" "view.outline" "view.text-preview"
            "view.area-status-bar" "view.distraction-free" :separator
            "view.layout"]}
   {:label (t :app.menu.play)
    :items ["scene.play" "scene.play-scene" :separator
            "play.restart" "play.pause" "play.step" "scene.stop"]}
   {:label (t :app.menu.window)
    :items ["view.bottom-area" "window.timeline" :separator
            "view.detach" "view.attach"]}
   {:label (t :app.menu.help)
    ;; Wie Godots Hilfe; Forum, Community und Spenden gibt es nicht.
    :items ["help.manual" "help.script-functions" :separator "help.copy-system-info" :separator "help.about"]}])

;; Symbole der Befehle: eine Zuordnung für Hauptmenü, Kontextmenüs und Palette in `scripts/command_icons.fnl`
;; (keine eigene Tabelle nur für das Hauptmenü).
(fn decorate [menus]
  "Trägt die Symbole aus command_icons in die Einträge der Menüfolge ein (rekursiv in Untermenüs); ein angehakter
  Eintrag behält seinen Haken. Liefert dieselbe Folge."
  (each [_ menu (ipairs menus)] (command-icons.decorate menu.items))
  ;; Die Einträge von „Zuletzt geöffnet ▸“ tragen das Symbol ihrer Dateiart (wie Reiter und
  ;; Projektbrowser).
  (let [f (. (. (require :engine) :state) :editor)]
    (fn walk [items]
      (each [_ item (ipairs (or items []))]
        (when (= (type item) :table)
          (if item.items (walk item.items)
              (let [symbol (and (not item.symbol) (recent-files.symbol-of f item.id))]
                (when symbol (set item.symbol symbol)))))))
    (each [_ menu (ipairs menus)] (walk menu.items)))
  menus)

;; Befehlspalette in Gruppen: wie VS Code („zuletzt verwendet“ oben) und die
;; Menüs von Godot und Unity. Die Gruppen sind die Menüs dieser Leiste in ihrer Folge (Untermenüs flach), danach die
;; Befehle, die nur in der Palette stehen, unter ihrer Gruppe der Anmeldung (gleichnamige gehen in das Menü). Jeder
;; Befehl steht genau einmal; zuletzt benutzte nur oben.
(fn palette [flat recent]
  "Einträge der Palette aus der flachen Folge (commands.palette-items) und den zuletzt benutzten Kennungen (neueste
  zuerst): Kopfzeilen {:header true :label …} vor jeder Gruppe, Symbole wie im Menü."
  (let [by-id {}
        used {}
        sections []
        by-label {}
        result []
        section-of (fn [label]
                     (or (. by-label label)
                         (let [section {:label label :items []}]
                           (table.insert sections section)
                           (tset by-label label section)
                           section)))]
    (each [_ item (ipairs flat)] (tset by-id item.id item))
    (fn decorated [item]
      (let [copy {}]
        (each [key value (pairs item)] (tset copy key value))
        (let [symbol (command-icons.symbol-of item.id)]
          (when (and symbol (not copy.checked)) (set copy.symbol symbol)))
        copy))
    (fn gather [items section]
      (each [_ entry (ipairs (or items []))]
        (if (= (type entry) :table)
            (gather entry.items section)
            (let [item (and (not= entry :separator) (. by-id entry))]
              (when (and item (not (. used entry)))
                (tset used entry true)
                (table.insert section.items item))))))
    (let [recent-section {:label (t :app.frame.palette_recent) :items []}]
      (each [_ id (ipairs (or recent []))]
        (let [item (. by-id id)]
          (when (and item (not (. used id)))
            (tset used id true)
            (table.insert recent-section.items item))))
      (when (> (length recent-section.items) 0) (table.insert sections recent-section)))
    (each [_ menu (ipairs (layout))]
      (gather menu.items (section-of menu.label)))
    (each [_ item (ipairs flat)]
      (when (not (. used item.id))
        (tset used item.id true)
        (table.insert (. (section-of (or item.group "")) :items) item)))
    (each [index section (ipairs sections)]
      (when (> (length section.items) 0)
        (table.insert result {:header true :id (.. "header-" index) :label section.label})
        (each [_ item (ipairs section.items)] (table.insert result (decorated item)))))
    result))

{: layout : decorate : palette}
