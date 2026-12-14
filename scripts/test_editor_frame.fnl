;; Drehbuch Rahmen und Projekt: Jeder Sprachschlüssel der Module steht in de und en. Der Editor öffnet das Projekt
;; mit Szene, Baum, Projektdateien und Menü; ein Eintrag des Baums wird gewählt und dupliziert, Speichern schreibt die
;; Szene, Rückgängig und erneutes Speichern stellen sie wieder her. Ein offenes Skript geht in den Papierkorb, danach
;; legt Eingabe im Dialog „Neues Skript“ die Datei an (und schaltet sonst nichts um). Beenden mit einem ungespeicherten
;; Dokument fragt nach; Abbrechen lässt den Editor laufen, „Alle speichern“ speichert und beendet. Am Ende steht die
;; Ergebniszeile (scripts/test_editor_kit.fnl).
;;   fen --editor <kopie von examples/crystal_hunt> --script scripts/test_editor_frame.fnl --size 1280 720
;; Der Papierkorb liegt unter XDG_DATA_HOME (die Gruppe setzt ein eigenes Verzeichnis).
(local engine (require :engine))
(local kit (require :test_editor_kit))
(local lang (require :lang))
(local catalog (require :material_nodes))
(local new-files (require :editor_project_new))
(local session-lib (require :editor_session))
(local files (require :editor_files))
(local documents (require :editor_app_documents))
(local code-ui (require :editor_code))
(local code (require :ui_widgets_code))
(local distraction-free (require :editor_distraction_free))
(local k (kit.new "editor_frame"))

(local SCENE "scenes/arena.scene")

(fn entity-count []
  (var n 0)
  (each [_ (string.gmatch (or (k.file-text SCENE) "") "\nentity ")] (set n (+ n 1)))
  n)

(var before 0)

;;; Sprachschlüssel

(fn literal-keys []
  "Wörtliche Schlüssel app.* und ed.* aus den Modulen unter scripts/ (ohne Prüfskripte); Präfixe (Ende . oder _)
  zählen nicht."
  (let [found {}
        keys []
        listing (io.popen "ls scripts")]
    (each [file (listing:lines)]
      (when (and (file:match "%.fnl$") (not (file:match "^test_")))
        (with-open [handle (assert (io.open (.. "scripts/" file) :rb))]
          (each [key (string.gmatch (handle:read :*a) "[\":]((%a+)%.[%w_%.%-]+)")]
            (when (and (or (key:match "^app%.") (key:match "^ed%.")) (not (key:match "[%._]$")) (not (. found key)))
              (tset found key true)
              (table.insert keys key))))))
    (listing:close)
    keys))

(fn material-key [prefix name]
  "Wie label-of in editor_material: app.material.<prefix>.<name>, Bindestriche als Unterstriche."
  (.. "app.material." prefix "." (pick-values 1 (string.gsub (tostring name) "-" "_"))))

;; Felder der Rauschknoten mit eigenem Hinweis (NOISE-HINTS in editor_material_inspector).
(local NOISE-HINTS [:period :scale :octaves :gain :warp :mode :dimensions])

(fn composed-keys []
  "Zusammengesetzte Schlüssel: Präfix im Code, Endungen aus dem Katalog der Materialknoten (Art, Gruppe, Feld, Wahl,
  Hinweis, Ausgang der Karten), den Domänen, Shading-Modellen, Mischarten und den Arten neuer Dateien; dazu, was die
  Module mit label-keys nennen (Animationsgraph, Modell, Knotengruppen, Neu, Einstellungen, Ansichtsleiste)."
  (let [keys []
        add (fn [key] (table.insert keys key))]
    (each [_ spec (ipairs catalog.NODES)]
      (add (material-key "kind" spec.kind))
      (each [_ field (ipairs (or spec.fields []))]
        (add (material-key "field" field.name))
        (when (= field.type :choice)
          (each [_ value (ipairs field.choices)] (add (material-key "choice" value))))
        (when (and (= spec.group :noise) (. (collect [_ name (ipairs NOISE-HINTS)] name true) field.name))
          (add (material-key "hint" field.name)))))
    (each [_ group (ipairs catalog.GROUPS)] (add (material-key "group" group)))
    (each [_ port (ipairs catalog.MAPS-OUTPUTS)] (add (material-key "output" port.id)))
    (each [_ id (ipairs (catalog.domain-ids))] (add (.. "app.material.domain." id)))
    (each [_ id (ipairs (catalog.shading-ids))] (add (.. "app.material.shading." id)))
    (each [_ id (ipairs (catalog.blend-ids))] (add (.. "app.material.blend." id)))
    (each [kind (pairs new-files.KINDS)]
      (add (.. "app.new.title_" kind))
      (add (.. "app.new.example_" kind)))
    ;; Module, die Schlüssel aus eigenen Tabellen zusammensetzen, nennen sie selbst.
    (each [_ name (ipairs [:editor_animgraph :editor_model :editor_model_clip_edit :editor_material_nodegroups
                           :editor_new :editor_settings_ui :editor_viewbar])]
      (each [_ key (ipairs ((. (require name) :label-keys)))] (add key)))
    keys))

(fn check-language-keys []
  (let [keys (literal-keys)]
    (k.check "wörtliche Schlüssel gefunden" (> (length keys) 500))
    (each [_ key (ipairs (composed-keys))] (table.insert keys key))
    (each [_ code (ipairs [:de :en])]
      (let [entries (or (lang.table-of code) {})
            seen {}
            missing (icollect [_ key (ipairs keys)]
                      (when (and (= nil (. entries key)) (not (. seen key))) (tset seen key true) key))]
        (table.sort missing)
        (k.check (.. "Sprache " code ": fehlende Schlüssel " (table.concat missing ", ")) (= (length missing) 0))))
    ;; Schlüssel, die der Code nur nach lang.has? nimmt (etwa ed.keys.name.*), gibt es in beiden Sprachen oder in keiner.
    (let [de (or (lang.table-of :de) {})
          en (or (lang.table-of :en) {})
          odd (doto (icollect [key (pairs de)] (when (= nil (. en key)) key)) (table.sort))]
      (each [key (pairs en)] (when (= nil (. de key)) (table.insert odd key)))
      (k.check (.. "Schlüssel nur in einer Sprache: " (table.concat odd ", ")) (= (length odd) 0)))))

;;; Papierkorb, neues Skript, Beenden

(fn exists? [path]
  (let [file (io.open (.. (engine.workspace-directory) "/" path) "rb")]
    (when file (file:close))
    (not= file nil)))

(var quits 0)
(local engine-quit engine.quit)

(k.plan
  (fn []
    (k.later check-language-keys)
    (k.wait-for "Szene offen" (fn [] (let [f (k.frame)] (and f f.scene (= f.scene.path SCENE)))))
    (k.idle 5)
    (k.later (fn []
               (set before (entity-count))
               (k.check "Szene hat Entities" (> before 0))
               (k.check "Baum zeigt den Spieler" (> (k.find "\"Spieler\"") 0))
               (k.check "Projektdateien zeigen project.game" (> (k.find "\"project.game\"") 0))
               (k.check "Menü Datei" (> (k.find "\"Datei\"") 0))
               (let [(ok _ data) (k.ask "commands file.save")]
                 (k.check "Befehl Speichern angemeldet" (and ok data (>= data.count 2))))
               (let [(ok _ data) (k.ask "commands scene.play")]
                 (k.check "Befehl Spielen angemeldet" (and ok data (>= data.count 1))))))
    (k.input "click \"Spieler\"")
    (k.idle 3)
    (k.command "scene.duplicate")
    (k.idle 3)
    (k.command "file.save")
    (k.wait-for "Duplikat gespeichert" (fn [] (= (entity-count) (+ before 1))))
    (k.command "edit.undo")
    (k.idle 3)
    (k.command "file.save")
    (k.wait-for "Rückgängig gespeichert" (fn [] (= (entity-count) before)))
    ;; Das aktive Dokument geht in den Papierkorb; Eingabe im Dialog „Neues Skript“ legt danach die Datei an und
    ;; erreicht nicht das Element, das nach dem Dialog den Fokus hat.
    (k.later (fn []
               (with-open [file (assert (io.open (.. (engine.workspace-directory) "/scripts/gone.fnl") "wb"))]
                 (file:write "(print 1)\n"))
               (documents.open-document (k.frame) "scripts/gone.fnl")))
    (k.wait-for "Skript offen" (fn [] (code-ui.editor-at (k.frame) "scripts/gone.fnl")))
    (k.later (fn [] (files.ask-delete-file (k.frame) "scripts/gone.fnl")))
    (k.idle 3)
    (k.input "click \"In den Papierkorb\"")
    (k.wait-for "im Papierkorb" (fn [] (not (exists? "scripts/gone.fnl"))))
    (k.idle 3)
    (k.command "file.new-script")
    (k.idle 3)
    (k.input "type probe_new")
    (k.input "key return")
    (k.wait-for "neues Skript angelegt" (fn [] (exists? "scripts/probe_new.fnl")))
    (k.idle 3)
    (k.later (fn [] (k.check "Eingabe schaltet nichts um" (not (distraction-free.active? (k.frame))))))
    ;; Beenden mit einem ungespeicherten Dokument: Rückfrage, Abbrechen, dann „Alle speichern“.
    (k.later (fn [] (let [editor (code-ui.editor-at (k.frame) "scripts/probe_new.fnl")]
                      (engine.focus-element (. (code.view-of editor) :grid))
                      (code.set-caret editor 0))))
    (k.input "type ;; dirty")
    (k.later (fn [] (set engine.quit (fn [] (set quits (+ quits 1))))))
    (k.command "file.quit")
    (k.idle 3)
    (k.later (fn [] (k.check "Rückfrage beim Beenden" (> (k.find "\"Verwerfen\"") 0))))
    (k.input "click \"Abbrechen\"")
    (k.idle 3)
    (k.later (fn []
               (k.check "Abbrechen beendet nicht" (= quits 0))
               (k.check "Rückfrage geschlossen" (= (k.find "\"Verwerfen\"") 0))
               (k.check "Datei noch ungespeichert" (not (k.file-has? "scripts/probe_new.fnl" ";; dirty")))))
    (k.command "file.quit")
    (k.idle 3)
    (k.input "click \"Alle speichern\"")
    (k.idle 3)
    (k.later (fn []
               (set engine.quit engine-quit)
               (k.check "Alle speichern beendet" (= quits 1))
               (k.check "Alle speichern schreibt die Datei" (k.file-has? "scripts/probe_new.fnl" ";; dirty"))
               (documents.close-active (k.frame))))
    (k.idle 5)))
