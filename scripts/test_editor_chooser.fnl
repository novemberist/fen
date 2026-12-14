;; Drehbuch Projektwahl: Ohne Projekt zeigt der Editor die Projektwahl (Öffnen, Neues Projekt, zuletzt geöffnet) und
;; leere Bereiche. „Neues Projekt …“ legt build/check/editor_frame/new/demo an und öffnet es mit seiner Startszene
;; (die Gruppe editor_frame leert den Ordner vorher). Hilfe → Handbuch (help.manual) öffnet docs/editor.md als Reiter. Ergebniszeile wie scripts/test_editor_kit.fnl.
;;   fen --editor --script scripts/test_editor_chooser.fnl --size 1280 720
(local kit (require :test_editor_kit))
(local k (kit.new "editor_chooser"))

(k.plan
  (fn []
    (k.wait-for "Projektwahl sichtbar" (fn [] (> (k.find "\"Projekte\"") 0)))
    (k.later (fn []
               (let [f (k.frame)]
                 (k.check "kein Projekt offen" (not (and f f.scene f.scene.path))))
               (k.check "Knopf Neues Projekt" (> (k.find "Neues Projekt") 0))
               (k.check "Knopf Öffnen" (> (k.find "\"Öffnen\"") 0))
               (k.check "Bereich Szene leer" (> (k.find "\"Kein Projekt geöffnet.\"") 0))
               ;; „Über den Editor“: Fassung aus fpm.toml wie fen --version, in einer Installation mit build/version;
               ;; Gegenprobe ohne build/version und ohne Git nur die Fassung.
               (let [about (require :editor_about)
                     wanted (with-open [file (assert (io.open "fpm.toml" "rb"))]
                              (: (file:read "*a") :match "\nversion = \"([^\"]+)\""))
                     root "build/check/editor_frame/about"]
                 (os.execute (.. "mkdir -p " root "/plain " root "/build"))
                 (with-open [file (assert (io.open (.. root "/build/version") "wb"))]
                   (file:write "Commit 0123456789ab, Profil dist\n"))
                 (k.check "Über: Fassung wie fen --version"
                          (and wanted
                               (= (about.version-text root) (.. wanted " (Commit 0123456789ab, Profil dist)"))
                               (= (about.version-text (.. root "/plain")) wanted))))))
    (k.command "file.new-project")
    (k.idle 2)
    (k.input "key ctrl+a")
    (k.input "type build/check/editor_frame/new/demo")
    (k.input "key enter")
    (k.wait-for "neues Projekt offen"
                (fn [] (let [f (k.frame)] (and f f.scene f.scene.path (f.scene.path:find "scenes/main%.scene$")))))
    (k.later (fn []
               (k.check "project.game nennt die Startszene" (k.file-has? "project.game" "start-scene = scenes/main.scene"))
               (k.check "Skript stellt die Szene auf" (k.file-has? "scripts/demo.fnl" "(start-scene)"))
               (k.check "Umgebung angelegt" (k.file-has? "scenes/main.environment" "sky on=true"))
               (k.check "Baum zeigt die Kamera" (> (k.find "\"Kamera\"") 0))))
    (k.command "help.manual")
    (k.wait-for "Handbuch als Reiter"
                (fn [] (let [f (k.frame)
                             entries ((. (require :editor_session) :entries) f.session)]
                         (accumulate [found false _ entry (ipairs entries) &until found]
                           (and (= entry.path "docs/editor.md") entry.read-only true)))))
    (k.idle 3)))
