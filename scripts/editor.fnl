;; Der Editor. Diese Datei ist die Anwendung: sie lädt die Teile, setzt init und update und gibt
;; die Tabelle zurück, die Drehbücher und Werkzeuge über `(require :editor)` sehen.
;;
;; Geteilt wegen der Grenze von 200 lokalen Namen:
;;   editor_app_state.fnl     Zustand (engine.state), Thema und Maße, Konsole und Meldungen, Kürzeltext
;;   editor_app_shell.fnl     Rahmen und Aufteilung, Leisten, Statuszeile, Konsole, Werkzeugfenster, Ressourcen
;;   editor_app_documents.fnl Dokumente und Sitzung, Ansichten (Textvorschau)
;;   editor_app_commands.fnl  Befehlsregister, Kürzel, Befehlspalette, Aufteilung zurücksetzen
;;   editor_app_project.fnl   Projekt, Rahmenbau, Menüzustände, Teiler- und Fensterlagen, Neubau nach Schriftwechsel
;;   editor_app_wiring.fnl    Rückrufe der Oberfläche und ihre Anmeldung
;;   editor_app_start.fnl     init und update
;;   editor_app_exports.fnl   die Tabelle für Drehbücher und Werkzeuge
;;
;; Aufbau, Aufteilung und Befehle: `docs/intern/editor-rahmen.md`;
;; Spielen und Konsole: `docs/intern/editor-spielen.md`.
;;
;;   fen --editor [projekt]

(local start (require :editor_app_start))
(local exports (require :editor_app_exports))
(require :text_document)
(require :scene_document)
(require :material_document)
(require :model_document)
(require :clip_document)
(require :editor_app_wiring)

(set _G.init start.init)
(set _G.update start.update)
exports
