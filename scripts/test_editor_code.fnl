;; Drehbuch des Skripteditors: ein Skript im Projektbrowser per Doppelklick öffnen, Einfärbung, Text tippen,
;; Vervollständigung (Tab übernimmt), Hinweisfenster (Strg+K), In Dateien suchen, Speichern schreibt die Datei, ein
;; offener Text wird als Fehler markiert. Am Ende steht eine Zeile mit dem Ergebnis.
;;   fen --editor <projekt> --script scripts/test_editor_code.fnl --size 1280 720 --frames 700
;; Das Projekt braucht scripts/game.fnl mit einer Definition `(fn spawn-crystal …)`.
(local kit (require :test_editor_kit))
(local session-lib (require :editor_session))
(local code-ui (require :editor_code))
(local code (require :ui_widgets_code))
(local fif (require :editor_find_in_files))
(local sf (require :editor_script_functions))
(local engine (require :engine))

(local PATH "scripts/game.fnl")
(local k (kit.new "editor_code"))

(fn session [] (. (k.frame) :session))
(fn active-path [] (let [e (and (session) (session-lib.active (session)))] (and e e.path)))
(fn ed [] (code-ui.editor-at (k.frame) PATH))
(fn to-end []
  "Fokus ins Quelltextgitter, Marke ans Textende."
  (engine.focus-element (. (code.view-of (ed)) :grid))
  (code.set-caret (ed) (length (code.text (ed)))))
(fn has? [text part] (not= nil (string.find (or text "") part 1 true)))

(fn roles []
  "Rollen des Lexers über alle Zeilen des Editors (Rolle → wahr)."
  (let [seen {}]
    (each [_ line (ipairs (or (?. (ed) :tokens :lines) []))]
      (each [_ token (ipairs (or line.tokens []))] (tset seen token.role true)))
    seen))

(k.plan
  (fn []
    (k.wait-for "Projekt offen" (fn [] (and (k.frame) (session) true)))
    (k.input "dclick \"scripts\" 2")
    (k.input "dclick \"game.fnl\"")
    (k.wait-for "Skript offen" (fn [] (and (= (active-path) PATH) (ed) true)))
    (k.later (fn []
               (let [seen (roles)]
                 (k.check "Einfärbung: Sonderform, Aufruf, Kommentar"
                          (and seen.special seen.call seen.comment true)))))
    ;; Ans Ende, eine eigene Definition und ein Aufruf mit Präfix: die Liste schlägt die Definition vor.
    (k.input "key ctrl+end")
    (k.input "key return")
    (k.input "type (fn helper-probe [x] (* x 2))")
    (k.input "key return")
    (k.input "type (helper-p")
    (k.wait-for "Vorschlagsliste offen" (fn [] (code.completion-open? (ed))))
    (k.later (fn []
               (k.check "Vorschlag helper-probe"
                        (accumulate [found false _ item (ipairs (or (code.completions (ed)) [])) &until found]
                          (= item.label "helper-probe")))))
    (k.input "key tab")
    (k.later (fn [] (k.check "Tab übernimmt" (has? (code.text (ed)) "(helper-probe"))))
    ;; Hinweisfenster für den Namen direkt vor der Marke (den eben übernommenen).
    (k.input "key ctrl+k")
    (k.later (fn [] (k.check "Hinweis zu helper-probe" (has? (?. (code.hint-shown (ed)) :header) "helper-probe"))))
    (k.input "key escape")
    (k.input "type \" 2)\"")
    ;; Speichern schreibt die Datei.
    (k.input "key ctrl+s")
    (k.wait-for "gespeichert" (fn [] (has? (k.file-text PATH) "(helper-probe 2)")))
    (k.later (fn [] (k.check "Dokument sauber" (not (code.dirty? (ed))))))
    ;; In Dateien suchen: Treffer in der Datei mit der Definition.
    (k.command "edit.find-in-files")
    (k.input "type spawn-crystal")
    (k.input "key return")
    (k.wait-for "Suche fertig" (fn [] (let [s (fif.store)] (and s.job s.job.done true))))
    (k.later (fn []
               (let [s (fif.store)]
                 (k.check "Treffer in game.fnl"
                          (accumulate [found false _ group (ipairs (or (?. s :job :groups) [])) &until found]
                            (= group.path PATH))))))
    ;; Ein offener Text bis zum Dateiende: der Lexer markiert ihn als Fehler (Farbe; Strich im Rollbalken, wenn einer
    ;; steht).
    (k.later to-end)
    (k.input "type \"offen")
    (k.wait-for "Fehler markiert" (fn [] (. (roles) :error)))
    ;; Hilfe → Skript-Funktionen: die Tabelle aus build.sh mit Beschreibungen der Engine-Funktionen.
    (k.command "help.script-functions")
    (k.later (fn []
               (k.check "Skript-Funktionen mit Beschreibung"
                        (and (sf.open?)
                             (accumulate [found false _ entry (ipairs (sf.entries)) &until found]
                               (and (= entry.name "engine.spawn") (> (length entry.description) 0)))))))
    (k.input "key escape")
    (k.idle 5)))

k
