;; Einstellungsdatei des Editors (aus `editor.fnl` ausgelagert, damit dessen Hauptfunktion unter der Grenze
;; lokaler Namen bleibt). Ort: `(engine.save-directory name)` → build/saves/<Anwendung>/<Name>/editor.settings; nichts
;; steht im Projekt. Die Datei wird nur bei geändertem Text geschrieben; fehlt sie, gelten die Vorgaben.
(local engine (require :engine))
(local {: t} (require :lang))
(local frame (require :editor_frame))
(local atomic (require :atomic_write))

(fn read-file [path]
  (let [file (io.open path "rb")]
    (when file
      (let [text (file:read "*a")]
        (file:close)
        text))))

(fn write-file [path text]
  "Schreibt über eine Nebendatei (atomic_write): Bei voller Platte bleibt die alte Datei stehen.
  true oder nil und der Grund."
  (atomic.write-file path text))

(fn report [f text]
  "Meldet einen Schreibfehler in Konsole und Statuszeile (über den Rückruf der Anwendung; ohne ihn ins Terminal)."
  (let [state (. package.loaded :editor_app_state)
        callback (and state state.callbacks (. state.callbacks "document-message"))]
    (if callback (callback text) (print text))))

(fn path [settings-name create]
  (let [directory (engine.save-directory settings-name create)]
    (and directory (.. directory "editor.settings"))))

(fn log-setting [f path text]
  ;; Vor der Konsole aufgerufen: die Meldung landet in f.messages und wird beim Bau nachgespielt. Nur der Pfad:
  ;; Ob die Datei beim Start fehlte, hinge sonst an der Zahl der Meldungen (F5 schreibt sie beim ersten Lauf) und
  ;; die Bilder eines Laufs mit und ohne Neuladen wären nicht mehr gleich.
  (when path
    (table.insert f.messages (t :app.settings.path {:path path}))))

(fn load [f settings-name]
  "Liest die Einstellungsdatei; fehlt sie, gelten die Vorgaben. Eine verdorbene Datei ergibt die gelesenen Teile."
  ;; Das Verzeichnis wird beim Start angelegt (die Datei erst beim Speichern): Sonst hinge die Meldung davon ab,
  ;; ob ein früherer Lauf schon gespeichert hat, und Bilder mit und ohne Neuladen wären nicht gleich.
  (let [file (path settings-name true)
        text (and file (read-file file))]
    (set f.settings (frame.copy (frame.parse text)))
    (set f.settings-path file)
    (log-setting f file text)
    ;; Verlauf der Fennel-Eingabe neben der Einstellungsdatei; fehlt er, beginnt die Sitzung leer.
    (let [directory (engine.save-directory settings-name false)]
      (set f.repl-history (if directory (frame.read-history (.. directory "repl.history")) [])))))

(fn save [f settings-name]
  "Schreibt die Einstellungen, wenn sich der Text geändert hat (Datei bei Bedarf angelegt)."
  (let [text (frame.format f.settings)
        file (path settings-name true)]
    (when (and file (not= text f.written))
      (let [(ok reason) (write-file file text)]
        (if ok
            (do (set f.written text)
                (set f.settings-failed nil)
                (set f.settings-path file))
            ;; Einmal je Stand melden: save läuft bei jeder Änderung und jedem Ziehen erneut.
            (when (not= f.settings-failed text)
              (set f.settings-failed text)
              (report f (t :app.settings.not_saved {:reason (tostring reason)}))))))))

{: read-file : write-file : report : path : load : save}
