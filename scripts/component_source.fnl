;; Quellen einer Skriptkomponente für die Fokusansicht. Aus der Laufzeit kommen die Datei der
;; `component`-Erklärung (schema.source) und die Methoden auf ihren Typ (types.methods); gelesen werden die
;; Fennel-Dateien, die Bereiche berechnet component_focus_model.fnl. Im Entwicklungsmodus nennen die Quellen bereits
;; die .fnl-Datei; im Auslieferungsprofil die übersetzte .lua unter build/ — hier wird sie auf ihre .fnl zurückgeführt.
;; Die Zeile aus der Laufzeit dient nur der Wahl unter gleichnamigen Methoden, keine Zusage über Auslieferungsläufe.
;;
;;   (local source (require :component_source))
;;   (local record (source.of :Player))        ; oder "Player"
;;   record.declaration record.methods record.helpers record.references record.parts
;;
;; Einmal je Öffnen der Ansicht, nicht je Schritt.
(local engine (require :engine))
(local types (require :types))
(local ct (require :component_types))
(local documents (require :documents))
(local model (require :component_focus_model))

(fn strip [source]
  (if (and (= (type source) :string) (= (source:sub 1 1) "@")) (source:sub 2) source))

(fn translated [path]
  "Der Pfad der Fennel-Quelle zu einer Datei, die die Laufzeit nennt."
  (let [path (strip (or path ""))
        (engine-name) (path:match "^build/scripts/(.+)%.lua$")
        (game name) (path:match "^build/games/([^/]+)/scripts/(.+)%.lua$")
        (application name) (path:match "^build/applications/([^/]+)/scripts/(.+)%.lua$")
        (convert name) (path:match "^build/games/([^/]+)/convert/(.+)%.lua$")]
    (if engine-name (.. "scripts/" engine-name ".fnl")
        game (.. "games/" game "/scripts/" name ".fnl")
        application (.. "applications/" application "/scripts/" name ".fnl")
        convert (.. "games/" convert "/convert/" name ".fnl")
        path)))

(fn open-text [file]
  (let [handle (io.open file "rb")]
    (when handle
      (let [text (handle:read "*a")]
        (handle:close)
        text))))

(fn read-path [path]
  "Der Text einer Datei. Ein offenes Dokument hat Vorrang (ungespeicherte Änderungen der Fokusansicht); sonst die
  Platte, ohne sie über engine.asset-file (Spiel vor Engine). Ein geschlossenes, nur für das Rückgängig gehaltenes
  Dokument (doc.detached, auch nach „Verwerfen“) gilt nicht; dann zählt die Platte."
  (let [doc (documents.document-at path)
        open-doc (and doc (not doc.detached) doc)]
    (or (and open-doc (documents.text open-doc))
        (open-text path)
        (let [(ok resolved) (pcall engine.asset-file path)]
          (when (and ok resolved (not= resolved path)) (open-text resolved))))))

(fn method-list [name]
  "Die Methoden auf diesen Typ aus der Laufzeit: {:generic :file :line}."
  (let [result []]
    (each [_ entry (ipairs (types.methods))]
      (var found false)
      (each [_ type-name (ipairs entry.types) &until found]
        (when (= type-name name) (set found true)))
      (when found
        (let [file (translated entry.source)]
          (when (and file (> (length file) 0))
            (table.insert result {:generic entry.generic :file file :line entry.line})))))
    result))

(fn of [what file]
  "Die Quellen einer Skriptkomponente: Analyse aus component_focus_model, dazu Laufzeitmethoden; nil und der Grund,
  wenn es keine Skriptkomponente ist (etwa eine Komponente der Engine aus api/components.json). file (freiwillig) liest
  eine andere Datei als die, in der die Laufzeit die Erklärung sah (etwa eine Arbeitskopie für Drehbücher)."
  (let [schema (ct.schema-of what)]
    (if (not schema)
        (values nil (.. (tostring what) ": keine Skriptkomponente (nur (component …) aus einem Skript hat Quellen)"))
        (let [name schema.name
              file (or file (translated schema.source))
              text (and file (> (length file) 0) (read-path file))]
          (if (not text)
              (values nil (.. (tostring file) ": nicht lesbar"))
              (let [methods (method-list name)
                    texts {file text}]
                (each [_ entry (ipairs methods)]
                  (when (and entry.file (not (. texts entry.file)))
                    (let [other (read-path entry.file)]
                      (when other (tset texts entry.file other)))))
                (let [(analysis reason) (model.analyze {:name name :file file :texts texts
                                                        :methods methods})]
                  (if analysis analysis (values nil reason)))))))))

(fn methods-of [what]
  "Nur die Methoden auf diesen Typ (für Drehbücher und Werkzeuge)."
  (let [schema (ct.schema-of what)]
    (and schema (method-list schema.name))))

{: of : methods-of : translated : read-path}
