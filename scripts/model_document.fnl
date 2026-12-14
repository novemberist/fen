;; Modelldateien als Dokumente: das Format :model für documents.fnl. Eine Einheit ist der Name einer Zeile (`detail`,
;; `rounding`). Ohne Engine lauffähig.
;;
;;   (require :model_document)
;;   (local doc (documents.open :model "model 1\n" "assets/models/kiste.model"))
;;   (documents.run doc {:do :set-field :line "rounding" :field "strength" :value 0.8})
;;   (documents.run doc {:do :reset-field :line "rounding" :field "on"})   ; nimmt die Zeile heraus
;;
;; Befehle und Felder: model_text.fnl. Ein Stand ohne Zeile und Kommentar ist leer (:empty?): Speichern
;; entfernt dann die Datei, statt eine leere zu schreiben (wie beim glb-Material).
(local mt (require :model_text))
(local documents (require :documents))

(fn describe [command]
  (.. (tostring command.do) " " (tostring command.line)
      (if command.field (.. "." command.field) "")
      (if (not= command.value nil) (.. "=" (tostring command.value)) "")
      (if (not= command.old nil) (.. " (vorher " (tostring command.old) ")") "")))

(fn slot [command]
  (when (= command.do :set-field)
    (.. (tostring command.line) " " (tostring command.field))))

(fn source-of [component]
  "Der Pfad einer Quelle aus dem Namen ihrer Einheit clips <Pfad>."
  (let [text (tostring (or component ""))]
    (when (= (text:sub 1 6) "clips ") (text:sub 7))))

(fn value [document unit component field]
  ;; Der Inspektor nennt die Zeile als Komponente; die Einheit ist das Modell. Eine Ablaufquelle ist ihre eigene
  ;; Einheit (clips <Pfad>), weil clips mehrfach stehen darf.
  (let [from (source-of component)]
    (if from
        (mt.clips-value-at document from field)
        (mt.value-at document (or component unit) field))))

(documents.register-format :model
  {:read (fn [text name] (mt.read-text text name))
   :write mt.write-text
   :commands mt.commands
   :empty? mt.empty?
   : describe : slot : value})

(fn format-of [path]
  (when (and (= (type path) :string) (path:find "%.model$")) :model))

{: format-of}
