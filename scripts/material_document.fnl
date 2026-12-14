;; Materialdateien als Dokumente: das Format :material für documents.fnl. Eine Einheit ist der Name einer Zeile
;; (`specular`, `sampler color`). Ohne Engine lauffähig.
;;
;;   (require :material_document)
;;   (local doc (documents.open-file :material path))
;;   (documents.run doc {:do :set-field :line "specular" :field "factor" :value 0.4})
;;   (documents.undo doc)                  ; der Text ist wieder der der Datei, Byte für Byte
;;
;; Ein abgelehnter Befehl ändert nichts.
(local mt (require :material_text))
(local documents (require :documents))

(fn describe [command]
  "Eine Zeile für das Protokoll."
  (.. (tostring command.do) " " (tostring (or command.line command.from ""))
      (if command.field (.. "." command.field) "")
      (if (not= command.value nil)
          (.. "=" (if (= (type command.value) :table) (table.concat command.value ",") (tostring command.value)))
          "")
      (if command.to (.. " -> " command.to) "")
      (if (not= command.old nil) (.. " (vorher " (tostring command.old) ")") "")))

(fn slot [command]
  "Befehle, die einander in einer Gruppe ersetzen (Ziehen eines Reglers)."
  (when (= command.do :set-field)
    (.. (tostring command.line) " " (tostring command.field))))

(fn value [document unit _component field]
  (mt.value-at document unit field))

(fn empty? [document]
  "Ob die Datei nichts trägt: nur die Kopfzeile, keine Zeile, kein Kommentar. Eine Materialdatei nennt Abweichungen von
  der glb; ohne eine ist sie überflüssig, und Speichern entfernt sie (documents.save, :empty?). Ein Kommentar (auch
  hinter der Kopfzeile) oder ein Titel hält sie."
  (not (accumulate [found false _ line (ipairs document.lines) &until found]
         (or (= line.kind :line) (= line.kind :comment)
             ;; Ein Kommentar am Ende der Kopfzeile (`material 1 # …`) steht im Rest der Zeile.
             (and (= line.kind :head) (= (type line.tail) :string) (not= nil (line.tail:find "#" 1 true)))))))

(documents.register-format :material
  {:read (fn [text name] (mt.read-text text name))
   :write mt.write-text
   :commands mt.commands
   : describe : slot : value : empty?})

;; Knotengruppen: dieselben Befehle und derselbe Schreiber, eigene
;; Kopfzeile und Zeilen. Eine Gruppe ohne Knoten ist kein gültiger Stand; sie wird nie als leer verworfen.
(documents.register-format :nodegroup
  {:read (fn [text name] (mt.read-text text name {:format :nodegroup}))
   :write mt.write-text
   :commands mt.commands
   : describe : slot : value
   :empty? (fn [_] false)})

(fn format-of [path]
  "Das Format zu einer Datei nach ihrer Endung, sonst nil."
  (when (= (type path) :string)
    (if (path:find "%.material$") :material
        (path:find "%.nodegroup$") :nodegroup)))

{: format-of : empty?}
