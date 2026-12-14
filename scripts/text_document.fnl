;; Format :text des Dokumentmodells: ein Text ohne Schema, etwa ein Fennelskript im Editor. Das Dokument hält den
;; ganzen Text; jeder Befehl ändert ihn über das Journal, Rückgängig gibt ihn Byte für Byte zurück.
;; Zwei Befehle:
;;   {:do :replace :from n :to m :text "…"}  ersetzt die Bytes [from, m) (ab 0, wie text_selection.fnl)
;;   {:do :set :text "…"}                    setzt den ganzen Text (etwa „Alle ersetzen“)
;; Tippen läuft in einer offenen Gruppe mit `replace`: Der Befehl trägt den Slot "text", ein neuer ersetzt den
;; vorigen, und die ganze Tippfolge ist ein Schritt der Geschichte. Ohne Engine lauffähig.
(local journal (require :journal))
(local documents (require :documents))

(fn read [text name]
  "Liest einen Text; name dient nur der Meldung."
  (if (= (type text) :string)
      {:text text :name name}
      (values nil (.. (tostring name) ": kein Text"))))

(fn write [data]
  data.text)

(fn offset [value fallback low high]
  "Eine ganze Zahl von low bis high; sonst fallback (dann nil, wenn fallback selbst nil ist)."
  (if (and (= (type value) :number) (= value (math.floor value)) (>= value low) (<= value high))
      value
      fallback))

(fn replace-command [data command]
  "Ersetzt [from, to) durch command.text. Die Angaben sind Bytepositionen ab 0 (to einschließlich ausgeschlossen)."
  (let [text data.text
        size (length text)
        from (offset command.from nil 0 size)
        to (offset command.to nil 0 size)]
    (if (or (not from) (not to)) (values nil "Byteposition fehlt")
        (> from to) (values nil "Bereich verdreht")
        (not= (type command.text) :string) (values nil "Ersatztext fehlt")
        (do
          (journal.put data :text (.. (text:sub 1 from) command.text (text:sub (+ to 1))))
          ["text"]))))

(fn set-command [data command]
  (if (not= (type command.text) :string)
      (values nil "Text fehlt")
      (do
        (journal.put data :text command.text)
        ["text"])))

(fn describe [command]
  (if (= command.do :set)
      (.. "Text gesetzt (" (tostring (length (or command.text ""))) " Bytes)")
      (.. "ersetzt " (tostring (- (or command.to 0) (or command.from 0))) " Bytes durch "
          (tostring (length (or command.text ""))) " Bytes")))

(fn slot [command]
  "Nur replace ersetzt in einer offenen Gruppe den vorigen Tippschritt; set ist ein eigener Schritt."
  (when (= command.do :replace) "text"))

(local format {:read read :write write :describe describe :slot slot
               :commands {:replace replace-command :set set-command}})

(documents.register-format :text format)

{: format : replace-command : set-command : describe : slot}
