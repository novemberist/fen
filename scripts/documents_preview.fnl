;; Zielstand eines ganzen Verlaufsschritts. Daten, Befehle und Journale gehören zusammen zur Kopie.
(local documents (require :documents))

(fn after [doc stack move]
  (if doc.group (values nil "erst die offene Gruppe schließen oder abbrechen")
      (let [copy (documents.copy-step doc stack)
            (units reason) (move copy)]
        (if units copy.data (values nil reason)))))

(fn after-undo [doc]
  "Liefert die Daten nach Rückgängig oder nil und den Grund. Das Dokument bleibt unberührt."
  (after doc :history documents.undo))

(fn after-redo [doc]
  "Liefert die Daten nach Wiederholen oder nil und den Grund des abgewiesenen Schritts."
  (after doc :future documents.redo))

{: after-undo : after-redo}
