;; Ort der Fehler im Materialreiter: an welchem Knoten, an welchem Kabel und welche am Material. Fläche der Wurzel,
;; Fläche einer Ebene und Inspektor lesen nur das.
(local SEPARATOR "\n")

(fn of [errors]
  "Fehler der Übersetzung für die sichtbare Ebene → {:by-node :by-wire :material}. Grenzen des Materials und Fehler ohne
  Ort stehen am Material, ein Fehler mit Kabel nur am Kabel (auch wenn er einen Knoten nennt), der Rest am Knoten.
  Derselbe Satz steht am Material einmal. Mehrere Gründe eines Knotens stehen als Zeilen; ein Kabel trägt den ersten."
  (let [by-node {}
        by-wire {}]
    (var material nil)
    (local said {})
    (fn joined [text reason] (if text (.. text SEPARATOR reason) reason))
    (each [_ item (ipairs (or errors []))]
      (if (or (= item.scope :material) (not (or item.wire item.node)))
          (when (not (. said item.reason))
            (tset said item.reason true)
            (set material (joined material item.reason)))
          item.wire
          (when (not (. by-wire item.wire)) (tset by-wire item.wire item.reason))
          (tset by-node item.node (joined (. by-node item.node) item.reason))))
    {: by-node : by-wire : material}))

(fn shown [s]
  "Die Fehler der gezeigten Ebene eines Reiters: in einer Gruppe out.level, sonst das Material."
  (let [compiled s.compiled]
    (of (and compiled (. (or compiled.level compiled) :errors)))))

(fn notes-by-wire [s]
  "Hinweise der gezeigten Ebene je Kabel (out.notes, etwa Kamera an der Maske): kein Fehler, das Kabel trägt den
  ersten gedämpft (Kabelgründe stehen am Kabel)."
  (let [compiled s.compiled
        by-wire {}]
    (each [_ item (ipairs (or (and compiled (. (or compiled.level compiled) :notes)) []))]
      (when (and item.wire (not (. by-wire item.wire))) (tset by-wire item.wire item.reason)))
    by-wire))

(fn root-reasons [s]
  "Die verschiedenen Gründe der Wurzel eines Reiters (nicht der gezeigten Ebene) in fester Folge."
  (let [said {} reasons []]
    (each [_ item (ipairs (or (?. s :compiled :errors) []))]
      (when (not (. said item.reason))
        (tset said item.reason true)
        (table.insert reasons item.reason)))
    (table.sort reasons)
    reasons))

{: of : shown : notes-by-wire : root-reasons}
