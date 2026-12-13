;; Baum mit Suchfilter als Daten: Knoten mit Tiefe, Aufklappen, Filtern nach Text, Auswahl und Tastenschritte. Ohne
;; Zeichnen, ohne Engine. Tasten kommen als Namen, der Stil ist die Angabe `hierarchy`, und die Kleinschreibung steht
;; einmal im Knoten statt bei jeder Neuberechnung.
;;
;; Ohne Suchtext zeigt der Baum alles, was nicht unter einem zugeklappten Knoten liegt. Mit Suchtext zeigt ein
;; flacher Baum (hierarchy aus) nur Treffer; ein hierarchischer Baum zeigt zusätzlich die Vorfahren der Treffer und
;; alle Kinder eines Treffers, und Auf- oder Zuklappen gilt nur für die Suche (das gespeicherte expanded bleibt).
(import-macros {: mutable-struct} :types-macros)

(mutable-struct TreeNode [id label lower depth expanded enabled])
(mutable-struct TreeModel [nodes visible selected first query hierarchy parents matches collapsed])

(fn tree-node [id label depth expanded enabled keywords]
  "keywords: weitere Wörter, die die Suche findet, ohne dass sie in der Zeile stehen."
  (TreeNode id label (if keywords (.. (label:lower) "\n" (keywords:lower)) (label:lower)) (or depth 0) (= expanded true)
            (not= enabled false)))

(fn tree-expanded? [model index]
  (if (and model.hierarchy (not= model.query ""))
      (not (. model.collapsed (. model.nodes index)))
      (. model.nodes index :expanded)))

(fn tree-branch? [model index]
  (let [following (. model.nodes (+ index 1))]
    (and following (> following.depth (. model.nodes index :depth)))))

(fn tree-rebuild [model]
  "visible neu aufstellen (Zeilennummern der gezeigten Knoten in Folge)."
  (for [i (length model.visible) 1 -1]
    (tset model.visible i nil))
  (let [hierarchical (and model.hierarchy (not= model.query ""))]
    (when hierarchical
      ;; Eltern und Treffer; ein Treffer schließt alle Kinder ein.
      (var parent 0)
      (each [index node (ipairs model.nodes)]
        (while (and (> parent 0) (>= (. model.nodes parent :depth) node.depth))
          (set parent (. model.parents parent)))
        (tset model.parents index parent)
        (tset model.matches index (or (and (> parent 0) (. model.matches parent))
                                      (not= (string.find node.lower model.query 1 true) nil)))
        (set parent index))
      ;; Die Wege zu den Treffern bleiben sichtbar, ohne das gespeicherte Aufklappen zu ändern.
      (for [index (length model.nodes) 1 -1]
        (let [up (. model.parents index)]
          (when (and (. model.matches index) (> up 0))
            (tset model.matches up true)))))
    (var collapsed nil)
    (each [index node (ipairs model.nodes)]
      (when (and collapsed (<= node.depth collapsed)) (set collapsed nil))
      (let [shown (if (= model.query "") (not collapsed)
                      hierarchical (and (not collapsed) (. model.matches index))
                      (not= (string.find node.lower model.query 1 true) nil))]
        (when shown (table.insert model.visible index)))
      (when (and (not collapsed) (not (tree-expanded? model index)))
        (set collapsed node.depth))))
  (set model.first (math.max 0 (math.min model.first (- (length model.visible) 1)))))

(fn tree-expand [model index expanded]
  "Knoten index auf- oder zuklappen (während einer Suche im hierarchischen Baum nur für die Suche) und visible
  neu aufstellen."
  (if (and model.hierarchy (not= model.query ""))
      (tset model.collapsed (. model.nodes index) (not expanded))
      (set (. model.nodes index :expanded) expanded))
  (tree-rebuild model))

(fn tree-model [nodes selected hierarchy]
  "Baum über nodes (Liste von TreeNode in Anzeigefolge); selected: gewählte Zeile (Vorgabe 1); hierarchy: ob die
  Suche die Vorfahren und Kinder der Treffer zeigt."
  (let [model (TreeModel nodes [] (or selected 1) 0 "" (= hierarchy true) [] [] {})]
    (tree-rebuild model)
    model))

(fn tree-filter [model query]
  "Suchtext setzen (Groß-/Kleinschreibung gleich); baut nur neu, wenn er sich geändert hat. Liefert, ob neu gebaut
  wurde."
  (let [normalized (query:lower)]
    (when (not= normalized model.query)
      (each [node _ (pairs model.collapsed)]
        (tset model.collapsed node nil))
      (set model.query normalized)
      (set model.first 0)
      (tree-rebuild model)
      true)))

(fn tree-position [model]
  "Stelle der gewählten Zeile in visible (0: nicht sichtbar)."
  (var position 0)
  (each [i index (ipairs model.visible)]
    (when (= index model.selected) (set position i)))
  position)

(fn tree-move [model action page]
  "Taste auf den Baum. action: :up :down :home :end :page-up :page-down (Auswahl in visible), :left (zuklappen,
  sonst zum Elternknoten), :right (aufklappen, sonst zum ersten Kind), :toggle (Aufklappen umschalten). page: Zeilen
  je Seite. Liefert die gewählte Zeile; die oberste sichtbare Zeile (first) folgt."
  (let [node (. model.nodes model.selected)]
    (when node
      (let [count (length model.visible)]
        (var position (tree-position model))
        (if (or (= action :up) (= action :down) (= action :home) (= action :end) (= action :page-up)
                (= action :page-down))
            (do (set position (if (= action :home) 1
                                  (= action :end) count
                                  (= action :up) (math.max 1 (- position 1))
                                  (= action :page-up) (math.max 1 (- position page))
                                  (= action :page-down) (math.min count (+ position page))
                                  (math.min count (+ position 1))))
                (when (. model.visible position) (set model.selected (. model.visible position))))
            (= action :left)
            (if (and (tree-expanded? model model.selected) (tree-branch? model model.selected))
                (tree-expand model model.selected false)
                (do (var parent (- model.selected 1))
                    (while (and (> parent 0) (>= (. model.nodes parent :depth) node.depth))
                      (set parent (- parent 1)))
                    (when (> parent 0) (set model.selected parent))))
            (= action :right)
            (when (tree-branch? model model.selected)
              (if (not (tree-expanded? model model.selected))
                  (tree-expand model model.selected true)
                  (set model.selected (+ model.selected 1))))
            (= action :toggle)
            (when (tree-branch? model model.selected)
              (tree-expand model model.selected (not (tree-expanded? model model.selected)))))
        (set position (tree-position model))
        (let [rows (math.max 1 page)]
          (when (> position 0)
            (when (< position (+ model.first 1)) (set model.first (- position 1)))
            (when (> position (+ model.first rows)) (set model.first (- position rows))))))))
  model.selected)

{: TreeNode : TreeModel : tree-node : tree-model : tree-rebuild : tree-filter : tree-expanded? : tree-expand
 : tree-branch? : tree-position : tree-move}
