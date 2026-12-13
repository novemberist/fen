;; Meldungen der mitgelieferten Komponenten (Mover, Item, Npc, PlayerFigure) an einer Stelle:
;; Eine Meldung zu einer Zeile einer Szenendatei nennt „datei:zeile: “ und kommt einmal je Zeile und Lauf; ohne Zeile
;; (glb-Knoten, Aufruf aus dem Code) einmal je Art und Lauf, mit dem Zusatz, dass weitere nicht einzeln kommen. Wie
;; Godot, Unity und Unreal Warnungen an den Knoten der Datei hängen, die sie auslöst. Ohne Engine (nur print).
;;
;;   (local notes (require :component_notes))
;;   (let [where (notes.where-of node instance :Mover)]                ; "scenes/a.scene:12" oder nil
;;     (notes.note :twice where "Mover an 'Tür'" "zwei Mover an einer Entity …"))
;;
;; Der Wortlaut nach dem Kopf bleibt Sache der Komponente (Drehbücher lesen ihn mit grep). Überlebt F5 nicht absichtlich:
;; Ein Neuladen meldet neu; Weltleeren meldet nicht neu (eine Szene, die zweimal aufgestellt wird, meldet einmal).
(local told {})

(fn where-of [node instance type-name]
  "„datei:zeile“ der Zeile type-name eines Knotens aus einer Szenendatei (node.games, instance.path), sonst nil."
  (var line nil)
  (each [_ game (ipairs (or (and node node.games) [])) &until line]
    (when (= game.name type-name) (set line game.line)))
  (when (and line instance (= (type instance.path) :string)) (.. instance.path ":" line)))

(fn note [kind where head text]
  "Druckt die Meldung kind einmal: mit where (Datei:Zeile) einmal je Zeile, ohne einmal je kind. head nennt die
  Komponente und die Entity („Mover an 'Tür'“). Liefert true, wenn gedruckt wurde."
  (let [key (if where (.. kind " " where) kind)]
    (when (not (. told key))
      (tset told key true)
      (print (if where
                 (.. where ": " head ": " text)
                 (.. head ": " text " (weitere nennt die Engine nicht einzeln)")))
      (io.flush)
      true)))

{: where-of : note}
