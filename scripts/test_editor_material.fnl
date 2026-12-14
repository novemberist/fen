;; Drehbuch des Materialeditors: ein `.material` öffnen, einen Knoten einfügen und an die Grundfarbe verbinden, einen
;; Wert der Oberfläche ziehen (ein Schritt der Geschichte), die Vorschau folgt, ein falsches Kabel und ein Fehler der
;; Datei werden gemeldet, Speichern schreibt den Text. Ablauf und Ergebniszeile: test_editor_kit.
;;   fen --editor <projekt> --script scripts/test_editor_material.fnl --size 1280 720 --frames 400
;; Das Projekt braucht assets/materials/probe.material (Oberfläche und Ausgang) und broken.material (param ohne Knoten).
(local app (require :editor))
(local session-lib (require :editor_session))
(local material-ui (require :editor_material))
(local insert-lib (require :editor_material_insert))
(local faults (require :editor_material_faults))
(local mg (require :material_graph))
(local app-state (require :editor_app_state))
(local kit (require :test_editor_kit))

(local PROBE "assets/materials/probe.material")
(local BROKEN "assets/materials/broken.material")
(local k (kit.new "editor_material"))
(local check k.check)
(local later k.later)
(local wait-for k.wait-for)
(local idle k.idle)

(fn f [] (app.frame))
(fn m [] (material-ui.state (f)))
(fn active [] (and (app.session) (session-lib.active (app.session))))
(fn active-path [] (let [e (active)] (and e e.path)))
(fn doc-text [] (let [e (active)] (or (and e (session-lib.text e)) "")))
(fn has? [text part] (not= nil (string.find (or text "") part 1 true)))
(fn node-of [id] (?. (m) :surface :model :by-id id))
(fn callback [name] (. app-state.callbacks name))
(fn color-node []
  "Die Kennung des eingefügten Farbknotens aus dem Text, sonst nil."
  (let [e (active)
        graph (and e (mg.read-graph e.doc.data))]
    (accumulate [found nil _ node (ipairs (or (and graph graph.nodes) [])) &until found]
      (when (= node.kind "color") node.id))))
(local file-text k.file-text)

(var program-before nil)
(var depth-before nil)

(fn open [path]
  (later (fn [] (app.open-document path)))
  (wait-for (.. path " offen") (fn [] (and (= (active-path) path) (node-of "surface") (node-of "output"))))
  (idle 10))

(fn build-plan []
  (open PROBE)
  (later (fn []
           (check "Fläche zeigt Oberfläche und Ausgang" (and (node-of "surface") (node-of "output")))
           (check "Vorschau hat eine Ansicht" (not= nil (?. (m) :preview :view)))
           (set program-before (?. (m) :compiled :program))))
  ;; Einfügen wie ein Zug aus der Knotenliste (links der Oberfläche), dann ein Kabel an die Grundfarbe.
  (later (fn [] (insert-lib.add-node-at (f) "color" -170 60 true)))
  (wait-for "Farbknoten im Text und auf der Fläche" (fn [] (let [id (color-node)] (and id (node-of id)))))
  (later (fn []
           ((callback "material-connected") nil {:from {:node (color-node) :port "out"}
                                                  :to {:node "surface" :port "surface.base"}})))
  (wait-for "Kabel an der Grundfarbe" (fn [] (has? (doc-text) (.. "wire " (tostring (color-node)) " surface.base"))))
  (idle 10)
  (later (fn []
           (check "Vorschau übersetzt den neuen Graphen"
                  (not= (?. (m) :compiled :program) program-before))
           (check "kein Fehler am Material" (= nil (. (faults.shown (m)) :material)))))
  ;; Griffzug an der Rauheit: Beginn, zwei Werte, Ende sind ein Schritt der Geschichte.
  (later (fn []
           (set depth-before (session-lib.undo-depth (app.session)))
           (let [cb (callback "material-value")]
             (cb nil {:phase :begin :node "surface" :port "surface.rough"})
             (cb nil {:phase :change :node "surface" :port "surface.rough" :value 0.4})
             (cb nil {:phase :change :node "surface" :port "surface.rough" :value 0.25})
             (cb nil {:phase :end :node "surface" :port "surface.rough"}))))
  (idle 5)
  (later (fn []
           (check "Rauheit im Text" (has? (doc-text) "rough=0.25"))
           (check "Griffzug ist ein Schritt" (= (session-lib.undo-depth (app.session)) (+ depth-before 1)))))
  ;; Ein Kabel, das nicht geht: die Grundfarbe in den Ausgang.
  (later (fn []
           (let [(ok reason) ((callback "material-wire") nil {:from {:node (color-node) :port "out"}
                                                               :to {:node "output" :port "surface"}})]
             (check "falsches Kabel abgewiesen mit Grund" (and (not ok) (= (type reason) :string))))))
  (later (fn [] (check "Speichern gelingt" (app.save))))
  (idle 2)
  (later (fn []
           (let [text (file-text PROBE)]
             (check "Datei trägt Knoten, Kabel und Wert"
                    (and (has? text "node ") (has? text " color") (has? text "surface.base") (has? text "rough=0.25"))))))
  (idle 20)
  ;; Fehler der Datei: Ein Parameter ohne Knoten steht am Material und in der Statuszeile.
  (open BROKEN)
  (idle 10)
  (later (fn []
           (let [shown (faults.shown (m))]
             (check "Fehler am Material gemeldet" (has? (tostring shown.material) "nosuch"))
             (check "Meldungszelle nennt den Fehler" (> (length (or (material-ui.status-reasons (f)) [])) 0)))))
  (open PROBE)
  (idle 30))

(k.plan build-plan)
