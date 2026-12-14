;; „In Knotengruppe umwandeln“ (Strg+G): Vorprüfung am übersetzten Ergebnis, Datei, Befehle, Wahl, Meldung. Was aus
;; der Auswahl wird, rechnet material_group_cut.
;; Geht es nicht, ändern sich weder Dokument noch Platte, und der Grund steht in der Statuszeile.
;;
;;   (convert.install {…})      ; Helfer aus editor_material (beim Laden)
;;   (convert.run f)            ; wandelt die gewählten Knoten der gezeigten Ebene um; true, wenn es gelang
(local engine (require :engine))
(local graph (require :ui_widgets_graph))
(local graph-model (require :ui_graph_model))
(local session-lib (require :editor_session))
(local documents (require :documents))
(local mt (require :material_text))
(local mg (require :material_graph))
(local cut (require :material_group_cut))
(local lookup (require :material_lookup))
(local base-lib (require :editor_material_base))
(local compiler (require :editor_material_compile))
(local nodegroups (require :editor_material_nodegroups))
(local inspector-ui (require :editor_material_inspector))
(local new (require :editor_project_new))
(local new-ui (require :editor_new))
(local {: t} (require :lang))

(local deps {})
(fn install [given] (each [key value (pairs given)] (tset deps key value)))

;; Mehr Schalter ergäben über 16 Stellungen und werden abgewiesen.
(local MAX-SWITCHES 4)
(local MAX-NAME 60)
(local MAX-TRIES 100)
;; Was zwei Übersetzungen gemeinsam haben müssen, damit das Bild dasselbe ist; die Bilder ohne den Knotennamen.
(local FIELDS [:program :maps :lowered :alpha :standard :sway :params :param-list :clocks :scene-depth :blend-rule
               :surface-wires :tinted :switches :quiet])

;;; Vorprüfung

(fn part-of [out field]
  (let [value (. out field)]
    (if (or (= value nil) (and (= (type value) :table) (= nil (next value)))) "-" (mg.signature value))))

(fn images-of [out]
  (table.concat (icollect [_ image (ipairs (or out.images []))] (.. image.name " " (tostring image.channel))) "|"))

(fn error-count [out layer]
  (let [part (if (= layer :root) out out.level)]
    (length (or (and part part.errors) []))))

(fn difference [before after]
  "Warum die Übersetzung nachher nicht die von vorher ist, sonst nil: mehr Fehler an Wurzel oder Ebene, dann das erste
  ungleiche Feld."
  (if (or (> (error-count after :root) (error-count before :root)) (> (error-count after :level) (error-count before :level)))
      (or (compiler.new-error (compiler.error-keys before) after nil) "errors")
      (not= (images-of before) (images-of after)) "images"
      (accumulate [found nil _ field (ipairs FIELDS) &until found]
        (when (not= (part-of before field) (part-of after field)) field))))

(fn unequal [reason] (t :app.material.convert.unequal {:reason (tostring reason)}))

(fn problem-of [f s entry before changed path group]
  "Vergleicht vorher und nachher: die unveränderte wirksame Wurzel (beim Kind die Kette vor der Übernahme), jede Stellung
  der Schalter, in einer Gruppe dazu das Hüllmaterial je Ausgang. before und changed sind neu gelesen. nil oder der Grund."
  (let [read (base-lib.group-reader f)
        read-after (fn [wanted] (if (= wanted path) group (read wanted)))
        first (compiler.trial f s entry before read {:exact true})
        names (or first.switches [])
        compare (fn [options]
                  (set options.exact true)
                  (difference (compiler.trial f s entry before read options)
                              (compiler.trial f s entry changed read-after options)))]
    (if (> (length names) MAX-SWITCHES) (t :app.material.convert.switches)
        (do
          (var reason (difference first (compiler.trial f s entry changed read-after {:exact true})))
          (when (> (length names) 0)
            (for [mask 0 (- (^ 2 (length names)) 1) &until reason]
              (set reason (compare {:switch-state (collect [index name (ipairs names)]
                                             name (= 1 (% (math.floor (/ mask (^ 2 (- index 1)))) 2)))}))))
          (when (= entry.doc.format :nodegroup)
            (let [own (lookup.project-path entry.path)]
              (each [_ output (ipairs (nodegroups.outputs-of before)) &until reason]
                (set reason (compare {:hull (nodegroups.hull-document own output)})))))
          (when reason (unequal reason))))))

(fn refusal [why]
  "Der Grund von cut.plan als Text."
  (let [name {:name why.name}]
    (case why.why
      :empty (t :app.material.convert.empty)
      :bad (t :app.material.convert.bad name)
      :gap (t (if why.fixed :app.material.convert.gap_fixed :app.material.convert.gap) name)
      :kind (t :app.material.convert.kind name)
      _ (t :app.material.convert.seed name))))

(fn prepare [f s entry path ids spots]
  "Der geprüfte Schnitt für genau diesen Pfad und der Plan (Kopie des Dokuments), der ihn ausführt; sonst nil und der
  Grund. Verglichen wird, was der Leser aus beiden Texten macht, nie die Kopie selbst: Deren Marken sind von vorher, und
  was sich nicht lesen lässt (Zeilen, Zeilenlänge, Bytes), wird abgewiesen."
  (let [format entry.doc.format
        read (fn [doc limits] (mt.read-text (documents.text doc) entry.path {: format : limits}))
        failed (fn [reason] (t :app.material.convert.failed {:reason (tostring reason)}))
        (before cause) (read entry.doc)
        copy (compiler.plan entry)
        stuck (if before (deps.plan-structure f copy) cause)
        ;; Zwischen Übernahme und Schnitt darf der Text zu groß sein; es zählt der endgültige.
        (whole broken) (when (not stuck) (read copy.doc {:bytes math.huge :line math.huge :lines math.huge}))]
    (if (or stuck (not whole)) (values nil (failed (or stuck broken)))
        (let [(plan why) (cut.plan whole ids (base-lib.group-reader f) path spots)]
          (if (not plan) (values nil (refusal why))
              (let [refused (compiler.try-all copy plan.commands)
                    (group garbled) (mt.read-text plan.text path {:format :nodegroup})
                    (changed unreadable) (read copy.doc)
                    reason (if refused (unequal refused)
                               (not group) (unequal garbled)
                               (> group.problem-count 0) (unequal (. group.problems 1))
                               (not changed) (failed unreadable)
                               (problem-of f s entry before changed path group))]
                (if reason (values nil reason) (values plan copy))))))))

;;; Name der neuen Datei

(fn named-paths [s entry root]
  "Die Pfade, die Dokument, Wurzel und Übersetzung nennen, auch fehlende: Bekäme die neue Datei so einen Namen, würde ein
  fremder Aufruf wirksam."
  (let [named {}]
    (fn add [path] (let [clean (lookup.project-path (or path ""))] (when clean (tset named clean true))))
    (each [_ document (ipairs [entry.doc.data root.doc.data s.effective])]
      (each [_ reference (ipairs (mt.references document))] (add reference.path)))
    (each [_ path (ipairs (or (?. s :compiled :groups) []))] (add path))
    named))

(fn stem-of [s entry ids]
  "Vorschlag aus dem Titel des ersten Knotens, der mitgeht; leer, wenn er nichts hergibt."
  (let [document (if (= entry.doc.format :material) s.effective entry.doc.data)
        title (accumulate [found nil _ id (ipairs ids) &until found]
                (let [line (mt.line-of document (.. "node " id))]
                  (when (and line (not (cut.stays? line))) (?. s :surface :model :by-id id :title))))
        stem (new.prefab-name (or title "") "")]
    (pick-values 1 (: (stem:sub 1 MAX-NAME) :gsub "-+$" ""))))

(fn free-path [f stem named]
  "Der erste freie Pfad unter materials/groups. Frei heißt: nicht auf der Platte, kein Dokument (auch verborgen: ein Aufruf
  läse dessen Text) und von niemandem genannt."
  (var number 1)
  (var path nil)
  (while (not path)
    (let [name (if (= stem "") (.. "group" number) (= number 1) stem (.. stem "-" number))
          candidate (new.path-of :nodegroup nil name)]
      (set number (+ number 1))
      (when (not (or (new-ui.exists? candidate) (session-lib.find-entry f.session candidate)
                     (documents.document-at candidate) (. named candidate)))
        (set path candidate))))
  path)

;;; Umwandeln

(fn apply-plan [f copy made]
  "Der geprüfte Plan als ein Schritt der Geschichte: Lehnt das Dokument wider Erwarten ab, ist die Datei wieder fort. Die Datei gehört nicht zum Schritt: Strg+Z nimmt nur das Dokument zurück. nil oder der
  Grund."
  (let [refused (deps.carry-out f copy (t :app.material.group_nodes))]
    (when refused (new-ui.discard-created made))
    refused))

(fn convert-nodes [f s entry root ids]
  "Pfad wählen, prüfen, genau diese Datei anlegen, Befehle. Kommt beim Anlegen jemand zuvor, beginnt der nächste Name mit
  einer neuen Vorprüfung. Liefert Plan und Pfad oder nil und den Grund."
  (let [spots (collect [_ id (ipairs ids)]
                (let [node (. s.surface.model.by-id id)]
                  (values id [(math.floor (+ node.x 0.5)) (math.floor (+ node.y 0.5))])))
        named (named-paths s entry root)
        stem (stem-of s entry ids)
        failed (fn [reason] (t :app.material.convert.failed {:reason (tostring reason)}))]
    (var done nil)
    (var at nil)
    (var problem nil)
    (for [_ 1 MAX-TRIES &until (or done problem)]
      (let [path (free-path f stem named)
            (plan found) (prepare f s entry path ids spots)]
        (if (not plan) (set problem found)
            (let [(made reason taken?) (new-ui.create-only path plan.text)]
              (if made
                  (let [refused (apply-plan f found made)]
                    (if refused (set problem (failed refused))
                        (do (set done plan) (set at path))))
                  (not taken?) (set problem (failed reason)))))))
    (if done (values done at)
        (values nil (or problem (failed stem))))))

(fn blocked [f s entry]
  "Warum jetzt nichts umgewandelt werden kann, sonst nil."
  (if (not (engine.workspace-directory)) (t :app.material.convert.no_project)
      ;; Eine Gruppe außerhalb des Projekts ruft niemand über einen Projektpfad: Die Vorprüfung sähe sie nicht.
      (and (= entry.doc.format :nodegroup) (not (lookup.project-path entry.path))) (t :app.material.convert.no_project)
      (or (graph.gesture s.surface) (and entry.doc.group (not entry.text-owner))) (t :app.material.convert.drag)))

(fn run [f]
  (let [s (deps.state f)
        entry (deps.active-entry f)
        root (deps.root-entry f)]
    ;; Nur die Fläche, die gerade dieses Dokument zeigt (nach einem Reiterwechsel baut sie erst der nächste Schritt).
    (when (and entry s.surface (= s.doc entry.doc))
      (when (and (not= s.revision entry.doc.revision) (not entry.doc.group)) (deps.follow-document f))
      (let [problem (blocked f s entry)
            (plan found) (if problem (values nil problem)
                             (convert-nodes f s entry root (graph-model.selected-nodes s.surface.model)))]
        (if (not plan) (do (deps.message found) false)
            (do
              (new-ui.refresh-project f)
              (set s.selected plan.call)
              (graph.select s.surface plan.call)
              (inspector-ui.update-inspector f)
              (deps.message (if (> (length plan.skipped) 0)
                                (t :app.material.convert.done_without {:path found :names (table.concat plan.skipped ", ")})
                                (t :app.material.convert.done {:path found})))
              true))))))

{: install : run}
