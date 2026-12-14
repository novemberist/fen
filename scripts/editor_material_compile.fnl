;; Der Übersetzungsstand des Materialreiters und private Befehlsproben für Kabel und Ablegen.
(local engine (require :engine))
(local base (require :editor_material_base))
(local chain (require :material_chain))
(local groups (require :material_groups))
(local mg (require :material_graph))
(local mt (require :material_text))
(local session (require :editor_session))
(local documents (require :documents))
(local lookup (require :material_lookup))
(local {: t} (require :lang))
(local cut (require :material_group_cut))

(fn compile [document read link level size previews]
  (let [options (chain.mixing document link)]
    (set options.level level)
    (set options.previews previews)
    (set options.size size)
    (groups.compile document read options)))

(fn topology [document]
  "Die für Knoten, Leitungen und Anschlüsse wirksame Struktur. Auch eine fehlende Gruppe unterscheidet sich von einer leeren."
  (when document
    (let [parts []]
      (each [_ line (ipairs document.lines)]
        (if (= line.name "node")
            (do (table.insert parts (.. "node " (tostring line.key) " " (tostring line.node-kind) (if line.bad " !" "")))
                (each [_ part (ipairs line.parts)]
                  (when (or (and (= part.key "name") (not= line.node-kind "nodegroup"))
                            (and (= line.node-kind "nodegroup") (= part.key "path"))
                            (and (= line.node-kind "group-input")
                                 (or (= part.key "type") (= part.key "min") (= part.key "max"))))
                    (table.insert parts part.raw))))
            (= line.name "wire") (table.insert parts line.text)
            (or (= line.name "surface") (= line.name "output") (= line.name "maps"))
            (each [_ part (ipairs line.parts)]
              (when (and part.key (or (not= line.name "surface")
                                      (= part.key "domain") (= part.key "blend") (= part.key "shading")))
                (table.insert parts (.. line.name " " part.raw))))))
      (table.concat parts "\n"))))

(fn trial [f s entry document read options]
  "Eine Probe der Wurzel ersetzt das Kind in seiner Elternkette. In einer Ebene sehen alle Aufrufe die Probekopie, wie die
  Fläche sie danach liest: über den Text (dort gilt ein ungültiges Kabel wieder, wenn es seinen Knoten inzwischen gibt).
  options: :switch-state Stellung der Schalter, :hull Hüllmaterial statt der wirksamen Wurzel, :exact mit der Bildgröße
  der Datei."
  (let [reader (or read (base.group-reader f))
        given (or options {})
        size (when (not given.exact) 2)
        root (fn [base-document] (if given.switch-state (cut.with-switches base-document given.switch-state) base-document))]
    (if (= entry.doc.format :nodegroup)
        (let [path (lookup.project-path entry.path)
              ;; Ein Plan nennt den Knoten, der danach gewählt ist: Das Hüllmaterial zeigt dann vielleicht seinen
              ;; Ausgang.
              selected (or entry.selects s.selected)
              (own cause) (mt.read-text (mt.write-text document) path {:format :nodegroup})
              wrapped (fn [wanted] (if (= wanted path) (values own cause) (reader wanted)))]
          (if given.hull (compile given.hull wrapped nil nil size)
              (compile (root ((. (require :editor_material_nodegroups) :context-with) f s path document selected))
                       wrapped s.link s.level-prefix size)))
        (let [merged (base.effective f entry.path document)]
          ;; Bei einer defekten Kette zeigt die Vorschau das Modellglied. Für die Befehlsprobe muss
          ;; der lokale Graph trotzdem übersetzt werden, auch nach dem Einsetzen der neuen Leitung.
          (compile (root (or merged document)) reader s.link nil size)))))

(fn error-key [layer item]
  ;; Eine Grenze des Materials steht an keinem Knoten; hier zählt ihr Verursacher samt Weg durch die Gruppen.
  (mg.signature [layer (or item.wire false) (or item.node item.owner false) (.. (or item.owner-trace "") item.reason)]))

(fn error-keys [out]
  (let [keys {} errors []]
    (each [_ layer (ipairs [:root :level])]
      (let [part (if (= layer :root) out out.level)]
        (each [_ item (ipairs (or (and part part.errors) []))]
          (tset keys (error-key layer item) true)
          (table.insert errors item))))
    (values keys errors)))

(fn new-error [before out to]
  (let [at (or out.level out)
        wire (and to (accumulate [found nil _ item (ipairs at.errors) &until found]
                       (when (= item.wire to) item.reason)))]
    (or wire
        (accumulate [found nil _ layer (ipairs [:level :root]) &until found]
          (let [part (if (= layer :root) out out.level)]
            (accumulate [reason nil _ item (ipairs (or (and part part.errors) [])) &until reason]
              (when (not (. before (error-key layer item))) item.reason)))))))

(fn adoption [f path document]
  "Befehle zur ersten Strukturänderung eines Kinds. Vorprüfung und Geschichte verwenden dieselben Zeilen."
  (when (and (= document.format :material) (mt.parent-path document) (not (mg.has-graph? document)))
    (let [(merged chain) (base.effective f path document)
          source (and merged (accumulate [found nil index item (ipairs chain.documents) &until found]
                               (when (and (> index 1) (mg.has-graph? item)) item)))]
      (when source
        (let [own-layout (mt.line-of document "layout")
              ;; Ein ungültiges eigenes Kabel (line.bad) wirkt nicht und hält das gültige Kabel des Elternmaterials
              ;; auf demselben Ziel nicht auf: Es fällt in derselben Gruppe.
              stale (icollect [_ line (ipairs source.lines)]
                      (let [own (and (= line.name "wire") line.key (mt.line-of document (mt.unit-of line)))]
                        (when (and own own.bad) {:do :disconnect :to line.key})))

              lines (icollect [_ line (ipairs source.lines)]
                      (when (and (= line.kind :line)
                                 (or (= line.name "node") (= line.name "wire") (= line.name "bake")
                                     (= line.name "layout"))
                                 (let [own (mt.line-of document (mt.unit-of line))]
                                   (or (not own) (and (= line.name "wire") own.bad))))
                        line))
              ;; Lagen des Elternmaterials, die der eigenen Zeile layout fehlen (je Feld, Byte für Byte der Wert).
              fields (let [parent-layout (and own-layout (mt.line-of source "layout"))]
                       (icollect [_ part (ipairs (or (and parent-layout parent-layout.parts) []))]
                         ;; Nur gültige Lagen (zwei Zahlen); ein kaputtes Feld des Elternmaterials fällt weg, statt
                         ;; die Übernahme scheitern zu lassen.
                         (let [value (and part.key (mt.value-at source "layout" part.key))]
                           (when (and (= (type value) :table) (= (length value) 2)
                                      (= (type (. value 1)) :number) (= (type (. value 2)) :number)
                                      (= nil (mt.value-at document "layout" part.key)))
                             {:do :set-field :line "layout" :field part.key :value part.value}))))
              commands stale]
          (table.insert commands {:do :adopt-lines : lines})
          (each [_ command (ipairs fields)] (table.insert commands command))
          commands)))))

(fn plan [entry]
  "Ein Plan: eine Kopie des Dokuments von entry (documents.copy), an der eine Befehlsfolge ganz läuft, bevor sie das
  Dokument ändert. Am Dokument selbst ließe schon der Abbruch der Gruppe Revision (auch die der Sitzung),
  Änderungsmarken und Protokoll verändert zurück. Wie ein Eintrag zu lesen (:path, :doc)."
  (let [doc (documents.copy entry.doc)]
    (documents.begin-group doc)
    {:path entry.path : doc :entry entry :steps []}))

(fn try [plan command replace]
  "Führt einen Befehl am Plan aus und merkt ihn; liefert wie documents.run nil und den Grund, wenn er nicht geht."
  (let [(units reason) ((if replace documents.replace documents.run) plan.doc command)]
    (if units (table.insert plan.steps {: command : replace}))
    (values units reason)))

(fn try-all [plan commands replace]
  "Führt commands am Plan aus; liefert nil oder den Grund des ersten abgelehnten."
  (accumulate [refused nil _ command (ipairs commands) &until refused]
    (let [(units reason) (try plan command replace)]
      (when (not units) (tostring reason)))))

(fn try-adoption [f plan]
  "Die Übernahme des Graphen vom Elternmaterial, wenn sie fällig ist; liefert nil oder den Grund der Ablehnung."
  (let [commands (adoption f plan.path plan.doc.data)]
    (when commands
      (set plan.adopted true)
      (try-all plan commands))))

(fn carry-out [s plan label]
  "Die Schritte des Plans am Dokument, ein Schritt der Geschichte. nil oder der Grund: Lehnt das Dokument wider
  Erwarten ab, nimmt die Gruppe alles zurück. Ist am Dokument schon eine Gruppe offen (nach dem Schließen eines
  Farbwählers), läuft darin nur ein einzelner Befehl ohne Endprüfung mit (Entf bei gehaltenem Wertzug): Er ändert alles
  oder nichts. Alles andere wird vorab abgewiesen, denn der Abbruch nähme deren Vorleistung mit. Nichts wird erneut
  entschieden, außer das Dokument trägt danach einen anderen Text als die Kopie (ein abweichender Schreibbefehl): Dann
  gilt die Endprüfung plan.check an ihm selbst."
  (session.settle s :begin-group)
  (let [entry plan.entry
        joins (and entry.doc.group (= 1 (length plan.steps)) (not (. plan.steps 1 :replace)) (not plan.check))]
    (if joins
        (let [(units reason) (session.run s entry (. plan.steps 1 :command))]
          (when (not units) (tostring reason)))
        entry.doc.group
        (t :app.material.change_open {:path entry.path})
        (let [_ (session.begin-group s entry label)
              refused (accumulate [refused nil _ step (ipairs plan.steps) &until refused]
                        (let [(units reason) ((if step.replace session.replace session.run) s entry step.command)]
                          (when (not units) (tostring reason))))
              refused (or refused
                          (when (and plan.check (not= (session.text entry) (documents.text plan.doc)))
                            (plan.check entry.doc.data)))]
          (if refused (session.cancel-group s entry) (session.end-group s entry))
          refused))))

(fn faults-before [f s entry read]
  "Die Fehler am Stand von entry, bevor das Kabel liegt; ein Plan rechnet sie je Stand einmal."
  (if (and entry.before (= entry.before-revision entry.doc.revision)) entry.before
      (let [before (error-keys (trial f s entry entry.doc.data read))]
        (when entry.steps
          (set entry.before before)
          (set entry.before-revision entry.doc.revision))
        before)))

(fn check-wire [f s entry commands to]
  "Ob das Kabel am Stand von entry (Eintrag oder Plan) geht: true und die Übersetzung danach, sonst false und der Grund."
  (let [read (base.group-reader f)
        before (faults-before f s entry read)
        trial-plan (plan entry)
        refused (or (try-adoption f trial-plan) (try-all trial-plan commands))
        out (when (not refused) (trial f s entry trial-plan.doc.data read))
        reason (or refused (new-error before out to))]
    (if reason (values false reason) (values true out))))

{: compile : adoption : plan : try : try-all : try-adoption : carry-out : topology :mixing chain.mixing : trial : error-keys : new-error
 : faults-before : check-wire}
