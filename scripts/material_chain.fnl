;; Das Erbe einer Materialdatei: `parent path=materials/….material`. Eine Datei nennt nur ihre Abweichungen; was sie
;; nicht nennt, kommt vom Elternmaterial, und was auch das nicht nennt, aus der glb. Die Kette glb → Elternmaterial →
;; Abweichungen wird hier zu **einem** Dokument zusammengelegt: je Zeile und Feld gilt das erste Dokument der Kette, das
;; es nennt. Nennt die Datei selbst kein `parent`, ist sie ihre eigene Kette (`merged` ist das Dokument selbst): Ohne
;; `parent` bleibt jedes Bild bitgleich.
;;
;;   (chain.resolve path read)      ; {:documents [eigenes eltern …] :merged dokument :paths […]} oder nil, Grund,
;;                                  ; besuchte Pfade
;;   (chain.mixing merged link)     ; {:blend :domain}: Feld der Kette, sonst das glb-Glied (glb_materials), sonst opaque
;;
;; read ist (fn [projektpfad] dokument | nil, grund); der Aufrufer entscheidet, woher der Text kommt (Platte, offene
;; Fassung im Editor). Ohne Engine. Kreise und ein fehlendes Elternmaterial lehnt resolve ab: Dann gilt die glb
;; (Rückfall).
(local mt (require :material_text))
(local lookup (require :material_lookup))
(local catalog (require :material_nodes))

(local MAX-DEPTH 32)
;; Zeilen des Graphen gehören ganz einem Dokument (dem ersten, das node oder wire nennt): Ein Kabel aus einer anderen
;; Datei zeigte auf Knoten, die es dort nicht gibt. `layout` ist eine Lage im Editor, keine Wirkung; `parent` ist mit
;; der Kette schon abgegolten.
(local GRAPH-LINES {:node true :wire true :bake true :layout true :parent true})

(fn line-unit [line]
  (mt.unit-of line))

(fn add-parts [target line]
  "Nimmt die Felder von line auf, die target noch nicht nennt (target ist das spezifischere Dokument)."
  (each [_ part (ipairs line.parts)]
    (when (and part.key (not (mt.field-of target part.key)))
      (table.insert target.parts {:sep part.sep :raw part.raw :key part.key :value part.value})))
  target)

(fn merge-lines [documents]
  "Die Zeilen der Kette, das spezifischere Dokument zuerst; je Zeile und Feld gewinnt das erste, das es nennt.
  Zeilen mit einem ungültigen Wert (line.bad) gelten nicht, wie beim Anwenden einer einzelnen Datei."
  (let [order []]
    (each [_ document (ipairs documents)]
      (each [_ line (ipairs document.lines)]
        (when (and (= line.kind :line) (not line.bad) (not (. GRAPH-LINES line.name)))
          (table.insert order line))))
    (let [merged [] by-unit {}]
      (each [_ line (ipairs order)]
        (let [unit (line-unit line)
              target (. by-unit unit)]
          (if target
              (add-parts target line)
              (let [fresh {:name line.name :kind :line :key line.key :number line.number
                           :parts (icollect [_ part (ipairs line.parts)]
                                    {:sep part.sep :raw part.raw :key part.key :value part.value})}]
                (tset by-unit unit fresh)
                (table.insert merged fresh)))))
      merged)))

(fn has-graph? [document]
  "Wie material_graph.has-graph?: eine Zeile node oder ein gültiges wire (ein Graph nur aus Kabeln des festen Knotens
  maps hat keine Zeile node)."
  (accumulate [found false _ line (ipairs document.lines) &until found]
    (or (= line.name "node") (and (= line.name "wire") (not line.bad)))))

(fn graph-document [documents]
  "Das erste Dokument der Kette, das einen Graphen nennt (Zeilen node oder wire), sonst nil."
  (accumulate [found nil _ document (ipairs documents) &until found]
    (when (has-graph? document) document)))

;; Graubilder, die neben `orm` nicht wirken (materials.map-set: es gilt orm).
(local GRAY-MAPS ["rough" "metal" "occlusion"])

(fn first-naming [documents field]
  "Das erste Dokument der Kette, dessen gültige Zeile maps field nennt, sonst nil."
  (accumulate [found nil _ document (ipairs documents) &until found]
    (let [line (mt.line-of document "maps")]
      (when (and line (not line.bad) (mt.field-of line field)) document))))

(fn orm-notes [documents]
  "Meldungen, wenn orm und Graubilder aus verschiedenen Dateien der Kette kommen: Es gilt orm wie in
  einer einzelnen Datei; das Graubild wirkt nicht. Innerhalb einer Datei meldet es schon der Leser (material_text
  check-maps). Kanalweise erben (Godot StandardMaterial3D mit Kanalwahl) bräuchte pack: mit Kanalwahl je Quelle in der
  Engine."
  (let [orm (first-naming documents "orm")]
    (if (not orm) []
        (icollect [_ field (ipairs GRAY-MAPS)]
          (let [gray (first-naming documents field)]
            (when (and gray (not= gray orm))
              (.. (tostring gray.name) ": maps " field "= wirkt nicht neben orm aus " (tostring orm.name)
                  "; es gilt orm (ein Graubild wirkt nur ohne orm in der Kette)")))))))

(fn merged-document [documents]
  "Ein Dokument aus der Kette: die zusammengelegten Wertzeilen und der Graph des ersten Dokuments mit einem.
  problems nennt Widersprüche über die Kette (orm-notes)."
  (let [own (. documents 1)
        lines (merge-lines documents)
        graph (graph-document documents)
        notes (orm-notes documents)]
    (when graph
      (each [_ line (ipairs graph.lines)]
        (when (. GRAPH-LINES line.name)
          (when (not= line.name "layout")
            (when (not= line.name "parent") (table.insert lines line))))))
    {:name (or (and own own.name) "material") :version 1 :bom "" :ending "\n"
     :lines lines :problems notes :problem-count (length notes)}))

(fn resolve [path read]
  "Die Kette eines Materials ab path (Projektpfad). Liefert {:documents [eigenes …] :merged dokument :paths [Pfade]}
  oder nil, den Grund (fehlendes Elternmaterial, Kreis, Pfad außerhalb des Projekts, mehr als MAX-DEPTH) und die
  besuchten Projektpfade (normalisiert, samt dem fehlenden oder unlesbaren Glied; ein abgewiesener Pfad außerhalb des
  Projekts steht nicht darin): Wer die Kette überwacht, sieht so auch das Glied, an dem sie scheiterte."
  (let [documents []
        paths []
        visited []
        seen {}]
    (var current (lookup.project-path path))
    (var reason nil)
    (when (not current) (set reason (.. (tostring path) ": Pfad im Projekt erwartet")))
    (while (and current (not reason))
      (if (. seen current)
          (set reason (.. current ": Elternmaterial führt im Kreis"))
          (>= (length documents) MAX-DEPTH)
          (set reason (.. current ": mehr als " MAX-DEPTH " Elternmaterialien"))
          (do
            (tset seen current true)
            (table.insert visited current)
            (let [(document cause) (read current)]
              (if (not document)
                  (set reason (or cause (.. current ": lässt sich nicht lesen")))
                  (do
                    (table.insert documents document)
                    (table.insert paths current)
                    (let [parent (mt.parent-path document)]
                      (if (not parent)
                          (set current nil)
                          (if (not (lookup.project-path parent))
                              (set reason (.. current ": Elternmaterial " parent " liegt außerhalb des Projekts"))
                              (set current (lookup.project-path parent)))))))))))
    ;; Ohne `parent` ist die Datei ihre eigene Kette: Das Dokument gilt unverändert, nicht zusammengelegt (Layout und
    ;; ungültige Zeilen bleiben wie beim Anwenden einer einzelnen Datei). Ohne `parent` bleibt so jedes Bild bitgleich.
    (if reason (values nil reason visited)
        {:documents documents :paths paths
         :merged (if (= (length documents) 1) (. documents 1) (merged-document documents))})))

(fn surface-field [document field]
  "Ein Feld der Zeile surface; eine ungültige Zeile wirkt nicht (wie material_graph.surface-at)."
  (let [line (and document (mt.line-of document "surface"))]
    (when (and line (not line.bad)) (mt.value-at document "surface" field))))

(fn mixing [merged link]
  "Die Mischart, die für das zusammengelegte Dokument merged gilt: das Feld der
  Kette (`surface blend`), sonst die des glb-Glieds link (glb_materials.link-of; die glb ist das unterste Glied), sonst
  opaque (glTF-Vorgabe, wie die Anzeige des Editors). Dazu die Domäne (Feld, sonst surface). Verändert kein Dokument:
  merged ist ohne `parent` das Originaldokument und wird von allen Modellen geteilt."
  (let [own (surface-field merged "blend")
        domain (surface-field merged "domain")]
    {:blend (if (catalog.blend-of own) own
                (and link (catalog.blend-of link.blend)) link.blend
                "opaque")
     :domain (if (catalog.domain-of domain) domain "surface")}))

{: resolve : merged-document : mixing : MAX-DEPTH}
