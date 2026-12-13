;; Knoten „Karten“ und Absenken von `sample` zur Teilkarte, für material_graph.fnl; ohne Engine.
;;
;; Der Knoten „Karten“ heißt in der Datei `maps` (reservierter Name wie `surface`, ohne Zeile `node`): Er steht für die
;; Teilkarten, die gelten (Zeile `maps`, Elternmaterial, glb), und hat je Kanal einen Ausgang (Unreal: Ausgänge einer
;; TextureSample, Godot: ein Feld je Kanal im StandardMaterial3D). Ein Kabel aus einem Ausgang liest die Teilkarte live
;; (`map k`, Op 30, zählt nicht gegen die Abtastungen):
;;   color     map 0, rgb (sRGB dekodiert wie die Engine)     alpha     map 0, w
;;   normal    map 1 · 2 − 1 (Tangentenraum −1..1)              occlusion map 2, x
;;   rough     map 2, y                                        metal     map 2, z
;;   emission  map 5
;; Ein Kabel ohne Rechnen in den passenden Eingang der Oberfläche (maps.color → surface.base, maps.alpha →
;; surface.opacity oder mask, maps.normal → normal, rough → rough, metal → metal, emission → emission) ist der
;; Standardweg der Engine: kein Programm, der Wert der Oberfläche bleibt Faktor (`standard-wire?`).
;;
;; Absenken: Ein `sample` ohne Rechnen (UV frei, Ziel direkt Grundfarbe, Eigenleuchten oder Normale) wird zur Teilkarte:
;; Eintrag in die Regel `maps` (out.lowered), kein Programm. Ebenso ein Bildknoten (Farbbild einer Rampe an Grundfarbe
;; oder Eigenleuchten, bump an der Normale; Name recipe:… statt Pfad). Nur, wo das Bild dem Programmweg bitgleich ist:
;; Das Programm ersetzt den Eingang ganz, die Teilkarte rechnet Bild × Faktor; darum nennt die Datei den Faktor nicht
;; oder als 1 (materials.apply-surface setzt ihn dann auf 1, auch gegen die glb), und für ein sample an der Farbe liest
;; die Mischart kein Alpha (das Programm setzt Alpha 1; ein Farbbild eines Bildknotens hat Alpha 255 und sinkt auch
;; dann). Nie, wenn ein Kabel denselben Kanal aus maps liest (Sperre: color und alpha sperren die Farbe, normal die
;; Normale, emission das Eigenleuchten; sonst läse maps.color das abgesenkte Bild). Graubilder (Rauheit, Metall,
;; Zahlenbilder) bleiben Programm: Eine gepackte Karte ersetzte die ganze Oberflächenkarte der glb (Metall und Rauheit),
;; und ob die glb eine hat, weiß erst das geladene Modell.
(local mt (require :material_text))
(local catalog (require :material_nodes))

(local ID "maps")

(local OUTPUTS catalog.MAPS-OUTPUTS)

;; Der Knoten im Graphen der Übersetzung (read-graph legt ihn an, sobald ein Kabel aus maps kommt).
(local SPEC {:kind ID :class :live :inputs [] :fields [] :outputs OUTPUTS :maps true})

;; Ausgang → Eingänge der Oberfläche, an denen er der Standardweg ist.
(local STANDARD {"color" {"base" true} "alpha" {"opacity" true "mask" true} "normal" {"normal" true}
                 "rough" {"rough" true} "metal" {"metal" true} "emission" {"emission" true}})

;; Ausgang → Kanal der Teilkarte, den ein Kabel aus ihm liest (Sperre beim Absenken).
(local LOCKS {"color" "color" "alpha" "color" "normal" "normal" "emission" "emission"})

(fn output? [port]
  (accumulate [found false _ output (ipairs OUTPUTS) &until found] (= output.id port)))

(fn standard-wire? [line]
  "Ob eine Zeile `wire` den Ausgang eines Kanals ohne Rechnen in seinen Eingang der Oberfläche führt (Standardweg)."
  (let [target (and line line.key (line.key:match "^surface%.(.+)$"))
        ports (and target (= line.from ID) (. STANDARD (or line.from-port "color")))]
    (and ports (= true (. ports target)))))

(fn program-value [state port push push-const]
  "Der Wert eines Ausgangs im Programm (Anweisungen über push/push-const der Übersetzung)."
  (case port
    "alpha" (push state :swizzle ID [(push state :map ID [] 0)] [:w :w :w :w])
    "normal" (let [at (push state :map ID [] 1)]
               (push state :sub ID [(push state :mul ID [at (push-const state ID 2 2 2 1)]) (push-const state ID 1 1 1 0)]))
    "occlusion" (push state :swizzle ID [(push state :map ID [] 2)] [:x :x :x 1])
    "rough" (push state :swizzle ID [(push state :map ID [] 2)] [:y :y :y 1])
    "metal" (push state :swizzle ID [(push state :map ID [] 2)] [:z :z :z 1])
    "emission" (push state :map ID [] 5)
    _ (push state :map ID [] 0)))

(fn virtual-node []
  {:id ID :kind ID :spec SPEC :line {:parts []} :number nil})

(fn add-node [graph]
  "Legt den Knoten maps im Graphen an, wenn ein gültiges Kabel aus ihm kommt; sonst nichts."
  (when (and (not (. graph.by-id ID)) (accumulate [any false _ line (pairs graph.wires)] (or any (= line.from ID))))
    (let [node (virtual-node)]
      (table.insert graph.nodes node)
      (tset graph.by-id ID node))))

;;; Absenken

(fn consumers [graph id]
  "Die Kabel aus dem Knoten id."
  (icollect [_ line (ipairs graph.wire-list)] (when (and (= line.from id) (= line (. graph.wires line.key))) line)))

(fn target-port [line] (line.key:match "^surface%.(.+)$"))

(fn channel-for [space port]
  "Der Kanal der Zeile maps für ein Bild im Farbraum space am Eingang port der Oberfläche, sonst nil."
  (if (and (= space "color") (= port "base")) "color"
      (and (= space "color") (= port "emission")) "emission"
      (and (= space "normal") (= port "normal")) "normal"
      nil))

(fn one? [value]
  "Ob ein Faktor der Datei fehlt oder 1 ist (Zahl oder drei Zahlen)."
  (if (= value nil) true
      (= (type value) :number) (= value 1)
      (= (type value) :table) (and (= (. value 1) 1) (= (. value 2) 1) (= (. value 3) 1))
      false))

(fn surface-at [document field]
  "Ein Feld der Zeile surface; eine ungültige Zeile wirkt nicht (wie material_graph.surface-at)."
  (let [line (mt.line-of document "surface")]
    (when (and line (not line.bad)) (mt.value-at document "surface" field))))

(fn same-as-program? [document channel alpha-read]
  "Ob die Teilkarte dem Programmweg bitgleich ist: Faktor der Datei fehlt oder ist 1; die Farbe nur ohne gelesenes Alpha."
  (case channel
    "color" (and (one? (surface-at document "base")) (not alpha-read))
    "emission" (one? (surface-at document "emission"))
    "normal" (one? (surface-at document "normal"))
    _ false))

(fn locked [graph standard-lines]
  "Die Kanäle der Teilkarten, die ein Kabel aus maps liest ({Kanal → true}), auch über den Standardweg."
  (let [found {}
        lock (fn [line] (let [channel (. LOCKS (or line.from-port "color"))] (when channel (tset found channel true))))]
    (each [_ line (pairs graph.wires)] (when (= line.from ID) (lock line)))
    (each [_ line (ipairs (or standard-lines []))] (lock line))
    found))

(fn coordinate-free? [graph node field-value]
  "Ob ein Bildknoten an der UV des Teils gelesen wird: kein Kabel an vector und scale, scale 1 (sonst liest das
  Programm woanders, die Teilkarte nicht)."
  (and (not (. graph.wires (.. node.id ".vector"))) (not (. graph.wires (.. node.id ".scale")))
       (let [scale (field-value node "scale")] (or (= scale nil) (= scale 1)))))

(fn lower [graph document field-value sample-path options]
  "Senkt jedes `sample` und jeden Bildknoten ohne Rechnen zur Teilkarte ab: entfernt ihre Kabel aus graph.wires und
  liefert {Kanal → Pfad oder Bildname} und die abgesenkten Bildknoten {Knoten → true}. options: :allowed (nil: alle)
  die Kanäle, die abgesenkt werden dürfen; :alpha-read die Mischart liest Alpha (ein sample an der Farbe bleibt dann
  Programm); :decal die wirksame Domäne ist decal (Feld der Datei, sonst die geerbte des Aufrufers); :image-of
  (fn [node] → {:name :channel} des Bildknotens oder nil); :locked die gesperrten Kanäle (locked)."
  (let [lowered {}
        images {}
        {: allowed : alpha-read : image-of} options
        locks (or options.locked {})
        ;; Ohne Angabe die Domäne der Datei.
        decal (if (= options.decal nil) (= (surface-at document "domain") "decal") options.decal)]
    ;; Ein Decal hat keine Teilkarten: Es liest sein Bild nur über das Programm. Auch ein geerbtes (nicht nur das Feld
    ;; der Datei; sonst würden Normale und Eigenleuchten trotzdem abgesenkt).
    (each [_ node (ipairs graph.nodes)]
      (let [image (and (not decal) image-of (image-of node))
            sample (and (not decal) (= node.kind "sample") (not node.bad) (not (. graph.wires (.. node.id ".uv"))))]
        (when (or sample (and image (not= image.channel "value") (coordinate-free? graph node field-value)))
          (let [path (if image image.name (sample-path node))
                space (if image image.channel (field-value node "space"))
                lines (consumers graph node.id)
                channels (icollect [_ line (ipairs lines)] (let [port (target-port line)] (and port (channel-for space port))))]
            (when (and (= (type path) :string) (> (length path) 0) (> (length lines) 0)
                       (= (length channels) (length lines))
                       (accumulate [all true _ channel (ipairs channels)]
                         (and all (= nil (. lowered channel)) (not (. locks channel))
                              (or (= allowed nil) (= true (. allowed channel)))
                              (same-as-program? document channel (and sample alpha-read)))))
              (each [_ channel (ipairs channels)] (tset lowered channel path))
              (when image (tset images node.id true))
              (each [_ line (ipairs lines)] (tset graph.wires line.key nil)))))))
    (values lowered images)))

{: ID : OUTPUTS : SPEC : STANDARD : output? : standard-wire? : program-value : add-node : virtual-node : locked : lower}
