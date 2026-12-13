;; Effekte an Entities (Komponente effect): Eine Zeile in der Szene stellt einen fertigen Effekt aus effects.fnl auf,
;; ohne Code im Spielskript. Wie GPUParticles3D bei Godot, Particle System bei Unity und die Niagara-Komponente bei
;; Unreal, aber fertig eingestellt: Feuer und Rauch.
;;
;;   effect kind=fire size=1.2
;;   effect kind=smoke
;;
;; Lage: die der Entity des Knotens (Modell, angehängtes Kind; eine Marke bekommt im Spiel einen unsichtbaren Träger,
;; scenes.holder-needed?); der Effekt folgt ihr im festen Schritt, wenn das Spiel sie bewegt. Im Editor gibt es keinen
;; Träger, dort steht er am Knoten. Gleichmäßige Skalierung des Knotens nimmt size mal, Drehung wirkt nicht.
;; Das Feuerlicht flackert im festen Schritt (entity_scripts.step-always), auch ohne Skript und auch im Editor, damit
;; die Szenenansicht zeigt, was das Spiel zeigt. F6 und scenes.follow-documents behalten einen unveränderten Effekt
;; (seine Partikel fliegen weiter; verglichen wird nur, was die Art liest); ändern sich Felder, Lage oder Entity,
;; endet er und ein neuer entsteht. Er endet mit der Szene (scenes: clear, discard-unused, remember) oder mit der
;; Entity, die ihn trägt (der Schritt sieht sie fort). Weltleeren leert das Register; Quellen und Lichter räumt die
;; Engine dabei selbst ab. Sind die Partikelquellen der Engine erschöpft (MAX_EMITTERS, 512), entsteht kein halber Effekt
;; (effects.whole): nichts, eine Meldung einmal je Lauf (im Editor dazu in Konsole und Statuszeile, take-notice), und
;; je Sekunde ein neuer Versuch, bis genug Quellen frei sind; was der Niederschlag vorgemerkt hat, bleibt ihm.
(local engine (require :engine))
(local entity-scripts (require :entity_scripts))

;; Überlebt F5, nicht das Weltleeren: running in Anlegefolge. Ein Exemplar:
;; {: kind : size : light? : x : y : z : entity : effect : time : gone : at-x : at-y : at-z : waiting : node-name}
;; (effect nil und waiting: es wartet auf Quellen); size ist schon mit
;; der Skalierung malgenommen, x y z die Lage aus der Datei, at-x … der Ort, an dem der Effekt gerade steht (der Entity
;; gefolgt). short-of: ob die Grenze der Quellen in diesem Lauf schon gemeldet ist; notice: Meldung für den Editor.
(local registry (or (rawget _G :__engine-entity-effects)
                    (let [fresh {:running [] :reported {} :short-of false :notice nil}]
                      (rawset _G :__engine-entity-effects fresh)
                      fresh)))

(engine.on-clear :entity-effects
                 (fn []
                   (for [index (length registry.running) 1 -1]
                     (tset (. registry.running index) :gone true)
                     (tset registry.running index nil))))

;; Die Arten mit der Zahl ihrer Partikelquellen (effects.fnl: fire drei, smoke eine).
(local KINDS {:fire 3 :smoke 1})
;; Wie oft ein Effekt, für den Quellen fehlten, erneut versucht wird (Schritte, eine Sekunde; wie der Niederschlag).
(local RETRY 60)

;; effects.fnl bindet scenes ein, scenes dieses Modul: erst beim ersten Effekt laden.
(fn effects [] (require :effects))

;;; Werte aus einem Knoten (glb: Text, .scene: schon Zahl und Wahrheitswert)

(fn property-flag [value]
  "Wahrheitswert einer Eigenschaft: true, false oder nil (fehlt oder ist kein Wahrheitswert)."
  (if (or (= value true) (= value "true")) true
      (or (= value false) (= value "false")) false
      (let [number (tonumber value)]
        (if (= number 1) true
            (= number 0) false
            nil))))

(fn scale-factor [node]
  "Gleichmäßige Skalierung des Knotens als eine Zahl: bei drei gleichen Achsen diese, sonst ihr geometrisches Mittel."
  (let [scale (or node.scale [1 1 1])
        (sx sy sz) (values (math.abs (or (. scale 1) 1)) (math.abs (or (. scale 2) 1)) (math.abs (or (. scale 3) 1)))]
    (if (and (= sx sy) (= sy sz)) sx (^ (* sx sy sz) (/ 1 3)))))

(fn read-settings [node]
  "Die Felder der Komponente aus den Eigenschaften des Knotens, oder nil ohne Komponente. Eine Art, die es nicht gibt
  (nur aus einer glb möglich, eine Szenendatei prüft sie), meldet sich einmal je Art und stellt nichts auf; ein leerer
  Text gilt wie keine Angabe. light zählt nur beim Feuer (sonst nil), damit es bei Rauch nichts neu startet."
  (let [properties (or node.properties {})
        kind properties.effect
        position (or node.position [0 0 0])]
    (when (and kind (not= kind false) (not= kind ""))
      (let [kind (if (= kind true) "fire" (tostring kind))]
        (if (. KINDS kind)
            {: kind
             :size (* (or (tonumber properties.effect-size) 1) (scale-factor node))
             :light? (when (= kind "fire") (not= (property-flag properties.effect-light) false))
             :x (. position 1) :y (. position 2) :z (. position 3)}
            (when (not (. registry.reported kind))
              (tset registry.reported kind true)
              (print (.. "Szene: effect '" kind "' an '" (tostring node.name)
                         "' gibt es nicht (fire, smoke); weitere dieser Art meldet die Engine nicht"))
              nil))))))

(fn same? [it wanted entity]
  "Ob das Exemplar dem Gewünschten gleicht: Art, Größe (mit Skalierung), Licht (nur Feuer), Lage aus der Datei und
  die Entity, an der es hängt."
  (and (= it.kind wanted.kind) (= it.size wanted.size) (= it.light? wanted.light?)
       (= it.x wanted.x) (= it.y wanted.y) (= it.z wanted.z) (= it.entity entity)))

(fn entity-place [entity]
  "Lage einer lebenden Entity aus den Feldern der Engine, oder nil."
  (let [place (and entity (engine.slot entity))]
    (when place
      (values (. engine.position-x place) (. engine.position-y place) (. engine.position-z place)))))

(fn short-of-sources [node]
  "Meldet einmal je Lauf, dass die Partikelquellen der Engine erschöpft sind (Ausgabe; für den Editor dazu notice)."
  (when (not registry.short-of)
    (set registry.short-of true)
    ;; Die Sprachtabelle lädt diese Schicht nicht selbst (sonst hinge jedes Szenenspiel an lang.fnl): Ist sie da
    ;; (Editor, Spiel mit Oberfläche), kommt die Meldung in der Sprache; sonst deutsch wie jede Ausgabe der Engine.
    (let [lang (. package.loaded :lang)
          facts {:name (tostring node.name) :count (accumulate [n 0 _ it (ipairs registry.running)] (if it.effect (+ n 1) n)) :limit (or ((. (effects) :source-limit)) "?")}
          text (if (and lang (lang.has? :entity_effects.no_source))
                   (lang.t :entity_effects.no_source facts)
                   (.. "Effekt an '" facts.name "' nicht aufgestellt: keine Partikelquelle mehr frei (höchstens "
                       facts.limit " je Welt; ein Feuer braucht 3, Rauch 1; es stehen " facts.count
                       " Effekte). Weitere meldet die Engine nicht einzeln."))]
      (set registry.notice text)
      (print text))))

(fn make [wanted x y z node]
  "Stellt den Effekt in der Engine auf (effects.fnl), an x y z, ganz oder gar nicht (effects.whole: fehlt eine Quelle,
  gehen die angelegten samt Licht wieder fort; nach dem ersten Mangel fragt es vorher nach freien Quellen, weil die
  Engine je abgewiesener Quelle eine Zeile schreibt). Ohne Quellen meldet es einmal je Lauf und liefert nil."
  (let [fx (effects)
        {: kind : size} wanted
        effect (fx.whole :entity-effects (. KINDS kind)
                         (fn [] (if (= kind "fire") (fx.fire x y z size (when (not wanted.light?) {:light false}))
                                    (fx.smoke x y z size))))]
    (when (not effect) (short-of-sources node))
    effect))

(fn detach [it]
  "Beendet den Effekt eines Exemplars (was schon fliegt, lebt zu Ende) und nimmt es aus dem Register."
  (when (and it (not it.gone))
    (set it.gone true)
    (when it.effect ((. (require :scenes) :release) it.effect))
    (for [index (length registry.running) 1 -1]
      (when (= (. registry.running index) it) (table.remove registry.running index)))))

(fn settle [before node entity]
  "Der Effekt eines Knotens beim Aufstellen, F6 oder follow: before (das vorhandene Exemplar oder nil) bleibt, wenn
  Felder und Lage gleich sind; sonst endet es und ein neues entsteht. Liefert das Exemplar oder nil."
  (let [wanted (read-settings node)
        before (and before (not before.gone) before)]
    (if (and before wanted (same? before wanted entity))
        before
        (do
          (when before (detach before))
          (when wanted
            (let [it wanted
                  (ex ey ez) (entity-place entity)
                  ;; An einer Entity: dort, wo sie steht (beim Aufstellen die Lage der Datei, nach F6 auch ein Ort,
                  ;; an den das Spiel sie gebracht hat); sonst die Lage des Knotens.
                  (x y z) (if ex (values ex ey ez) (values it.x it.y it.z))
                  effect (make wanted x y z node)]
              ;; Ohne Quellen wartet das Exemplar (waiting: Schritte bis zum nächsten Versuch, wie der Niederschlag);
              ;; der Schritt legt es an, sobald genug frei sind. So entsteht es auch bei F6 nicht doppelt.
              (set it.entity entity)
              (set it.time 0)
              (set it.at-x x) (set it.at-y y) (set it.at-z z)
              (set it.effect effect)
              (set it.waiting (when (not effect) RETRY))
              (set it.node-name node.name)
              (table.insert registry.running it)
              it))))))

(fn step [dt]
  "Ein Schritt: Ein Effekt an einer Entity folgt ihr, wenn sie sich bewegt hat; das Licht jedes Feuers flackert mit
  seiner eigenen Zeit; ein Effekt, dessen Entity fort ist, endet."
  (when (> (length registry.running) 0)
    (let [fx (effects)]
      (for [index (length registry.running) 1 -1]
        (let [it (. registry.running index)]
          (if (and it.entity (not (engine.alive? it.entity)))
              (detach it)
              (not it.effect)
              (do
                (set it.waiting (- (or it.waiting RETRY) 1))
                (when (<= it.waiting 0)
                  (set it.effect (make it it.at-x it.at-y it.at-z {:name it.node-name}))
                  (set it.waiting (when (not it.effect) RETRY))))
              (do
                (when it.entity
                  (let [(x y z) (entity-place it.entity)]
                    (when (and x (or (not= x it.at-x) (not= y it.at-y) (not= z it.at-z)))
                      (set it.at-x x) (set it.at-y y) (set it.at-z z)
                      (fx.place-effect it.effect x y z))))
                (when (and it.effect it.effect.light)
                  (set it.time (+ it.time dt))
                  (fx.flicker it.effect it.time)))))))))

(entity-scripts.step-always :entity-effects step)

(fn running [] "Die laufenden Exemplare in Anlegefolge (für Prüfungen und den Abzug)." registry.running)

(fn take-notice []
  "Die Meldung zur Grenze der Quellen, einmal (der Editor zeigt sie in Konsole und Statuszeile), sonst nil."
  (let [text registry.notice]
    (set registry.notice nil)
    text))

{: settle : detach : step : running : take-notice}
