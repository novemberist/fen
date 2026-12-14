;; Vorschau des Materialreiters: überträgt das offene Material auf den Vorschaukörper (Regel und Programm des Graphen,
;; Uhren, Werte und Karten der glb auf einem fremden Körper, Zurücknehmen). Aus editor_material.fnl ausgegliedert
;; (Grenze von 200 lokalen Namen je Lua-Datei). editor_material ruft install beim Laden; seine Helfer kommen über
;; install (deps).
;;
;;   (preview-lib.install {: state : active-entry : message})
;;   (preview-lib.apply-values f)  (preview-lib.release-program f model)
(local engine (require :engine))
(local mt (require :material_text))
(local materials (require :materials))
(local mg (require :material_graph))
(local catalog (require :material_nodes))
(local graph-apply (require :material_apply))
(local preview (require :material_preview))
(local parts-lib (require :editor_material_parts))
(local {: t} (require :lang))

;; Von install gesetzt (editor_material): Zustand, offenes Dokument und Meldezeile. F5 lädt beide Module neu und ruft
;; install wieder.
(local deps {})
(fn state [f] (deps.state f))
(fn active-entry [f] (deps.active-entry f))
(fn message [text] (deps.message text))

;;; Material an das Vorschaumodell (Setzer; nil stellt den Dateistand des Modells wieder her)

(fn body-part [s model]
  "Der Materialname, auf den die Vorschau wirkt: am Modell selbst nur dessen Material, an einem Vorschaukörper alle
  Teile (nil)."
  (when (and s.base (= model s.base.model)) s.base.name))

(fn rule-keys-of [s]
  "Je Vorschaumodell der Stand der Regeln maps/two-sided, den der Materialreiter gesetzt hat (nil: keine)."
  (when (not s.rule-keys) (set s.rule-keys {}))
  ;; Je Vorschaumodell die zuletzt gebauten Regeln (preview.set-rules): Dorthin geht ein gescheiterter Neuaufbau zurück.
  (when (not s.built) (set s.built {}))
  s.rule-keys)

(fn release-program [f model closing-world]
  "Die Materialregel eines Vorschaumodells samt Programm freigeben: Körperwechsel, Tab zu, F5. Danach gilt der Stand als
  nicht angewandt, sodass ein erneutes Öffnen die Regel wieder setzt. Am Modell selbst (Körper „Modell“) stellt die
  Zuordnung der Szene danach ihren Stand wieder her."
  (let [s (state f)
        part (and model (body-part s model))
        had-program (and model (. s.program-keys model))
        rule-keys (rule-keys-of s)
        had-rules (and model (. rule-keys model))]
    (when model
      (when (engine.set-model-rules-live model true)
        (engine.set-model-material-program model part nil)
        ;; Karten und Zweiseitig des Materials zurücknehmen (nil: es gilt wieder die glb); ebenso die Mischart
        ;; als Regel.
        (when had-rules
          (engine.set-model-maps model part nil)
          (engine.set-model-two-sided model part nil)
          (engine.set-model-blend-rule model part nil)))
      (graph-apply.release engine model part (. s.program-keys model))
      (tset s.program-keys model nil)
      (tset s.programs model nil)
      (tset s.built model nil)
      (tset rule-keys model nil)
      (when (= model s.model) (set s.program nil))
      ;; Nach dem Öffnen eines Projekts gehört der Dateileser bereits dem neuen Projekt.
      (when (not closing-world)
        (if part
          ;; Die Zuordnung der Szene setzt ihre Regeln danach selbst und baut einmal um (reapply-part vergisst den
          ;; Stand des Halters samt Karten und Zweiseitig).
          (parts-lib.reapply-part f model part)
          ;; Ein fremder Vorschaukörper (Kugel, Würfel, Tafel) nimmt die Regel erst mit dem Neuaufbau ab; ohne ihn
          ;; bliebe das Programm des Materials am Körper aktiv, obwohl es niemanden mehr hat.
          (when (and (or had-program had-rules) (engine.model-valid? model))
            (engine.rebuild-model model))))))
  true)

(fn apply-rule [f model document]
  "Die Materialregel des Graphen am Vorschaumodell samt Programm, dazu die Regeln `maps` und `surface two-sided`
  (nil nimmt sie zurück, wenn die Zeile oder das Feld entfällt): Der Stand gilt erst nach dem Neuaufbau des
  Modells; nicht während eines Griffzugs (das Programm folgt beim Loslassen). Eine abgelöste Programmfassung
  wird freigegeben, sobald die neue Regel steht (sonst wüchse der Vorrat mit jedem Wert eines color-Knotens). Liefert, ob
  am Modell selbst die anderen Teile folgten."
  (let [s (state f)
        compiled s.compiled
        part (body-part s model)
        maps (materials.map-set document compiled)
        sided (materials.two-sided-of document)
        ;; Tiefenausblenden verlangt die Mischart schon beim Laden; die Regel vor dem Neuaufbau.
        blend compiled.blend-rule
        rules (when (or maps (not= sided nil) blend)
                (mg.signature {:maps (or maps false) :sided (tostring sided) :blend (tostring blend)}))
        wanted (mg.signature {:program compiled.program :maps compiled.maps :rules (or rules false)})
        program-key (graph-apply.program-key compiled)
        rule-keys (rule-keys-of s)]
    (when (not s.entry-group)
      (let [set? (not= nil (or rules (. rule-keys model)))
            wanted-rules {: compiled : maps : sided : blend}
            kinds {:program true :maps set? :sided set? :blend set?}
            previous (. s.program-keys model)
            ;; Vor dem ersten eigenen Neuaufbau steht am Modell selbst der Stand der Szene.
            held (or (and part (. (parts-lib.state f) :holders (.. model "|" part))) {})
            own {:name part :changed (not= wanted (. s.programs model))}]
        (var program nil)
        (set own.set
             (fn []
               (let [(id missing) (preview.set-rules engine model part wanted-rules kinds)]
                 (set program id)
                 missing)))
        (set own.accept
             (fn []
               (set s.program program)
               (tset rule-keys model rules)
               (tset s.programs model wanted)
               (tset s.program-keys model program-key)
               (tset s.built model wanted-rules)
               (when (and previous (not= previous program-key))
                 (graph-apply.release engine model part previous))))
        (set own.back
             (fn []
               (preview.set-rules engine model part (or (. s.built model) held.built) kinds)
               (when (and program-key (not= program-key (or previous held.program-key)))
                 (graph-apply.release engine model part program-key))))
        ;; Am Modell selbst folgen die anderen Teile im selben Neuaufbau, auch wenn nur sie sich geändert haben.
        (if part
            (set own.beside (parts-lib.refresh-beside f model own))
            (preview.build engine model [own]))
        (when (and own.changed (not own.applied))
          (message (t :app.material.rebuild_failed)))
        own.beside))))

(fn apply-clocks [f]
  "Die Uhren des Graphen laufen (kein Satz; Bildknoten sind Karten der Regel)."
  (let [s (state f)
        compiled s.compiled]
    (graph-apply.clocks engine compiled)
    (set s.animated (> (length compiled.clocks) 0))))

;; Ein leeres Material: Es nimmt über die Setzer mit reset den Stand eines Vorschaukörpers zurück.
(local EMPTY-DOCUMENT (values (mt.read-text "material 1")))

(fn reset-body [f model keep]
  "Der Vorschaukörper ohne das Material der Datei: Textur, Faktoren und Karten zurück auf seine Dateiwerte. keep
  nennt je Kanal true, dessen Karte der Aufrufer gleich wieder aus der glb setzt (apply-glb-values): Sie bleibt
  stehen, sonst würde dieselbe Textur bei jeder Fassung des Dokuments frei und neu geladen."
  (let [s (state f)
        part (body-part s model)]
    (materials.apply-properties engine model part EMPTY-DOCUMENT true)
    (materials.apply-surface engine model part EMPTY-DOCUMENT nil true)
    (each [_ channel (ipairs ["color" "normal" "surface" "emission"])]
      (when (not (and keep (. keep channel)))
        (engine.set-model-part-map model part channel nil)))))

(fn map-covered-by-rule? [maps channel]
  "Ob die Karten der Datei (materials.map-set) den Kanal der Engine (color normal surface emission) nennen."
  (case channel
    (where (or :color "color")) (not= nil maps.color)
    (where (or :normal "normal")) (not= nil maps.normal)
    (where (or :surface "surface")) (not= nil (or maps.orm maps.rough maps.metal maps.occlusion))
    (where (or :emission "emission")) (not= nil maps.emission)
    _ false))

(fn glb-map-channels [s document]
  "Die Kanäle, für die die glb eines offenen Materials eine Karte hat (s.maps) und die die Zeile `maps` der Datei nicht
  nennt (sonst gilt die Regel)."
  (let [keep {}
        own (or (materials.map-set document s.compiled) {})]
    (each [_ item (ipairs (or s.maps []))]
      (when (not (map-covered-by-rule? own item.channel)) (tset keep item.channel true)))
    keep))

(fn apply-glb-values [f model]
  "Die Werte und Karten der glb auf einen fremden Vorschaukörper (Kugel, Würfel, Tafel): Am Modell selbst stehen sie
  schon am Teil; die anderen Körper sollen dasselbe Material zeigen. Die Karten kommen als dieselben Bilder (die
  Zeilen der glb im Knoten „Karten“, base.maps), Normale und Oberfläche gepackt wie in der Datei."
  (let [s (state f)
        g s.glb
        part (body-part s model)]
    (when (and s.base g (not= model s.base.model))
      (let [base (. g "surface.base")
            emission (. g "surface.emission")
            specular (. g "specular.color")
            sheen (. g "sheen.color")
            scatter (. g "scatter.color")]
        (engine.set-model-base-color model part (. base 1) (. base 2) (. base 3) (or (. g "surface.opacity") 1))
        ;; Mischart und Schwelle der glb: Die Vorschau zeigt dieselbe Durchsicht wie das Modell.
        (let [blend (. g "surface.blend")]
          (engine.set-model-blend model part (catalog.engine-blend blend))
          (engine.set-model-alpha-cutoff model part (if (= blend "masked") (or (. g "surface.cutoff") 0.5)
                                                        (= blend "dither") :dither
                                                        0)))
        (engine.set-model-emission model part (. emission 1) (. emission 2) (. emission 3))
        (engine.set-model-roughness model part (. g "surface.rough"))
        (engine.set-model-metal model part (. g "surface.metal"))
        (engine.set-model-normal-strength model part (. g "surface.normal"))
        (engine.set-model-occlusion-strength model part (. g "surface.occlusion"))
        (engine.set-model-specular model part (. g "specular.factor") (. specular 1) (. specular 2) (. specular 3))
        (engine.set-model-part-sheen model part (. sheen 1) (. sheen 2) (. sheen 3))
        (engine.set-model-part-scatter model part (. g "scatter.amount") (. scatter 1) (. scatter 2) (. scatter 3))
        (engine.set-model-part-coat model part (. g "coat.strength") (. g "coat.rough"))
        (engine.set-model-part-grain model part (. g "grain.strength") (. g "grain.turn"))
        ;; Was die Zeile `maps` der Datei nennt, gilt über der Karte der glb: Die Regel steht schon am Körper.
        (let [own (or (materials.map-set (or s.effective (?. (active-entry f) :doc :data)) s.compiled) {})]
          (each [_ item (ipairs (or s.maps []))]
            (when (not (map-covered-by-rule? own item.channel))
              (engine.set-model-part-map model part item.channel item.source))))))))

(fn glb-additions [g]
  "Woraus eine nur teilweise genannte Zeile am fremden Vorschaukörper erbt: Streuung, Klarlack und Glanzrichtung der
  glb, in der Form von materials.apply-additions (:scatter [r g b Stärke], :coat [Stärke Rauheit Glanzstärke Drehung
  im Bogenmaß]). Ohne sie nähme der Anwender die Datei des Vorschaukörpers, nicht die glb."
  (let [color (or (. g "scatter.color") [1 1 1])]
    {:scatter [(. color 1) (. color 2) (. color 3) (or (. g "scatter.amount") 0)]
     :coat [(or (. g "coat.strength") 0) (or (. g "coat.rough") 0.05)
            (or (. g "grain.strength") 0) (math.rad (or (. g "grain.turn") 0))]}))

(fn clear-values [f model]
  "Das Material ganz zurücknehmen (Oberfläche getrennt): Regel frei, der Körper wieder ohne die Datei. Dann zeigt die
  Vorschau, was die glb (bzw. die Engine ohne Datei) gibt."
  (release-program f model)
  (reset-body f model))

(fn apply-values [f]
  "Überträgt die Werte des offenen Materials auf das Vorschaumodell; fehlt eine Zeile, gilt die Datei des Modells.
  Die Eigenschaften kommen aus `materials` — derselbe Anwender wie im Spiel —, der Graph folgt dazwischen wie dort.
  Drei Fälle: Oberfläche getrennt (`output surface=false`, die Datei wirkt nicht), glb-Material auf einem fremden
  Körper (erst der Körper ohne Material, dann die Werte und Karten der glb, dann die Abweichungen der Datei), sonst
  die Datei mit reset. Liefert das Modell, wenn dort zugleich alle anderen Teile folgten (refresh-beside)."
  (let [s (state f)
        entry (active-entry f)
        ;; Vorschau und Modell zeigen die Kette (Elternmaterial samt dessen Eltern), die Fläche die Datei selbst.
        document (and entry (or s.effective entry.doc.data))
        model s.model]
    (var beside false)
    (when (and model document)
      (if (mt.output-off? document)
          (clear-values f model)
          (if (and s.base s.glb (not= model s.base.model))
              (do
                ;; Erst die Regel: Ein neuer Programmstand baut das Modell um und nimmt gesetzte Werte mit.
                (apply-rule f model document)
                ;; Karten, die die glb gleich liefert, bleiben stehen: Ein Abräumen dazwischen gäbe ihre Texturen frei
                ;; und lüde sie im selben Schritt neu.
                (reset-body f model (glb-map-channels s document))
                (apply-glb-values f model)
                (materials.apply-properties engine model (body-part s model) document nil s.link)
                (apply-clocks f)
                (materials.apply-surface engine model (body-part s model) document s.compiled nil
                                         (glb-additions s.glb) nil s.link))
              (do
                (set beside (apply-rule f model document))
                ;; An einem fremden Körper gilt das glb-Glied (Mischart, Schwelle, Alpha-Faktor), am Modell selbst
                ;; dessen eigener Stand.
                (let [link (and s.base (not= model s.base.model) s.link)]
                  (materials.apply-properties engine model (body-part s model) document true link)
                  (apply-clocks f)
                  (materials.apply-surface engine model (body-part s model) document s.compiled true nil nil
                                           link)))))
      (and beside model))))

(fn install [given]
  (each [key value (pairs given)] (tset deps key value)))

{: install : release-program : apply-values}
