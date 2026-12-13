;; Beschreibungen prüfen und einmalig in native Eigenschaften übertragen. Kein Layout in Lua.
(local engine (require :engine))
(local modes {:free true :stack true :line true :grid true :anchor true :scroll true})
(local aliases {:screen :stack :row :line :column :line :spacer :free})
(local aligns {:start true :center true :end true :fill true})
(local anchors {:top-left [0 0] :top [0.5 0] :top-right [1 0]
                :left [0 0.5] :center [0.5 0.5] :right [1 0.5]
                :bottom-left [0 1] :bottom [0.5 1] :bottom-right [1 1]})
(local known {:layout true :width true :height true :min-width true :min-height true :max-width true :max-height true
              :grow true :margin true :padding true :gap true :dir true :wrap true :align-x true :align-y true
              :align true :justify true :anchor true :offset-x true :offset-y true :hidden true :columns true :scroll true
              :clip true
              ;; Drehung eines Textelements um 90°.
              :rotation true})
(local rotations {:none true :ccw true :cw true})

(fn finite? [value]
  (and (= (type value) :number) (= value value) (<= (math.abs value) 1e12)))
(fn nonnegative? [value] (and (finite? value) (>= value 0)))
(fn edges [value]
  (if (= (type value) :number) (values value value value value)
      (= (length value) 2) (values (. value 1) (. value 2) (. value 1) (. value 2))
      (values (. value 1) (. value 2) (. value 3) (. value 4))))
(fn check-vector [value sizes nonnegative]
  (assert (= (type value) :table) "ui: Zahlenliste erwartet")
  (assert (. sizes (length value)) "ui: falsche Länge der Zahlenliste")
  (each [_ v (ipairs value)]
    (assert (and (finite? v) (or (not nonnegative) (>= v 0))) "ui: ungültiges Maß")))

(fn validate [props]
  (each [_ key (ipairs [:width :height :min-width :min-height :max-width :max-height :grow])]
    (when (not= (. props key) nil) (assert (nonnegative? (. props key)) (.. "ui: ungültiges " key))))
  (each [_ key (ipairs [:offset-x :offset-y])]
    (when (not= (. props key) nil) (assert (finite? (. props key)) "ui: ungültiger Versatz")))
  (each [_ key (ipairs [:margin :padding :gap])]
    (let [v (. props key)]
      (when (not= v nil)
        (if (= (type v) :number) (assert (nonnegative? v) "ui: negativer Abstand")
            (if (= key :gap) (check-vector v {2 true} true) (check-vector v {2 true 4 true} true))))))
  (each [_ key (ipairs [:hidden :wrap :clip])]
    (when (not= (. props key) nil) (assert (= (type (. props key)) :boolean) "ui: Wahrheitswert erwartet")))
  (each [_ key (ipairs [:align-x :align-y :align])]
    (when (. props key) (assert (. aligns (. props key)) "ui: unbekannte Ausrichtung")))
  (when props.justify (assert (or (= props.justify :between) (and (. aligns props.justify) (not= props.justify :fill)))
                             "ui: unbekannte Verteilung"))
  (when props.layout (assert (. modes props.layout) "ui: unbekanntes Layout"))
  (when props.dir (assert (or (= props.dir :row) (= props.dir :column)) "ui: dir muss row oder column sein"))
  (when props.anchor (assert (. anchors props.anchor) "ui: unbekannter Anker"))
  (when props.scroll (check-vector props.scroll {2 true} true))
  (when props.rotation
    (assert (. rotations props.rotation) "ui: rotation muss :none, :ccw oder :cw sein")
    (when (and props.wrap (not= props.rotation :none))
      (assert false "ui: rotation und wrap schließen sich aus (ein gedrehter Text bricht nicht um)")))
  (when props.columns
    (assert (and (= (type props.columns) :table) (> (length props.columns) 0) (<= (length props.columns) 1024))
            "ui: 1 bis 1024 Spalten erforderlich")
    (each [_ spec (ipairs props.columns)]
      (assert (or (nonnegative? spec) (= spec :auto) (= spec :grow)
                  (and (= (type spec) :table) (nonnegative? spec.grow) (> spec.grow 0)))
              "ui: ungültige Spalte"))))

;; Kopie beim Laden: Das gemeinsame Orakel und Beschreibungen dürfen mehrfach verwendet werden. originals (freiwillig)
;; merkt zu jeder Kopie die Beschreibung, aus der sie entstand; ui_source_text findet darüber die Kennungen wieder.
(fn normalize [tree seen originals]
  (assert (= (type tree) :table) "ui: Beschreibung als Tabelle erforderlich")
  (assert (not (. seen tree)) "ui: Kreis oder mehrfach verwendete Beschreibung")
  (tset seen tree true)
  (let [kind (. tree 1)
        second (. tree 2)
        has-props (and (= (type second) :table) (= (. second 1) nil))
        props {}
        result []]
    (when has-props (each [k v (pairs second)] (tset props k v)))
    (var mode (. aliases kind))
    (when (and (. modes kind) (not= kind :free)) (set mode kind))
    (if mode
        (do
          (tset result 1 :free)
          (when (not props.layout) (set props.layout mode)))
        (tset result 1 kind))
    (when (= kind :row) (set props.dir :row))
    (when (= kind :column) (set props.dir :column))
    (when (and (= kind :spacer) (not (or props.width props.height props.grow))) (set props.grow 1))
    (tset result 2 props)
    (when originals (tset originals result tree))
    (for [i (if has-props 3 2) (length tree)] (table.insert result (normalize (. tree i) seen originals)))
    result))

(fn apply [id p]
  (when p.layout (engine.set-element-layout id p.layout))
  (when (or p.width p.height) (engine.set-element-size id p.width p.height))
  (when (or p.min-width p.min-height) (engine.set-element-min-size id p.min-width p.min-height))
  (when (or p.max-width p.max-height) (engine.set-element-max-size id p.max-width p.max-height))
  (when p.grow (engine.set-element-grow id p.grow))
  (when p.margin (engine.set-element-margin id (edges p.margin)))
  (when p.padding (engine.set-element-padding id (edges p.padding)))
  (when p.gap
    (if (= (type p.gap) :number) (engine.set-element-gap id p.gap p.gap)
        (engine.set-element-gap id (. p.gap 1) (. p.gap 2))))
  (when p.dir (engine.set-element-direction id p.dir))
  (when (not= p.wrap nil) (engine.set-element-wrap id p.wrap))
  (when (or p.align-x p.align-y) (engine.set-element-align id p.align-x p.align-y))
  (when p.align (engine.set-element-cross-align id p.align))
  (when p.justify (engine.set-element-justify id p.justify))
  (when p.anchor (engine.set-element-anchor id (table.unpack (. anchors p.anchor))))
  (when (or p.offset-x p.offset-y) (engine.set-element-offset id (or p.offset-x 0) (or p.offset-y 0)))
  (when (not= p.hidden nil) (engine.set-element-hidden id p.hidden))
  (when (not= p.clip nil) (engine.set-element-clip id p.clip))
  (when p.columns (engine.set-element-columns id p.columns))
  ;; Drehung um 90°; die Maße des Elements sind danach Breite und Höhe vertauscht.
  (when p.rotation (engine.set-element-rotation id p.rotation)))

{: known : validate : normalize : apply}
