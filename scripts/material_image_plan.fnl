;; Plan für die belegten Oberflächenkanäle des expandierten Graphen („Als Bild speichern“). Kein Dateizugriff.
(local mt (require :material_text))
(local catalog (require :material_nodes))

(fn input-port [channel alpha]
  (case channel :color :base :alpha alpha _ channel))

(fn source-problem [graph sources alpha field-value]
  (let [seen {}]
    (fn visit [id port target]
      (let [key (.. id "." (or port "out"))
            node (. graph.by-id id)
            wire (fn [input] (. graph.wires (.. id "." input)))
            reason
            (if node.spec.param "Parameter bleibt veränderlich; erst in einen festen Wert umwandeln"
                (or (= node.kind :sample) (= node.kind :triplanar) (= node.kind :detail) node.spec.maps)
                "liest ein Modell- oder Dateibild"
                (and (= node.spec.class :image) (catalog.input-of node.kind :scale)
                     (or (wire :vector) (wire :scale) (not= (field-value node :scale) 1)))
                "Muster braucht scale=1 und freie Eingänge vector und scale")]
        (if reason (.. key " an " target ": " reason)
            (. seen key) nil
            (do (tset seen key true)
                (accumulate [problem nil _ input (ipairs node.spec.inputs) &until problem]
                  (let [line (wire input.id)]
                    (when line (visit line.from line.from-port (.. id "." input.id)))))))))
    (accumulate [problem nil _ channel (ipairs mt.IMAGE-CHANNELS) &until problem]
      (let [port (input-port channel alpha)
            source (and port (. sources port))]
        (when source (visit (. source 1) (. source 2) (.. "surface." port)))))))

(fn dependencies [state]
  ;; Auch implizite Quellen wie die Uhr eines unverkabelten Panners erkennen.
  (accumulate [problem nil _ op (ipairs state.code) &until problem]
    (when (or (. {:time true :world-normal true :base-color true :world true :view true :object true
                  :vertex-color true :scene-distance true :screen-uv true :map true :param true} op.op)
              (and (= op.op :uv) (not= op.literal 0)))
      (.. op.owner ".out: " op.op " hängt von Szene, Modell oder Uhr ab"))))

{: input-port : source-problem : dependencies}
