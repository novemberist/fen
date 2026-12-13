;; Gitter und Einstellungen des indirekten Lichts gehören der Hauptszene. Kacheln und Kindinstanzen binden sie nicht.
(local engine (require :engine))
(local bounds (require :model_bounds))
(local state (or engine.state {}))
(local bindings (or state.probe-bindings (setmetatable {} {:__mode :k})))

(fn file-of [path]
  (and path (.. (path:gsub "%.[^./]*$" "") ".probes")))

(fn spacing-of [properties largest]
  (let [given (tonumber (and properties properties.probes))]
    (if (and given (> given 0)) given (math.max 1 (/ largest 32)))))

(fn grid [node]
  (when node
    (let [(x y z) (bounds.model-center node)
          half (or node.bounds-half [0.5 0.5 0.5])
          sx (* (. half 1) (math.abs (. node.scale 1)))
          sy (* (. half 2) (math.abs (. node.scale 2)))
          sz (* (. half 3) (math.abs (. node.scale 3)))
          spacing (spacing-of node.properties (* 2 (math.max sx sy sz)))]
      (engine.light-grid (- x sx) (- y sy) (- z sz) (+ x sx) (+ y sy) (+ z sz)
                         spacing))))

(fn reset-settings [record]
  (when record.dynamic (engine.set-dynamic-light false))
  (when record.lamps (engine.set-dynamic-light-lamps false))
  (when record.visibility (engine.set-light-visibility false)))

(fn release [owner]
  (when (and owner (. bindings owner))
    (when (= state.probe-owner owner)
      (let [record (. bindings owner)]
        (when (= (type record) :table)
          (reset-settings record)
          (when record.grid (engine.set-light-probes ""))))
      (set state.probe-owner nil))
    (tset bindings owner nil)
    (set owner.probes false)))

(fn info [path]
  (and path (if (= (path:sub 1 1) "/") (engine.file-info-absolute path) (engine.file-info path))))

(fn register-geometry [nodes]
  (each [_ node (ipairs nodes)]
    (when node.probe-geometry (engine.light-add node.probe-geometry))
    (when (and node.child node.child.nodes) (register-geometry node.child.nodes))))

(fn file-key [path stat]
  (if stat (.. path "/" stat.modified "/" stat.size) ""))

(fn apply-setting [record field value setter]
  ;; nil bedeutet nicht angegeben, false als Besitzmarke bedeutet vom Skript übernommen.
  (when (not= (. record.settings field) value)
    (when (not= (. record field) false)
      (when (or (not= value nil) (. record field)) (setter value))
      (tset record field (when (not= value nil) true)))
    (tset record.settings field value)))

(fn prepare [path nodes fallback owner options]
  (let [node (accumulate [first nil _ n (ipairs nodes) &until first] (and n.properties.probes n))
        p (or (and node node.properties) {})
        mode p.probes-mode
        visible (or (= p.probes-visibility true) (= p.probes-visibility 1) (= p.probes-visibility "true") (= p.probes-visibility "1"))
        lamps (tonumber p.probes-lamps)
        baking (and options options.baking)
        window (and options options.light-window)
        main (file-of path)
        other (file-of fallback)
        files (and (not baking) (not= mode "off") (not= mode "dynamic") (or (not window) (= mode "baked")))
        primary (and files (info main))
        secondary (and files (not= main other) (or (not primary) (not mode)) (info other))
        kind (if (= mode "off") :off (and window (not= mode "baked")) :window
                 (and files (= mode "baked")) :baked files :implicit :grid)
        layout (if (= kind :window)
                   (.. (or window.half 48) "/" (or window.half-z window.half 48) "/" (or window.spacing 4)
                       "/" (or window.low -2) "/" (or window.high 30))
                   (and node (or (= kind :grid) (= kind :implicit)))
                   (table.concat [(tostring p.probes) (table.concat node.position ",") (table.concat node.scale ",")
                                  (table.concat (or node.bounds-half []) ",") (table.concat (or node.center []) ",")
                                  (table.concat (or node.bounds-center []) ",")] "|") "")
        file-signature (.. (file-key main primary) "|" (file-key other secondary))
        previous state.probe-owner
        prior (and previous (. bindings previous))
        current (and (= previous owner) prior prior.settings prior)
        record (or current {:settings {}})
        rebuild (or (not current) (not= kind record.kind)
                    (and (not= layout record.layout) (not= record.source :file))
                    (and record.grid (or (not= file-signature record.file-signature)
                                         (and files options options.force))))
        made (or (not rebuild)
                 (if (= kind :off) (do (engine.set-light-probes "") true)
                     (= kind :window) (engine.light-window (or window.half 48) (or window.half-z window.half 48)
                                                           (or window.low -2) (or window.high 30) (or window.spacing 4))
                     (= kind :baked) (if primary (engine.set-light-probes main) secondary (engine.set-light-probes other)
                                         (do (print (.. "Messpunkte: " main " fehlt; Licht neu backen")) false))
                     (or (and primary (engine.set-light-probes main) :file)
                         (and secondary (engine.set-light-probes other) :file)
                         (grid node))))]
    (if made
        (do
          (when (and prior (not current)) (reset-settings prior))
          (when rebuild
            (set record.source made)
            (set record.grid true)
            (when (and options options.placed (not= mode "off")) (register-geometry nodes)))
          ;; Ein ausdrücklicher Moduswechsel bindet das Licht neu. Das Nachladen derselben Datei tut das nicht.
          (when (and current (not= record.mode mode))
            (each [_ field (ipairs [:dynamic :lamps :visibility])]
              (when (= (. record field) false)
                (tset record field nil)
                (tset record.settings field nil))))
          (set record.mode mode)
          (apply-setting record :dynamic (and mode (not baking) (= mode "dynamic"))
                         (fn [on] (engine.set-dynamic-light (not (not on)))))
          (apply-setting record :lamps (when (or mode lamps) (if (= mode "off") 0 (or lamps 0)))
                         (fn [limit] (engine.set-dynamic-light-lamps (> (or limit 0) 0) limit)))
          (apply-setting record :visibility (when (or mode (not= p.probes-visibility nil)) (and (not= mode "off") visible))
                         (fn [on] (engine.set-light-visibility (not (not on)))))
          (set record.kind kind)
          (set record.layout layout)
          (set record.file-signature file-signature)
          (set record.fallback fallback)
          (set record.enabled (not= mode "off"))
          (set state.probe-owner owner)
          (when owner
            (tset bindings owner record)
            (set owner.probes record.enabled))
          record)
        (if (and current (or mode primary secondary)) current
            (do (release owner) false)))))

{: prepare : release : spacing-of}
