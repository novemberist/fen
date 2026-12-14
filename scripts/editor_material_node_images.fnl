;; Bildplätze gehören der offenen Fläche. Erst nach dem letzten Streifen wechselt das sichtbare Bild.
(local engine (require :engine))
(local graph (require :ui_widgets_graph))
(local model (require :ui_graph_model))
(local saves (require :saves))

(local SIDE 48)
(local LIMIT 64)
(local BUDGET 4000000)
;; Eine Worley-Zeile mit sechs Oktaven brauchte am Host bis zu 1,30 ms.
(local FIRST-STRIP-NS 1400000)
;; Mit festen Schritten (`engine.fixed-steps?`: Prüfläufe, Fotos, Mitschnitte) rechnet jeder Aufruf von `step`
;; (ein Editor-Update, nicht ein Bild: `--time-scale 2` gibt zwei je Bild, die Pause keins) statt nach der Uhr höchstens
;; ein laufendes Gitter vom Start bis zum Upload. So hängt der Stand nach n Updates nicht von der Rechnerlast ab.
;; Drehbücher, die das Uhrbudget selbst prüfen oder messen, schalten `options.fixed` für ihre Dauer ab.
(local options {:fixed (engine.fixed-steps?)})

(fn new []
  {:slots [] :cache {} :bound {} :bound-revision {} :revision 0 :stamp 0 :starts 0 :uploads 0 :peak 0 :max-frame 0 :max-strip 0})

(fn cancel [c]
  (when c.job (engine.remove-material-grid c.job))
  (set c.job nil)
  (set c.ready false))

(fn bind [c surface id slot]
  (tset c.bound id slot)
  (tset c.bound-revision id (and slot c.revision))
  (graph.set-node-preview surface id (and slot slot.texture)))

(fn detach [c surface slot]
  (each [id bound (pairs c.bound)]
    (when (= slot bound) (bind c surface id nil))))

(fn discard-slot [c surface slot]
  (detach c surface slot)
  (tset c.cache slot.key nil)
  (engine.remove-drawing-texture slot.texture)
  (for [i (length c.slots) 1 -1]
    (when (= (. c.slots i) slot) (table.remove c.slots i))))

(fn drop-binding [c surface id]
  (let [old (. c.bound id)]
    (bind c surface id nil)
    (when (and old (not (accumulate [shared false _ slot (pairs c.bound) &until shared] (= slot old))))
      (discard-slot c surface old))))

(fn close [c surface]
  (when c
    (cancel c)
    (each [_ slot (ipairs c.slots)]
      (detach c surface slot)
      (engine.remove-drawing-texture slot.texture))
    (set c.slots [])
    (set c.cache {})
    (set c.plan nil)
    (set c.memo {})
    (set c.source nil)
    (set c.nodes nil)
    (set c.visible nil)))

(fn begin-grid [spec]
  (if spec.recipe (engine.evaluate-recipe-grid spec.recipe)
      (let [program (engine.material-program spec.program)]
        (when (and program (>= program 0))
          ;; Der Auftrag übernimmt den Programmcode schon beim Start.
          (let [job (engine.evaluate-material-program-grid program SIDE SIDE
                                                           {:params spec.params :footprint 0 :clock-time spec.clock-time} spec.channel)]
            (engine.remove-material-program program)
            job)))))

(fn plan [c surface source prefix ids revision]
  (cancel c)
  (set c.source source)
  (when revision (set c.revision (+ c.revision 1)))
  (set c.stamp (+ c.stamp 1))
  (let [memo (if revision {} c.memo)
        current {}
        targets {}
        list []]
    (each [_ id (ipairs ids)]
      (let [bound (. c.bound id)
            known (if (not= (. memo id) nil) (. memo id)
                      (and bound (= (. c.bound-revision id) c.revision)) bound.spec)]
        (when (not= known nil) (tset current id known))
        (table.insert list {: id :spec known})))
    (each [id slot (pairs c.bound)]
      (let [node (. surface.model.by-id id)]
        (if (and node node.preview) (graph.set-node-preview surface id slot.texture)
            (drop-binding c surface id))))
    (set c.memo current)
    (set c.plan {: list : targets :failed {} :keys {} :prepare 1 :next 1 : prefix})))

(fn prepare-one [c surface p item]
  (let [id item.id
        spec (if (not= item.spec nil) item.spec (c.source (.. p.prefix id) nil SIDE))]
    (if spec
        (do
          (when (not spec.key)
            (set spec.side SIDE)
            (when spec.program (set spec.clock-time 0))
            (set spec.oracle (if spec.recipe :srgb-torus :srgb-cell-centres-footprint-zero))
            ;; Der vollständige, sortierte Text unterscheidet auch Typen, Trennzeichen und Lücken der Parameter.
            (set spec.key (saves.encode spec)))
          (set item.spec spec)
          (tset c.memo id spec)
          (tset p.targets spec.key true)
          (tset p.keys id spec.key))
        (do (tset c.memo id false) (drop-binding c surface id)))
    (set p.prepare (+ p.prepare 1))))

(fn spare [c p id key]
  ;; Wechsel am gleichen Platz nur, wenn alle noch gebundenen Knoten dasselbe neue Bild erwarten.
  (let [old (. c.bound id)
        reuse (and old (not (. p.targets old.key))
                   (accumulate [ok true other bound (pairs c.bound) &until (not ok)]
                     (or (not= bound old) (= (. p.keys other) key))))]
    (if reuse (values old true)
        (< (length c.slots) LIMIT) nil
        (accumulate [oldest nil _ slot (ipairs c.slots)]
          (if (and (not (. p.targets slot.key)) (or (not oldest) (< slot.used oldest.used))) slot oldest)))))

(fn publish [c surface p id spec]
  (let [key spec.key
        (slot reuse) (spare c p id key)]
    ;; Bei einem Wechsel des Besitzers darf eine alte Zeichenliste nie die neuen Bytes sehen.
    (when (and slot (not reuse)) (discard-slot c surface slot))
    (let [old (when reuse slot)
          texture (engine.publish-material-grid c.job (and old old.texture))]
      (if texture
          (let [target (or old {: texture})]
            (if old (tset c.cache old.key nil) (table.insert c.slots target))
            (set target.key key)
            (set target.spec spec)
            (set target.used c.stamp)
            (tset c.cache key target)
            (bind c surface id target)
            (set c.job nil)
            (set c.uploads (+ c.uploads 1))
            (set c.peak (math.max c.peak (length c.slots)))
            true)
          (when old (discard-slot c surface old) false)))))

(fn failed [c surface p item]
  (cancel c)
  (tset p.failed item.spec.key true)
  (drop-binding c surface item.id)
  true)

(fn advance [c surface p item]
  "Führt einen Start, Streifen oder Upload aus. true schließt den Kandidaten ab."
  (let [spec item.spec id item.id
        found (and spec (. c.cache spec.key))]
    (if (not spec) true
        (. p.failed spec.key) (do (drop-binding c surface id) true)
        found (do (set found.used c.stamp) (bind c surface id found) true)
        (not c.job) (do (set c.job (begin-grid spec))
                        (if c.job (do (set c.starts (+ c.starts 1)) (set c.strip-estimate FIRST-STRIP-NS) false) (failed c surface p item)))
        c.ready (if (publish c surface p id spec) (do (set c.ready false) true) (failed c surface p item))
        (let [start (and (not options.fixed) (engine.monotonic-ns))
              status (engine.advance-material-grid c.job 1)]
          (when start
            (let [elapsed (- (engine.monotonic-ns) start)]
              (set c.max-strip (math.max c.max-strip elapsed))
              (set c.strip-estimate (* 1.05 elapsed))))
          (case status
            :ready (do (set c.ready true) false)
            :pending false
            _ (failed c surface p item))))))

(fn step [c surface selected source prefix]
  (let [m surface.model
        (_ _ w h) (engine.element-rect surface.view)
        zoom (model.zoom-of m)
        revision (not= source c.source)
        changed (or revision (not= m.nodes c.nodes) (not= selected c.selected)
                    (not= m.pan-x c.x) (not= m.pan-y c.y) (not= zoom c.zoom) (not= w c.w) (not= h c.h))
        ;; Die 64-Bit-Rückgabe der Uhr belegt im LuaJIT-Interpreter Heap. Nur für Bildarbeit lesen.
        start (and (not options.fixed) (or changed c.plan) (engine.monotonic-ns))]
    (when changed
      (set c.selected selected)
      (set c.x m.pan-x) (set c.y m.pan-y) (set c.zoom zoom) (set c.w w) (set c.h h)
      (let [ids (graph.visible-previews surface selected w h LIMIT)
            previous c.visible
            same (and previous (= (length previous) (length ids))
                      (accumulate [ok true i id (ipairs ids) &until (not ok)] (= id (. previous i))))]
        (when (or revision (not same) (not= c.nodes m.nodes))
          (set c.nodes m.nodes)
          (set c.visible ids)
          (plan c surface source prefix ids revision))))
    (when c.plan
      (let [p c.plan]
        (if options.fixed
            ;; Feste Schritte: Vorbereitung, geteilte Plätze und abgewiesene Starts kosten nichts; das Bild endet,
            ;; sobald ein laufendes Gitter fertig hochgeladen oder gescheitert ist.
            (do
              (var spent false)
              (while (and c.plan (not spent))
                (let [candidate (. p.list p.prepare)
                      item (. p.list p.next)]
                  (if candidate (prepare-one c surface p candidate)
                      item (let [busy c.job]
                             (when (advance c surface p item)
                               (set p.next (+ p.next 1))
                               (when busy (set spent true))))
                      (set c.plan nil)))))
            (do
              ;; Der erste Schritt darf anfangen, auch wenn ein Streifen auf diesem Rechner länger als das Budget
              ;; dauert.
              (var reserve 0)
              (while (and c.plan (< (+ (- (engine.monotonic-ns) start) reserve) BUDGET))
                (let [candidate (. p.list p.prepare)
                      item (. p.list p.next)]
                  (if candidate (prepare-one c surface p candidate)
                      item (when (advance c surface p item) (set p.next (+ p.next 1)))
                      (set c.plan nil))
                  (set reserve (if (and c.job (not c.ready)) c.strip-estimate 0))))
              (set c.max-frame (math.max c.max-frame (- (engine.monotonic-ns) start))))))
      (engine.request-redraw))))

{: new : close : step : options}
