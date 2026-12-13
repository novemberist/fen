;; Verhalten für das Drehbuch test_entity_hooks.fnl: zählt jeden Haken, den die Engine an seiner Entity ruft. Mit
;; limit wirft update im Schritt limit einen Fehler (die Engine legt dann nur dieses Verhalten still).
(import-macros {: component} :types-macros)
(local {: Thing} (require :things))
(local entity-scripts (require :entity_scripts))

(entity-scripts.add-hook "probe-ping")

(component TestHookProbe Thing "Zählt die Haken an seiner Entity."
  [limit :number 0 "Schritt, in dem update wirft (0: nie)"]
  [counts :runtime "Zahl der Aufrufe je Haken"])

(fn count [self hook]
  (tset self.counts hook (+ (or (. self.counts hook) 0) 1)))

{:ready (fn [self _scene] (set self.counts {}) (count self :ready))
 :update (fn [self _dt]
           (count self :update)
           (when (and (> self.limit 0) (>= self.counts.update self.limit)) (error "Fehler mit Absicht")))
 :enter (fn [self _who] (count self :enter))
 :leave (fn [self _who] (count self :leave))
 :touch (fn [self _other] (count self :touch))
 :probe-ping (fn [self value] (tset self.counts :ping (+ (or self.counts.ping 0) value)))}
