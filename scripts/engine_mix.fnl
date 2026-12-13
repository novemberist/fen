;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen; Skripte binden engine ein): Mischprogramme je
;; Entity. Engine-Seite: src/engine/api_mix.f90, Zustand engine_mix.f90, Kern src/scene/mix_programs.f90.
;; mix-program nimmt eine Beschreibung mit Namen (:players, :ramps,
;; :masks, :steps) oder die Felder von animgraph_compile.arrays (player_clip, op_code, …) unverändert.
(local c (require :engine_c))

(local input-numbers (c.engine_mix_input_numbers))
(local input-values (c.engine_mix_input_values))
(local player-limit (c.engine_mix_limit 0))
(local ramp-limit (c.engine_mix_limit 1))
(local step-limit (c.engine_mix_limit 2))
;; Dieselben Nummern wie animgraph_compile.fnl (codes, flags, shapes).
(local op-codes {:pose 1 :mix 2 :mask 3 :tilt 4 :add 5})
(local shapes {:linear 0 :smooth 1 :seconds 2})
(local faults {-1 :entity -2 :limits -3 :step -4 :node -5 :full})
;; Je Platz die Schlüssel der Spieler (Schlüssel → Nummer): Beim Neuschreiben übernimmt ein Spieler mit gleichem
;; Schlüssel die Zeit des vorigen. Ein F5 vergisst sie; dann gilt die Zeit der
;; Beschreibung.
(local player-keys {})
(local times (c.engine_mix_array 0))

(fn flag-of [p]
  (+ (if p.loop 1 0) (if p.hold 2 0) (if p.events 4 0)))

(fn from-names [spec]
  "Die Beschreibung mit Namen als Liste von Spielern, Rampen, Schritten (je Feld eine Zahl) und Masken."
  {:players (icollect [_ p (ipairs (or spec.players []))]
              {:clip (or p.clip 0) :flags (flag-of p) :group (or p.group 0) :ramp (or p.ramp 0) :time (or p.time 0)
               :rate (or p.rate 1) :key p.key})
   :ramps (icollect [_ r (ipairs (or spec.ramps []))]
            {:shape (or (. shapes (or r.shape :linear)) 0) :value (or r.value 0) :target (or r.target r.value 0)
             :rate (or r.rate 0)})
   :steps (icollect [_ s (ipairs (or spec.steps []))]
            (if (= s.op :tilt)
                [4 0 0 (or s.pitch 0) (or s.ramp 0) (or s.lean 0) (or s.mask 0)]
                [(or (. op-codes s.op) 0) (or s.out 0) (or s.player s.a 0) (or s.b 0) (or s.c 0) (or s.ramp 0)
                 (or s.mask 0)]))
   :masks (icollect [_ m (ipairs (or spec.masks []))] {:root m.root :except (or m.except [])})
   :output (or spec.output 0)})

(fn from-arrays [arrays]
  "Die Felder von animgraph_compile.arrays in derselben Form wie from-names."
  (let [keys (or arrays.player_key [])]
    {:players (icollect [i clip (ipairs arrays.player_clip)]
                {: clip :flags (or (. arrays.player_flags i) 0) :group (or (. arrays.player_group i) 0)
                 :ramp (or (and arrays.player_ramp (. arrays.player_ramp i)) 0) :time (or (. arrays.player_time i) 0)
                 :rate (or (. arrays.player_rate i) 1) :key (. keys i)})
     :ramps (icollect [i value (ipairs arrays.ramp_value)]
              {:shape (or (. arrays.ramp_shape i) 0) : value :target (or (. arrays.ramp_target i) value)
               :rate (or (. arrays.ramp_rate i) 0)})
     :steps (icollect [i code (ipairs arrays.op_code)]
              [code (or (. arrays.op_out i) 0) (or (. arrays.op_a i) 0) (or (. arrays.op_b i) 0)
               (or (and arrays.op_c (. arrays.op_c i)) 0) (or (. arrays.op_ramp i) 0) (or (. arrays.op_mask i) 0)])
     :masks (icollect [i root (ipairs arrays.mask_root)] {: root :except (or (. arrays.mask_except i) [])})
     :output (or arrays.output 0)}))

(fn kept-time [entity p]
  "Die Zeit des vorigen Spielers mit demselben Schlüssel, sonst nil."
  (let [slot (c.engine_mix_slot entity)
        old (and (> slot 0) p.key (. player-keys slot))
        index (and old (. old p.key))]
    (when index (. times (+ (* (- slot 1) 16) (- index 1))))))

(fn write [entity program]
  (for [i 1 (math.min (length program.players) player-limit)]
    (let [p (. program.players i)
          at (* (- i 1) 4)
          v (* (- i 1) 2)]
      (tset input-numbers at p.clip)
      (tset input-numbers (+ at 1) p.flags)
      (tset input-numbers (+ at 2) p.group)
      (tset input-numbers (+ at 3) p.ramp)
      (tset input-values v (or (kept-time entity p) p.time))
      (tset input-values (+ v 1) p.rate)))
  (for [i 1 (math.min (length program.ramps) ramp-limit)]
    (let [r (. program.ramps i)
          v (+ (* player-limit 2) (* (- i 1) 3))]
      (tset input-numbers (+ (* player-limit 4) (- i 1)) r.shape)
      (tset input-values v r.value)
      (tset input-values (+ v 1) r.target)
      (tset input-values (+ v 2) r.rate)))
  (for [i 1 (math.min (length program.steps) step-limit)]
    (let [at (+ (* player-limit 4) ramp-limit (* (- i 1) 7))]
      (each [k number (ipairs (. program.steps i))]
        (tset input-numbers (+ at k -1) number)))))

(fn mask-names [masks]
  (let [lines []]
    (each [_ m (ipairs masks)]
      (let [names [m.root]]
        (each [_ name (ipairs m.except)]
          (table.insert names name))
        (table.insert lines (table.concat names "\t"))))
    (table.concat lines "\n")))

(fn mix-program [entity spec]
  "Legt das Mischprogramm der Entity an oder ersetzt es: Platz ab 1 oder nil und
  Grund (:entity, :limits, :step, :node, :full). spec mit Namen oder die Felder von animgraph_compile.arrays."
  (let [program (if spec.op_code (from-arrays spec) (from-names spec))]
    (write entity program)
    (let [slot (c.engine_mix_program entity (length program.players) (length program.ramps) (length program.steps)
                                     (length program.masks) program.output (mask-names program.masks))]
      (if (> slot 0)
          (do
            (tset player-keys slot (collect [i p (ipairs program.players)] (when p.key (values p.key i))))
            slot)
          (values nil (. faults slot))))))

(var fields nil)

(fn mix-fields []
  "Die festen FFI-Felder aller Programme; Stelle (Platz - 1) * 16 + i - 1."
  (when (not fields)
    (set fields {:player-time times
                 :player-rate (c.engine_mix_array 1)
                 :ramp-value (c.engine_mix_array 2)
                 :ramp-target (c.engine_mix_array 3)
                 :ramp-rate (c.engine_mix_array 4)
                 :player-duration (c.engine_mix_array 5)
                 :player-flags (c.engine_mix_int_array 0)
                 :ramp-shape (c.engine_mix_int_array 1)}))
  fields)

{: mix-program
 :mix-clear c.engine_mix_clear
 :mix-slot (fn [entity] (let [slot (c.engine_mix_slot entity)] (when (> slot 0) slot)))
 : mix-fields}
