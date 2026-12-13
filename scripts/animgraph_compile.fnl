;; Übersetzer: Animationsgraph (Modell aus animgraph_check.fnl) und Stand → flaches Mischprogramm (Spieler, Rampen,
;; Schritte, Masken), ohne Engine. Die Engine (engine_mix.f90) rückt Zeiten und Rampen je Bild vor und mischt; Fennel
;; (animation_graphs.fnl) wertet je Schritt die Übergänge aus, ruft program und schreibt bei neuer Signatur das ganze
;; Programm, sonst nur Ziele und Tempi.
;;
;;   (local compile (require :animgraph_compile))
;;   (local state (compile.initial-state model))
;;   (local (program reason) (compile.program model state {:clips (fn [name] {:index 3 :duration 1.2})}))
;;   (compile.arrays program)    ; dieselben Felder als Listen je Feld (player_clip, op_code, …)
(local {: say} (require :animgraph_text))

;; Grenzen je Programm (Annahme; die Engine meldet sie über runtime_limits).
(local limits {:players 16 :ramps 16 :ops 32 :slots 8 :masks 8})
(local codes {:pose 1 :mix 2 :mask 3 :tilt 4 :add 5})
(local flags {:loop 1 :hold 2 :reports 4})
(local shapes {:linear 0 :smooth 1 :seconds 2})

;;; Stand

(fn initial-state [model]
  "Der Stand vor dem ersten Schritt: Parameter mit ihren Vorgaben, jede Zustandsmaschine im ersten Zustand (ohne
  Eintrag), kein Einmal aktiv, alle Spieler bei 0."
  (let [params {}]
    (each [_ name (ipairs model.parameter-order)]
      (tset params name (. model.parameters name :default)))
    {: params :machines {} :oneshots {} :times {} :weights {}}))

;;; Bauen

(fn fail [b key args]
  (error {:animgraph-compile (say key args)}))

(fn new-builder [model state options]
  {: model : state :options (or options {}) :players [] :ramps [] :ops [] :masks [] :mask-keys {} :free []
   :fades {} :shots {} :gates [] :weights {}
   :next-slot 1 :slots 0 :groups 0 :missing [] :missing-seen {}
   :limits (or (and options options.limits) limits)})

(fn alloc [b]
  (let [slot (table.remove b.free)]
    (if slot slot
        (let [fresh b.next-slot]
          (when (> fresh b.limits.slots) (fail b :limit_slots {:n b.limits.slots}))
          (set b.next-slot (+ fresh 1))
          (set b.slots (math.max b.slots fresh))
          fresh))))

(fn release [b slot] (table.insert b.free slot))

(fn add-op [b op]
  (when (>= (length b.ops) b.limits.ops) (fail b :limit_ops {:n b.limits.ops}))
  (table.insert b.ops op)
  op)

(fn add-ramp [b value target rate shape source]
  "Eine Rampe; source sagt refresh, woher ihr Wert je Schritt kommt: {:spec :default} (Zahleneingang), :dynamic (Gewicht
  eines Mischraums: Aufbau kann wechseln, refresh übersetzt neu) oder nil (Engine oder Laufzeit führen sie)."
  (when (>= (length b.ramps) b.limits.ramps) (fail b :limit_ramps {:n b.limits.ramps}))
  (when (= source :dynamic) (set b.dynamic true))
  (table.insert b.ramps {: value : target : rate :shape (or shape :linear)
                         :source (when (not= source :dynamic) source)})
  (length b.ramps))

(fn number-of [b spec default]
  "Der Wert eines Zahleneingangs: {:value}, {:param} (Wert aus dem Stand) oder die Vorgabe."
  (if (not spec) default
      (not= spec.value nil) spec.value
      spec.param (let [v (. b.state.params spec.param)] (if (= (type v) :number) v default))
      default))

(fn renamed [b kind name]
  "Ersetzung je Figur (Unity: Animator Override Controller): :animations für Abläufe, :nodes für Knoten des Modells."
  (let [map (and b.options.rename (. b.options.rename kind))]
    (or (and map (. map name)) name)))

(fn node-present? [b name]
  "Ob das Modell den Knoten name (nach den Ersetzungen) hat; ohne Angabe :node? in den Optionen immer. Eine Maske oder
  ein Neigen an einem Knoten, den das Modell nicht hat, fällt aus dem Programm (ein Graph dient Modellen mit
  und ohne Oberkörperknoten)."
  (let [known? b.options.node?]
    (if known? (known? (renamed b :nodes name)) true)))

(fn clip-info [b name]
  (let [lookup b.options.clips
        real (renamed b :animations name)]
    (when lookup
      (let [info (if (= (type lookup) :function) (lookup real) (. lookup real))]
        (when info (values info real))))))

(fn resolve-clip [b names]
  "Der erste Ablauf aus names (clip=a|b), den das Modell hat: Info und Name; sonst nil (gemeldet in :missing)."
  (var found nil)
  (var real nil)
  (each [_ name (ipairs names) &until found]
    (let [(info used) (clip-info b name)]
      (when info (set found info) (set real used))))
  (when (not found)
    (let [label (table.concat names "|")]
      (when (not (. b.missing-seen label))
        (tset b.missing-seen label true)
        (table.insert b.missing label))))
  (values found real))

(fn first-clip-info [b names]
  "Wie resolve-clip, aber ohne Meldung fehlender Abläufe (je Schritt aus refresh: legt nichts an)."
  (var found nil)
  (each [_ name (ipairs names) &until found]
    (set found (clip-info b name)))
  found)

(fn add-player [b player]
  (when (>= (length b.players) b.limits.players) (fail b :limit_players {:n b.limits.players}))
  (table.insert b.players player)
  (let [slot (alloc b)]
    (add-op b {:code :pose :out slot :a (length b.players)})
    slot))

(fn rest-pose [b key ctx]
  "Die Ruhelage (Ablauf 0) für einen Eingang ohne Kabel oder einen Knoten, den es nicht gibt."
  (add-player b {: key :clip 0 :name nil :time 0 :rate 0 :duration 0 :loop false :hold true :reports false
                 :group ctx.group :still true}))

(fn at-time [params at range]
  "Zeit aus Parameter: range=a,b bildet -1..1 auf a..b Sekunden ab, ohne range ist der Wert die Zeit."
  (let [v (let [x (. params at)] (if (= (type x) :number) x 0))]
    (if range
        (let [s (/ (+ (math.max -1 (math.min 1 v)) 1) 2)]
          (+ (. range 1) (* s (- (. range 2) (. range 1)))))
        (math.max 0 v))))

(fn clip-player [b key names fields ctx]
  "Ein Spieler für einen Ablauf mit den Feldern loop, speed, at, range (Knoten clip, Zustand, Punkt, Einmal)."
  (let [(info real) (resolve-clip b names)
        params b.state.params
        loop (if (= fields.loop nil) (not= fields.once true) fields.loop)
        player {: key :clip (if info info.index 0) :name real :duration (if info (or info.duration 0) 0)
                : loop :hold (not loop) :reports ctx.reports :leads ctx.leads :group ctx.group
                :time (or (. b.state.times key) 0) :rate (* ctx.rate (number-of b fields.speed 1))
                :terms ctx.terms :speed fields.speed :at fields.at :range fields.range}]
    (when fields.at
      (set player.rate 0)
      (set player.time-fixed true)
      (set player.time (at-time params fields.at fields.range)))
    (add-player b player)))

(fn mask-of [b root except]
  "Platz einer Maske (Knoten root und alles darunter, ohne die Teilbäume except); gleiche Masken teilen den Platz."
  (let [root (renamed b :nodes root)
        except (icollect [_ name (ipairs (or except []))] (renamed b :nodes name))
        key (.. root "\0" (table.concat except "\0"))]
    (or (. b.mask-keys key)
        (do
          (when (>= (length b.masks) b.limits.masks) (fail b :limit_masks {:n b.limits.masks}))
          (table.insert b.masks {: root : except})
          (tset b.mask-keys key (length b.masks))
          (length b.masks)))))

(fn mix-op [b code a b-slot ramp mask]
  "Ein Schritt mix, mask oder add: Ergebnis im Platz von a, der Platz von b wird frei."
  (add-op b {: code :out a : a :b b-slot : ramp : mask})
  (release b b-slot)
  a)

;;; Mischräume

(fn weights-1d [points v]
  "Gewichte der Punkte (Folge nach at) für den Wert v: höchstens zwei benachbarte Punkte, außen der äußerste."
  (let [n (length points)
        w (fcollect [_ 1 n] 0)]
    (if (<= v (. points 1 :at)) (tset w 1 1)
        (>= v (. points n :at)) (tset w n 1)
        (for [i 1 (- n 1)]
          (let [a (. points i :at) c (. points (+ i 1) :at)]
            (when (and (>= v a) (< v c))
              (let [t (/ (- v a) (- c a))]
                (tset w i (- 1 t))
                (tset w (+ i 1) t))))))
    w))

(fn circum-empty? [pts i j k]
  "Ob kein anderer Punkt im Umkreis des Dreiecks i j k liegt (Delaunay)."
  (let [[ax ay] (. pts i) [bx by] (. pts j) [cx cy] (. pts k)
        d (* 2 (+ (* ax (- by cy)) (* bx (- cy ay)) (* cx (- ay by))))]
    (if (< (math.abs d) 1e-12) false
        (let [a2 (+ (* ax ax) (* ay ay)) b2 (+ (* bx bx) (* by by)) c2 (+ (* cx cx) (* cy cy))
              ux (/ (+ (* a2 (- by cy)) (* b2 (- cy ay)) (* c2 (- ay by))) d)
              uy (/ (+ (* a2 (- cx bx)) (* b2 (- ax cx)) (* c2 (- bx ax))) d)
              r2 (+ (* (- ax ux) (- ax ux)) (* (- ay uy) (- ay uy)))]
          (var empty true)
          (for [m 1 (length pts) &until (not empty)]
            (when (and (not= m i) (not= m j) (not= m k))
              (let [[px py] (. pts m)]
                (when (< (+ (* (- px ux) (- px ux)) (* (- py uy) (- py uy))) (- r2 1e-9)) (set empty false)))))
          empty))))

(fn triangles-of [node]
  "Dreiecke des Mischraums 2D (Delaunay über alle Dreiergruppen; höchstens 16 Punkte, einmal je Knoten gemerkt)."
  (or node.triangles
      (let [pts (icollect [_ point (ipairs node.points)] point.at)
            found []]
        (for [i 1 (length pts)]
          (for [j (+ i 1) (length pts)]
            (for [k (+ j 1) (length pts)]
              (when (circum-empty? pts i j k) (table.insert found [i j k])))))
        (set node.triangles found)
        found)))

(fn weights-2d [node x y]
  "Gewichte der Punkte für (x, y): baryzentrisch im Dreieck, das den Punkt enthält; außerhalb auf der nächsten Kante."
  (let [pts (icollect [_ point (ipairs node.points)] point.at)
        w (fcollect [_ 1 (length pts)] 0)]
    (var done false)
    (each [_ [i j k] (ipairs (triangles-of node)) &until done]
      (let [[ax ay] (. pts i) [bx by] (. pts j) [cx cy] (. pts k)
            d (+ (* (- by cy) (- ax cx)) (* (- cx bx) (- ay cy)))
            l1 (/ (+ (* (- by cy) (- x cx)) (* (- cx bx) (- y cy))) d)
            l2 (/ (+ (* (- cy ay) (- x cx)) (* (- ax cx) (- y cy))) d)
            l3 (- 1 l1 l2)]
        (when (and (>= l1 -1e-9) (>= l2 -1e-9) (>= l3 -1e-9))
          (tset w i (math.max 0 l1)) (tset w j (math.max 0 l2)) (tset w k (math.max 0 l3))
          (set done true))))
    (when (not done)
      (var best nil)
      (each [_ [i j k] (ipairs (triangles-of node))]
        (each [_ [p q] (ipairs [[i j] [j k] [i k]])]
          (let [[px py] (. pts p) [qx qy] (. pts q)
                ex (- qx px) ey (- qy py)
                len2 (+ (* ex ex) (* ey ey))
                t (math.max 0 (math.min 1 (/ (+ (* (- x px) ex) (* (- y py) ey)) len2)))
                dx (- x (+ px (* t ex))) dy (- y (+ py (* t ey)))
                dist (+ (* dx dx) (* dy dy))]
            (when (or (not best) (< dist (. best 1))) (set best [dist p q t])))))
      (let [[_ p q t] best]
        (tset w p (- 1 t))
        (tset w q (+ (. w q) t))))
    w))

;;; Knoten

(var eval-node nil)
(var eval-machine nil)
(var eval-graph nil)

(fn input [b block id port ctx]
  (let [from (. block.inputs (.. id "." port))]
    (if from (eval-node b block from ctx) (rest-pose b (.. ctx.path "/" id "." port) ctx))))

(fn with [ctx changes]
  (let [copy {}]
    (each [k v (pairs ctx)] (tset copy k v))
    (each [k v (pairs changes)] (tset copy k v))
    copy))

(fn point-weights [b node]
  (if (= node.kind "blend1d")
      (let [v (number-of b {:param node.fields.input} 0)] (weights-1d node.sorted v))
      (weights-2d node (number-of b {:param (. node.fields.input 1)} 0) (number-of b {:param (. node.fields.input 2)} 0))))

(fn natural-of [b block id node-path]
  "Das Tempo, für das der Ablauf unter einem Knoten Tempo gemacht ist (natural=input): pace des Ablaufs eines Knotens
  clip; bei einem Mischraum 1D die Summe der Gewichte mal pace (ohne pace: at des Punkts); bei einer Zustandsmaschine
  pace des Ablaufs ihres Zielzustands (Zeile pace der .clips oder aus seiner Wegspur), sonst pace= des Zustands (im
  Übergang laufen Quelle und Ziel mit dem Tempo des Ziels, wie play mit einem Tempo je Figur). Sonst nil."
  (let [node (. block.nodes id)]
    (when node
      (case node.kind
        :clip (let [info (resolve-clip b node.fields.clip)] (and info info.pace))
        :machine (let [machine (. b.model.blocks node.fields.machine)
                       entry (. b.state.machines node-path)
                       current (and machine (if (and entry (. machine.states entry.current)) entry.current
                                                (. machine.state-order 1)))
                       state (and current (. machine.states current))
                       ;; pace des Ablaufs aus der <Quelle>.clips geht vor pace= des Zustands (und damit
                       ;; vor paces der Figur, die dort als Parameter ankommt).
                       info (and state state.fields state.fields.clip (first-clip-info b state.fields.clip))]
                   ;; Nur für Zustände in Schleife: Ein Sprung oder Hechten hat kein Tempo des
                   ;; Gehens, auch wenn seine Spur eins ergäbe.
                   (or (and info info.pace (> info.pace 0) (not= state.fields.loop false) info.pace)
                       (and state state.fields state.fields.pace (number-of b state.fields.pace nil))))
        :blend1d (do
                   (when (not node.sorted)
                     (set node.sorted (icollect [_ p (ipairs node.points)] p))
                     (table.sort node.sorted (fn [x y] (< x.at y.at))))
                   (let [w (point-weights b node)]
                     (accumulate [sum 0 index point (ipairs node.sorted)]
                       (let [info (and point.clip (resolve-clip b point.clip))]
                         (+ sum (* (. w index) (or (and info info.pace) point.at)))))))
        _ nil))))

(var tempo-rate nil)

(fn pace-rate [pace natural]
  "Die Regel des Tempos nach dem Weg: unter 0,2 m/s oder weniger als 5 % daneben genau 1, sonst 0,3 bis 2."
  (let [ratio (/ pace (math.max natural 0.01))]
    (if (or (< pace 0.2) (< (math.abs (- ratio 1)) 0.05)) 1
        (math.max 0.3 (math.min 2 ratio)))))

(set tempo-rate
     (fn [b term]
       "Das Tempo eines Knotens Tempo (term aus dem Übersetzen): rate, oder pace nach der Regel von pace-rate."
       (let [fields term.fields]
         (if fields.pace
             (let [pace (number-of b fields.pace 0)
                   natural (if (or (not fields.natural) fields.natural.input)
                               (natural-of b term.block term.in-id term.in-path)
                               (number-of b fields.natural nil))]
               (if natural (pace-rate pace natural) 1))
             (number-of b term.rate-spec 1)))))

(fn blend [b block node ctx]
  (when (not node.sorted)
    (set node.sorted (icollect [_ p (ipairs node.points)] p))
    (when (= node.kind "blend1d") (table.sort node.sorted (fn [x y] (< x.at y.at)))))
  (let [w (point-weights b node)
        points node.sorted
        fresh (and node.fields.sync (= ctx.group 0))
        group (if fresh
                  (do (set b.groups (+ b.groups 1)) b.groups)
                  ctx.group)
        leads (or fresh ctx.leads)]
    (var strongest 1)
    (each [index weight (ipairs w)]
      (when (> weight (. w strongest)) (set strongest index)))
    (var acc nil)
    (var total 0)
    (each [index point (ipairs points)]
      (let [pctx (with ctx {: group :reports (and ctx.reports (= index strongest))
                            :leads (and leads (= index strongest))})
            key (.. ctx.path "/" node.id "#" index)
            slot (if point.clip (clip-player b key point.clip {} pctx)
                     (eval-node b block point.node (with pctx {:path (.. ctx.path "/" node.id "#" index)})))
            weight (. w index)]
        (set total (+ total weight))
        (if (not acc) (set acc slot)
            (let [ratio (if (> total 0) (/ weight total) 0)]
              (set acc (mix-op b :mix acc slot (add-ramp b ratio ratio 0 :linear :dynamic) nil))))))
    acc))

(set eval-node
     (fn [b block id ctx]
       (let [node (. block.nodes id)
             path (.. ctx.path "/" id)
             fields (and node node.fields)]
         (if (not node) (rest-pose b path ctx)
             (case node.kind
               :clip (clip-player b path fields.clip fields ctx)
               (where (or :mix :add))
               (let [a (input b block id (if (= node.kind "mix") :a :base) ctx)
                     c (input b block id (if (= node.kind "mix") :b :add) ctx)
                     spec (or fields.weight (. block.numbers (.. id ".weight")))
                     default (if (= node.kind "mix") 0.5 1)
                     w (number-of b spec default)]
                 (mix-op b (if (= node.kind "mix") :mix :add) a c (add-ramp b w w 0 :linear {: spec : default}) nil))
               :mask
               (let [spec (or fields.weight (. block.numbers (.. id ".weight")))
                     w (number-of b spec 1)
                     fade (or fields.fade 0)
                     known (. b.state.weights path)
                     now (if (and (> fade 0) (= (type known) :number)) known w)
                     gate {: spec :default 1 : fade :active true : path}
                     ;; Spielstand: state.gates hält den Aufbau des gespeicherten Programms fest, wo er von der Regel
                     ;; abwich (Rampe eben bei 0, das Gewicht steigt im nächsten Schritt wieder; animation_graphs).
                     forced (and b.state.gates (. b.state.gates path))
                     out (if (= forced nil) (and (<= w 0) (<= now 0)) (not forced))]
                 ;; Ohne Gewicht (und ausgeblendet) oder ohne Knoten fällt die Maske aus dem Programm: Bit für Bit
                 ;; dasselbe wie Gewicht 0, ohne den Ablauf darüber abzutasten. Der Wechsel ist ein neuer Aufbau.
                 (if (or (not (node-present? b fields.root)) out)
                     (do (set gate.active false)
                         (when (node-present? b fields.root)
                           (table.insert b.gates gate)
                           (when (> fade 0) (tset b.weights path false)))
                         (input b block id :base ctx))
                     (let [a (input b block id :base ctx)
                           c (input b block id :layer ctx)
                           ramp (if (> fade 0)
                                    (add-ramp b now w (/ 1 fade) :smooth {: spec :default 1 :target-only true})
                                    (add-ramp b w w 0 :linear {: spec :default 1}))]
                       (set gate.ramp ramp)
                       (table.insert b.gates gate)
                       (when (> fade 0) (tset b.weights path ramp))
                       (mix-op b :mask a c ramp (mask-of b fields.root fields.except)))))
               (where (or :blend1d :blend2d)) (blend b block node ctx)
               :speed
               (let [in-id (. block.inputs (.. id ".in"))
                     term {: block : fields : in-id :in-path (.. ctx.path "/" (tostring in-id))
                           :rate-spec (or fields.rate (. block.numbers (.. id ".rate")))}
                     terms (icollect [_ x (ipairs (or ctx.terms []))] x)]
                 (table.insert terms term)
                 (input b block id :in (with ctx {:rate (* ctx.rate (tempo-rate b term)) : terms})))
               :oneshot
               (let [base (input b block id :base ctx)
                     shot-state (. b.state.oneshots path)]
                 (if (and shot-state (or (> (or shot-state.weight 0) 0) (> (or shot-state.target 0) 0)))
                     ;; Ein Streifen einer Zeitleiste (strip slot=) spielt seinen Ablauf durch das Einmal
                     ;; (shot-state.clip, animation_graphs.play-animation-slot), statt clip= oder des Eingangs shot.
                     (let [shot (if shot-state.clip
                                    (clip-player b (.. path "/shot") [shot-state.clip] {:loop false} ctx)
                                    fields.clip
                                    (clip-player b (.. path "/shot") fields.clip {:loop false} ctx)
                                    (input b block id :shot ctx))
                           ramp (add-ramp b (or shot-state.weight 0) (or shot-state.target 1) (or shot-state.rate 0)
                                          :smooth)]
                       (tset b.shots path ramp)
                       (if fields.mask
                           (mix-op b :mask base shot ramp (mask-of b fields.mask nil))
                           (mix-op b :mix base shot ramp nil)))
                     base))
               :machine (eval-machine b (. b.model.blocks fields.machine) path ctx)
               :tilt
               (let [slot (input b block id :in ctx)
                     lean-spec (or fields.lean (. block.numbers (.. id ".lean")))
                     pitch-spec (or fields.pitch (. block.numbers (.. id ".pitch")))
                     lean (number-of b lean-spec 0)
                     pitch (number-of b pitch-spec 0)]
                 (when (node-present? b fields.root)
                   (add-op b {:code :tilt :out slot :a slot :lean (add-ramp b lean lean 0 :linear {:spec lean-spec :default 0})
                              :pitch (add-ramp b pitch pitch 0 :linear {:spec pitch-spec :default 0})
                              :mask (mask-of b fields.root nil)}))
                 slot)
               _ (rest-pose b path ctx))))))

(set eval-graph
     (fn [b block path ctx]
       (let [ctx (with ctx {: path})]
         (if (and block block.output) (eval-node b block block.output ctx)
             (rest-pose b (.. path "/output") ctx)))))

(fn eval-state [b machine name path ctx]
  (let [state (. machine.states name)
        fields (and state state.fields)
        key (.. path "/" name)]
    (if (not state) (rest-pose b key ctx)
        fields.clip (clip-player b key fields.clip fields ctx)
        fields.graph (eval-graph b (. b.model.blocks fields.graph) key ctx)
        (eval-machine b (. b.model.blocks fields.machine) key ctx))))

(set eval-machine
     (fn [b machine path ctx]
       (if (or (not machine) (= (length machine.state-order) 0)) (rest-pose b path ctx)
           (let [entry (or (. b.state.machines path) {})
                 current (if (. machine.states entry.current) entry.current (. machine.state-order 1))
                 previous (and entry.previous (. machine.states entry.previous) (> (or entry.fade 0) 0)
                               (< (or entry.elapsed 0) entry.fade) entry.previous)]
             (if (not previous) (eval-state b machine current path ctx)
                 (let [fresh (and (= entry.sync "phase") (= ctx.group 0))
                       group (if fresh
                                 (do (set b.groups (+ b.groups 1)) b.groups)
                                 ctx.group)
                       a (eval-state b machine previous path (with ctx {:reports false :leads false : group}))
                       c (eval-state b machine current path (with ctx {: group :leads (or fresh ctx.leads)}))
                       ramp (add-ramp b (or entry.elapsed 0) entry.fade 1 :seconds)]
                   ;; Überblenden wie play: die Rampe zählt die Sekunden im Übergang (Tempo 1, Ziel die Länge), gemischt
                   ;; wird mit s²(3 − 2s) von Sekunden durch Länge, Bit für Bit der Anteil von play.
                   (tset b.fades path ramp)
                   (mix-op b :mix a c ramp nil)))))))

;;; Programm

(fn signature [program]
  "Der Aufbau ohne Zahlen, die sich je Schritt ändern (Zeiten, Tempi, Gewichte, Ziele): Gleiche Signatur heißt, die
  Laufzeit schreibt nur Ziele und Tempi, sonst das ganze Programm."
  (let [out []]
    (each [_ p (ipairs program.players)]
      (table.insert out (.. "p" p.clip (if p.loop "l" "") (if p.hold "h" "") (if p.reports "r" "") "g" p.group
                            (if p.time-fixed "t" "") (if p.ramp (.. "w" p.ramp) ""))))
    (each [_ r (ipairs program.ramps)] (table.insert out (.. "r" r.shape)))
    (each [_ op (ipairs program.ops)]
      (table.insert out (.. op.code op.out "," (tostring op.a) "," (tostring op.b) "," (tostring op.ramp) ","
                            (tostring op.mask) "," (tostring op.lean) "," (tostring op.pitch))))
    (each [_ m (ipairs program.masks)] (table.insert out (.. "m" m.root "/" (table.concat m.except "/"))))
    (table.concat out ";")))

(fn lead-groups [b]
  "Führung in Synchrongruppen ohne meldenden Spieler: Die Engine lässt den mit dem größten
  Gewicht seiner Rampe führen, bei Gleichstand den meldenden. Liegt eine Gruppe ganz in einem Teil, der nicht meldet
  (Quelle eines Übergangs), führte sonst der Spieler mit der kleinsten Nummer statt des stärksten Punkts, und das Tempo
  spränge beim Ausblenden. Die Spieler, die führen würden, wäre der Teil meldend (:leads, dieselbe Regel wie :reports
  ab dem Knoten der Gruppe), behalten Rampe 0 (Gewicht 1); die übrigen bekommen eine gemeinsame Rampe mit dem Wert 0.
  Gruppen mit meldendem Spieler bleiben unberührt (dort führt er schon); ohne freie Rampe bleibt die Führung der Engine."
  (var zero nil)
  (for [g 1 b.groups]
    (var reporting false)
    (each [_ p (ipairs b.players)]
      (when (and (= p.group g) p.reports) (set reporting true)))
    (when (not reporting)
      (each [_ p (ipairs b.players)]
        (when (and (= p.group g) (not p.leads))
          (when (and (not zero) (< (length b.ramps) b.limits.ramps))
            (set zero (add-ramp b 0 0 0 :linear nil)))
          (when zero (set p.ramp zero)))))))

(fn program [model state options]
  "Das Mischprogramm für model im Stand state ({:params :machines :oneshots :times}). options: :clips (Name →
  {:index :duration :pace} oder nil; Funktion oder Tabelle), :rename {:animations {…} :nodes {…}}, :limits. Liefert
  {:players :ramps :ops :masks :output :slots :missing :fades :signature} oder nil und den Grund (Grenze
  überschritten); :fades nennt je Maschine im Übergang (Pfad) die Nummer ihrer Rampe (Sekunden im Übergang), :shots je
  laufendem Einmal die seines Gewichts."
  (let [b (new-builder model (or state (initial-state model)) options)
        main (. model.blocks (or model.main ""))
        (ok result) (pcall (fn []
                             (eval-graph b main (or model.main "main")
                                         {:rate 1 :reports true :leads true :group 0 :path ""})))]
    (if (not ok)
        (if (and (= (type result) :table) result.animgraph-compile) (values nil result.animgraph-compile)
            (error result 0))
        (let [_ (lead-groups b)
              prog {:players b.players :ramps b.ramps :ops b.ops :masks b.masks :output result :slots b.slots
                    :missing b.missing :fades b.fades :shots b.shots :dynamic b.dynamic :gates b.gates
                    :weights b.weights}]
          (set prog.signature (signature prog))
          prog))))

(fn refresher [model state options]
  "Einmal je Graph und Figur: der Zustand, mit dem refresh ohne neue Tabellen rechnet (dieselben Felder wie beim
  Übersetzen; state und options bleiben dieselben Tabellen, ihr Inhalt ändert sich)."
  (new-builder model state options))

(fn refresh [r prog on-rate on-time on-ramp]
  "Je Schritt bei gleichem Aufbau: Tempo jedes Spielers, Zeit der Spieler mit at=, Werte der Rampen aus
  Zahleneingängen, dieselben Ausdrücke in derselben Folge wie program (Bit für Bit), ohne Tabellen anzulegen. r aus
  refresher. Für Programme mit :dynamic (Mischräume) gilt es nicht: dort ganz neu übersetzen."
  (each [i p (ipairs prog.players)]
    (if p.still (on-rate i 0)
        p.at (do (on-rate i 0) (on-time i (at-time r.state.params p.at p.range)))
        (do
          (var acc 1)
          (when p.terms
            (each [_ term (ipairs p.terms)]
              (set acc (* acc (tempo-rate r term)))))
          (on-rate i (* acc (number-of r p.speed 1))))))
  (each [i ramp (ipairs prog.ramps)]
    (when ramp.source
      (on-ramp i (number-of r ramp.source.spec ramp.source.default) ramp.source.target-only))))

(fn gates-changed? [r prog weight-of]
  "Ob eine Maske ihren Aufbau wechseln muss: Sie fällt aus dem Programm, wenn ihr Gewicht 0 ist und sie ausgeblendet
  ist (weight-of nennt den wirksamen Wert ihrer Rampe), und kommt hinein, sobald es über 0 steigt. Legt nichts an."
  (var changed false)
  (each [_ gate (ipairs prog.gates) &until changed]
    (let [w (number-of r gate.spec gate.default)
          now (if (and gate.ramp (> gate.fade 0)) (or (weight-of gate.ramp) w) w)
          active (or (> w 0) (> now 0))]
      (when (not= active gate.active) (set changed true))))
  changed)

(fn gates-differing [r prog weight-of]
  "Die Masken, deren Aufbau im Programm prog nicht mehr der Regel von gates-changed? folgt (Pfad → ob sie im Programm
  steht), oder nil: Für einen Spielstand, damit die neue Übersetzung den Aufbau des laufenden Programms behält."
  (var differing nil)
  (each [_ gate (ipairs prog.gates)]
    (let [w (number-of r gate.spec gate.default)
          now (if (and gate.ramp (> gate.fade 0)) (or (weight-of gate.ramp) w) w)
          active (or (> w 0) (> now 0))]
      (when (not= active gate.active)
        (when (not differing) (set differing {}))
        (tset differing gate.path gate.active))))
  differing)

(fn arrays [prog]
  "Dasselbe Programm als Felder je Art (Strukturen von Feldern), Zählung ab 1 wie in Fortran: Codes
  pose 1, mix 2, mask 3, tilt 4, add 5; Merker loop 1, hold 2 (am Ende stehen), reports 4; Form linear 0, smooth 1,
  seconds 2.
  Für tilt trägt op_ramp die Rampe der Neigung, op_b die des Nickens; op_mask nennt die Maske, deren root der Knoten ist.
  player_ramp nennt die Rampe, deren Gewicht in einer Synchrongruppe über die Führung entscheidet (0: Gewicht 1).
  player_key ist der feste Schlüssel je Spieler (Pfad): engine.mix-program übernimmt beim Neuschreiben die Zeit eines
  Spielers mit gleichem Schlüssel."
  (let [out {:player_clip [] :player_time [] :player_rate [] :player_duration [] :player_flags [] :player_group []
             :player_key [] :player_ramp []
             :ramp_value [] :ramp_target [] :ramp_rate [] :ramp_shape []
             :op_code [] :op_out [] :op_a [] :op_b [] :op_ramp [] :op_mask []
             :mask_root [] :mask_except [] :output prog.output}]
    (each [_ p (ipairs prog.players)]
      (table.insert out.player_clip p.clip)
      (table.insert out.player_time p.time)
      (table.insert out.player_rate p.rate)
      (table.insert out.player_duration p.duration)
      (table.insert out.player_flags (+ (if p.loop flags.loop 0) (if p.hold flags.hold 0) (if p.reports flags.reports 0)))
      (table.insert out.player_group p.group)
      (table.insert out.player_ramp (or p.ramp 0))
      (table.insert out.player_key p.key))
    (each [_ r (ipairs prog.ramps)]
      (table.insert out.ramp_value r.value)
      (table.insert out.ramp_target r.target)
      (table.insert out.ramp_rate r.rate)
      (table.insert out.ramp_shape (. shapes r.shape)))
    (each [_ op (ipairs prog.ops)]
      (table.insert out.op_code (. codes op.code))
      (table.insert out.op_out op.out)
      (table.insert out.op_a op.a)
      (table.insert out.op_b (if (= op.code :tilt) op.pitch (or op.b 0)))
      (table.insert out.op_ramp (if (= op.code :tilt) op.lean (or op.ramp 0)))
      (table.insert out.op_mask (or op.mask 0)))
    (each [_ m (ipairs prog.masks)]
      (table.insert out.mask_root m.root)
      (table.insert out.mask_except m.except))
    out))

(fn state-available? [b-or-options model machine-name state-name]
  "Ob ein Zustand der Maschine machine-name gilt: Ein Zustand clip= gilt nur, wenn das Modell einen der Abläufe hat
  (Übergänge dorthin ruhen sonst); Teilgraphen und Maschinen gelten immer."
  (let [machine (. model.blocks machine-name)
        state (and machine (. machine.states state-name))]
    (if (not state) false
        (not state.fields.clip) true
        (let [b (new-builder model (initial-state model) b-or-options)]
          (not= nil (resolve-clip b state.fields.clip))))))

{: limits : codes : flags : shapes : initial-state : program : refresher : refresh : gates-changed? : gates-differing : arrays : signature
 : state-available? : pace-rate
 : weights-1d}
