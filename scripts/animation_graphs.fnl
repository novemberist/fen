;; Animationsgraphen zur Laufzeit: liest eine Datei .animgraph (animgraph_text, animgraph_check), hält je Entity den
;; Stand (Parameter, Zustandsmaschinen, Einmal), wertet in festen Schritten die Übergänge aus und schreibt das
;; Mischprogramm (animgraph_compile → engine.mix-program). Beim gleichen Aufbau schreibt ein Schritt nur Tempi, Gewichte
;; und Zeiten aus Parametern in die festen FFI-Felder.
;;
;;   (local graphs (require :animation_graphs))
;;   (graphs.set-animation-graph body "assets/animations/figure.animgraph" {:animations {:idle "Stehen"}})
;;   (graphs.set-animation-parameter body :speed 1.2)     ; je Schritt, dann
;;   (graphs.advance-animation-graph body dt)              ; Übergänge, Programm
;;   (graphs.animation-state body :Bewegung)               ; "Gehen"
;;
;; Der Stand liegt in _G (überlebt F5), je Kennung der Entity; clear-world räumt ihn ab. Graphen aus der Komponente
;; animation graph= einer Szene rücken ohne Aufruf im Spielskript von selbst vor (entity_scripts.self-step); ein Spiel,
;; das step-animation-graphs selbst ruft, behält den Takt.
(local engine (require :engine))
(local entity-scripts (require :entity_scripts))
(local text (require :animgraph_text))
(local check (require :animgraph_check))
(local conditions (require :animgraph_conditions))
(local compile (require :animgraph_compile))

(local shared (or (rawget _G :__engine-animation-graphs)
                  (let [fresh {:graphs {} :files {} :order []}]
                    (rawset _G :__engine-animation-graphs fresh)
                    fresh)))
;; scene: Graphen aus Szenen (Entity → Stand) für den Selbstlauf; ein Eintrag, dessen Stand nicht mehr der der Entity
;; ist, fällt beim nächsten Durchlauf weg. Ein Stand von davor (F5) bekommt die Tabelle hier.
(when (not shared.scene) (set shared.scene {}))

;; Sooft je Programm stehen Spieler und Rampen in den FFI-Feldern.
(local per-slot 16)
(local seconds-shape 2)

;;; Dateien

(fn read-all [path]
  (let [file (io.open path "rb")]
    (when file
      (let [content (file:read "*a")]
        (file:close)
        content))))

(fn load-graph [path]
  "Das geprüfte Modell der Datei path (Projektpfad) oder nil und Grund. Einmal je Pfad gelesen; Meldungen der Prüfung
  stehen einmal im Terminal (die Zeile wirkt dann nicht, wie im Editor)."
  (let [known (. shared.files path)]
    (if known (values known.model known.reason)
        (let [real (engine.asset-file path)
              content (and real (read-all real))
              (document reason) (if content (text.read-text content path) (values nil (.. path ": Datei fehlt")))
              (model issues) (if document (check.run document :figure) nil)
              entry {: model :reason (when (not model) reason)}]
          (each [_ item (ipairs (or issues []))]
            (print (.. "Animationsgraph " item.text)))
          (tset shared.files path entry)
          (values entry.model entry.reason)))))

(fn define-graph [path content options]
  "Legt den Graphen path aus dem Text content an, statt ihn zu lesen (Drehbücher, Vorschau im Editor). Liefert das
  Modell oder nil und Grund. options :quiet: keine Meldungen der Prüfung im Terminal (der Editor zeigt sie selbst)."
  (let [(document reason) (text.read-text content path)
        (model issues) (if document (check.run document :figure) nil)]
    (when (not (and options options.quiet))
      (each [_ item (ipairs (or issues []))]
        (print (.. "Animationsgraph " item.text))))
    (tset shared.files path {: model :reason (when (not model) reason)})
    (values model reason)))

(fn forget-graph-files []
  "Vergisst die gelesenen Dateien (nach einer Änderung); die laufenden Graphen behalten ihr Modell."
  (each [k (pairs shared.files)] (tset shared.files k nil)))

;;; Stand je Entity

;; Stand der Nachbesserungen (<Quelle>.clips). clip_files.reload (F6) und der Editor zählen ihn hoch,
;; wenn sie der Engine neue melden; ein Graph, der einen älteren Stand kennt, schlägt seine Abläufe neu nach (Namen der
;; Kurven, Dauer, Wegspur) und schreibt das Programm ganz. Ohne Neuladen bleibt alles wie zuvor.
(fn edits-stamp [] (rawget _G :__engine-clip-edits-stamp))

(fn instance [entity]
  (and entity (. shared.graphs entity)))

(fn clip-lookup [inst]
  "Ablauf nach Namen für den Übersetzer: Nummer und Dauer im Modell der Entity, gemerkt je Name."
  (fn [name]
    (let [known (. inst.clips name)]
      (if (not= known nil) (or known nil)
          (let [index (engine.find-animation inst.entity name)
                pace (and index (> index 0) (engine.animation-pace inst.entity index))
                curves (and index (> index 0) (engine.animation-curve-names inst.entity index))
                info (when (and index (> index 0))
                       ;; pace aus der <Quelle>.clips (natural-of) und ob der Ablauf Weg aus der Pose nimmt;
                       ;; Namen seiner Wertkurven (nil ohne).
                       {: index :duration (engine.animation-duration inst.entity index)
                        :pace (when (and pace (> pace 0)) pace)
                        :root (not= nil (engine.animation-root-motion inst.entity index))
                        :curves (when (and curves (> (length curves) 0)) curves)})]
            (tset inst.clips name (or info false))
            info)))))

(fn node-lookup [inst]
  "Ob das Modell der Entity einen Knoten hat (für den Übersetzer: Masken und Neigen an fehlenden Knoten fallen aus),
  gemerkt je Name."
  (fn [name]
    (let [known (. inst.nodes name)]
      (if (not= known nil) known
          (let [yes (not= nil (engine.node-visible? inst.entity name))]
            (tset inst.nodes name yes)
            yes)))))

(fn child [inst path id]
  "Der Pfad path/id, gemerkt: Ein Schritt legt im eingeschwungenen Zustand keine neuen Texte an."
  (let [known (. inst.paths path)]
    (if (and known (. known id)) (. known id)
        (let [row (or known {})
              text (.. path "/" id)]
          (tset inst.paths path row)
          (tset row id text)
          text))))

(fn available? [inst machine-name state-name]
  "Ob ein Zustand gilt (ein Zustand clip=, dessen Abläufe das Modell nicht hat, gilt nicht; gemerkt)."
  (let [row (. inst.available machine-name)
        known (and row (. row state-name))]
    (if (not= known nil) known
        (let [yes (compile.state-available? inst.options inst.model machine-name state-name)
              row (or row {})]
          (tset inst.available machine-name row)
          (tset row state-name yes)
          yes))))

(fn resolved-clip [inst machine-name state-name]
  "Nummer und Schleife des Ablaufs eines Zustands clip= (erster vorhandener), sonst nil."
  (let [machine (. inst.model.blocks machine-name)
        state (and machine (. machine.states state-name))
        fields (and state state.fields)]
    (when (and fields fields.clip)
      (var found nil)
      (each [_ name (ipairs fields.clip) &until found]
        (let [real (or (and inst.rename.animations (. inst.rename.animations name)) name)
              info (inst.lookup real)]
          (when info (set found info.index))))
      (when found
        (values found (if (= fields.loop nil) true fields.loop))))))

(fn fields-of []
  (engine.mix-fields))

(fn ffi-index [inst i]
  (+ (* (- inst.slot 1) per-slot) (- i 1)))

(fn player-time [inst key]
  "Zeit und Dauer des Spielers mit dem (unverzierten) Schlüssel key im zuletzt geschriebenen Programm, sonst nil."
  (let [i (. inst.player-index key)]
    (when (and inst.slot i)
      (let [f (fields-of)]
        (values (. f.player-time (ffi-index inst i)) (. f.player-duration (ffi-index inst i)))))))

(fn ramp-value [inst r]
  (when (and inst.slot r)
    (. (fields-of) :ramp-value (ffi-index inst r))))

;;; Schlüssel der Spieler

(fn decorate [inst key]
  "Der Schlüssel eines Spielers mit der Zahl der Eintritte jedes Zustands und Einmal darüber: Wer einen Zustand neu
  betritt, beginnt seinen Ablauf von vorn (wie play), statt die Zeit eines früheren Spielers zu übernehmen."
  (let [found []]
    (each [prefix count (pairs inst.entries)]
      (when (or (= key prefix) (= (key:sub 1 (+ (length prefix) 1)) (.. prefix "/")))
        (table.insert found (.. prefix "=" count))))
    ;; Sortiert: die Folge von pairs hängt an der Geschichte der Tabelle, der Schlüssel darf es nicht.
    (table.sort found)
    (.. key "@" (table.concat found "@"))))

(fn enter [inst path]
  (tset inst.entries path (+ 1 (or (. inst.entries path) 0))))

;;; Übergänge

(var walk-graph nil)

(var seen-entity nil)
(var seen-kind nil)
(var seen false)
(fn see [entity k]
  (when (and (= entity seen-entity) (= k seen-kind)) (set seen true)))

(fn event-seen? [inst kind]
  (set seen-entity inst.entity)
  (set seen-kind kind)
  (set seen false)
  (engine.each-animation-event see)
  seen)

(fn kind-of [inst name]
  (or (. inst.kinds name)
      (let [kind (engine.animation-event-kind name)]
        (tset inst.kinds name kind)
        kind)))

(fn holds? [inst machine-name path entry transition]
  "Ob alle Angaben des Übergangs gelten (when, after, event)."
  (and (or (not transition.when) (conditions.evaluate transition.when inst.state.params))
       (or (not transition.after)
           (if (= transition.after "end")
               (let [(time duration) (player-time inst (child inst path entry.current))]
                 (and time (> duration 0) (>= time duration)))
               (>= (or entry.since 0) transition.after)))
       (or (not transition.event) (event-seen? inst (kind-of inst transition.event)))))

(fn clear-changes [inst]
  (for [i (length inst.changes) 1 -1] (tset inst.changes i nil)))

(fn note-change [inst path from to]
  (table.insert inst.changes {:machine path : from : to}))

(fn switch [inst machine-name path entry to transition]
  "Der Wechsel in den Zustand to. Wie play: derselbe Ablauf läuft ohne Übergang weiter; sonst Überblenden über fade
  mit dem bisherigen Ziel als Quelle (ein älterer Anteil fällt weg), beim ersten Schritt und aus der Ruhelage sofort."
  (let [from entry.current
        (clip-from loop-from) (resolved-clip inst machine-name from)
        (clip-to loop-to) (resolved-clip inst machine-name to)
        fade (if (or inst.starting inst.fresh (not clip-from)) 0 (or transition.fade 0))]
    (if (and clip-from (= clip-from clip-to) (= loop-from loop-to))
        ;; Derselbe Ablauf: Zeit übernehmen, ein laufendes Überblenden läuft weiter.
        (let [(time) (player-time inst (.. path "/" from))]
          (when time (tset inst.state.times (.. path "/" to) time))
          (tset inst.entries (.. path "/" to) (. inst.entries (.. path "/" from)))
          ;; Die Schrittuhr des Wegs geht mit, das Überblenden läuft weiter.
          (when inst.root-list
            (when (not inst.root-carry) (set inst.root-carry {}))
            (tset inst.root-carry (.. path "/" to) (.. path "/" from)))
          (set entry.current to))
        (do
          (set entry.previous (when (> fade 0) from))
          (set entry.current to)
          (set entry.elapsed 0)
          ;; Zeit des Übergangs in Schritten für das Gewicht des Wegs (since beginnt auch beim Wechsel auf
          ;; denselben Ablauf von vorn, das Überblenden nicht).
          (set entry.faded 0)
          (set entry.fade fade)
          (set entry.sync transition.sync)
          (enter inst (.. path "/" to))))
    (set entry.since 0)
    (set inst.rewrite true)
    (note-change inst path from to)))

(fn walk-machine [inst machine-name path]
  (let [machine (. inst.model.blocks machine-name)]
    (when (and machine (> (length machine.state-order) 0))
      (var entry (. inst.state.machines path))
      (when (not entry)
        (set entry {:current (. machine.state-order 1) :since 0})
        (tset inst.state.machines path entry)
        (enter inst (.. path "/" entry.current)))
      ;; Ist das Überblenden zu Ende (die Rampe zählt Sekunden), fällt die Quelle weg.
      (when entry.previous
        (let [elapsed (ramp-value inst (. inst.fades path))]
          (when elapsed (set entry.elapsed elapsed))
          (when (>= (or entry.elapsed 0) (or entry.fade 0))
            (set entry.previous nil)
            (set inst.rewrite true))))
      (var done false)
      (each [_ transition (ipairs machine.transitions) &until done]
        (when (and (or (= transition.from "*") (= transition.from entry.current))
                   (available? inst machine-name transition.to)
                   (holds? inst machine-name path entry transition))
          (set done true)
          (each [_ name (ipairs transition.triggers)] (tset inst.state.params name false))
          (when (not= transition.to entry.current)
            (switch inst machine-name path entry transition.to transition))))
      (let [state (. machine.states entry.current)
            fields (and state state.fields)
            key (child inst path entry.current)]
        (when fields
          (if fields.graph (walk-graph inst (. inst.model.blocks fields.graph) key)
              fields.machine (walk-machine inst fields.machine key)))))))

(fn shot [inst node path]
  "Einmal: der Auslöser startet den Schuss (einblenden über fade), kurz vor seinem Ende blendet er über fade-out aus."
  (let [fields node.fields
        trigger fields.trigger
        live (. inst.state.oneshots path)
        fade (or fields.fade 0)
        out (or (and live live.fade-out) fields.fade-out fade)]
    (when live
      (let [weight (ramp-value inst (. inst.shots path))]
        (when weight (set live.weight weight)))
      (if (and (<= live.target 0) (<= (or live.weight 0) 0))
          (do (tset inst.state.oneshots path nil) (set inst.rewrite true))
          (> live.target 0)
          (let [(time duration) (player-time inst (child inst path "shot"))]
            (when (and time duration (> duration 0) (>= time (- duration out)))
              (set live.target 0)
              (set live.rate (if (> out 0) (/ 1 out) 0))
              (set inst.rewrite true)))))
    (when (= (. inst.state.params trigger) true)
      (tset inst.state.params trigger false)
      ;; Läuft der Schuss noch, blendet er von seinem jetzigen Gewicht weiter ein (der Ablauf beginnt von vorn);
      ;; neu von 0 fiele die Pose ein Bild lang auf die Grundlage zurück.
      (let [prior (. inst.state.oneshots path)
            from (if (<= fade 0) 1 prior (or prior.weight 0) 0)]
        (tset inst.state.oneshots path {:weight from :target 1 :rate (if (> fade 0) (/ 1 fade) 0)}))
      (enter inst (.. path "/shot"))
      (set inst.rewrite true))))

(set walk-graph
     (fn [inst block path]
       (when block
         (each [_ id (ipairs block.node-order)]
           (let [node (. block.nodes id)]
             (when node
               (case node.kind
                 :machine (walk-machine inst node.fields.machine (child inst path id))
                 :oneshot (shot inst node (child inst path id)))))))))

;;; Wurzelbewegung
;;
;; Die Zeiten der Spieler rücken je Bild vor (engine_mix); der Weg der Wurzel ist Spiellogik und darf nicht an der
;; Bildrate hängen. Deshalb führt der Graph je Spieler, dessen Ablauf Weg aus der Pose nimmt (Zeile root der
;; <Quelle>.clips), eine Schrittuhr (root-clocks, Schlüssel wie engine.mix-program) und rückt sie je Schritt um
;; dt · Tempo vor (Schleife modulo, sonst begrenzt; Synchrongruppe: der Führende nach der Regel von advance_mix, die
;; anderen seine Phase). Gewichte je Schritt: Überblenden einer Maschine s²(3 − 2s) aus der Zeit im Zustand, Einmal ein
;; eigenes Gewicht je Schritt, sonst das Ziel der Rampe; Masken und add tragen nur den Weg ihres Eingangs base.
;; Ohne solche Spieler: kein Aufruf, keine Tabelle (root-list ist nil).
;;
;; Spieler, deren Ablauf Wertkurven trägt, bekommen dieselben Schrittuhren und Gewichte. Je Schritt ist der Wert einer
;; Kurve Σ w · Wert(Uhr) über die Spieler mit dieser Kurve, geteilt durch deren Gewichtssumme (ein Ablauf ohne die Kurve
;; zählt nicht); danach bekommt ein Parameter number gleichen Namens den Wert (wie in Unity). Welche Namen Parameter
;; sind, merkt sich root-plan je Programm. Ohne Kurven: curve-names ist nil, nichts davon läuft.

(fn smooth [v]
  (let [s (math.max 0 (math.min 1 v))] (* s s (- 3 (* 2 s)))))

(fn curve-plan [inst]
  "Namen der Wertkurven der Spieler des Programms (Folge des ersten Auftretens), Summen je Name und die Namen, die
  ein Parameter number des Graphen sind. nil ohne Kurven. Vorhandene Summen bleiben (Spielstand, gleicher Name)."
  (var names nil)
  (each [_ p (ipairs inst.prog.players)]
    (let [info (and p.name (> p.clip 0) (. inst.clips p.name))]
      (when (and info info.curves)
        (when (not names) (set names []))
        (each [_ name (ipairs info.curves)]
          (when (not (accumulate [seen false _ known (ipairs names)] (or seen (= known name))))
            (table.insert names name))))))
  (set inst.curve-names names)
  (if (not names)
      (do (set inst.curve-params nil) (set inst.curve-sum nil) (set inst.curve-weight nil))
      ;; Neue Tabellen nur beim ganzen Schreiben; Namen, die das Programm nicht mehr trägt, fallen heraus.
      (let [old-sum (or inst.curve-sum {})
            old-weight (or inst.curve-weight {})
            sum {}
            weight {}]
        (each [_ name (ipairs names)]
          (tset sum name (or (. old-sum name) 0))
          (tset weight name (or (. old-weight name) 0)))
        (set inst.curve-sum sum)
        (set inst.curve-weight weight)
        (set inst.curve-params
             (icollect [_ name (ipairs names)]
               (let [parameter (. inst.model.parameters name)]
                 (when (and parameter (= parameter.type "number")) name)))))))

(fn root-plan [inst arrays]
  "Nach dem Schreiben eines Programms: welche Spieler eine Wegspur haben (und wer in ihrer Synchrongruppe mitläuft),
  ihre Uhren (vorhandene bleiben, neue beginnen bei der Zeit des Spielers), Rampen der Überblenden und des Einmal."
  (var tracked nil)
  (var any false)
  (var any-root false)
  (each [_ p (ipairs inst.prog.players)]
    (let [info (and p.name (> p.clip 0) (. inst.clips p.name))]
      (when (and info (or info.root info.curves)) (set any true))
      (when (and info info.root) (set any-root true))))
  (set inst.root-has any-root)
  (when any
    (let [groups {}]
      (set tracked [])
      (each [i p (ipairs inst.prog.players)]
        (let [info (and p.name (> p.clip 0) (. inst.clips p.name))]
          (when (and info (or info.root info.curves))
            (table.insert tracked i)
            (when (> (or p.group 0) 0) (tset groups p.group true)))))
      (each [i p (ipairs inst.prog.players)]
        (when (and (> (or p.group 0) 0) (. groups p.group))
          (var known false)
          (each [_ j (ipairs tracked)] (when (= i j) (set known true)))
          (when (not known) (table.insert tracked i))))))
  (curve-plan inst)
  (if (not tracked)
      (do (set inst.root-list nil) (set inst.root-clocks nil))
      (let [old (or inst.root-clocks {})
            ;; Uhren nach unverziertem Schlüssel: Ein Wechsel auf denselben Ablauf (switch) nimmt die Uhr mit.
            old-plain (collect [key clock (pairs old)] (values (. (or inst.root-bare {}) key) clock))
            carry (or inst.root-carry {})
            clocks {}
            bare-of {}
            f (fields-of)]
        (each [_ i (ipairs tracked)]
          (let [key (. arrays.player_key i)
                bare (. inst.prog.players i :key)
                from (. carry bare)
                clock (or (. old key) (and from (. old-plain from)) (. f.player-time (ffi-index inst i)))]
            (tset clocks key clock)
            (tset bare-of key bare)))
        (set inst.root-bare bare-of)
        (set inst.root-carry nil)
        (set inst.root-list tracked)
        (set inst.root-keys arrays.player_key)
        (set inst.root-clocks clocks)
        (set inst.fade-ramps (collect [path r (pairs (or inst.prog.fades {}))] (values r path)))
        (set inst.shot-ramps (collect [path r (pairs (or inst.prog.shots {}))] (values r path)))
        (set inst.shot-steps (or inst.shot-steps {}))
        (when (not inst.root-regs) (set inst.root-regs (fcollect [_ 1 (* 8 per-slot)] 0)))
        (when (not inst.root-moves) (set inst.root-moves (fcollect [_ 1 (* 2 per-slot)] 0)))
        (when (not inst.root-out) (set inst.root-out {:dx 0 :dy 0 :dz 0 :dyaw 0 :share 0})))))

(fn ramp-weight [inst r dt]
  "Wirksames Gewicht der Rampe r auf der Seite des Schritts."
  (let [path (. inst.fade-ramps r)
        shot (. inst.shot-ramps r)]
    (if path
        (let [entry (. inst.state.machines path)
              fade (or (and entry entry.fade) 0)]
          (if (<= fade 0) 1 (smooth (/ (or entry.faded entry.since 0) fade))))
        shot
        (let [live (. inst.state.oneshots shot)
              target (or (and live live.target) 0)
              rate (or (and live live.rate) 0)
              was (and live (. inst.shot-steps shot))
              now (if (not live) 0
                      (= was nil) (or live.weight 0)
                      (<= rate 0) target
                      (> target was) (math.min target (+ was (* rate dt)))
                      (math.max target (- was (* rate dt))))]
          (tset inst.shot-steps shot (when live now))
          (smooth now))
        (let [ramp (. inst.prog.ramps r)
              target (. (fields-of) :ramp-target (ffi-index inst r))]
          (if (= ramp.shape :smooth) (smooth target) target)))))

(fn leader-of [inst group]
  "Der Führende einer Synchrongruppe wie in advance_mix: größtes Gewicht seiner Rampe (0: 1), bei Gleichstand der
  meldende, dann die kleinere Nummer; ohne Dauer nur, wenn keiner eine hat."
  (var best nil)
  (var best-weight 0)
  (var best-reports false)
  (each [i p (ipairs inst.prog.players)]
    (when (and (= p.group group) (or (> (or p.duration 0) 0) (not best)))
      ;; Ziel der Rampe (Seite des Schritts), nicht ihr Wert je Bild.
      (let [w (if (and p.ramp (> p.ramp 0)) (or (. (fields-of) :ramp-target (ffi-index inst p.ramp)) 0) 1)
            better (or (not best)
                       (and (> (or p.duration 0) 0) (<= (or (. inst.prog.players best :duration) 0) 0))
                       (> w best-weight)
                       (and (= w best-weight) p.reports (not best-reports)))]
        (when better
          (set best i)
          (set best-weight w)
          (set best-reports (if p.reports true false))))))
  best)

(fn advance-clock [p t0 dt rate]
  "Neue Uhr und Zeit ohne Umlauf (für den Weg) eines Spielers nach dt mit rate."
  (let [d (or p.duration 0)
        t1 (+ t0 (* dt rate))]
    (if (<= d 0) (values 0 t1)
        p.loop (values (% t1 d) t1)
        (let [c (math.max 0 (math.min d t1))] (values c c)))))

(fn step-clocks [inst dt]
  "Rückt die Schrittuhren vor; in root-moves je Spieler die Zeit davor und danach (ohne Umlauf, für den Weg)."
  (let [f (fields-of)
        moves inst.root-moves]
    (each [_ i (ipairs inst.root-list)]
      (let [p (. inst.prog.players i)]
        (when (<= (or p.group 0) 0)
          (let [key (. inst.root-keys i)
                t0 (or (. inst.root-clocks key) 0)
                rate (. f.player-rate (ffi-index inst i))
                (clock t1) (advance-clock p t0 dt rate)]
            (tset inst.root-clocks key clock)
            (tset moves (+ (* 2 (- i 1)) 1) t0)
            (tset moves (+ (* 2 (- i 1)) 2) t1)))))
    ;; Synchrongruppen: der Führende wie oben, die anderen in seiner Phase.
    (each [_ i (ipairs inst.root-list)]
      (let [p (. inst.prog.players i)]
        (when (and (> (or p.group 0) 0) (= (leader-of inst p.group) i))
          (let [key (. inst.root-keys i)
                d (or p.duration 0)
                t0 (or (. inst.root-clocks key) 0)
                rate (. f.player-rate (ffi-index inst i))
                (clock t1) (advance-clock p t0 dt rate)
                phase0 (if (> d 0) (/ t0 d) 0)
                step (if (> d 0) (/ (- t1 t0) d) 0)]
            (tset inst.root-clocks key clock)
            (tset moves (+ (* 2 (- i 1)) 1) t0)
            (tset moves (+ (* 2 (- i 1)) 2) t1)
            (each [_ j (ipairs inst.root-list)]
              (let [q (. inst.prog.players j)]
                (when (and (not= j i) (= q.group p.group))
                  (let [e (or q.duration 0)
                        from (* phase0 e)
                        to (+ from (* step e))]
                    (tset inst.root-clocks (. inst.root-keys j) (if (and q.loop (> e 0)) (% to e) (math.max 0 (math.min e to))))
                    (tset moves (+ (* 2 (- j 1)) 1) from)
                    (tset moves (+ (* 2 (- j 1)) 2) to)))))))))))

(fn step-root [inst dt]
  "Ein Schritt der Wurzelbewegung: Uhren, Weg je Spieler, Gewichte aus dem Programm, Summe in root-out."
  (step-clocks inst dt)
  (let [moves inst.root-moves
        regs inst.root-regs
        out inst.root-out
        players inst.prog.players]
    (set out.dx 0) (set out.dy 0) (set out.dz 0) (set out.dyaw 0) (set out.share 0)
    ;; Gewichte: je Platz die Anteile der Spieler (Platz s, Spieler i an (s − 1) · 16 + i).
    (each [_ op (ipairs inst.prog.ops)]
      (let [o (* (- op.out 1) per-slot)]
        (case op.code
          :pose (do (for [i 1 per-slot] (tset regs (+ o i) 0))
                    (when (and op.a (> op.a 0)) (tset regs (+ o op.a) 1)))
          :mix (let [w (math.max 0 (math.min 1 (if (and op.ramp (> op.ramp 0)) (ramp-weight inst op.ramp dt) 1)))
                     a (* (- op.a 1) per-slot)
                     b (* (- op.b 1) per-slot)]
                 (for [i 1 per-slot]
                   (tset regs (+ o i) (if (>= w 1) (. regs (+ b i))
                                          (+ (* (- 1 w) (. regs (+ a i))) (* w (. regs (+ b i))))))))
          (where (or :mask :add)) (let [a (* (- op.a 1) per-slot)]
                                    (when (not= op.out op.a)
                                      (for [i 1 per-slot] (tset regs (+ o i) (. regs (+ a i))))))
          _ nil)))
    (let [result (* (- (or inst.prog.output 1) 1) per-slot)]
      (each [_ i (ipairs inst.root-list)]
        (let [p (. players i)
              info (and p.name (. inst.clips p.name))
              w (. regs (+ result i))]
          (when (and info info.root (> w 0))
            (let [(dx dy dz dyaw) (engine.animation-root-delta inst.entity p.clip (. moves (+ (* 2 (- i 1)) 1))
                                                               (. moves (+ (* 2 (- i 1)) 2)) p.loop)]
              (when dx
                (set out.dx (+ out.dx (* w dx)))
                (set out.dy (+ out.dy (* w dy)))
                (set out.dz (+ out.dz (* w dz)))
                (set out.dyaw (+ out.dyaw (* w dyaw)))
                (set out.share (+ out.share w)))))))
      ;; Wertkurven mit denselben Gewichten zur Schrittuhr (Zeit nach dem Schritt).
      (when inst.curve-names
        (let [sum inst.curve-sum
              weight inst.curve-weight]
          (each [_ name (ipairs inst.curve-names)]
            (tset sum name 0)
            (tset weight name 0))
          (each [_ i (ipairs inst.root-list)]
            (let [p (. players i)
                  info (and p.name (. inst.clips p.name))
                  w (. regs (+ result i))]
              (when (and info info.curves (> w 0))
                (let [t (or (. inst.root-clocks (. inst.root-keys i)) 0)]
                  (each [k name (ipairs info.curves)]
                    (tset sum name (+ (. sum name) (* w (engine.animation-curve-value inst.entity p.clip k t))))
                    (tset weight name (+ (. weight name) w)))))))
          ;; Ein Parameter number gleichen Namens folgt der Kurve (nach dem Schritt des Spiels, überschreibt).
          (each [_ name (ipairs inst.curve-params)]
            (let [w (. weight name)]
              (when (> w 0) (tset inst.state.params name (/ (. sum name) w)))))
          (set inst.curve-step true)))))
    (set inst.root-step true))

(fn root-motion [entity]
  "Der Weg der Wurzel im letzten Schritt des Graphen der Entity (nach advance-animation-graph): dx dy dz im Raum
  des Modells (Blick entlang +z), dyaw (Bogenmaß) und share, der Anteil der Pose, der Weg trägt (0 bis 1; im Übergang
  von Gehen nach Stehen fällt er mit der Überblendung). Der Weg ist schon gewichtet: Eine Steuerung bewegt die Kapsel
  um (dx, dz) und lässt der Eingabe (1 − share). nil, wenn kein Ablauf des Programms Weg aus der Pose nimmt."
  (let [inst (instance entity)]
    (when (and inst inst.root-list inst.root-has inst.root-step (not inst.suspended))
      (let [out inst.root-out]
        (values out.dx out.dy out.dz out.dyaw out.share)))))

(fn animation-curve [entity name]
  "Wert der Wertkurve name (Zeile curve der <Quelle>.clips) für die Entity im letzten Schritt: mit Graph Σ w · Wert
  über die Spieler, deren Ablauf die Kurve trägt, geteilt durch deren Gewichtssumme (Überblenden, Mischraum, Einmal wie
  root-motion); ohne Graph der Ablauf von play zu seiner Zeit. nil, wenn kein laufender Ablauf die Kurve trägt (oder ihr
  Gewicht 0 ist). Mit Graph legt der Aufruf nichts an (je Schritt)."
  ;; Ein ruhender Graph (play spielt weiter) liefert wie ohne Graph den Ablauf von play.
  (let [inst (instance entity)]
    (if (and inst (not inst.suspended))
        (when (and inst.curve-names inst.curve-step)
          (let [w (. inst.curve-weight name)]
            (when (and w (> w 0)) (/ (. inst.curve-sum name) w))))
        (let [current (engine.current-animation entity)]
          (when (and current (> current 0))
            (engine.animation-curve-at entity current name (engine.animation-time entity)))))))

(fn apply-root-motion [entity]
  "Setzt Ort und Drehung der Entity selbst um den Weg des letzten Schritts (für Dinge ohne Körper: Requisiten,
  Zwischensequenzen; Figure und Npc nehmen :root-motion). Wahr, wenn es einen Weg gab."
  (let [(dx dy dz dyaw) (root-motion entity)
        place (and dx (engine.slot entity))]
    (when place
      (let [turn (. engine.rotation-y place)
            c (math.cos turn)
            s (math.sin turn)]
        (engine.set-position entity (+ (. engine.position-x place) (* dx c) (* dz s)) (+ (. engine.position-y place) dy)
                             (+ (. engine.position-z place) (- (* dz c) (* dx s))))
        (engine.set-rotation entity (. engine.rotation-x place) (+ turn dyaw) (. engine.rotation-z place))
        true))))

(fn clip-destination [entity clip seconds loop]
  "Wo die Entity nach seconds Sekunden des Ablaufs clip (Name oder Nummer) ohne Hindernis stünde: die Wegspur an
  Ort und Gier der Entity gelegt. Liefert x y z yaw oder nil (kein Ablauf, keine Spur). loop wie animation-root-at."
  (let [index (if (= (type clip) :number) clip (engine.find-animation entity clip))
        place (engine.slot entity)
        (x y z yaw) (when (and index (> index 0) place) (engine.animation-root-at entity index seconds loop))]
    (when x
      (let [turn (. engine.rotation-y place)
            c (math.cos turn)
            s (math.sin turn)]
        (values (+ (. engine.position-x place) (* x c) (* z s)) (+ (. engine.position-y place) y)
                (+ (. engine.position-z place) (- (* z c) (* x s))) (+ turn yaw))))))

;;; Programm schreiben

;; Rückrufe für compile.refresh: schreiben in die festen FFI-Felder des Programms (einmal je Graph angelegt).
(fn writers [inst]
  (set inst.on-rate (fn [i v] (tset (. (fields-of) :player-rate) (ffi-index inst i) v)))
  (set inst.on-time (fn [i v] (tset (. (fields-of) :player-time) (ffi-index inst i) v)))
  (set inst.on-ramp (fn [i v target-only]
                      (let [f (fields-of)]
                        ;; Ein Gewicht mit fade= (Maske) läuft in der Engine auf sein Ziel zu: nur das Ziel.
                        (when (not target-only) (tset f.ramp-value (ffi-index inst i) v))
                        (tset f.ramp-target (ffi-index inst i) v))))
  (set inst.weight-of (fn [r] (ramp-value inst r))))

(fn keep-weights [inst]
  "Die Gewichte der Masken mit fade= aus dem letzten Programm in den Stand (Wert der Rampe; ausgefallen: 0), damit ein
  neu geschriebenes Programm dort weiterblendet."
  (when inst.prog
    (each [path r (pairs (or inst.prog.weights {}))]
      (tset inst.state.weights path (if r (or (ramp-value inst r) 0) 0)))))

(fn write-full [inst]
  "Übersetzt den Graphen im jetzigen Stand und schreibt das ganze Programm (Wechsel, neuer Aufbau, erster Schritt)."
  (keep-weights inst)
  (let [(prog reason) (compile.program inst.model inst.state inst.options)]
    (if (not prog)
        (do (when (not= reason inst.failed)
              (print (.. "Animationsgraph " inst.path ": " (tostring reason)))
              (set inst.failed reason))
            (set inst.prog nil)
            false)
        (let [arrays (compile.arrays prog)]
          (set arrays.player_key (icollect [_ key (ipairs arrays.player_key)] (decorate inst key)))
          (when inst.starting
            (set arrays.player_rate (icollect [_ _ (ipairs arrays.player_rate)] 0)))
          (let [(written why) (engine.mix-program inst.entity arrays)]
            (if written
                (set inst.slot written)
                (do (set inst.slot nil)
                    (when (not= why inst.failed)
                      (print (.. "Animationsgraph " inst.path ": mix-program " (tostring why)))
                      (set inst.failed why)))))
          (set inst.rewrite false)
          (set inst.prog prog)
          (set inst.fades prog.fades)
          (set inst.shots prog.shots)
          (set inst.player-index (collect [i p (ipairs prog.players)] (values p.key i)))
          ;; Schrittuhren der Wurzelbewegung (nur mit Spielern, deren Ablauf Weg aus der Pose nimmt).
          (if inst.slot (root-plan inst arrays) (set inst.root-list nil))
          ;; Übernommene Zeiten gelten einmal (Spielstand, derselbe Ablauf in einem anderen Zustand).
          (each [k (pairs inst.state.times)] (tset inst.state.times k nil))
          (set inst.state.gates nil)
          true))))

(fn write-program [inst]
  "Gleicher Aufbau: nur Tempi, Zeiten und Gewichte aus Parametern (compile.refresh, ohne neue Tabellen); sonst ganz.
  Mischräume (:dynamic) übersetzen je Schritt neu, weil der stärkste Punkt den Aufbau wechseln kann."
  (if (and inst.prog inst.slot (not inst.rewrite) (not inst.prog.dynamic) (not inst.starting)
           (= (engine.mix-slot inst.entity) inst.slot)
           (not (compile.gates-changed? inst.refresher inst.prog inst.weight-of)))
      (do (compile.refresh inst.refresher inst.prog inst.on-rate inst.on-time inst.on-ramp)
          true)
      (write-full inst)))

;;; Öffentlich

(fn forget-dead []
  "Räumt die Graphen entfernter Entities ab. Geführte Graphen (:driven) rückt nach despawn niemand mehr vor; ohne das
  blieben sie liegen und meldeten ihre letzten Wechsel immer wieder. Legt nichts an (Zuweisen von nil in pairs ist
  erlaubt)."
  (each [entity (pairs shared.graphs)]
    (when (not (engine.alive? entity)) (tset shared.graphs entity nil))))

(fn has-animation-graph? [entity]
  (not= nil (instance entity)))

(fn clear-animation-graph [entity]
  "Nimmt den Graphen der Entity zurück; ihre Pose kommt wieder aus play."
  (let [inst (instance entity)]
    (when inst
      (tset shared.graphs entity nil)
      (engine.mix-clear entity))))

(fn set-animation-graph [entity path options]
  "Gibt der Entity den Animationsgraphen der Datei path. options: :animations und :nodes (Ersetzungen der Namen von
  Abläufen und Knoten je Figur, wie :animations der Steuerung), :params (Startwerte), :driven (eine Steuerung rückt
  ihn selbst vor; step-animation-graphs lässt ihn aus), :scene (aus der Komponente animation graph= einer Szene: rückt
  ohne Aufruf im Spielskript von selbst vor, scenes.fnl). Bis zum ersten Schritt
  (advance-animation-graph) steht die Zeit (Tempo 0), dann gilt die erste Wahl ohne Überblenden. Liefert den Stand oder
  nil und Grund."
  (forget-dead)
  (let [(model reason) (load-graph path)]
    (if (not model) (values nil reason)
        (let [o (or options {})
              inst {: entity : path : model :rename {:animations o.animations :nodes o.nodes}
                    :state (compile.initial-state model) :entries {} :clips {} :available {} :kinds {} :paths {}
                    :nodes {} :fades {} :shots {} :player-index {} :changes [] :starting true :rewrite true
                    :driven o.driven :scene (when o.scene true) :edits-stamp (edits-stamp)}]
          (set inst.lookup (clip-lookup inst))
          (set inst.options {:clips inst.lookup :rename inst.rename :node? (node-lookup inst)})
          (set inst.refresher (compile.refresher model inst.state inst.options))
          (writers inst)
          (each [name value (pairs (or o.params {}))] (tset inst.state.params name value))
          (tset shared.graphs entity inst)
          (when inst.scene (tset shared.scene entity inst))
          (walk-graph inst (. model.blocks model.main) model.main)
          (clear-changes inst)
          (write-program inst)
          inst))))

(fn set-animation-parameter [entity name value]
  "Setzt einen Parameter des Graphen (gilt ab dem nächsten advance-animation-graph)."
  (let [inst (instance entity)]
    (when inst (tset inst.state.params name value))))

(fn animation-parameter [entity name]
  (let [inst (instance entity)]
    (when inst (. inst.state.params name))))

(fn trigger-animation [entity name]
  "Setzt den Auslöser name; ein Übergang oder Einmal verbraucht ihn, sonst gilt er bis zum Ende des Schritts."
  (set-animation-parameter entity name true))

(fn reset-triggers [inst]
  (each [_ name (ipairs inst.model.parameter-order)]
    (when (= (. inst.model.parameters name :type) "trigger")
      (tset inst.state.params name false))))

(fn advance-animation-graph [entity dt]
  "Ein Schritt des Graphen der Entity: Übergänge (von oben nach unten, der erste gilt), Einmal, dann das Programm."
  (let [inst (instance entity)]
    (when (and inst (not inst.suspended))
      (if (not (engine.alive? entity))
          (tset shared.graphs entity nil)
          (do
            (let [stamp (edits-stamp)]
              (when (not= stamp inst.edits-stamp)
                (set inst.edits-stamp stamp)
                (set inst.clips {})
                (set inst.available {})
                (set inst.rewrite true)))
            (when (and inst.slot (not= (engine.mix-slot entity) inst.slot))
              ;; Das Programm ist weg (anderes Modell, F6): neu nachschlagen und ganz schreiben.
              (set inst.slot nil)
              (set inst.clips {})
              (set inst.nodes {})
              (set inst.available {})
              (set inst.rewrite true))
            (clear-changes inst)
            (each [_ entry (pairs inst.state.machines)]
              (set entry.since (+ (or entry.since 0) (or dt 0)))
              (when entry.faded (set entry.faded (+ entry.faded (or dt 0)))))
            (walk-graph inst (. inst.model.blocks inst.model.main) inst.model.main)
            (set inst.starting false)
            (set inst.fresh false)
            (set inst.root-step false)
            (set inst.curve-step false)
            (write-program inst)
            (when (and inst.root-list inst.slot) (step-root inst (or dt 0)))
            (reset-triggers inst))))))

(fn apply-animation-parameters [entity]
  "Schreibt Parameter, die nach advance-animation-graph im selben Schritt gesetzt wurden (Gewichte, Neigen, Tempi),
  sofort ins Programm, ohne Übergänge zu prüfen; Bit für Bit wie beim nächsten Schritt."
  (let [inst (instance entity)]
    (when (and inst (not inst.suspended) inst.slot (not inst.starting))
      (write-program inst))))

(fn slot-path [inst slot]
  "Der Pfad des Knotens Einmal mit dem Namen slot: im ersten Block graph, sonst der kürzeste unter den schon begangenen
  Pfaden (Teilgraphen laufender Zustände); nil ohne solchen Knoten."
  (let [main (. inst.model.blocks inst.model.main)
        node (and main main.nodes (. main.nodes slot))]
    (if (and node (= node.kind :oneshot)) (child inst inst.model.main slot)
        (do
          (var found nil)
          (var kind-ok false)
          (each [_ block (pairs inst.model.blocks)]
            (let [other (and block.nodes (. block.nodes slot))]
              (when (and other (= other.kind :oneshot)) (set kind-ok true))))
          (when kind-ok
            (each [_ row (pairs inst.paths)]
              (let [text (. row slot)]
                (when (and text (or (not found) (< (length text) (length found))
                               (and (= (length text) (length found)) (< text found))))
                  (set found text)))))
          found))))

(fn play-animation-slot [entity slot clip options]
  "Für Streifen einer Zeitleiste mit slot= (wie eine Montage in einem Slot bei Unreal): spielt den Ablauf clip einmal
  durch den Knoten Einmal slot des Graphen; Beine und Blick laufen weiter. options: :fade (Einblenden, Vorgabe fade
  des Knotens), :fade-out (Vorgabe: fade-out des Knotens, sonst :fade), :time (Sekunden ab Anfang des Ablaufs, nach
  einem Sprung der Zeitleiste). Wie der Auslöser: Läuft der Schuss schon, beginnt der Ablauf von vorn und das Gewicht
  blendet vom jetzigen Wert weiter. Wahr, wenn es den Knoten gibt; ein ruhender Graph spielt nichts."
  (let [inst (instance entity)
        path (and inst (not inst.suspended) (slot-path inst slot))]
    (when path
      (let [o (or options {})
            ;; Der Knoten im ersten Block (Dateifolge), der ein Einmal dieses Namens hat: Felder ohne pairs-Folge.
            node (accumulate [found nil _ name (ipairs (or inst.model.block-order [])) &until found]
                   (let [block (. inst.model.blocks name)
                         n (and block block.nodes (. block.nodes slot))]
                     (when (and n (= n.kind :oneshot)) n)))
            fade (or o.fade node.fields.fade 0)
            out (or o.fade-out node.fields.fade-out fade)
            prior (. inst.state.oneshots path)
            from (if (<= fade 0) 1 prior (or prior.weight 0) 0)]
        (tset inst.state.oneshots path {:weight from :target 1 :rate (if (> fade 0) (/ 1 fade) 0)
                                        :clip clip :fade-out out})
        (enter inst (.. path "/shot"))
        (when (and o.time (> o.time 0)) (tset inst.state.times (.. path "/shot") o.time))
        (set inst.rewrite true)
        (when (not inst.starting) (write-program inst))
        true))))

(fn step-animation-graphs [dt]
  "Ein Schritt aller Graphen, die keine Steuerung führt (Komponente animation.graph in einer Szene, Graphen aus dem
  Code ohne :driven). Figure und Npc rücken ihren Graphen in ihrem eigenen Schritt vor; die Graphen entfernter
  Entities fallen hier weg. Ein Spiel, das dies selbst ruft, behält den Takt: Die Engine rückt die Graphen aus Szenen
  dann nicht von selbst vor (bis zum nächsten Weltleeren)."
  (entity-scripts.claim :animation-graphs)
  (forget-dead)
  (each [entity inst (pairs shared.graphs)]
    (when (not inst.driven) (advance-animation-graph entity dt))))

;; Selbstlauf: ohne Aufruf im Spielskript rücken die Graphen aus der Komponente animation graph= einer Szene von selbst
;; vor, nach den Verhalten des Schritts und nach den Zeitleisten (ein Streifen mit slot= stößt sein Einmal vorher an,
;; wie ein Spielskript, das erst auslöst und dann vorrückt); in der Pause und im Editor nicht. Graphen aus dem Code
;; (ohne :scene) rückt weiter nur ihr Spiel vor: Wer advance-animation-graph je Figur ruft, schritte sonst doppelt.
(entity-scripts.self-step :animation-graphs
                          (fn [dt]
                            ;; Nur die Liste der Szenengraphen: Ohne sie (Figuren, NPCs, Graphen aus dem Code) legt der
                            ;; Läufer nichts an und räumt nichts ab (forget-dead bleibt beim Weg des Spiels).
                            (each [entity inst (pairs shared.scene)]
                              (if (not= (. shared.graphs entity) inst) (tset shared.scene entity nil)
                                  (not inst.driven) (advance-animation-graph entity dt)))))

(fn machine-at [model path]
  "Der Block der Zustandsmaschine mit dem Pfad path (main/knoten, main/knoten/Zustand/knoten im Teilgraphen eines
  Zustands graph=, main/knoten/Zustand für einen Zustand machine=) und, wenn sie an einem Knoten steht, dessen Name.
  Folgt dem Pfad durch das Modell; nil, wenn er keine Maschine nennt."
  (var block nil)
  (var machine nil)
  (var node-id nil)
  (var broken false)
  (each [part (path:gmatch "[^/]+") &until broken]
    (if (not block)
        (set block (. model.blocks part))
        machine
        ;; In einer Maschine: der Zustand führt in seinen Teilgraphen oder in eine weitere Maschine.
        (let [state (and block.states (. block.states part))
              fields (and state state.fields)]
          (set node-id nil)
          (if (and fields fields.graph) (do (set block (. model.blocks fields.graph)) (set machine nil))
              (and fields fields.machine) (do (set block (. model.blocks fields.machine)) (set machine fields.machine))
              (set broken true)))
        ;; In einem Graphen: der Knoten ist eine Maschine oder der Pfad endet woanders.
        (let [node (and block.nodes (. block.nodes part))]
          (if (and node (= node.kind :machine))
              (do (set machine node.fields.machine) (set node-id part) (set block (. model.blocks machine)))
              (set broken true))))
    (when (not block) (set broken true)))
  (when (and (not broken) machine block block.states)
    (values machine node-id)))

(fn named? [model path machine]
  "Ob der Pfad path die Maschine machine nennt: Name ihres Blocks oder Name des Knotens, an dem sie steht."
  (let [(block node-id) (machine-at model path)]
    (and block (or (= block machine) (= node-id machine)))))

(fn animation-state [entity machine]
  "Der laufende Zustand der Zustandsmaschine machine (Name des Blocks oder des Knotens, auch in Teilgraphen; bei
  mehreren Knoten derselben Maschine der mit dem kürzesten Pfad, bei gleicher Länge der im Alphabet erste) oder nil."
  (let [inst (instance entity)]
    (when inst
      (var found nil)
      (var best nil)
      (each [path entry (pairs inst.state.machines)]
        (when (and (named? inst.model path machine)
                   (or (not best) (< (length path) (length best))
                       (and (= (length path) (length best)) (< path best))))
          (set best path)
          (set found entry.current)))
      found)))

(fn force-animation-state [entity machine state fade]
  "Stellt die Zustandsmaschine machine (Name des Blocks oder des Knotens, auch in Teilgraphen) sofort (oder über
  fade) in den Zustand state, ohne Bedingung."
  (let [inst (instance entity)]
    (when inst
      (each [path entry (pairs inst.state.machines)]
        (let [block (machine-at inst.model path)]
          (when (and block (named? inst.model path machine) (not= entry.current state)
                     (. inst.model.blocks block :states state))
            (switch inst block path entry state {:fade (or fade 0)})))))))

(fn set-animation-node [entity name node]
  "Ersetzt zur Laufzeit den Knoten name des Graphen (Wurzel einer Maske oder eines Neigens) durch node im Modell (nil:
  wieder name). Die mitgelieferten Graphen nennen den Oberkörper upper."
  (let [inst (instance entity)]
    (when inst
      (when (not inst.rename.nodes) (set inst.rename.nodes {}))
      (when (not= (. inst.rename.nodes name) node)
        (tset inst.rename.nodes name node)
        (set inst.rewrite true)))))

(fn mixed-for [inst]
  "Ob die Pose des Programms mehr ist als der Ablauf des meldenden Spielers (Überblenden, Einmal, Maske, Mischraum,
  Neigen) und über wie viele Sekunden play sie übernehmen soll: die Restzeit des längsten Überblendens, sonst 0,2.
  nil, wenn sie genau dieser Ablauf ist (dann übernimmt play ohne Unterschied)."
  (let [prog inst.prog]
    (var seconds nil)
    (each [path entry (pairs inst.state.machines)]
      (when entry.previous
        (let [elapsed (or (ramp-value inst (. inst.fades path)) entry.elapsed 0)
              rest (- (or entry.fade 0) elapsed)]
          (when (> rest (or seconds 0)) (set seconds rest)))))
    (var mixed (> (length prog.players) 1))
    (each [_ op (ipairs prog.ops) &until mixed]
      (when (= op.code :tilt)
        (set mixed (or (not= 0 (or (ramp-value inst op.lean) 0)) (not= 0 (or (ramp-value inst op.pitch) 0))))))
    (when (or mixed seconds)
      (or seconds 0.2))))

(fn suspend-animation-graph [entity]
  "Der Graph der Entity ruht, und play übernimmt (eine Gliederpuppe, die fällt oder aufsteht, ein Ablauf zum Umfallen):
  Der Ablauf des Zielzustands läuft in play mit seiner Zeit und seinem Tempo weiter, das Programm geht. Zeigte das
  Programm mehr als diesen Ablauf (mitten im Überblenden, Zielen, Einmal), hält die Entity die gezeigte Pose fest
  (keep-pose) und blendet über die Restzeit des Überblendens (sonst 0,2 s) in play über: Puppe und Umfallen beginnen in
  der Pose, die zu sehen war. Parameter lassen sich weiter setzen; advance-animation-graph tut nichts, bis
  resume-animation-graph. Wahr, wenn er lief."
  (let [inst (instance entity)]
    (when (and inst (not inst.suspended))
      (var found nil)
      (when (and inst.slot inst.prog)
        (each [i p (ipairs inst.prog.players) &until found]
          (when (and p.reports (> p.clip 0)) (set found i))))
      ;; Eine schon gehaltene Pose (liegende Puppe) gilt vor dem Programm: dann nichts festhalten.
      (let [seconds (and found (not (engine.pose-held? entity)) (mixed-for inst))
            held (and seconds (engine.keep-pose entity))]
        (when found
          (let [p (. inst.prog.players found)
                f (fields-of)
                k (ffi-index inst found)
                time (. f.player-time k)
                rate (. f.player-rate k)]
            (engine.play-animation entity p.clip p.loop)
            (engine.set-animation-time entity time)
            (engine.set-animation-speed entity rate)))
        (engine.mix-clear entity)
        (when held (engine.release-pose entity seconds)))
      (set inst.slot nil)
      (set inst.suspended true)
      true)))

(fn resume-animation-graph [entity fade]
  "Der Graph übernimmt wieder (nach suspend-animation-graph): Seine Zustände wählen sofort nach den Parametern, und die
  Pose geht über fade Sekunden (Vorgabe 0,2) aus der von play in die des Graphen über. Wahr, wenn er ruhte."
  (let [inst (instance entity)]
    (when (and inst inst.suspended)
      (let [seconds (or fade 0.2)
            held (and (> seconds 0) (engine.keep-pose entity))]
        (set inst.suspended false)
        (set inst.fresh true)
        (set inst.rewrite true)
        ;; Die Schrittuhren (Wegspur, Kurven) beginnen bei der Zeit der Spieler des neuen
        ;; Programms; die Uhr vom Stand beim Ruhen liefe sonst neben der Pose her.
        (set inst.root-clocks nil)
        (advance-animation-graph entity 0)
        (when held (engine.release-pose entity seconds)))
      true)))

(fn animation-graph-suspended? [entity]
  (let [inst (instance entity)]
    (if (and inst inst.suspended) true false)))

(fn set-animation-clip [entity name clip]
  "Ersetzt zur Laufzeit den Ablauf name des Graphen durch clip im Modell (nil: wieder name)."
  (let [inst (instance entity)]
    (when inst
      (when (not inst.rename.animations) (set inst.rename.animations {}))
      (tset inst.rename.animations name clip)
      (set inst.available {})
      (set inst.rewrite true))))

(fn each-animation-state-change [callback]
  "Ruft callback mit Entity, Pfad der Maschine, bisherigem und neuem Zustand für jeden Wechsel im letzten Schritt jedes
  Graphen."
  (forget-dead)
  (each [entity inst (pairs shared.graphs)]
    (each [_ change (ipairs inst.changes)]
      (callback entity change.machine change.from change.to))))

(fn copy [t]
  (if (= (type t) :table)
      (collect [k v (pairs t)] (values k (copy v)))
      t))

(fn may-drop? [inst machines oneshots]
  "Ob eine neue Übersetzung aus dem gespeicherten Stand Spieler des laufenden Programms weglassen oder den Aufbau einer
  Maske anders wählen kann: eine Maschine am Ende ihres Überblendens (Rampe = fade), ein
  ausgeblendetes Einmal, eine Maske, deren Aufbau nicht mehr der Regel folgt, ein Programm, das ohnehin neu geschrieben
  wird. Sonst sind die Spieler des Programms genau die der neuen Übersetzung. Legt nichts an."
  (var drop (or (not inst.prog) (not inst.slot) inst.rewrite inst.starting inst.prog.dynamic
                (compile.gates-changed? inst.refresher inst.prog inst.weight-of)))
  (each [_ entry (pairs machines) &until drop]
    (when (and entry.previous (or (<= (or entry.fade 0) 0) (>= (or entry.elapsed 0) entry.fade)))
      (set drop true)))
  (each [_ live (pairs oneshots) &until drop]
    (when (and (<= (or live.weight 0) 0) (<= (or live.target 0) 0))
      (set drop true)))
  drop)

(fn rebuilt-keys [inst machines oneshots gates]
  "Die Schlüssel der Spieler des Programms, das restore-animation-graph aus diesem Stand schriebe (dieselbe Übersetzung,
  compile.program); nil, wenn er sich nicht übersetzen lässt."
  (let [prog (compile.program inst.model {:params inst.state.params : machines : oneshots :times {}
                                          :weights inst.state.weights : gates}
                              inst.options)]
    (when prog (collect [_ p (ipairs prog.players)] (values p.key true)))))

(fn capture-animation-graph [entity options]
  "Stand des Graphen als schlichte Tabelle für einen Spielstand: Datei, Ersetzungen, Parameter (ohne Auslöser),
  Zustände samt Zeit im Übergang, Einmal samt Gewicht, Zeiten und Schrittuhren der Spieler, die das Programm nach dem
  Laden hat, Masken, deren Aufbau von der Regel abweicht (gates). nil ohne Graph. options :full übersetzt immer (für die
  Prüfung des schnellen Wegs)."
  (let [inst (instance entity)]
    (when inst
      (let [machines (copy inst.state.machines)
            oneshots (copy inst.state.oneshots)
            times {}]
        (each [path entry (pairs machines)]
          (when entry.previous
            (let [v (ramp-value inst (. inst.fades path))] (when v (set entry.elapsed v)))))
        (each [path live (pairs oneshots)]
          (let [v (ramp-value inst (. inst.shots path))] (when v (set live.weight v))))
        (keep-weights inst)
        ;; Nur die Zeiten der Spieler, die das neu übersetzte Programm nach dem Laden hat. Am Ende eines
        ;; Überblendens (Rampe = fade) läuft die Quelle noch im Programm, eine Übersetzung aus diesem Stand lässt sie
        ;; weg (Gewicht 0, der nächste Schritt nimmt sie ohnehin heraus, ein neuer Eintritt beginnt bei 0); ihre Zeit
        ;; stünde im ersten Abzug, im zweiten nach dem Laden nicht. Ebenso ein ausgeblendetes Einmal. Eine Maske, deren
        ;; Rampe eben 0 erreicht hat, bleibt dagegen im Programm (gates): Steigt ihr Gewicht im nächsten Schritt wieder,
        ;; läuft ihr Ablauf mit seiner Zeit weiter wie ohne Speichern.
        (let [gates (when (and inst.prog (not inst.suspended))
                      (compile.gates-differing inst.refresher inst.prog inst.weight-of))
              kept (if inst.suspended {}
                       (or (and options options.full) (may-drop? inst machines oneshots))
                       (rebuilt-keys inst machines oneshots gates)
                       inst.player-index)
              filter? (and kept (not= kept inst.player-index) (not inst.suspended))
              bare-of (or inst.root-bare {})
              clocks (if (and filter? inst.root-clocks)
                         (let [t (collect [key clock (pairs inst.root-clocks)]
                                   (when (. kept (or (. bare-of key) key)) (values key clock)))]
                           (when (next t) t))
                         (copy inst.root-clocks))
              ;; Wertkurven: nur Namen, die ein behaltener Spieler trägt (curve-plan behält nach dem Laden nur diese).
              names (when (and filter? inst.curve-step inst.curve-sum)
                      (let [found {}]
                        (each [_ p (ipairs inst.prog.players)]
                          (let [info (and (. kept p.key) p.name (> p.clip 0) (. inst.clips p.name))]
                            (when (and info info.curves)
                              (each [_ name (ipairs info.curves)] (tset found name true)))))
                        found))
              curves (fn [t] (if (not names) (copy t)
                                 (let [kept-t (collect [name v (pairs (or t {}))] (when (. names name) (values name v)))]
                                   (when (next kept-t) kept-t))))]
          (each [key (pairs inst.player-index)]
            (when (or (not kept) (. kept key))
              (let [(time) (player-time inst key)] (when time (tset times key time)))))
          {:path inst.path :rename (copy inst.rename) :params (copy inst.state.params) : machines : oneshots : times
           :weights (copy inst.state.weights) :entries (copy inst.entries) :starting inst.starting :driven inst.driven
           ;; Immer ein Wahrheitswert: nil heißt ein Stand von vor dem Selbstlauf (restore nimmt dann den ersetzten).
           :scene (= inst.scene true)
           :suspended inst.suspended : gates
           ;; Schrittuhren der Wurzelbewegung und Gewichte des Einmal je Schritt (nur, wenn es sie gibt); die
           ;; Uhren wie die Zeiten nur der Spieler des Programms nach dem Laden.
           :root-clocks clocks :shot-steps (copy inst.shot-steps)
           ;; Summen der Wertkurven des letzten Schritts (animation-curve gilt nach dem Laden gleich).
           :curve-sum (when inst.curve-step (curves inst.curve-sum))
           :curve-weight (when inst.curve-step (curves inst.curve-weight))})))))

(fn restore-animation-graph [entity saved]
  "Stellt einen Stand aus capture-animation-graph wieder her (der Graph wird neu angelegt). Liefert den Stand oder nil
  und Grund; lässt sich die Datei nicht laden, bleibt ein laufender Graph der Entity, wie er ist. Ein Graph aus einer
  Szene bleibt einer (Selbstlauf), auch wenn ein älterer Stand das Merkmal scene nicht trägt."
  (let [(model reason) (load-graph saved.path)]
    (if (not model) (values nil reason)
        (let [before (instance entity)
              scene? (if (= saved.scene nil) (and before (= before.scene true) true) (= saved.scene true))
              scene? (if scene? true nil)
              _ (clear-animation-graph entity)
              inst {: entity :path saved.path : model :rename (copy (or saved.rename {}))
                    :state {:params (copy saved.params) :machines (copy saved.machines) :oneshots (copy saved.oneshots)
                            :times (copy saved.times) :weights (copy (or saved.weights {}))
                            ;; Aufbau der Masken wie im gespeicherten Programm (gilt einmal, wie times).
                            :gates (copy saved.gates)}
                    :entries (copy (or saved.entries {})) :clips {} :available {} :kinds {} :fades {} :shots {}
                    :player-index {} :changes [] :starting saved.starting :rewrite true :driven saved.driven
                    :scene scene? :paths {} :nodes {}
                    ;; nil statt false wie vor dem Speichern (Speichern → Laden → Speichern gleich).
                    :suspended (when (= saved.suspended true) true)
                    :root-clocks (copy saved.root-clocks) :shot-steps (copy saved.shot-steps)
                    :curve-sum (copy saved.curve-sum) :curve-weight (copy saved.curve-weight)
                    :curve-step (not= saved.curve-sum nil) :edits-stamp (edits-stamp)}]
          (set inst.lookup (clip-lookup inst))
          (set inst.options {:clips inst.lookup :rename inst.rename :node? (node-lookup inst)})
          (set inst.refresher (compile.refresher model inst.state inst.options))
          (writers inst)
          (tset shared.graphs entity inst)
          (when inst.scene (tset shared.scene entity inst))
          ;; Ein ruhender Graph schreibt kein Programm: Die Pose kommt aus play (im Abzug der Entity).
          (when (not inst.suspended) (write-program inst))
          inst))))

(fn graph-for [given animations fallback]
  "Der Graph einer Figur aus ihrer Angabe :graph: ein Pfad; true oder ohne Angabe der mitgelieferte fallback, wenn
  die Figur Abläufe nennt (:animations); false keiner (die Pose kommt dann aus play des Spiels)."
  (if (= given false) nil
      (= (type given) :string) given
      (or (= given true) animations) fallback
      nil))

(fn clip-coverage [entity path]
  "Wie gut die Abläufe, die der Graph path nennt (je Zustand und Knoten clip=a|b, Alternativen), zum Modell der Entity
  passen: Zahl der Nennungen, die einen Ablauf des Modells finden, die Liste der Nennungen (Text a|b, in Dateifolge,
  ohne doppelte) und die Namen der Abläufe des Modells. nil und Grund, wenn sich der Graph nicht laden lässt. Für
  Meldungen beim Aufstellen (PlayerFigure, Npc): Findet keine Nennung einen Ablauf, nennt der Aufrufer beide Listen."
  (let [(model reason) (load-graph path)]
    (if (not model) (values nil reason)
        (let [wanted []
              seen {}
              present []]
          (var found 0)
          (for [i 0 (engine.animation-count entity)]
            (let [name (engine.animation-name entity i)]
              (when (and name (not (. seen (.. "=" name))))
                (tset seen (.. "=" name) true)
                (table.insert present name))))
          (let [has (collect [_ name (ipairs present)] (values name true))
                note (fn [fields]
                       (let [names (and fields (= (type fields.clip) :table) fields.clip)]
                         (when (and names (> (length names) 0))
                           (let [label (table.concat names "|")]
                             (when (not (. seen label))
                               (tset seen label true)
                               (table.insert wanted label)
                               (when (accumulate [hit false _ name (ipairs names) &until hit] (. has name))
                                 (set found (+ found 1))))))))
                names (icollect [name (pairs model.blocks)] name)]
            (table.sort names)
            (each [_ name (ipairs names)]
              (let [block (. model.blocks name)]
                (each [_ id (ipairs (or block.state-order []))]
                  (note (. (or block.states {}) id :fields)))
                (let [ids (icollect [id (pairs (or block.nodes {}))] id)]
                  (table.sort ids)
                  (each [_ id (ipairs ids)]
                    (let [node (. block.nodes id)]
                      (when (= (type node) :table) (note node.fields))))))))
          (values found wanted present)))))

(engine.on-clear :animation-graphs (fn [] (each [k (pairs shared.graphs)] (tset shared.graphs k nil))
                                      (set shared.scene {})))

{: graph-for : load-graph : define-graph : forget-graph-files : set-animation-graph : clear-animation-graph : set-animation-parameter
 : animation-parameter : trigger-animation : advance-animation-graph : apply-animation-parameters : step-animation-graphs : animation-state
 : play-animation-slot : force-animation-state : set-animation-clip : set-animation-node : suspend-animation-graph : resume-animation-graph
 : animation-graph-suspended? : each-animation-state-change : capture-animation-graph : restore-animation-graph
 : has-animation-graph? : clip-coverage : root-motion : apply-root-motion : clip-destination : animation-curve}
