;; Klang an Entities (Komponente audio): Eine Zeile in der Szene startet einen Klang an der Entity, ohne Code im
;; Spielskript. Wie AudioStreamPlayer3D bei Godot, AudioSource bei Unity und AudioComponent bei Unreal; ein Klang je
;; Entity, mehrere über Kind-Entities. Die Felder der Komponente sind Startwerte, Feinsteuerung geht über audio-voice
;; und die vorhandenen set-sound-Funktionen.
;;
;;   audio path=assets/sounds/hum.wav volume=0.7 loop=true near=3 far=22
;;
;; Abspielen: räumlich über play-sound-on (die Stimme folgt der Entity), ohne Raum über play-sound. Die Tonhöhe setzt
;; nur ein von 1 verschiedener Wert (sonst bliebe der ungeänderte, ganzzahlige Leseweg). autoplay startet beim
;; Aufstellen; im Editor (set-editing) startet nichts, auch play-audio und resume-audio nicht. F6 führt geänderte
;; Felder nach: path, loop und spatial starten die Stimme neu (lief eine, auch eine von play-audio gestartete,
;; unabhängig von autoplay; eine mit pause-audio angehaltene beginnt angehalten); volume, pitch, near, far und falloff
;; stellen nur nach, was sich in der Szene geändert hat.
;; falloff: natural (Vorgabe) oder linear, an set-sound-range weitergereicht.
;; Entfernte Entities: die Engine beendet räumliche Schleifen selbst; der Schritt unten beendet die übrigen Stimmen.
;; Weltleeren leert das Register. Pause eines Spiels (set-paused): Jeder Klang der Komponente steht (pause-sound), auch
;; einer, der in der Pause beginnt (Aufstellen, play-audio); danach spielen genau diese weiter. Was das Spielskript selbst
;; spielt (play-sound, Musik des Menüs), läuft weiter; pause-audio und resume-audio gelten auch in der Pause, und was sie
;; entscheiden, bleibt danach so.
(local engine (require :engine))

;; Überlebt F5, nicht das Weltleeren: instances in Anlegefolge, by-entity, holes für den nächsten Durchgang, holding
;; (die Pause eines Spiels gilt; dann hält held am Exemplar seine Stimme an). Ein Exemplar: {: entity : node : scene
;; : path : volume : pitch : loop? : autoplay? : spatial? : near : far : falloff : voice : applied-pitch : gone : held}.
(local registry (or (rawget _G :__engine-entity-audios)
                    (let [fresh {:instances [] :by-entity {} :holes false :editing false :voice-failures 0
                                 :preview nil :holding false}]
                      (rawset _G :__engine-entity-audios fresh)
                      fresh)))

(engine.on-clear :entity-audio
                 (fn []
                   (for [index 1 (length registry.instances)]
                     (let [it (. registry.instances index)]
                       (when (and it it.voice) (engine.stop-sound it.voice))
                       (tset registry.instances index nil)))
                   (set registry.by-entity {})
                   (set registry.holes false)
                   (when registry.preview (engine.stop-sound registry.preview))
                   (set registry.preview nil)))

(fn set-editing [on]
  "Im Editor: Szenen stellen auf, aber Komponentenklänge starten nicht (das Vorhören ist ein eigener Weg)."
  (set registry.editing (and on true)))

(fn running? [] (not registry.editing))

;;; Werte aus einem Knoten (glb: Text, .scene: schon Zahl und Wahrheitswert)

(fn property-flag [value]
  "Wahrheitswert einer Eigenschaft: true, false oder nil (fehlt oder ist kein Wahrheitswert)."
  (if (or (= value true) (= value "true")) true
      (or (= value false) (= value "false")) false
      (let [number (tonumber value)]
        (if (= number 1) true
            (= number 0) false
            nil))))

(fn number-or [value default]
  (let [number (tonumber value)]
    (if number number default)))

(fn read-settings [node]
  (let [properties (or node.properties {})]
    {:path properties.audio
     :volume (number-or properties.audio-volume 1)
     :pitch (number-or properties.audio-pitch 1)
     :loop? (= (property-flag properties.audio-loop) true)
     :autoplay? (not= (property-flag properties.audio-autoplay) false)
     :spatial? (not= (property-flag properties.audio-spatial) false)
     :near (number-or properties.audio-near 2)
     :far (number-or properties.audio-far 40)
     :falloff (if (= properties.audio-falloff "linear") :linear :natural)}))

(fn entity-of [what]
  "Die Entity zu einer Nummer oder einem Thing (Feld entity)."
  (if (= (type what) :number) what
      (and (= (type what) :table) (= (type what.entity) :number)) what.entity))

;;; Stimmen

(fn state-of [voice]
  (if (= voice nil) nil (engine.sound-state voice)))

(fn live-voice [it]
  "Die Stimme des Exemplars, solange sie spielt oder angehalten ist."
  (let [voice it.voice state (state-of voice)]
    (and voice (or (= state :playing) (= state :paused)) voice)))

(fn note-voice-failure []
  "Zählt, dass keine freie Stimme mehr da war (play liefert -1). Nicht gemeldet: bei vielen Umgebungsklängen wäre
  eine Zeile je Klang nur Lärm."
  (set registry.voice-failures (+ registry.voice-failures 1)))

(fn start-voice [it audible]
  "Spielt den Klang des Exemplars; dieselbe Reihenfolge wie ein Skript: laden, abspielen, Reichweite, Tonhöhe. Unter
  set-editing startet die Komponente nichts (das Vorhören im Inspektor ist ein eigener Weg, preview). In der Pause
  eines Spiels beginnt er angehalten, außer mit audible (resume-audio)."
  (when (and (not registry.editing) it.path (not= it.path "") (not it.gone) (engine.alive? it.entity))
    (let [sound (engine.sound it.path)]
      (when (and (= (type sound) :number) (>= sound 0))
        (let [voice (if it.spatial?
                        (engine.play-sound-on sound it.entity it.volume it.loop?)
                        (engine.play-sound sound it.volume it.loop?))]
          (if (and (= (type voice) :number) (>= voice 0))
              (do
                (when it.spatial? (engine.set-sound-range voice it.near it.far it.falloff))
                (when (not= it.pitch 1) (engine.set-sound-pitch voice it.pitch 0))
                (set it.voice voice)
                (set it.applied-pitch it.pitch)
                ;; In der Pause eines Spiels beginnt der Klang angehalten (ready eines Verhaltens, Aufstellen).
                (when (and registry.holding (not audible))
                  (engine.pause-sound voice)
                  (set it.held true)))
              (do
                (set it.voice nil)
                (note-voice-failure))))))
    it))

(fn stop-voice [it]
  (when (live-voice it) (engine.stop-sound it.voice))
  (set it.voice nil)
  (set it.held nil)
  it)

(fn apply-fields [it changed]
  "Stellt eine laufende Stimme nur in den Feldern nach, die sich in der Szenenzeile geändert haben (F6): Lautstärke,
  Reichweite und Tonhöhe. Ein unverändertes Feld lässt den laufenden Stand der Stimme in Ruhe, etwa was ein Skript mit
  set-sound-volume gesetzt hat; near, far und falloff setzt der eine Aufruf set-sound-range zusammen."
  (let [voice (live-voice it)]
    (when voice
      (when changed.volume? (engine.set-sound-volume voice it.volume))
      (when (and changed.range? it.spatial?) (engine.set-sound-range voice it.near it.far it.falloff))
      (when (and changed.pitch? (not= it.applied-pitch it.pitch))
        (engine.set-sound-pitch voice it.pitch 0)
        (set it.applied-pitch it.pitch))))
  it)

;;; Exemplare

(fn attach [entity node scene deferred]
  "Hängt den Klang der Komponente an die Entity und startet ihn, wenn autoplay es sagt."
  (let [settings (read-settings node)
        it {:entity entity :node node :scene scene :path settings.path :volume settings.volume
             :pitch settings.pitch :loop? settings.loop? :autoplay? settings.autoplay?
             :spatial? settings.spatial? :near settings.near :far settings.far :falloff settings.falloff :voice nil
             :applied-pitch settings.pitch :gone false}]
    (table.insert registry.instances it)
    (tset registry.by-entity entity it)
    (when it.autoplay?
      (if deferred (set it.deferred true) (start-voice it)))
    it))

(fn keep [it entity node scene]
  "Ein Knoten wurde wiedererkannt und nennt dieselbe Komponente (F6, follow): geänderte Angaben werden nachgeführt.
  path, loop und spatial starten die Stimme neu; lief eine (auch eine von play-audio gestartete, unabhängig von
  autoplay), spielt sie danach mit den neuen Werten weiter, sonst bleibt es still. volume, pitch, near, far und falloff stellen
  nur nach, was sich in der Szenenzeile geändert hat."
  (let [before-path it.path before-loop it.loop? before-spatial it.spatial?
        before-volume it.volume before-pitch it.pitch before-near it.near before-far it.far
        before-falloff it.falloff
        live (live-voice it)
        ;; Mit pause-audio angehalten (nicht von der Pause des Spiels, die regelt held): Der Ersatz beginnt ebenso angehalten.
        paused? (and live (not it.held) (= (state-of live) :paused))
        settings (read-settings node)]
    (set it.scene scene)
    (set it.node node)
    (set it.path settings.path)
    (set it.volume settings.volume)
    (set it.pitch settings.pitch)
    (set it.loop? settings.loop?)
    (set it.autoplay? settings.autoplay?)
    (set it.spatial? settings.spatial?)
    (set it.near settings.near)
    (set it.far settings.far)
    (set it.falloff settings.falloff)
    (if (or (not= before-path it.path) (not= before-loop it.loop?) (not= before-spatial it.spatial?))
        (do
          (stop-voice it)
          (when (or live it.autoplay?) (start-voice it))
          (let [voice (live-voice it)]
            ;; Angehalten bleibt sie auch nach dem Ende einer Spielpause: held gehört dann nicht der Spielpause.
            (when (and paused? voice)
              (set it.held nil)
              (when (= (state-of voice) :playing) (engine.pause-sound voice)))))
        (apply-fields it {:volume? (not= before-volume it.volume)
                          :pitch? (not= before-pitch it.pitch)
                          :range? (or (not= before-near it.near) (not= before-far it.far)
                                      (not= before-falloff it.falloff))}))
    it))

(fn detach [it]
  "Nimmt den Klang von der Entity (die Entity bleibt). Ab jetzt wird er nicht mehr nachgeführt."
  (stop-voice it)
  (set it.gone true)
  (set registry.holes true)
  (when (= (. registry.by-entity it.entity) it) (tset registry.by-entity it.entity nil))
  it)

(fn instance-of [what]
  (let [entity (entity-of what)]
    (when (= (type entity) :number)
      (let [it (. registry.by-entity entity)]
        (when (and it (not it.gone)) it)))))

;;; Skript-API

(fn play-audio [what]
  "Startet den Klang der Entity (Nummer oder Thing) neu und liefert die Stimme; nil, wenn es keine Komponente gibt
  oder ihr Klang nicht ladbar ist. Eine schon laufende Stimme des Exemplars endet dabei."
  (let [it (instance-of what)]
    (when (and it (engine.alive? it.entity))
      (stop-voice it)
      (start-voice it)
      (live-voice it))))

(fn stop-audio [what]
  "Beendet den laufenden Klang der Entity; true, wenn eine Stimme lief."
  (let [it (instance-of what) voice (and it (live-voice it))]
    (when it (stop-voice it))
    (= (type voice) :number)))

(fn pause-audio [what]
  "Hält den Klang der Entity an (er steht still, die Kennung bleibt belegt); resume-audio setzt ihn fort. Auch in der
  Pause eines Spiels: Dann bleibt er nach ihr angehalten."
  (let [it (instance-of what) voice (and it (live-voice it))]
    (when it (set it.held nil))
    (if voice (engine.pause-sound voice) false)))

(fn resume-audio [what]
  "Setzt den angehaltenen Klang der Entity fort; lief keiner mehr, startet ihn neu. Auch in der Pause eines Spiels: Das
  Spiel will ihn dann hören (etwa im Menü)."
  (let [it (instance-of what)]
    (when it (set it.held nil))
    (if (not it) false
        (let [voice (live-voice it)]
          (if voice
              (engine.resume-sound voice)
              (do (start-voice it true) (if (live-voice it) true false)))))))

(fn audio-voice [what]
  "Die Kennung der Stimme dieser Entity oder nil (keine Komponente, nichts gestartet, schon beendet)."
  (let [it (instance-of what)] (and it (live-voice it))))

;;; Spielstand

(fn saved-mode [it voice]
  (if voice
      (if (and (not it.held) (= (state-of voice) :paused)) :paused :playing)
      :stopped))

(fn capture-audio [what]
  "Stand der Komponente mit Dateipfad, Laufzustand und Abspielposition. Die Stimmennummer gehört zur Sitzung."
  (let [it (instance-of what)
        voice (and it (live-voice it))]
    (when (and it (or voice it.autoplay?))
      {:version 1 :path it.path :mode (saved-mode it voice)
       :sample (when voice (engine.raw.engine_voice_sample_position voice))})))

(fn restore-audio [what saved]
  "Stellt den Klangstand wieder her oder startet den beim Laden zurückgestellten Autoplay-Klang der Datei."
  (let [it (instance-of what)]
    (when it
      (let [mode (and (= (type saved) :table) saved.mode)
            sample (and mode saved.sample)
            valid (and mode (= saved.version 1) (= saved.path it.path)
                       (or (= mode :stopped)
                           (and (or (= mode :playing) (= mode :paused)) (= (type sample) :number)
                                (>= sample 0) (< sample math.huge))))
            old (live-voice it)]
        (if valid
            (when (or (not= mode (saved-mode it old))
                      (and old (not= sample (engine.raw.engine_voice_sample_position old))))
              (stop-voice it)
              (when (not= mode :stopped)
                (start-voice it)
                (let [voice (live-voice it)]
                  (when voice
                    (if (not (engine.raw.engine_voice_seek_start voice sample))
                        (stop-voice it)
                        (= mode :paused)
                        (do (engine.pause-sound voice) (set it.held nil)))))))
            (and it.deferred (not old)) (start-voice it))
        (set it.deferred nil)))))

;;; Schritt: Stimmen entfernter Entities beenden

(fn sweep []
  (let [list registry.instances]
    (var kept 0)
    (for [index 1 (length list)]
      (let [it (. list index)]
        (when (and it (not it.gone))
          (set kept (+ kept 1))
          (tset list kept it))))
    (for [index (length list) (+ kept 1) -1] (tset list index nil))
    (set registry.holes false)))

(fn hold [halted]
  "Pause eines Spiels, nur beim Wechsel: hält beim Eintritt jede spielende Stimme der Komponente an (held) und setzt
  beim Austritt genau diese fort. Was pause-audio und resume-audio dazwischen entscheiden (held fort), bleibt."
  (each [_ it (ipairs registry.instances)]
    (if halted
        (when (and (not it.gone) (not it.held) (live-voice it) (= (state-of it.voice) :playing))
          (engine.pause-sound it.voice)
          (set it.held true))
        it.held
        (do
          (set it.held nil)
          (when (live-voice it) (engine.resume-sound it.voice))))))

(fn step [halted]
  "Ein Schritt: räumliche Stimmen enden mit ihrer Entity in der Engine; hier enden die übrigen, und das Exemplar
  verlässt das Register. halted: die Pause eines Spiels gilt (hold). Ohne Exemplare tut der Schritt nichts und legt
  nichts an."
  (let [now (if halted true false)]
    (when (not= now (if registry.holding true false))
      (hold now)
      (set registry.holding now)))
  (when (> (length registry.instances) 0)
    (for [index 1 (length registry.instances)]
      (let [it (. registry.instances index)]
        (when (and it (not it.gone) (not (engine.alive? it.entity)))
          (stop-voice it)
          (set it.gone true)
          (set registry.holes true)
          (when (= (. registry.by-entity it.entity) it) (tset registry.by-entity it.entity nil)))))
    (when registry.holes (sweep))))

;;; Vorhören im Editor (ohne Raum, einmal, auch bei loop)

(fn preview-stop []
  "Beendet eine laufende Vorschau im Editor; ohne Vorschau tut der Aufruf nichts."
  (when registry.preview (engine.stop-sound registry.preview))
  (set registry.preview nil)
  true)

(fn preview [path volume pitch]
  "Spielt eine Klangdatei im Editorprozess ohne Raum einmal ab (auch bei loop) und liefert die Stimme. Eine frühere
  Vorschau endet. nil und kein Ton bei fehlendem oder unlesbarem Pfad."
  (preview-stop)
  (when (and (= (type path) :string) (not= path ""))
    (let [sound (engine.sound path)]
      (when (and (= (type sound) :number) (>= sound 0))
        (let [voice (engine.play-sound sound (or volume 1) false)]
          (when (and (= (type voice) :number) (>= voice 0))
            (when (and pitch (not= pitch 1)) (engine.set-sound-pitch voice pitch 0))
            (set registry.preview voice)
            voice))))))

(fn preview-voice []
  (let [state (state-of registry.preview)]
    (when (or (= state :playing) (= state :paused)) registry.preview)))

(fn preview-duration [path]
  "Dauer einer Klangdatei in Sekunden (lädt sie einmal, wie sound); nil, wenn sie nicht geht."
  (when (and (= (type path) :string) (not= path ""))
    (let [sound (engine.sound path)]
      (when (and (= (type sound) :number) (>= sound 0))
        (engine.sound-duration sound)))))

(fn preview-channels [path]
  "Kanalzahl einer Klangdatei (1 mono, 2 stereo; lädt sie einmal, wie sound); nil, wenn sie nicht geht."
  (when (and (= (type path) :string) (not= path ""))
    (let [sound (engine.sound path)]
      (when (and (= (type sound) :number) (>= sound 0))
        (let [channels (engine.sound-channels sound)]
          (when (and (= (type channels) :number) (> channels 0)) channels))))))

(fn voice-failures []
  "Wie oft play keine freie Stimme mehr hatte (nicht gemeldet, gezählt)."
  registry.voice-failures)

{: set-editing : running? : attach : keep : detach : step
 : play-audio : stop-audio : pause-audio : resume-audio : audio-voice
 : capture-audio : restore-audio
 : preview : preview-stop : preview-voice : preview-duration : preview-channels : voice-failures}
