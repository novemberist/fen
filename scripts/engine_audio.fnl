;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen; Skripte binden engine ein): Klänge, Stimmen,
;; Musik. Engine-Seite: src/engine/api_audio.f90.
(local c (require :engine_c))

;; Synthese verwendet ausschließlich Zahlen; Wellen: 0 Rechteck, 1 Sägezahn, 2 Dreieck, 3 Sinus, 4 Rauschen.
;; Rauschfarbe: 0 weiß, 1 rosa (Näherung), 2 braun. Eine Voreinstellung wird immer vollständig kopiert.
(local {: made : slot} (require :engine_base))
(local synth-defaults
  {:wave 3
   :noise 0
   :delay 0
   :attack 0.005
   :hold 0.04
   :decay 0.08
   :sustain 0.4
   :release 0.12
   :frequency 440
   :slide 0
   :acceleration 0
   :duty 0.5
   :duty-slide 0
   :vibrato-depth 0
   :vibrato-rate 8
   :jump 0
   :jump-time 0.08
   :repeat 0
   :lowpass 20000
   :lowpass-slide 0
   :highpass 0
   :highpass-slide 0
   :resonance 0
   :comb-delay 0
   :comb-sweep 0
   :comb-mix 0
   :drive 0
   :crush 0
   :volume 0.5})
(local synth-presets
  {:pickup {:wave 0 :frequency 900 :jump 12 :jump-time 0.06 :hold 0.08 :release 0.1 :duty 0.3}
   :laser {:wave 1 :frequency 1500 :slide -6000 :duty-slide -0.7 :hold 0.03 :release 0.18 :comb-delay 0.004 :comb-mix 0.35}
   :explosion {:wave 4 :noise 0 :hold 0.06 :decay 0.3 :release 0.45 :lowpass 1800 :lowpass-slide -1800 :drive 2}
   :hit {:wave 4 :hold 0.01 :decay 0.04 :release 0.08 :highpass 500 :lowpass 5000 :drive 1}
   :jump {:wave 2 :frequency 240 :slide 1500 :hold 0.04 :decay 0.07 :release 0.15}
   :blip {:wave 0 :frequency 1000 :hold 0.015 :decay 0.015 :release 0.035 :duty 0.25}
   :powerup {:wave 1 :frequency 300 :slide 900 :jump 7 :jump-time 0.12 :hold 0.12 :decay 0.12 :release 0.25 :vibrato-depth 0.025}
   :alarm {:wave 0 :frequency 700 :slide 2400 :repeat 0.18 :hold 0.6 :decay 0.1 :release 0.2 :lowpass 3500}
   :step {:wave 4 :noise 1 :hold 0.01 :decay 0.025 :release 0.06 :lowpass 1600 :highpass 80 :volume 0.8}
   :door {:wave 4 :noise 2 :attack 0.02 :hold 0.06 :decay 0.12 :release 0.15 :lowpass 1000 :resonance 0.5 :comb-delay 0.012 :comb-mix 0.7 :volume 0.9}})

(fn valid-synth-seed? [seed]
  (and (= (type seed) :number) (>= seed 0) (<= seed 2147483647) (= seed (math.floor seed))))

(fn sound-preset [name seed]
  "Eine veränderbare vollständige Parametertabelle für pickup, laser, explosion, hit, jump, blip, powerup,
  alarm, step oder door. Derselbe Startwert (ganze Zahl 0..2147483647, Vorgabe 1) würfelt dieselbe Variante.
  Anlegen nur bei Bedarf, etwa in init oder nach einer Taste; keine Tabelle je Schritt erzeugen."
  (let [source (. synth-presets name)]
    (var initial seed)
    (when (= initial nil) (set initial 1))
    (if (not source) (values nil "unbekannte Klangvoreinstellung")
        (not (valid-synth-seed? initial)) (values nil "ungültiger Klangstartwert")
        (let [params {}]
          (each [key val (pairs synth-defaults)] (tset params key val))
          (each [key val (pairs source)] (tset params key val))
          ;; Park-Miller in Lua exakt: das größte Produkt bleibt unter 2^53; feste Feldreihenfolge.
          (var rng (+ 1 (% initial 2147483646)))
          (set rng (% (* rng 16807) 2147483647))
          (let [factor (+ 0.85 (* 0.3 (/ rng 2147483647)))]
            (set params.frequency (* params.frequency factor))
            (set params.slide (* params.slide factor)))
          (set rng (% (* rng 16807) 2147483647))
          (let [factor (+ 0.85 (* 0.3 (/ rng 2147483647)))]
            (set params.hold (* params.hold factor))
            (set params.decay (* params.decay factor))
            (set params.release (* params.release factor)))
          (set params.seed initial)
          params))))

(fn make-sound [params]
  "Erzeugt einen gewöhnlichen Mono-Klang bei 48 kHz aus einer Parametertabelle; gleiche Werte und seed ergeben
  denselben Cache-Eintrag. Fehlende Felder nehmen Vorgaben; Fehler liefern nil und eine Ursache. Höchstens fünf
  Sekunden einschließlich delay, attack, hold, decay, release. Tabellen/Erzeugen außerhalb des Schritt-Alltags."
  (if (not= (type params) :table) (values nil "make-sound erwartet eine Tabelle")
      (not (valid-synth-seed? (or params.seed 1))) (values nil "ungültiger Klangstartwert")
      (do
        (var invalid false)
        (each [key val (pairs params)]
          (when (or (and (not= key :seed) (= (. synth-defaults key) nil)) (not= (type val) :number))
            (set invalid true)))
        (if invalid (values nil "ungültiges Synthesefeld")
        (let [id (c.engine_make_sound (or params.seed 1)
                                     (or (. params :wave) 3)
                                     (or (. params :noise) 0)
                                     (or (. params :delay) 0)
                                     (or (. params :attack) 0.005)
                                     (or (. params :hold) 0.04)
                                     (or (. params :decay) 0.08)
                                     (or (. params :sustain) 0.4)
                                     (or (. params :release) 0.12)
                                     (or (. params :frequency) 440)
                                     (or (. params :slide) 0)
                                     (or (. params :acceleration) 0)
                                     (or (. params :duty) 0.5)
                                     (or (. params :duty-slide) 0)
                                     (or (. params :vibrato-depth) 0)
                                     (or (. params :vibrato-rate) 8)
                                     (or (. params :jump) 0)
                                     (or (. params :jump-time) 0.08)
                                     (or (. params :repeat) 0)
                                     (or (. params :lowpass) 20000)
                                     (or (. params :lowpass-slide) 0)
                                     (or (. params :highpass) 0)
                                     (or (. params :highpass-slide) 0)
                                     (or (. params :resonance) 0)
                                     (or (. params :comb-delay) 0)
                                     (or (. params :comb-sweep) 0)
                                     (or (. params :comb-mix) 0)
                                     (or (. params :drive) 0)
                                     (or (. params :crush) 0)
                                     (or (. params :volume) 0.5)
                                     )]
          (if (< id 0) (values nil "ungültige Syntheseparameter oder kein Speicher") (made id)))))))

(fn sound [path]
  "Lädt eine WAV-Datei und liefert die Nummer des Klangs. Dieselbe Datei wird nur einmal geladen; der Aufruf darf
  deshalb auch in update stehen."
  (c.engine_sound_load path))

(fn release-sound [id-or-path]
  "Gibt einen unbenutzten Klang nach Nummer oder Pfad frei; false, solange eine Stimme ihn noch benutzt."
  (if (= id-or-path nil) false
      (= (type id-or-path) :string) (c.engine_release_sound_path id-or-path)
      (c.engine_release_sound id-or-path)))

(fn play-sound [sound-id volume loop?]
  "Spielt den Klang überall gleich laut und liefert die Kennung der Stimme. volume ist ohne Angabe 1, loop? ohne
  Angabe aus."
  (c.engine_sound_play sound-id (or volume 1) (= loop? true)))

(fn play-sound-at [sound-id x y z volume loop?]
  "Spielt den Klang an einem Ort: leiser mit der Entfernung zur Kamera, von links oder rechts je nach Lage."
  (c.engine_sound_play_at sound-id x y z (or volume 1) (= loop? true)))

(fn play-sound-on [sound-id entity volume loop?]
  "Spielt den Klang dort, wo die Entity ist; er wandert mit ihr mit. Verschwindet die Entity, endet eine Schleife.
  nil, wenn die Entity fehlt oder ihre Kennung abgelaufen ist."
  (when (slot entity)
    (let [voice (c.engine_sound_play_at sound-id 0 0 0 (or volume 1) (= loop? true))]
      (c.engine_voice_follow voice entity)
      voice)))

;; Abtastwerte je Sekunde des Mischers (MIX_RATE in src/audio/audio_rate.f90).
(local mix-rate 48000)

(fn pause-sound [voice]
  "Hält die Stimme an (auch Schleifen und räumliche); resume-sound setzt sie an derselben Stelle fort. Eine hörbare
  blendet im nächsten Block aus, danach steht sie. Die Kennung bleibt belegt, sound-playing? bleibt wahr;
  sound-state sagt :paused. false bei nil oder einer Kennung, die nicht mehr gilt. Getrennt von pause-music."
  (if (= voice nil) false (c.engine_voice_pause voice)))

(fn resume-sound [voice]
  "Setzt eine mit pause-sound angehaltene Stimme an ihrer Stelle fort (sie blendet über einen Block ein). false bei
  nil oder einer Kennung, die nicht mehr gilt; bei einer laufenden Stimme wahr ohne Änderung."
  (if (= voice nil) false (c.engine_voice_resume voice)))

(fn sound-state [voice]
  "Zustand einer Stimmenkennung: :playing (auch stumm mitlaufend), :paused, :ended (verklungen, abgebrochen oder
  ausblendend) oder :invalid (nil, negativ oder nie vergeben)."
  (if (= voice nil) :invalid
      (let [status (c.engine_voice_state voice)]
        (if (= status 1) :playing
            (= status 2) :paused
            (= status 0) :ended
            :invalid))))

(fn sound-progress [voice]
  "Gemischter Fortschritt der Stimme seit ihrem Start: Sekunden und Abtastwerte (48000 je Sekunde). 0 vor dem ersten
  Mischblock, danach positiv, auch bei Lautstärke 0 oder stumm mitlaufend; zählt über die Schleifennaht weiter und
  steht in der Pause. -1 -1, wenn die Kennung beendet oder ungültig ist."
  (if (= voice nil) (values -1 -1)
      (let [frames (c.engine_voice_progress voice)]
        (if (< frames 0) (values -1 -1) (values (/ frames mix-rate) frames)))))

(fn sound-offset [voice]
  "Stelle der Stimme in ihrem Klang: Sekunden und Abtastwerte; eine Schleife beginnt an der Naht wieder bei 0.
  -1 -1, wenn die Kennung beendet oder ungültig ist."
  (if (= voice nil) (values -1 -1)
      (let [frames (c.engine_voice_offset voice)]
        (if (< frames 0) (values -1 -1) (values (/ frames mix-rate) frames)))))

(fn music [path]
  "Öffnet ein Musikstück (Ogg Vorbis) und liefert seine Nummer, oder nil, wenn es nicht geht. Es läuft im Strom:
  entpackt wird, während es spielt. play-music lässt es laufen. Die Nummer 0 ist gültig."
  (let [id (c.engine_music path)]
    (when (>= id 0) id)))

(fn set-output-lowpass [hertz seconds]
  "Tiefpass auf alles, was zu hören ist (Stimmen und Musik): Über hertz wird es dumpf. Die Grenzfrequenz gleitet in
  seconds Sekunden dorthin (ohne Angabe 0,1). nil oder false statt hertz nimmt ihn in dieser Zeit wieder weg."
  (c.engine_set_output_lowpass (or hertz 0) (or seconds 0.1)))

(local falloff-codes {:natural 0 :linear 1})

(fn set-sound-range [voice near far falloff]
  "Reichweite einer räumlichen Stimme: bis near voll zu hören, bei far verklungen (Vorgabe 2 und 40). falloff wählt
  die Kurve dazwischen: :natural (Vorgabe der Stimme: near/Entfernung, dazu geradlinig auf null bei far) oder
  :linear (gleichmäßig auf null bei far; mit near 0 genau 1 - Entfernung/far, wie Unitys Linear Rolloff). Ohne
  falloff bleibt die Kurve der Stimme, wie sie ist; ein unbekanntes Wort ist ein Fehler."
  (when (not= voice nil)
    (let [code (when (not= falloff nil)
                 (or (. falloff-codes falloff)
                     (error (.. "set-sound-range: unbekannte Abfallkurve " (tostring falloff) " (:natural oder :linear)") 2)))]
      (c.engine_voice_set_range voice near far)
      (when code (c.engine_voice_set_falloff voice code)))))

(fn sound-falloff [voice]
  "Abfallkurve der Stimme, :natural oder :linear; nil bei einer beendeten oder ungültigen Kennung."
  (when (not= voice nil)
    (let [code (c.engine_voice_falloff voice)]
      (if (= code 0) :natural (= code 1) :linear nil))))

(fn set-sound-lowpass [voice hertz seconds]
  "Tiefpass nur dieser Stimme; nil nimmt ihn weg, Übergang ohne Angabe 0,1 Sekunden."
  (when (not= voice nil) (c.engine_voice_set_lowpass voice (or hertz 0) (or seconds 0.1))))

(fn sound-lowpass [voice]
  "Verlangte Grenze in Hertz, nil ohne Filter oder bei einer beendeten Stimme."
  (when (not= voice nil)
    (let [hertz (c.engine_voice_lowpass voice)] (when (> hertz 0) hertz))))

(fn set-sound-damping [voice volume seconds]
  "Zusätzliche Dämpfung nur dieser Stimme (0 bis 1), gleitend in seconds (ohne Angabe 0,1)."
  (when (not= voice nil) (c.engine_voice_set_damping voice volume (or seconds 0.1))))

(fn sound-damping [voice]
  "Verlangte Dämpfung; 1 bei einer beendeten Stimme."
  (if (= voice nil) 1 (c.engine_voice_damping voice)))

(fn set-sound-pitch [voice factor seconds]
  "Tonhöhe nur dieser laufenden Stimme: Faktor 0,25 bis 4 auf die Lesegeschwindigkeit (1 unverändert, außerhalb
  geklemmt, nicht endlich abgewiesen), gleitend in seconds (ohne Angabe 0,1; 0 sofort). Die Stimme liest von da an
  gebrochen mit linearer Zwischenlage; Faktor 1 klingt wie zuvor. Der Ton eines geöffneten Videos bleibt bei 1."
  (when (not= voice nil) (c.engine_voice_set_pitch voice (or factor 1) (or seconds 0.1))))

(fn sound-pitch [voice]
  "Verlangter Faktor der Tonhöhe; 1 ohne Aufruf, bei einer beendeten Stimme und beim Videoton."
  (if (= voice nil) 1 (c.engine_voice_pitch voice)))

(fn output-lowpass []
  "Die zuletzt verlangte Grenzfrequenz des Tiefpasses in Hertz; nil, wenn er aus ist."
  (let [hertz (c.engine_output_lowpass)]
    (when (> hertz 0) hertz)))

(fn set-level-delay [seconds]
  "Verzögert sound-level und music-level um seconds (0 bis 0,5 s, auf Millisekunden gerundet).
  Ohne Angabe oder mit 0 aus; Geräteverzögerung ausdrücklich einstellen, ändert keinen Ton.
  Änderungen verwerfen den Pegelverlauf; clear-world behält die Einstellung."
  (c.engine_set_level_delay (or seconds 0)))

(fn sound-level [voice seconds]
  "Pegel einer laufenden Stimme (Effektivwert der letzten seconds Sekunden ihres Klangs, ohne Angabe 0,03), gemessen
  vor Lautstärke und Lage im Raum, auch wenn sie gerade stumm mitläuft. Mit set-level-delay zeitlich versetzt, sonst 0 nach dem Ende."
  (if (= voice nil) 0 (c.engine_voice_level voice (or seconds 0.03))))

(fn music-level [id seconds]
  "Dasselbe für ein Musikstück, vor seiner Lautstärke."
  (if (= id nil) 0 (c.engine_music_level id (or seconds 0.03))))

(fn set-audio-buffer [frames]
  "Setzt die Puffergröße des Geräts in Abtastwerten (32 bis 4096) und öffnet beide Tonströme neu: der alte Strom
  verliert seinen Vorrat (Lücke bis 60 ms). false bei ungültiger Größe oder wenn SDL den Hinweis nicht annimmt; dann bleibt alles, wie es war."
  (c.engine_set_audio_buffer (or frames 0)))

(fn audio-buffer []
  "Gewünschte Puffergröße des Geräts in Abtastwerten; 0, wenn keine Angabe gilt und SDL wählt (project.game
  audio-buffer oder --audio-buffer)."
  (c.engine_audio_buffer))

{: set-audio-buffer
 : audio-buffer
 : make-sound
 : sound-preset
 : sound
 : release-sound
 :release-unused-sounds c.engine_release_unused_sounds
 : play-sound
 : play-sound-at
 : play-sound-on
 :sound-duration c.engine_sound_duration
 :sound-channels c.engine_sound_channels
 :stop-sound c.engine_voice_stop
 :sound-playing? c.engine_voice_playing
 : pause-sound
 : resume-sound
 : sound-state
 : sound-progress
 : sound-offset
 :set-sound-volume c.engine_voice_set_volume
 :set-sound-position c.engine_voice_set_position
 : set-sound-range
 : sound-falloff
 :set-master-volume c.engine_set_master_volume
 : set-sound-lowpass
 : sound-lowpass
 : set-sound-damping
 : sound-damping
 : set-sound-pitch
 : sound-pitch
 : set-output-lowpass
 : output-lowpass
 :set-output-volume (fn [volume seconds] (c.engine_set_output_volume volume (or seconds 0.1)))
 :output-volume c.engine_output_volume
 : set-level-delay
 :level-delay c.engine_level_delay
 : sound-level
 : music-level
 : music
 :remove-music c.engine_remove_music
 :play-music (fn [id loop?] (c.engine_music_play id (= loop? true)))
 :pause-music c.engine_music_pause
 :set-music-volume (fn [id volume seconds] (c.engine_music_set_volume id volume (or seconds 0)))
 :set-music-time c.engine_music_set_time
 :music-time c.engine_music_time
 :music-duration c.engine_music_duration
 :music-playing? c.engine_music_playing}
