;; Die aktive Umgebung zur Laufzeit: Umgebungsdateien einstellen, weich überblenden und einzelne Werte setzen. Die Werte
;; gehen über die nativen Setzer der Engine (engine_c) an genau die Stelle, die sie hält (light_setup, Farbzustand,
;; Bildrand). Die Schicht merkt sich, was sie der Engine zuletzt gegeben hat (`applied`), und schickt nur, was sich
;; geändert hat.
;;
;; Der Eintrag `weather` sind Faktoren auf Sonne, Himmel und Schatten (das Wettermodul schreibt sie); beim Schicken
;; rechnet die Schicht daraus die wirksamen Werte.
;; Bei eingeschalteter Weltuhr oder Erdatmosphäre bleiben Richtung, Farbe und Himmelsfarben unangetastet.
;;
;; Öffentlich über engine.fnl: set-environment, set-environment-value, environment-value, environment-path,
;; environment-capture, environment-restore.
;; Der Zustand übersteht F5 (_G.__engine-environment); Weltleeren behält ihn wie die übrige Lichteinstellung.
(local c (require :engine_c))
(local text (require :environment_text))

(local curves {:none 0 :neutral 1 :filmic 2 :agx 3})
(local looks {:none 0 :punchy 1 :base-contrast 2})
(local atmospheres {:off 0 :earth 1})
(local meterings {:mean 0 :percentile 1})

;; Wie die Umgebungsdatei einen Pfad nennt, löst engine.fnl auf (asset-file); bis dahin der Pfad selbst.
(var resolve (fn [path] path))

(fn set-resolver [action]
  "engine.fnl reicht die Pfadauflösung der Assets herein (ein Teil darf engine nicht einbinden)."
  (set resolve action))

(local state (or (rawget _G :__engine-environment)
                 (let [fresh {:current (text.defaults) :applied (text.defaults)
                              :from nil :to nil :progress 1 :duration 0 :path nil}]
                   (rawset _G :__engine-environment fresh)
                   fresh)))

;; Nach einem F5 mit einem Stand aus einer älteren Fassung: fehlende Einträge und Felder holen ihre Vorgabe.
(fn upgrade []
  (let [defaults (text.defaults)]
    (each [_ record (ipairs [state.current state.applied (or state.from false) (or state.to false)])]
      (when record
        (each [_ entry (ipairs text.entries)]
          (let [target (. record entry.name)]
            (if (not target)
                (tset record entry.name (. defaults entry.name))
                (each [_ field (ipairs entry.fields)]
                  (when (= nil (. target field.name))
                    (tset target field.name (. (. defaults entry.name) field.name))))))))))
  (when (= nil state.luts) (set state.luts {}))
  (when (= nil state.overlay) (set state.overlay {}))
  ;; Bereiche mit Feldern nach dem Ort der Kamera (Zone -> Werte, genannte Felder, Übergang).
  (when (= nil state.areas) (set state.areas {})))
(upgrade)

;; Überlagerung: Wer einen Wert nur zeitweise über die Umgebung legt (das Wetter seine
;; Faktoren), ruft override und am Ende release. Den Grundwert führt die Schicht in state.overlay (Eintrag → Feld →
;; Wert): Eine neue Umgebung (use), ein Spielstand (restore) und ein Setzer von außen (set-value) ändern den Grundwert,
;; die Überlagerung bleibt bis release; capture schreibt den Grundwert. Wie ein Volume mit Vorrang in Unity oder ein
;; Override in Godots WorldEnvironment-Mischung: Der Grundwert gehört der Umgebung.
(var overriding false)

(fn copy-value [v]
  "Ein Wert als reine Daten (Tabellen als neue Liste)."
  (if (= (type v) :table)
      (let [out []] (each [_ x (ipairs v)] (table.insert out x)) out)
      v))

(fn overlay-copy []
  "Die Überlagerung als Kopie (zum Zurückstellen nach einem abgelehnten Wechsel)."
  (let [out {}]
    (each [entry-name fields (pairs state.overlay)]
      (let [inner {}]
        (each [field-name v (pairs fields)] (tset inner field-name (copy-value v)))
        (tset out entry-name inner)))
    out))

(fn adopt-under [loaded]
  "Ein neuer ganzer Stand (Datei oder Spielstand) wird der Grundwert überlagerter Felder; dort bleibt im Stand der
  überlagerte Wert stehen (er wechselt nicht und nimmt an keinem Übergang teil). Liefert die Überlagerung von vorher."
  (let [before (overlay-copy)]
    (each [entry-name fields (pairs state.overlay)]
      (each [field-name _ (pairs fields)]
        (tset fields field-name (copy-value (. loaded entry-name field-name)))
        (tset (. loaded entry-name) field-name (copy-value (. state.current entry-name field-name)))))
    before))

;; Der Vorrat der LUTs, gemerkt nach aufgelöstem Pfad; die native Grenze sind 16 zugleich geladene.
(fn lut-of [path]
  "Kennung des Looks am Pfad (leerer Pfad = keiner, -1) oder nil und der Grund."
  (if (= path "")
      -1
      (or (. state.luts path)
          (let [id (c.engine_color_lut (resolve path))]
            (if (< id 0)
                (values nil (.. "Look " path " lässt sich nicht laden"))
                (do (tset state.luts path id) id))))))

;; Geladene Looks, die weder aktiv noch in einem laufenden Übergang gebraucht werden, geben ihre Besitzerreferenz
;; zurück (der native Vorrat sind 16). Die Engine löst ihre eigene Auswahl erst beim nächsten Schicken; bis dahin hält
;; sie den Look selbst, die Datei bleibt also geladen, bis niemand mehr darauf zeigt.
(fn area-needs-lut? [path]
  (var needed false)
  (each [_ area (pairs (or state.areas {})) &until needed]
    (when (and area (?. area.named "color" "lut") (= path area.values.color.lut))
      (set needed true)))
  needed)

(fn lut-needed? [path]
  (or (= path (. state.current "color" "lut"))
      ;; Die Looks der Bereiche (geladen bei set-area, gehalten, solange der Bereich besteht).
      (area-needs-lut? path)
      (and state.to (= path (. state.from "color" "lut")))
      (and state.to (= path (. state.to "color" "lut")))))
(fn release-unused []
  (each [path id (pairs state.luts)]
    (when (not (lut-needed? path))
      (c.engine_remove_color_lut id)
      (tset state.luts path nil))))

;; Je nativem Setzer eine Einheit: Eintrag, Felder, die er setzt, der Aufruf mit den Werten des Eintrags und
;; `needs`: weitere Felder, von denen die wirksamen Werte abhängen (etwa weather.sun für die Sonnenfarbe), damit
;; eine Änderung dort die Einheit erneut schickt.
(local units
  [{:entry "background" :fields ["color"]
    :push (fn [r] (let [x r.color] (c.engine_set_clear_color (. x 1) (. x 2) (. x 3))))}
   {:entry "ambient" :fields ["color"]
    :push (fn [r] (let [x r.color] (c.engine_set_ambient (. x 1) (. x 2) (. x 3))))}
   ;; Sonne: Die Farbe nimmt immer die Umgebung (auch bei laufender Weltuhr). Die Richtung führt bei laufender Uhr
   ;; die Engine; api_set_sun merkt sie dann als Ersatzrichtung, die beim Ausschalten der Uhr wieder gilt. Die
   ;; Erdatmosphäre rechnet ihre Farben aus dieser Richtung und braucht sie deshalb weiter aus der Umgebung.
   {:entry "sun" :fields ["direction" "color"] :needs [["weather" "sun"]]
    :push (fn [r]
            (let [w (. state.current "weather") d r.direction x r.color k w.sun]
              (c.engine_set_sun (. d 1) (. d 2) (. d 3) (* (. x 1) k) (* (. x 2) k) (* (. x 3) k))))}
   {:entry "sun" :fields ["shadows" "shadow-reach" "shadow-strength"] :needs [["weather" "shadow"]]
    :push (fn [r] (c.engine_set_shadows r.shadows (. r "shadow-reach") (* (. r "shadow-strength") (. state.current "weather" :shadow))))}
   {:entry "sun" :fields ["shadow-softness"] :needs [["weather" "grey"]]
    :push (fn [r] (c.engine_set_shadow_softness (math.max (. r "shadow-softness") (. state.current "weather" :grey))))}
   ;; Die Atmosphäre steht vor den Himmelsfarben: Solange sie an ist, überspringt deren Einheit den Aufruf; sie darf
   ;; dabei nicht verbuchen, was erst nach dem Abschalten gilt. Die Reihenfolge der Einheiten entscheidet.
   {:entry "atmosphere" :fields ["mode" "aerosol"]
    :push (fn [r] (c.engine_set_atmosphere (. atmospheres r.mode) r.aerosol))}
   {:entry "sky" :fields ["on"] :push (fn [r] (c.engine_set_sky r.on))}
   {:entry "sky" :fields ["sun-size"] :push (fn [r] (c.engine_set_sky_sun_size (. r "sun-size")))}
   ;; Himmelsfarben: das Wetter mischt Grau und Blitz hinein. Bei laufender Uhr und Erdatmosphäre bleiben sie
   ;; unangetastet; `guard` merkt den Uhrstand, damit ein Ausschalten der Uhr sie nachschickt (sky.fnl meldet es über
   ;; repush).
   {:entry "sky" :fields ["zenith" "horizon" "ground"]
    :needs [["weather" "grey"] ["weather" "flash"] ["weather" "sun"] ["atmosphere" "mode"]]
    :guard (fn [] (c.engine_sky_value 1))
    :push (fn [r]
            (when (and (= 0 (c.engine_sky_value 1)) (= 0 (c.engine_atmosphere_mode)))
              (let [w (. state.current "weather")
                    dim (+ 0.35 (* 0.65 w.sun))
                    high (* 0.34 dim)
                    low (* 0.52 dim)
                    flash (* w.flash w.flash (+ 0.6 (* 0.4 (math.sin (* 60 w.flash)))))
                    glare (* 2.2 flash)
                    grey w.grey
                    z r.zenith h r.horizon g r.ground
                    mix (fn [a b share] (+ a (* (- b a) share)))]
                (c.engine_set_sky_colors
                 (+ glare (mix (. z 1) high grey)) (+ glare (mix (. z 2) (* 1.03 high) grey))
                 (+ (* 1.2 glare) (mix (. z 3) (* 1.1 high) grey))
                 (+ glare (mix (. h 1) low grey)) (+ glare (mix (. h 2) (* 1.02 low) grey))
                 (+ (* 1.2 glare) (mix (. h 3) (* 1.06 low) grey))
                 (. g 1) (. g 2) (. g 3))))) }
   {:entry "clouds" :fields ["cover" "height" "size" "shadow"]
    :push (fn [r] (c.engine_set_clouds r.cover r.height r.size r.shadow))}
   ;; Eigener Wolkenwind oder wieder der des Bodens (set_cloud_follow_wind nimmt die Bindung zurück).
   {:entry "clouds" :fields ["follow-wind" "drift"]
    :push (fn [r] (if (. r "follow-wind")
                      (c.engine_set_cloud_follow_wind true)
                      (c.engine_set_cloud_wind (. r.drift 1) (. r.drift 2))))}
   {:entry "wind" :fields ["flow" "gusts"]
    :push (fn [r] (c.engine_set_wind (. r.flow 1) (. r.flow 2) r.gusts))}
   {:entry "weather" :fields ["wet"] :push (fn [r] (c.engine_set_wetness r.wet))}
   {:entry "fog" :fields ["distance"] :needs [["weather" "haze"]]
    :push (fn [r]
            (if (> (. state.current "weather" :haze) 0.00002)
                (c.engine_set_fog (/ 1 (. state.current "weather" :haze)))
                (c.engine_set_fog r.distance)))}
   {:entry "fog" :fields ["start" "end"] :push (fn [r] (c.engine_set_fog_range r.start r.end))}
   ;; Eigene Farbe des Dunsts; -1,-1,-1 nimmt sie zurück (Horizont, ohne Himmel der Hintergrund).
   {:entry "fog" :fields ["color"] :push (fn [r] (let [x r.color] (c.engine_set_fog_color (. x 1) (. x 2) (. x 3))))}
   {:entry "volumetric-fog" :fields ["density" "reach" "forward"]
    :push (fn [r] (c.engine_set_volumetric_fog r.density r.reach r.forward))}
   {:entry "reflections" :fields ["strength" "reach"]
    :push (fn [r] (c.engine_set_reflections r.strength r.reach))}
   {:entry "reflections" :fields ["refine"] :push (fn [r] (c.engine_set_reflection_refine r.refine))}
   {:entry "bloom" :fields ["strength" "threshold"] :push (fn [r] (c.engine_set_bloom r.strength r.threshold))}
   {:entry "tone-mapping" :fields ["curve" "look"]
    :push (fn [r] (let [curve (. curves r.curve)]
                    (c.engine_set_tone_mapping curve)
                    (when (= curve 3) (c.engine_set_tone_look (. looks r.look)))))}
   {:entry "exposure" :fields ["factor"] :push (fn [r] (c.engine_set_exposure r.factor))}
   {:entry "exposure" :fields ["compensation"] :push (fn [r] (c.engine_set_exposure_compensation r.compensation))}
   {:entry "exposure" :fields ["auto" "least" "most"]
    :push (fn [r] (c.engine_set_auto_exposure r.auto r.least r.most))}
   ;; Zweiter Weg der Automatik: getrennte Zeiten und EV-Grenzen; aus nimmt ihn ganz zurück. Die Engine setzt dabei
   ;; auch die Messart und ihr Fenster auf die Vorgabe zurück; die Schicht folgt, damit Stand und Engine gleich bleiben.
   {:entry "exposure" :fields ["adapt" "brighten" "darken" "min-ev" "max-ev"]
    :push (fn [r]
            (if r.adapt
                (c.engine_set_exposure_adaptation r.brighten r.darken (. r "min-ev") (. r "max-ev"))
                (do
                  (c.engine_clear_exposure_adaptation)
                  (each [_ name (ipairs ["brighten" "darken" "min-ev" "max-ev" "metering" "low" "high"])]
                    (let [field (text.field-of "exposure" name)]
                      (each [_ record (ipairs [state.current state.applied (or state.from false) (or state.to false)])]
                        (when record (tset (. record "exposure") name field.default)))))
                  true)))}
   {:entry "exposure" :fields ["metering" "low" "high"]
    :push (fn [r] (c.engine_set_exposure_metering (. meterings r.metering) r.low r.high))}
   {:entry "color" :fields ["temperature" "tint"] :push (fn [r] (c.engine_set_white_balance r.temperature r.tint))}
   {:entry "color" :fields ["contrast" "saturation"] :push (fn [r] (c.engine_set_color_basic r.contrast r.saturation))}
   {:entry "color" :fields ["lift" "gamma" "gain"]
    :push (fn [r] (let [l r.lift g r.gamma n r.gain]
                    (c.engine_set_color_lgg (. l 1) (. l 2) (. l 3) (. g 1) (. g 2) (. g 3) (. n 1) (. n 2) (. n 3))))}
   ;; Ein Look je Umgebung: Wechsel von A nach B über den vorhandenen Zwei-Look-Weg, Gewicht = Fortschritt. Die
   ;; Einheit hängt damit am Fortschritt (`progress`): Sie wird in jedem Schritt des Übergangs geschickt, auch beim
   ;; Start mit Gewicht 0 (sonst spränge das Bild sofort auf das Ziel).
   ;; Ohne Look (beide Kennungen -1) geht die Stärke als 0 an die Engine: Eine Stärke über 0 schaltet dort den
   ;; Look-Weg ein, auch ohne Look, und das Bild wiche von dem ohne Umgebung ab.
   {:entry "color" :fields ["lut" "lut-strength"] :progress true
    :push (fn [r]
            (let [to r.lut strength (. r "lut-strength")
                  (id why) (lut-of to)]
              (if (= id nil)
                  (values false why)
                  ;; Nennt der Bereich der Kamera den Look, gilt er ohne den Übergang der Szene.
                  (let [from (and state.to (not (?. state.camera :named "color" "lut")) (. state.from "color" "lut"))
                        first (or (and from (lut-of from)) -1)
                        sent (if (and (= id -1) (= first -1)) 0 strength)]
                    (if (and from (not= from to))
                        (c.engine_set_color_luts first id state.progress sent)
                        (c.engine_set_color_luts id -1 0 sent))))))}
   {:entry "lens" :fields ["dirt" "dirt-strength"]
    :push (fn [r] (c.engine_set_lens_dirt (if (= r.dirt "") "" (resolve r.dirt)) (. r "dirt-strength")))}
   {:entry "lens" :fields ["glare"] :push (fn [r] (c.engine_set_light_glare r.glare))}
   {:entry "vignette" :fields ["strength" "inner" "outer" "color"]
    :push (fn [r] (let [x r.color] (c.engine_set_vignette r.strength r.inner r.outer (. x 1) (. x 2) (. x 3))))}
   {:entry "film-grain" :fields ["strength" "size" "color"]
    :push (fn [r] (c.engine_set_film_grain r.strength r.size r.color))}
   {:entry "chromatic-aberration" :fields ["strength"]
    :push (fn [r] (c.engine_set_chromatic_aberration r.strength))}])

;; Einheiten je Eintrag und je Feld, einmal beim Laden.
(local units-of {})
(local unit-of-field {})
(each [_ unit (ipairs units)]
  (when (not (. units-of unit.entry)) (tset units-of unit.entry []) (tset unit-of-field unit.entry {}))
  (table.insert (. units-of unit.entry) unit)
  (each [_ field (ipairs unit.fields)]
    (tset unit-of-field unit.entry field unit))
  ;; Die Eingaben der Ableitung, die diese Einheit zuletzt benutzt hat. Je Einheit getrennt: Ein gemeinsames
  ;; Notizblatt verdeckte eine Einheit, sobald eine andere dieselbe Eingabe schon geschickt hatte.
  (when unit.needs
    (set unit.used {})
    (each [_ dependency (ipairs unit.needs)]
      (let [entry-name (. dependency 1)]
        (when (= nil (. unit.used entry-name)) (tset unit.used entry-name {})))))
  ;; Weitere Eingaben, die nicht aus dem Umgebungsstand kommen: der Fortschritt des Übergangs und ein Wächter
  ;; (etwa der Schalter der Weltuhr), dessen Wechsel die Einheit erneut schickt.
  (when unit.progress (set unit.progress-value nil))
  (when unit.guard (set unit.guard-value nil)))

(fn put [record name value]
  "Setzt das Feld, Vektoren und Paare an Ort und Stelle (ohne neue Tabelle)."
  (let [old (. record name)]
    (if (= (type value) :table)
        (do (each [i v (ipairs value)] (tset old i v))
            ;; Ein Paar über einem alten Vektor: den dritten Wert gibt es dort nicht.
            (when (and (> (length old) (length value)) (= nil (. value 3)))
              (for [i (+ (length value) 1) (length old)] (tset old i nil))))
        (tset record name value))))

;; Wie ein Volume in Unity, ein Post Process Volume in Unreal: Steht die Kamera in einem Bereich,
;; legen sich dessen genannte Felder der Einträge in CAMERA-ENTRIES über die aktive Umgebung (state.camera: Zone,
;; Gewicht im Übergang, Werte, genannte Felder). Geschickt wird der wirksame Stand; state.current, Übergänge, Spielstand
;; und environment-value bleiben die der Szene. Je Eintrag ein Notizblatt, einmal angelegt.
(local overlay-scratch {})

(fn discrete? [field]
  (or (= field.kind :boolean) (= field.kind :enum) (= field.kind :path)))

(fn effective [entry-name]
  "Der wirksame Stand eines Eintrags: der der Umgebung, mit dem Bereich der Kamera darüber."
  (let [now (. state.current entry-name)
        camera state.camera
        named (and camera (. camera.named entry-name))]
    (if (not named)
        now
        (let [entry (. text.by-name entry-name)
              record (or (. overlay-scratch entry-name)
                         (let [fresh (. (text.copy {entry-name now}) entry-name)]
                           (tset overlay-scratch entry-name fresh)
                           fresh))
              share camera.weight
              area (. camera.values entry-name)]
          (each [_ field (ipairs entry.fields)]
            (put record field.name (. now field.name))
            (when (. named field.name)
              (let [a (. now field.name) b (. area field.name)]
                (if (or (>= share 1) (and (discrete? field) (>= share 0.5)))
                    (put record field.name b)
                    (discrete? field) nil
                    (= (type a) :table)
                    (let [v (. record field.name)]
                      (for [i 1 (length b)] (tset v i (+ (. a i) (* (- (. b i) (. a i)) share)))))
                    (tset record field.name (+ a (* (- b a) share)))))))
          (text.settle entry record)
          record))))

(fn changed? [unit]
  (let [now (effective unit.entry)
        was (. state.applied unit.entry)]
    (var differs false)
    (each [_ name (ipairs unit.fields) &until differs]
      (when (not (text.same-value? (. now name) (. was name))) (set differs true)))
    (when unit.needs
      (each [_ dependency (ipairs unit.needs) &until differs]
        (when (not (text.same-value? (. state.current (. dependency 1) (. dependency 2))
                                     (. unit.used (. dependency 1) (. dependency 2))))
          (set differs true))))
    (when (and unit.progress (not= unit.progress-value state.progress))
      (set differs true))
    (when (and unit.guard (not= unit.guard-value (unit.guard)))
      (set differs true))
    differs))

(fn push [unit]
  "Gibt der Engine die Werte der Einheit und merkt sich, was sie angenommen hat. Liefert true, oder false und den
  Grund, wenn der native Setzer abgelehnt hat; dann bleibt applied auf dem alten Wert und ein späterer Schritt
  versucht es erneut."
  (let [now (effective unit.entry)
        was (. state.applied unit.entry)
        (ok problem) (unit.push now)]
    (if (= ok false)
        (values false problem)
        (do
          (each [_ name (ipairs unit.fields)]
            (put was name (. now name)))
          (when unit.needs
            (each [_ dependency (ipairs unit.needs)]
              (let [entry-name (. dependency 1) field-name (. dependency 2)]
                (tset (. unit.used entry-name) field-name (. (. state.current entry-name) field-name)))))
          ;; Auch ein übersprungener Aufruf (Uhr, Atmosphäre) verbucht seinen Zustand: Erst ein Wechsel desselben
          ;; schickt die Einheit erneut.
          (when unit.progress (set unit.progress-value state.progress))
          (when unit.guard (set unit.guard-value (unit.guard)))
          true))))

(fn push-changed [everything]
  "Schickt, was sich gegen applied geändert hat (mit everything alle Einheiten: so stellt eine Umgebungsdatei den
  ganzen Stand). Liefert true, oder false und den Grund, wenn die Engine einen Wert abgelehnt hat."
  (var problem nil)
  (each [_ unit (ipairs units) &until problem]
    (when (or everything (changed? unit))
      (let [(ok why) (push unit)]
        (when (= ok false)
          (set problem (or why (.. "Umgebung: " unit.entry ": die Engine hat den Wert abgelehnt")))))))
  (if problem (values false problem) true))

(fn copy-into [target source]
  "Setzt target auf die Werte von source (Vektoren an Ort und Stelle, ohne neue Tabelle)."
  (each [_ entry (ipairs text.entries)]
    (each [_ field (ipairs entry.fields)]
      (put (. target entry.name) field.name (. source entry.name field.name)))))

(fn mix-into [share]
  "Setzt state.current zwischen from und to (share 0 bis 1); Wörter, Pfade und Wahrheitswerte stehen schon auf to."
  (each [_ entry (ipairs text.entries)]
    (let [from (. state.from entry.name) to (. state.to entry.name) now (. state.current entry.name)]
      (each [_ field (ipairs entry.fields)]
        (when (not (discrete? field))
          (let [a (. from field.name) b (. to field.name)]
            (if (= (type a) :table)
                (let [v (. now field.name)]
                  ;; Ein Feld mit `unset` (Farbe des Dunsts, -1,-1,-1 = keine) lässt sich mit „keine“ nicht
                  ;; mischen: Dann steht es ab dem ersten Schritt auf dem Ziel.
                  (if (and field.unset (or (< (. a 1) 0) (< (. b 1) 0)))
                      (for [i 1 (length a)] (tset v i (. b i)))
                      (for [i 1 (length a)] (tset v i (+ (. a i) (* (- (. b i) (. a i)) share))))))
                (tset now field.name (+ a (* (- b a) share)))))))
      (text.settle entry now))))

(fn finish-blend []
  (each [_ entry (ipairs text.entries)]
    (let [to (. state.to entry.name) now (. state.current entry.name)]
      (each [_ field (ipairs entry.fields)]
        (put now field.name (. to field.name)))))
  (set state.from nil)
  (set state.to nil)
  (set state.progress 1))

(fn use [path seconds source]
  "Macht die Umgebungsdatei path (schon aufgelöst; nil: die Vorgabe) zur aktiven Umgebung, mit seconds > 0 in dieser
  Zeit überblendet. Liefert true, oder nil und den Grund; dann bleibt alles, wie es war."
  (let [(loaded why) (if path (text.read-file path source) (text.defaults))]
    (if (not loaded)
        (values nil why)
        (let [time (or seconds 0)]
          (if (or (not= (type time) :number) (not= time time) (< time 0) (> time 3600))
              (values nil (.. "Überblenden: Sekunden von 0 bis 3600, nicht " (tostring seconds)))
              (let [previous (text.copy state.current)
                    previous-from state.from previous-to state.to previous-progress state.progress
                    previous-duration state.duration previous-path state.path
                    ;; Überlagerte Felder (Wetter): die Datei wird ihr Grundwert, der Stand bleibt überlagert.
                    previous-overlay (adopt-under loaded)]
                (set state.path source)
                (if (> time 0)
                    (do
                      (set state.from (text.copy state.current))
                      (set state.to loaded)
                      (set state.duration time)
                      (set state.progress 0)
                      ;; Wörter, Pfade und Wahrheitswerte wechseln am Anfang.
                      (each [_ entry (ipairs text.entries)]
                        (each [_ field (ipairs entry.fields)]
                          (when (discrete? field)
                            (tset (. state.current entry.name) field.name (. loaded entry.name field.name))))))
                    (do
                      (set state.from nil)
                      (set state.to nil)
                      (set state.progress 1)
                      (each [_ entry (ipairs text.entries)]
                        (each [_ field (ipairs entry.fields)]
                          (put (. state.current entry.name) field.name (. loaded entry.name field.name))))))
                (let [(ok problem) (push-changed true)]
                  (if ok
                      (do (release-unused) true)
                      (do
                        ;; Nichts übernehmen: Stand und Übergang zurück; was schon geschickt war, holt die Engine nach.
                        (copy-into state.current previous)
                        (set state.from previous-from) (set state.to previous-to)
                        (set state.progress previous-progress) (set state.duration previous-duration)
                        (set state.path previous-path)
                        (set state.overlay previous-overlay)
                        (push-changed false)
                        (release-unused)
                        (values nil problem))))))))))


;;; Bereiche: eine Zone mit Umgebung. Was je Entity wirkt (Umgebungslicht,
;;; Sonnenfarbe, Nebel), hält die Engine (zone_set_environment); was nach dem Ort der Kamera wirkt, legt follow-camera
;;; über die aktive Umgebung (wie ein lokales Volume in Unity). Ungenanntes bleibt das der Szene.

;; Felder je Entity und ihr Bit in zone_set_environment.
(local ENTITY-FIELDS {"ambient" {"color" 1} "sun" {"color" 2} "fog" {"distance" 4 "start" 8 "end" 8 "color" 16}})
;; Einträge, die nach dem Ort der Kamera gelten; alle übrigen (Himmel, Wolken, Wind, Wetter, Atmosphäre,
;; Sonnenrichtung und Schatten) wirken nur in der Umgebung der Szene.
(local CAMERA-ENTRIES {"background" true "volumetric-fog" true "reflections" true "bloom" true "tone-mapping" true
                       "exposure" true "color" true "lens" true "vignette" true "film-grain" true
                       "chromatic-aberration" true})

(fn area-entry-reach [entry-name field-name]
  "Wo ein Feld in einem Bereich wirkt: :entity, :camera oder nil (nur in der Umgebung der Szene)."
  (if (?. ENTITY-FIELDS entry-name field-name) :entity
      (. CAMERA-ENTRIES entry-name) :camera
      nil))

(fn area-from-table [source]
  "Werte und genannte Felder aus einer Tabelle im Format der Umgebung ({:ambient {:color [r g b]} …}), geprüft wie
  eine Datei. Liefert values und named, oder nil und den Grund."
  (let [loaded (text.defaults) named {}]
    (var problem nil)
    (each [entry-name fields (pairs source) &until problem]
      (let [entry (. text.by-name entry-name)]
        (if (not entry) (set problem (.. "unbekannter Eintrag " (tostring entry-name)))
            (not= (type fields) :table) (set problem (.. entry-name ": keine Tabelle"))
            (let [seen {}]
              (tset named entry-name seen)
              (each [key value (pairs fields) &until problem]
                (let [field (. entry.by-name key)
                      w (and field (text.width field))]
                  (if (not field) (set problem (.. entry-name ": unbekanntes Feld " (tostring key)))
                      (if (= w 1) (= (type value) :table) (or (not= (type value) :table) (not= (length value) w)))
                      (set problem (.. entry-name "." key ": " (if (= w 1) "kein Einzelwert" (.. "keine " w " Zahlen"))))
                      (let [why (text.check-field field value)]
                        (if why (set problem (.. entry-name "." key ": " why))
                            (do (tset seen key true)
                                (tset (. loaded entry-name) key (if (= (type value) :table) [(unpack value)] value))))))))
              (when (not problem)
                (let [why (text.entry-problem entry (. loaded entry-name))]
                  (if why (set problem (.. entry-name ": " why)) (text.settle entry (. loaded entry-name)))))))))
    (if problem (values nil (.. "Bereich: " problem)) (values loaded named))))

(fn follow-camera [force]
  "Welcher Bereich mit Feldern der Kamera am Ort der Kamera gilt (Stand des Schritts) und mit welchem Gewicht;
  ändert sich das (oder force), schickt die Schicht den wirksamen Stand. Ohne solche Bereiche kehrt es sofort zurück."
  (if (= nil (next state.areas))
      (when state.camera
        (set state.camera nil)
        (push-changed false)
        (release-unused))
      (let [eye (c.engine_camera_values)
            found (c.engine_zone_environment_at (. eye 0) (. eye 1) (. eye 2))
            zone (math.floor (+ (. found 0) 0.5))
            weight (. found 1)
            area (and (> weight 0) (. state.areas zone))
            before state.camera]
        ;; Die Engine kennt keinen Bereich mehr (Zonen entfernt, F6, Weltleeren): der Stand der Schicht auch nicht.
        (when (= 0 (. found 2)) (set state.areas {}))
        (when (or force
                  (not= (if area zone -1) (if before before.zone -1))
                  (and area before (not= weight before.weight)))
          (if (not area)
              (set state.camera nil)
              ;; Im Übergangsband ändert sich nur das Gewicht: dieselbe Tabelle fortschreiben.
              (let [camera (or before {})]
                (set camera.zone zone)
                (set camera.weight weight)
                (set camera.values area.values)
                (set camera.named area.named)
                (set state.camera camera)))
          (push-changed false)
          (release-unused)))))

(fn set-area [zone source blend resolved]
  "Macht die Zone zum Bereich mit der Umgebung source: Pfad einer .environment (resolved: schon aufgelöst) oder eine
  Tabelle im Format der Umgebung; nil nimmt den Bereich weg. blend: Übergang nach innen in Metern (Vorgabe 0, hart).
  Liefert true oder nil und den Grund; dann bleibt der vorige Stand des Bereichs."
  (if (not= (type zone) :number)
      (values nil (.. "Bereich: keine Zone (" (tostring zone) ")"))
      (= source nil)
      (do (c.engine_zone_clear_environment zone)
          (tset state.areas zone nil)
          (follow-camera true)
          true)
      (let [share (or blend 0)
            (loaded named) (if (= (type source) :table)
                               (area-from-table source)
                               (text.read-file (or resolved source) source))
            camera-named {}]
        (var camera-any false)
        (when loaded
          (each [entry-name fields (pairs named)]
            (when (. CAMERA-ENTRIES entry-name)
              (set camera-any true)
              (tset camera-named entry-name fields))))
        (if (not loaded)
            (values nil named)
            (or (not= (type share) :number) (not= share share) (< share 0) (= share math.huge))
            (values nil (.. "Bereich: Übergang in Metern ab 0, nicht " (tostring blend)))
            ;; Der Look eines Bereichs wird hier geladen und gehalten, solange der Bereich besteht (lut-needed?), nicht
            ;; erst beim Betreten.
            (and (?. camera-named "color" "lut") (= nil (lut-of loaded.color.lut)))
            (values nil (.. "Bereich: Look " loaded.color.lut " lässt sich nicht laden"))
            (let [bits (do (var b (if camera-any 32 0))
                         (each [entry-name fields (pairs named)]
                           (each [field-name _ (pairs fields)]
                             (let [flag (?. ENTITY-FIELDS entry-name field-name)]
                               ;; Nebelfarbe -1,-1,-1 heißt „keine eigene“: dann gilt die der Szene.
                               (when (and flag (not (and (= field-name "color") (= entry-name "fog")
                                                         (< (. loaded.fog.color 1) 0))))
                                 (set b (bit.bor b flag))))))
                         b)
                  a loaded.ambient.color s loaded.sun.color f loaded.fog f-color f.color
                  own (>= (. f-color 1) 0)
                  ok (c.engine_zone_set_environment zone bits (. a 1) (. a 2) (. a 3) (. s 1) (. s 2) (. s 3)
                                                     f.distance f.start f.end
                                                     (if own (. f-color 1) 0) (if own (. f-color 2) 0)
                                                     (if own (. f-color 3) 0) share)]
              (if (not ok)
                  (do (release-unused)
                      (values nil (.. "Bereich: Zone " (tostring zone) " gibt es nicht, oder kein Platz mehr (256 Bereiche)")))
                  (do
                    (tset state.areas zone (when camera-any {:values loaded :named camera-named}))
                    ;; Neue Werte am selben Ort: der wirksame Stand neu, auch wenn Zone und Gewicht gleich bleiben.
                    (follow-camera true)
                    true)))))))

(fn forget-areas []
  "Weltleeren hat die Zonen samt ihren Bereichen abgeräumt; die Schicht folgt."
  (set state.areas {})
  (follow-camera true))

(fn step [dt]
  "Ein Schritt der Spiellogik: folgt dem Bereich der Kamera und rückt einen laufenden Übergang vor."
  (follow-camera false)
  (when state.to
    (set state.progress (math.min 1 (+ state.progress (/ dt state.duration))))
    (var finished false)
    (if (>= state.progress 1)
        (do (finish-blend) (set finished true))
        (mix-into state.progress))
    (push-changed false)
    ;; Nach dem Ziel braucht den alten Look niemand mehr.
    (when finished (release-unused))))

;; Zählt die Aufrufe von set-value; eine Einheit, deren Marke schon diesen Stand trägt, ist darin schon geschickt.
(var calls 0)

;; Notizblatt für set-value: je Eintrag eine Kopie, in der die neuen Werte vor dem Übernehmen geprüft werden.
(local scratch (text.defaults))
;; Zweites Blatt: die Werte vor dem Übernehmen, falls die Engine einen davon doch ablehnt.
(local undo (text.defaults))
;; Ein laufender Übergang hat eigene Endpunkte; sie werden getrennt zurückgestellt, nicht mit dem Zwischenwert.
(local undo-from (text.defaults))
(local undo-to (text.defaults))

(fn mark-named [entry n ...]
  "Merkt an den Feldern, welche dieser Aufruf nennt (Marke calls)."
  (var i 1)
  (while (<= i n)
    (let [key (select i ...)
          field (. entry.by-name key)]
      (tset field :stamp calls)
      (set i (+ i 1 (text.width field))))))

(fn set-value [entry-name ...]
  "Setzt Felder eines Eintrags der aktiven Umgebung: (set-value :bloom :strength 0.4 :threshold 2), Farben,
  Vektoren und Paare als Zahlen. Geprüft wird alles, bevor etwas übernommen wird; liefert true oder false und den
  Grund. Ein gesetztes Feld nimmt an einem laufenden Übergang nicht mehr teil. Legt keine Tabellen an."
  (let [entry (. text.by-name entry-name)
        n (select :# ...)]
    (if (not entry) (values false (.. "Umgebung: unbekannter Eintrag " (tostring entry-name)))
        (= n 0) (values false (.. "Umgebung: " entry-name ": kein Feld genannt"))
        (let [now (. state.current entry.name)
              note (. scratch entry.name)]
          (each [_ field (ipairs entry.fields)] (put note field.name (. now field.name)))
          ;; Stand vor dem Übernehmen: Eintrag und beide Endpunkte eines laufenden Übergangs.
          (each [_ field (ipairs entry.fields)]
            (put (. undo entry.name) field.name (. now field.name))
            (when state.to
              (put (. undo-from entry.name) field.name (. state.from entry.name field.name))
              (put (. undo-to entry.name) field.name (. state.to entry.name field.name))))
          (var i 1)
          (var problem nil)
          (while (and (<= i n) (not problem))
            (let [key (select i ...)
                  field (. entry.by-name key)]
              (if (not field)
                  (do (set problem (.. "Umgebung: " entry-name ": unbekanntes Feld " (tostring key)))
                      (set i (+ i 1)))
                  (let [w (text.width field)]
                    (if (> (+ i w) n)
                        (do (set problem (.. "Umgebung: " entry-name "." key ": zu wenige Werte"))
                            (set i (+ i 1)))
                        (do
                          (let [why (text.value-problem field (select (+ i 1) ...))]
                            (if why
                                (set problem (.. "Umgebung: " entry-name "." key ": " why))
                                (if (= w 1)
                                    (tset note key (select (+ i 1) ...))
                                    (let [v (. note key) (a b c) (select (+ i 1) ...)]
                                      (tset v 1 a) (tset v 2 b)
                                      (when (= w 3) (tset v 3 c))))))
                          (set i (+ i 1 w))))))))
          (when (and (not problem) (not= entry-name "weather"))
            (set problem (text.entry-problem entry note)))
          (if problem
              (values false problem)
              (do
                (text.settle entry note)
                (set calls (+ calls 1))
                (mark-named entry n ...)
                (each [_ field (ipairs entry.fields)]
                  (let [old (. now field.name)
                        new (. note field.name)
                        ;; Nur genannte Felder (und was settle daraus folgen ließ) verlassen den Übergang; die
                        ;; übrigen laufen weiter zu ihrem Ziel.
                        leaves (or (= field.stamp calls) (not (text.same-value? new old)))]
                    (put now field.name new)
                    (when (and state.to leaves)
                      (put (. state.from entry.name) field.name new)
                      (put (. state.to entry.name) field.name new))))
                ;; Die genannten Einheiten immer schicken, die übrigen nur geändert; jede höchstens einmal.
                (var pushed nil)
                (var j 1)
                (while (and (<= j n) (not pushed))
                  (let [key (select j ...)
                        unit (. unit-of-field entry.name key)]
                    (when (and unit (not= unit.stamp calls))
                      (set unit.stamp calls)
                      (let [(ok why) (push unit)]
                        (when (= ok false)
                          (set pushed (or why (.. "Umgebung: " entry-name ": die Engine hat den Wert abgelehnt"))))))
                    (set j (+ j 1 (text.width (. entry.by-name key))))))
                (each [_ unit (ipairs (. units-of entry.name)) &until pushed]
                  (when (and (not= unit.stamp calls) (changed? unit))
                    (set unit.stamp calls)
                    (let [(ok why) (push unit)]
                      (when (= ok false)
                        (set pushed (or why (.. "Umgebung: " entry-name ": die Engine hat den Wert abgelehnt")))))))
                ;; Einheiten anderer Einträge, die diesen als Eingabe brauchen (Wetter: Sonne, Himmel, Schatten,
                ;; Nebel), folgen sofort; sonst bliebe der neue Faktor bis zum nächsten Schritt liegen.
                (when (not pushed)
                  (let [(ok why) (push-changed false)]
                    (when (= ok false)
                      (set pushed (or why (.. "Umgebung: " entry-name ": die Engine hat den Wert abgelehnt"))))))
                (when pushed
                  ;; Nichts übernehmen: Eintrag und beide Endpunkte auf den Stand von vorher; was schon geschickt
                  ;; war, holt die Engine nach.
                  (each [_ field (ipairs entry.fields)]
                    (put now field.name (. (. undo entry.name) field.name))
                    (when state.to
                      (put (. state.from entry.name) field.name (. (. undo-from entry.name) field.name))
                      (put (. state.to entry.name) field.name (. (. undo-to entry.name) field.name))))
                  (push-changed false))
                ;; Ein per Wert gewechselter Look gibt den vorigen frei, sobald ihn kein Übergang mehr braucht.
                (when (not pushed) (release-unused))
                ;; Ein Setzer von außen auf ein überlagertes Feld: Der gesetzte Wert ist der neue Grundwert und gilt
                ;; sofort; die Überlagerung nimmt beim nächsten override wieder diesen als Grundwert.
                (let [under (. state.overlay entry.name)]
                  (when (and under (not pushed) (not overriding))
                    (each [_ field (ipairs entry.fields)]
                      (when (= field.stamp calls) (tset under field.name nil)))))
                (values (not pushed) pushed)))))))

(fn override [entry-name ...]
  "Legt Felder eines Eintrags zeitweise über die Umgebung (wie set-value); beim ersten Mal merkt die Schicht den
  Grundwert je Feld, release stellt ihn zurück. Liefert wie set-value. Legt nach dem ersten Aufruf keine Tabellen an."
  (let [entry (. text.by-name entry-name)
        n (select :# ...)]
    (if (not entry) (set-value entry-name ...)
        (let [under (or (. state.overlay entry-name)
                        (let [fresh {}] (tset state.overlay entry-name fresh) fresh))]
          ;; Neu überlagerte Felder merken (zum Zurücknehmen, falls der Setzer ablehnt): Marke mit negativer Zahl.
          (var i 1)
          (var added 0)
          (while (<= i n)
            (let [key (select i ...)
                  field (. entry.by-name key)]
              (if (not field) (set i (+ i 1))
                  (do
                    (when (= nil (. under key))
                      ;; Im laufenden Übergang das Ziel, nicht der Zwischenwert.
                      (tset under key (copy-value (. (or state.to state.current) entry-name key)))
                      (set added (+ added 1))
                      (tset field :fresh true))
                    (set i (+ i 1 (text.width field)))))))
          (set overriding true)
          (let [(ok why) (set-value entry-name ...)]
            (set overriding false)
            (when (> added 0)
              (each [_ field (ipairs entry.fields)]
                (when field.fresh
                  (set field.fresh nil)
                  (when (not ok) (tset under field.name nil)))))
            (values ok why))))))

(fn release [entry-name]
  "Nimmt die Überlagerung eines Eintrags zurück: Die gemerkten Grundwerte gelten wieder. Liefert true (auch ohne
  Überlagerung) oder false und den Grund."
  (let [under (. state.overlay entry-name)
        entry (. text.by-name entry-name)]
    (if (not (and under entry)) true
        (let [args []]
          (each [_ field (ipairs entry.fields)]
            (let [base (. under field.name)]
              (when (not= base nil)
                (table.insert args field.name)
                (if (= (type base) :table)
                    (each [_ x (ipairs base)] (table.insert args x))
                    (table.insert args base)))))
          (tset state.overlay entry-name nil)
          (if (= (length args) 0) true
              (do
                (set overriding true)
                (let [(ok why) (set-value entry-name (unpack args))]
                  (set overriding false)
                  (values ok why))))))))

(fn overlaid? [entry-name field-name]
  "Ob ein Feld gerade überlagert ist (zum Nachsehen)."
  (let [under (. state.overlay entry-name)] (and under (not= nil (. under field-name)))))


(fn value [entry-name field-name]
  "Der Wert eines Felds der aktiven Umgebung (Farben, Vektoren und Paare als Zahlen) oder nil."
  (let [record (. state.current entry-name)
        v (and record (. record field-name))]
    (if (= (type v) :table) (values (unpack v 1 (length v))) v)))

(fn path []
  "Liefert den Pfad der aktiven Umgebungsdatei, wie das Skript ihn nannte. Bei der Vorgabe nil."
  state.path)

(fn reset-entries [names]
  "Die Engine hat diese Einträge selbst auf ihre Vorgabe gesetzt (Weltleeren): Die Schicht folgt, im aktiven Stand
  wie in einem laufenden Übergang."
  (each [_ name (ipairs names)]
    (let [[entry-name field-name] name
          field (text.field-of entry-name field-name)]
      (each [_ record (ipairs [state.current state.applied (or state.from false) (or state.to false)])]
        (when record (put (. record entry-name) field-name field.default))))))

(local cleared-by-world [["vignette" "strength"] ["vignette" "inner"] ["vignette" "outer"] ["vignette" "color"]
                         ;; Weltleeren nimmt die Dauerblendung der Quellen zurück (flares_clear_world).
                         ["lens" "glare"]])

(fn after-clear-world []
  (reset-entries cleared-by-world)
  (forget-areas)
  ;; Weltleeren behält den aktiven Look; was nur noch im Vorrat lag, geht zurück.
  (release-unused))

(fn capture []
  "Die aktive Umgebung als reine Daten für einen Spielstand (saves.encode/save): Version, Pfad und je Feld ein
  Tripel [Eintrag Feld Wert]; ein überlagertes Feld mit seinem Grundwert. Nur hier entstehen Tabellen."
  (let [items []]
    (each [_ entry (ipairs text.entries)]
      (let [record (. state.current entry.name)
            under (. state.overlay entry.name)]
        (each [_ field (ipairs entry.fields)]
          (let [base (and under (. under field.name))]
            (table.insert items [entry.name field.name
                                 (copy-value (if (not= base nil) base (. record field.name)))])))))
    {:version 1 :path state.path :values items}))

(fn saved-value-problem [field v]
  "Grund, warum v kein Wert des Felds in einem Spielstand ist, oder nil. Vollständig geprüft, bevor etwas an die
  Engine geht: einzelne Felder brauchen einen Einzelwert, Farben, Vektoren und Paare eine Liste genau ihrer Länge."
  (let [w (text.width field)]
    (if (= w 1)
        (if (= (type v) :table) "kein Einzelwert" (text.value-problem field v))
        (if (not= (type v) :table)
            (.. "keine Liste aus " w " Zahlen")
            (do
              (var why nil)
              (when (not= (length v) w) (set why (.. "nicht " w " Zahlen")))
              (for [i 1 w &until why]
                (when (not= (type (. v i)) :number) (set why "kein Zahlenwert")))
              (or why (text.value-problem field (. v 1) (. v 2) (. v 3))))))))

(fn restore [saved]
  "Prüft einen gespeicherten Stand vollständig und übernimmt ihn als Schnitt (ohne Übergang). Liefert true, oder
  false; bei einem Fehler bleibt alles, wie es war. Legt nur beim Aufruf Tabellen an."
  (if (not (and (= (type saved) :table) (= saved.version 1)
                (or (= saved.path nil) (= (type saved.path) :string))
                (= (type saved.values) :table)))
      false
      (let [loaded (text.defaults)
            previous (text.copy state.current)
            previous-from state.from previous-to state.to previous-progress state.progress
            previous-duration state.duration previous-path state.path]
        (var problem false)
        (each [_ item (ipairs saved.values) &until problem]
          (if (not= (type item) :table)
              (set problem true)
              (let [entry-name (. item 1) field-name (. item 2) v (. item 3)
                    entry (and (= (type entry-name) :string) (. text.by-name entry-name))
                    field (and entry (= (type field-name) :string) (. entry.by-name field-name))]
                (if (not field)
                    (set problem true)
                    (let [why (saved-value-problem field v)]
                      (if why
                          (set problem true)
                          (tset (. loaded entry-name) field-name (copy-value v))))))))
        (when (not problem)
          (each [_ entry (ipairs text.entries) &until problem]
            (if (text.entry-problem entry (. loaded entry.name))
                (set problem true)
                (text.settle entry (. loaded entry.name)))))
        ;; Den Look vor dem Übernehmen laden: Ein fehlender Look lässt den vorigen Stand samt laufendem Übergang
        ;; unangetastet (der native Vorrat hält beide Endpunkte und den neuen Look zugleich).
        (when (and (not problem) (= nil (lut-of (. loaded "color" "lut"))))
          (set problem true))
        (if problem
            false
            (let [previous-overlay (adopt-under loaded)]
              (set state.from nil)
              (set state.to nil)
              (set state.progress 1)
              (set state.path saved.path)
              (copy-into state.current loaded)
              (let [(ok _why) (push-changed true)]
                (if ok
                    (do (release-unused) true)
                    (do
                      ;; Nichts übernehmen: den ganzen vorigen Stand mit Übergang, Pfad und Überlagerung zurück.
                      (set state.overlay previous-overlay)
                      (copy-into state.current previous)
                      (set state.from previous-from) (set state.to previous-to)
                      (set state.progress previous-progress) (set state.duration previous-duration)
                      (set state.path previous-path)
                      (push-changed true)
                      (release-unused)
                      false))))))))

(fn repush []
  "Schickt erneut, was sich gegen applied geändert hat. sky.fnl meldet damit den Wechsel des Uhrschalters: Die
  Himmelsfarben bleiben bei laufender Uhr unangetastet und müssen beim Ausschalten nachkommen."
  (push-changed false))

;; Der Haken je Schritt (src/script/scripting.f90 ruft ihn vor update, wenn es ihn gibt).
(rawset _G :engine_environment_step step)

{: use : step : set-value : value : path : set-resolver : capture : restore : repush
 : after-clear-world : override : release : overlaid? :state state : set-area : area-entry-reach}
