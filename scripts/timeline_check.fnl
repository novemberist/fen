;; Prüfregeln und Modell einer Zeitleiste, ohne Engine. Liest das Dokument aus timeline_text.fnl, meldet
;; alles, was nicht Bauart ist, mit Datei und Zeile (die Zeile wirkt dann nicht) und baut aus den gültigen Zeilen das
;; Modell, das timelines.fnl abspielt. Das Register der animierbaren Felder steht hier (`targets`): Was es nicht kennt,
;; lehnt die Prüfung mit Zeile ab.
;;
;;   (local (model issues) (check.run document))   ; issues: [{:line n :key :args :text}]
(local tt (require :timeline_text))
(local keyframes (require :keyframes))
(local say tt.say)

;; Register: Ziel einer Spur → Art des Werts. kind: :number, :vector (Breite 3), :color, :boolean, :strips (Spur einer
;; Figur), :game (Feld einer Spielkomponente, Art erst zur Laufzeit aus ihrem Schema). place: das Feld folgt dem Ort
;; (body= erlaubt). camera: das Feld hält die Kamera.
(local targets {"transform.position" {:kind :vector :place true}
                "transform.rotation" {:kind :vector}
                "transform.scale" {:kind :vector :uniform true}
                "look.visible" {:kind :boolean}
                "light.color" {:kind :color}
                "light.power" {:kind :number :min 0}
                "light.range" {:kind :number :min 0}
                "camera.eye" {:kind :vector :camera true}
                "camera.target" {:kind :vector :camera true}
                "camera.fov" {:kind :number :camera true :min 1 :max 179}
                "animation" {:kind :strips}})

;; Inspektorfeld → Spurziel (eine Stelle neben `targets`). Nur Felder, deren Wert dasselbe bedeutet
;; wie das Ziel des Registers: `light.power` heißt im Inspektor wie im Register, `look.visible` ist die Sichtbarkeit des
;; Modells; `camera.eye`/`camera.target` haben kein Inspektorfeld (die Kamera der Szene steht nicht als Komponente), und
;; Kinder mit `parent` sind ausgenommen (das Register kennt nur Weltlagen; der Aufrufer sperrt sie).
(local field-targets
  {"transform" {"position" "transform.position" "rotation" "transform.rotation" "scale" "transform.scale"}
   "look" {"visible" "look.visible"}
   "light" {"color" "light.color" "power" "light.power" "range" "light.range"}
   "camera" {"fov" "camera.fov"}})

(fn field-target [component field]
  "Das Spurziel zu einem Inspektorfeld (Komponente Feld) oder nil. Felder von Spielkomponenten (`<Komponente>.<feld>`)
  entscheidet der Aufrufer mit seinem Schema."
  (let [by-field (. field-targets (tostring component))]
    (and by-field (. by-field (tostring field)))))

(local key-fields {:at true :value true :ease true :tangent true :slope true :in true :out true})
(local strip-fields {:at true :clip true :fade true :loop true :slot true :speed true :length true})
(local track-fields {:body true})
(local bodies {:guided true :set true})

(fn target-of [text]
  "Der Eintrag des Registers zu einem Ziel oder nil: feste Namen, model.morph:<Name> (Gewicht einer Verformung),
  <Komponente>.<feld> einer Spielkomponente (Name groß, Feld klein)."
  (or (. targets text)
      (let [morph (text:match "^model%.morph:(.+)$")]
        (when morph {:kind :number :morph morph :min 0 :max 1}))
      (let [(component field) (text:match "^(%u[%w_]*)%.([%l][%w-]*)$")]
        (when component {:kind :game : component : field}))))

;;; Meldungen

(fn new-run [document]
  {: document :issues []
   :model {:tracks [] :markers [] :cuts [] :rate 30 :length nil :scene nil :camera false}})

(fn issue [run line key args]
  (when line (set line.bad true))
  (let [number (or (and line line.number (> line.number 0) line.number) 1)
        text (.. (tostring run.document.name) ":" number ": " (say key args))]
    (table.insert run.issues {:line number : key :args (or args {}) : text})))

;;; Werte

(fn number-field [run line key options]
  "Zahl des Felds key (nil ohne Feld oder bei Fehler, dann gemeldet); options :min :above :required."
  (let [text (tt.field-value line key)
        o (or options {})]
    (if (= text nil)
        (when o.required (issue run line :field_missing {:field key :line line.name}) nil)
        (let [value (tonumber text)]
          (if (or (not value) (not= value value) (= value math.huge) (= value (- math.huge)))
              (do (issue run line :number_bad {:field key :value text}) nil)
              (and o.min (< value o.min)) (do (issue run line :number_low {:field key :value text :min o.min}) nil)
              (and o.above (<= value o.above)) (do (issue run line :number_low {:field key :value text :min o.above}) nil)
              value)))))

(fn flag [text]
  (if (= text "true") true (= text "false") false nil))

(fn parse-value [entry text]
  "Der Wert eines Schlüssels nach der Art des Ziels, oder nil und Grund (Schlüssel der Meldung)."
  (case entry.kind
    :number (let [value (tonumber text)]
              (if (or (not value) (not= value value) (= (math.abs value) math.huge)) (values nil :value_number)
                  (and entry.min (< value entry.min)) (values nil :value_range)
                  (and entry.max (> value entry.max)) (values nil :value_range)
                  value))
    (where (or :vector :color))
    (let [list (tt.numbers text)]
      (if (and list (= (length list) 1) entry.uniform) [(. list 1) (. list 1) (. list 1)]
          (not (and list (= (length list) 3))) (values nil :value_vector)
          (and (= entry.kind :color) (or (< (. list 1) 0) (< (. list 2) 0) (< (. list 3) 0))) (values nil :value_color)
          list))
    :boolean (let [value (flag text)] (if (= value nil) (values nil :value_boolean) value))
    ;; Spielkomponente: Wahrheitswert, Zahl, drei Zahlen oder ein Wort; ob es zum Feld passt, sagt erst das Schema.
    :game (let [value (flag text)
                list (tt.numbers text)]
            (if (not= value nil) value
                (and list (= (length list) 1)) (. list 1)
                (and list (= (length list) 3)) list
                text))
    _ (values nil :value_number)))

(fn width-of [entry samples]
  "Breite für keyframes.prepare: 1 bei Zahlen, 3 bei Vektoren, 0 bei Werten ohne Rechnung."
  (case entry.kind
    :number 1
    (where (or :vector :color)) 3
    :game (let [first (. samples 1)]
            (if (= (type first) :number) 1
                (and (= (type first) :table) (= (type (. first 1)) :number)) 3
                0))
    _ 0))

(fn unknown-fields [run line allowed words]
  "Meldet Felder, die allowed nicht kennt, und Wörter ohne Feld hinter den ersten words (Vorgabe 1: nur der Name)."
  (each [index part (ipairs line.parts)]
    (if (and part.key (not (. allowed part.key))) (issue run line :field_unknown {:field part.key :line line.name})
        (and (not part.key) (> index (or words 1))) (issue run line :word_unknown {:word part.value :line line.name}))))

;;; Zeilen

(fn slope-field [run line key]
  "Steigung einer Tangente (eine Zahl oder eine Zahl je Anteil), nil ohne Feld, :bad (gemeldet) ohne Zahl."
  (let [text (tt.field-value line key)]
    (when text
      (let [list (tt.numbers text)]
        (if (not list) (do (issue run line :tangent_number {:field key :value text}) :bad)
            (= (length list) 1) (. list 1)
            list)))))

(fn check-tangent [run line value]
  "Felder tangent, slope, in, out eines Schlüssels. Liefert {:tangent :slope :in :out} (ohne Tangente nil); ein
  Fehler meldet und macht die Zeile wirkungslos. Welche Felder zu welcher Art gehören: auto und flat keine, free nur
  slope, broken in und out. Tangenten gibt es nur bei Zahlen; die Zahl der Steigungen ist 1 oder die der Anteile."
  (let [tangent (tt.field-value line :tangent)
        slope (slope-field run line :slope)
        in (slope-field run line :in)
        out (slope-field run line :out)
        width (if (= (type value) :number) 1 (and (= (type value) :table) (= (type (. value 1)) :number)) (length value))
        fits (fn [s] (or (= s nil) (= (type s) :number) (= (length s) width)))]
    (if (or (= slope :bad) (= in :bad) (= out :bad)) nil
        (and tangent (not (. keyframes.tangents tangent))) (do (issue run line :tangent_bad {:tangent tangent}) nil)
        (and (not tangent) (or slope in out)) (do (issue run line :tangent_missing) nil)
        (not tangent) nil
        (not width) (do (issue run line :tangent_numbers) nil)
        (not (case tangent
               :free (and slope (not in) (not out))
               :broken (and in out (not slope))
               _ (not (or slope in out))))
        (do (issue run line :tangent_fields {:tangent tangent}) nil)
        (not (and (fits slope) (fits in) (fits out))) (do (issue run line :tangent_width {:n width}) nil)
        (not= tangent "auto") {:tangent tangent : slope : in : out}
        nil)))

(fn check-key [run track line]
  (unknown-fields run line key-fields)
  (if (= track.kind :strips) (issue run line :key_on_strips)
      (let [at (number-field run line :at {:min 0 :required true})
            text (tt.field-value line :value)
            ease (tt.field-value line :ease)]
        (when (and ease (not (. keyframes.eases ease))) (issue run line :ease_bad {:ease ease}))
        (if (= text nil) (issue run line :field_missing {:field "value" :line "key"})
            (let [(value why) (parse-value track.entry text)
                  tangent (and (not= value nil) (check-tangent run line value))]
              (if (= value nil) (issue run line why {:value text :target track.target})
                  (and at (not line.bad))
                  (if (. track.times at) (issue run line :key_twice {:at (tt.value-text at)})
                      (let [key {: at : value :ease (and (. keyframes.eases ease) ease) :line line.number}]
                        (tset track.times at true)
                        (when tangent
                          (set key.tangent tangent.tangent)
                          (set key.slope tangent.slope)
                          (set key.in tangent.in)
                          (set key.out tangent.out))
                        (table.insert track.keys key)))))))))

(fn check-strip [run track line]
  (unknown-fields run line strip-fields)
  (if (not= track.kind :strips) (issue run line :strip_not_animation {:target track.target})
      (let [at (number-field run line :at {:min 0 :required true})
            clip (tt.field-value line :clip)
            fade (number-field run line :fade {:min 0})
            loop-text (tt.field-value line :loop)
            loop (and loop-text (flag loop-text))
            speed (number-field run line :speed {:above 0})
            span (number-field run line :length {:above 0})
            slot (tt.field-value line :slot)]
        (when (and loop-text (= loop nil)) (issue run line :boolean_bad {:field "loop" :value loop-text}))
        (when (not clip) (issue run line :field_missing {:field "clip" :line "strip"}))
        (when (and slot (or span (= loop true) speed)) (issue run line :slot_once))
        (when (and at clip (not line.bad))
          (table.insert track.strips {: at : clip :fade (or fade 0) :loop (if (= loop nil) (= slot nil) loop)
                                      :speed (or speed 1) :length span : slot :line line.number})))))

(fn check-track [run line]
  (unknown-fields run line track-fields 3)
  (let [entry (target-of line.target)
        body (tt.field-value line :body)]
    (if (not entry) (do (issue run line :target_unknown {:target line.target}) nil)
        (do
          (when (and body (not (and entry.place (. bodies body)))) (issue run line :body_bad {:body body}))
          {:id line.id :target line.target : entry :kind entry.kind :body (and (not line.bad) body)
           :keys [] :strips [] :times {} :line line.number :unit line.key}))))

(fn check-marker [run line]
  (unknown-fields run line {:at true :name true})
  (let [at (number-field run line :at {:min 0 :required true})
        name (tt.field-value line :name)]
    (when (not name) (issue run line :field_missing {:field "name" :line "marker"}))
    (when (and at name (not line.bad))
      (table.insert run.model.markers {: at : name :line line.number}))))

(fn check-cut [run line]
  (unknown-fields run line {:at true :camera true})
  (let [at (number-field run line :at {:min 0 :required true})
        camera (tt.field-value line :camera)]
    (when (not camera) (issue run line :field_missing {:field "camera" :line "cut"}))
    (when (and camera (not (tt.id? camera))) (issue run line :id_bad {:id camera}))
    (when (and at camera (not line.bad))
      (table.insert run.model.cuts {: at : camera :line line.number}))))

(fn check-single [run line]
  (case line.name
    :scene (set run.model.scene line.value)
    (where (or :length :rate))
    (let [value (tonumber line.value)]
      (if (or (not value) (not= value value) (= value math.huge) (<= value 0))
          (issue run line :number_low {:field line.name :value line.value :min 0})
          (tset run.model line.name value)))))

(fn by-time [a b] (if (= a.at b.at) (< a.line b.line) (< a.at b.at)))

(fn finish [run]
  "Ordnet Schlüssel, Streifen, Marken und Schnitte nach der Zeit, rechnet die Spuren für keyframes und die Länge
  (ohne Zeile length: die späteste Zeit; Zeiten hinter einer genannten Länge melden)."
  (let [model run.model]
    (var latest 0)
    (fn seen [at line]
      (set latest (math.max latest at))
      (when (and run.declared (> at run.declared)) (issue run line :after_length {:at (tt.value-text at)})))
    (each [_ track (ipairs model.tracks)]
      (table.sort track.keys by-time)
      (table.sort track.strips by-time)
      (set track.times nil)
      (each [_ key (ipairs track.keys)] (seen key.at {:number key.line}))
      (each [_ strip (ipairs track.strips)] (seen strip.at {:number strip.line}))
      (set track.width (width-of track.entry (icollect [_ key (ipairs track.keys)] key.value)))
      (when (= track.kind :game)
        ;; Gemischte Werte (Zahl neben Wort) rechnet keine Spur: Sie hält dann jeden Schlüssel (step).
        (each [_ key (ipairs track.keys)]
          (when (not= (width-of track.entry [key.value]) track.width) (set track.width 0))))
      ;; Eine Tangente an einer Spur, die nicht rechnet (gemischte Werte), wirkt nicht; gemeldet.
      (when (= track.width 0)
        (each [_ key (ipairs track.keys)]
          (when key.tangent
            (issue run {:number key.line} :tangent_numbers)
            (set key.tangent nil))))
      (set track.curve (keyframes.prepare track.keys track.width))
      (when track.entry.camera (set model.camera true)))
    (table.sort model.markers by-time)
    (table.sort model.cuts by-time)
    (each [_ marker (ipairs model.markers)] (seen marker.at {:number marker.line}))
    (each [_ cut (ipairs model.cuts)] (seen cut.at {:number cut.line}))
    (when (> (length model.cuts) 0) (set model.camera true))
    (when (not model.length) (set model.length latest))))

(fn run-check [document]
  "Prüft das Dokument; liefert das Modell aus den gültigen Zeilen und die Meldungen in Zeilenfolge."
  (let [run (new-run document)
        tracks {}]
    (each [_ line (ipairs document.lines)]
      (when (= line.kind :line)
        (set line.bad nil)
        (if line.unknown (issue run line :line_unknown {:line line.name})
            (= line.name "track")
            (let [track (check-track run line)]
              (when track
                (tset tracks line.key track)
                (table.insert run.model.tracks track)))
            line.track
            (let [track (. tracks line.track)]
              ;; Unter einer Spur, die selbst nicht gilt, meldet die Zeile nichts dazu.
              (when track
                (if (= line.name "key") (check-key run track line) (check-strip run track line))))
            (= line.name "marker") (check-marker run line)
            (= line.name "cut") (check-cut run line)
            (check-single run line))))
    (set run.declared run.model.length)
    (finish run)
    (each [index item (ipairs run.issues)] (set item.order index))
    (table.sort run.issues (fn [a b] (if (= a.line b.line) (< a.order b.order) (< a.line b.line))))
    (values run.model run.issues)))

(fn attach [document]
  "Prüft und legt die Meldungen in document.problems (Texte) und document.issues ab; liefert das Modell."
  (let [(model issues) (run-check document)]
    (set document.issues issues)
    (set document.problem-count (length issues))
    (set document.problems (icollect [index item (ipairs issues)] (when (<= index tt.limits.problems) item.text)))
    (set document.model model)
    model))

{: targets : target-of : field-targets : field-target : parse-value :run run-check : run-check : attach}
