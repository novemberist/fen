;; Was die Abläufe einer glb (oder gltf) im Original mitbringen, ohne Engine: Name, Dauer und Ereignisse je Ablauf,
;; gelesen nur aus dem JSON-Teil der Datei. Der Reiter des Modells braucht das für die Zeitleiste beim Nachbessern
;; (<Quelle>.clips): Der Ausschnitt steht in Sekunden des Originals, die Engine kennt nach der Nachbesserung nur den
;; geschnittenen Ablauf; Ereignisse der glb (Name#n) zeigt die Zeitleiste als Marken an ihrer Zeit im Original.
;;
;;   (local glb-clips (require :glb_clips))
;;   (glb-clips.read "pfad/zur/figur.glb")   ; {:Gehen {:name :duration :events [{:name :at :ordinal}]}} und :order, oder nil
;;
;; Regeln wie der Lader (src/assets/gltf_loader.f90, read_animations, read_events): Ein Ablauf ohne Namen heißt
;; „Ablauf <n>“; die Dauer ist die größte Zeit der Eingänge seiner Kanäle (glTF verlangt max an diesen Zugriffen);
;; Ereignisse stehen in extras.events als „Name@Sekunden, Name@Sekunden“, Unlesbares entfällt. Name#n zählt gleichnamige
;; in Zeitfolge (bei gleicher Zeit Dateifolge), wie clip_edits.f90.
(local json (require :json_text))

(fn read-all [path]
  (let [file (and path (io.open path "rb"))]
    (when file
      (let [text (file:read "*a")]
        (file:close)
        text))))

(fn u32 [text at]
  (let [(a b c d) (text:byte at (+ at 3))]
    (+ a (* 256 b) (* 65536 c) (* 16777216 d))))

(fn json-of [text]
  "Der JSON-Teil: bei einer glb der erste Abschnitt (Art JSON), sonst der ganze Text."
  (if (= (text:sub 1 4) "glTF")
      (let [size (u32 text 13)
            kind (text:sub 17 20)]
        (when (= kind "JSON") (text:sub 21 (+ 20 size))))
      text))


(fn parse-events [text]
  "Ereignisse „Name@Sekunden, …“ in Dateifolge; Unlesbares (kein @, kein Name, keine Zahl ≥ 0) entfällt."
  (let [out []]
    (when (= (type text) :string)
      (each [piece (text:gmatch "[^,]+")]
        (let [(name seconds) (piece:match "^(.-)@(.*)$")
              clean (and name (pick-values 1 (: (pick-values 1 (name:gsub "^%s+" "")) :gsub "%s+$" "")))
              at (and seconds (tonumber (pick-values 1 (: (pick-values 1 (seconds:gsub "^%s+" "")) :gsub "%s+$" ""))))]
          (when (and clean (not= clean "") at (>= at 0))
            (table.insert out {:name clean : at :file (+ (length out) 1)})))))
    ;; Nummern: gleichnamige in Zeitfolge, bei gleicher Zeit in Dateifolge.
    (let [sorted (icollect [_ e (ipairs out)] e)
          counts {}]
      (table.sort sorted (fn [a b] (if (= a.at b.at) (< a.file b.file) (< a.at b.at))))
      (each [_ e (ipairs sorted)]
        (tset counts e.name (+ 1 (or (. counts e.name) 0)))
        (set e.ordinal (. counts e.name))))
    out))

(fn decode [text]
  (let [body (and text (json-of text))]
    (when body
      (let [(ok value) (pcall json.decode body)]
        (when (and ok (= (type value) :table)) value)))))

(fn bin-of [text]
  "Der Binärteil einer glb (zweiter Abschnitt) als Text, sonst nil."
  (when (= (text:sub 1 4) "glTF")
    (let [json-size (u32 text 13)
          at (+ 21 json-size)
          size (and (<= (+ at 7) (length text)) (u32 text at))]
      (when (and size (= (text:sub (+ at 4) (+ at 7)) "BIN\0"))
        (text:sub (+ at 8) (+ at 7 size))))))

(local (has-ffi ffi) (pcall require :ffi))

(fn largest-float [doc bin accessor]
  "Größte Zahl eines Zugriffs mit Gleitkommazahlen im Binärteil (wenn max fehlt, was glTF eigentlich verlangt)."
  (let [view (and (= (type accessor.bufferView) :number) (. (or doc.bufferViews []) (+ accessor.bufferView 1)))]
    (when (and has-ffi bin view (= accessor.componentType 5126) (= (or view.buffer 0) 0))
      (let [start (+ (or view.byteOffset 0) (or accessor.byteOffset 0))
            stride (or view.byteStride 4)
            count (or accessor.count 0)
            box (ffi.new "float[1]")]
        (var most nil)
        (for [i 0 (- count 1)]
          (let [at (+ start (* i stride))]
            (when (<= (+ at 4) (length bin))
              (ffi.copy box (bin:sub (+ at 1) (+ at 4)) 4)
              (let [v (. box 0)] (when (or (not most) (> v most)) (set most v))))))
        most))))

(fn duration-of [doc bin animation]
  (var longest 0)
  (each [_ sampler (ipairs (or animation.samplers []))]
    (let [accessor (and (= (type sampler.input) :number) (. (or doc.accessors []) (+ sampler.input 1)))
          most (and accessor (if (= (type accessor.max) :table) (. accessor.max 1) (largest-float doc bin accessor)))]
      (when (and (= (type most) :number) (> most longest)) (set longest most))))
  longest)

(local cache {})
;; Zählt, wie oft eine ganze Datei gelesen wurde (nur wenn ein Zugriff kein max hat); für die Prüfung.
(local stats {:full-reads 0})

(fn head-of [path]
  "Größe der Datei und ihr JSON-Teil, ohne den Binärteil zu lesen (sonst läse jeder Neubau die ganze glb, bei 60 MB
  je Loslassen eines Griffs). Bei gltf ist der JSON-Teil die Datei. nil, wenn sie fehlt."
  (let [file (and path (io.open path "rb"))]
    (when file
      (let [size (file:seek "end")
            _ (file:seek "set" 0)
            head (or (file:read 20) "")
            body (if (and (= (head:sub 1 4) "glTF") (= (length head) 20) (= (head:sub 17 20) "JSON"))
                     (or (file:read (u32 head 13)) "")
                     (.. head (or (file:read "*a") "")))]
        (file:close)
        (values size (if (= (head:sub 1 4) "glTF") (.. head body) body))))))

(fn needs-bin? [doc]
  "Ob die Dauer eines Ablaufs aus dem Binärteil kommen muss (ein Eingang ohne max)."
  (var needed false)
  (each [_ animation (ipairs (or doc.animations [])) &until needed]
    (each [_ sampler (ipairs (or animation.samplers [])) &until needed]
      (let [accessor (and (= (type sampler.input) :number) (. (or doc.accessors []) (+ sampler.input 1)))]
        (when (and accessor (not= (type accessor.max) :table)) (set needed true)))))
  needed)

(fn read [path]
  "Die Abläufe der Datei: Tabelle Name → {:name :duration :events}, dazu :order (Namen in Dateifolge); nil, wenn die
  Datei fehlt oder kein glTF ist. Gemerkt je Pfad, Größe der Datei und JSON-Teil; die ganze Datei wird nur gelesen,
  wenn ein Eingang kein max hat."
  (let [(size text) (head-of path)
        known (and text (. cache path))]
    (if (not text) nil
        (and known (= known.size size) (= known.json text)) known.clips
        (let [doc (decode text)
              bin (when (and doc (= (text:sub 1 4) "glTF") (needs-bin? doc))
                    (set stats.full-reads (+ stats.full-reads 1))
                    (bin-of (or (read-all path) "")))]
          (when doc
            (let [clips {:order []}]
              (each [index animation (ipairs (or doc.animations []))]
                (let [name (if (and (= (type animation.name) :string) (not= animation.name "")) animation.name
                               (.. "Ablauf " index))
                      extras (or animation.extras {})]
                  (table.insert clips.order name)
                  (when (not (. clips name))
                    (tset clips name {: name :duration (duration-of doc bin animation)
                                      :events (parse-events (and (= (type extras) :table) extras.events))}))))
              (tset cache path {: size :json text : clips})
              clips))))))

{: read : parse-events : stats}
