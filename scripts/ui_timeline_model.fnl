;; Reines Modell der Zeitleiste, ohne Engine. Es kennt keine Animationsdaten: Eine Zeitleiste sind Spuren mit Namen und
;; je Spur eine aufsteigende Liste von Zeiten (Schlüssel), dazu benannte Bereiche (Anfang, Ende) und die Abspielmarke.
;; Das Modell rechnet Ansicht (Zoom in Einheiten je Sekunde, linker Rand, Bildlauf der Spuren), Treffer, Auswahl, Züge
;; mit Einrasten an Bilder und das Lineal. Es ändert nie die Schlüssel des Aufrufers; ein Zug liefert die
;; Verschiebungen, der Aufrufer schreibt sie und reicht den neuen Stand herein.
;;
;;   (local model (require :ui_timeline_model))
;;   (local m (model.new {:fps 30}))
;;   (model.set-size m 800 300)
;;   (model.set-data m {:tracks [{:id "tuer" :name "Tür" :keys [0 0.5 1]}]
;;                      :ranges [{:id "spiel" :label "Wiedergabe" :start 0 :end 2}]})
;;   (model.hit-key m x y)          ; → Spur, Index (Lage relativ zur linken oberen Ecke des Widgets)
;;
;; Alle Lagen sind Einheiten der Oberfläche (dp) relativ zur linken oberen Ecke des Widgets. Aufbau von oben: Lineal
;; (RULER), je Bereich eine Zeile (ROW), dann die Spuren (ROW je Spur); links die Kopfspalte (m.head breit) mit den
;; Namen. Zeiten sind Sekunden; Bilder entstehen aus m.fps. Mit `:markers` in den Daten kommt unter den Spuren eine
;; feste Markenspur (MARKER-ROW hoch), die die Fläche der Spuren verkürzt. Ein Schlüssel heißt nach Spur und Zeit
;; (Mikrosekunden, `code`), damit die Auswahl einen neuen Stand des Aufrufers übersteht, auch wenn sich die Lage in der
;; Liste verschiebt.

(local ROW 16)
(local RULER 24)
;; Höhe der Markenspur unter den Spuren (nur mit :markers in den Daten) und Zahl der Farben ihrer Palette.
(local MARKER-ROW 24)
(local MARKER-COLORS [:gray :red :olive :green :teal :blue :violet :pink])
(local HEAD 160)
;; Raute eines Schlüssels: halbe Diagonale; Treffer bis HIT waagerecht, senkrecht die ganze Zeile.
(local KEY-HALF 4.5)
(local HIT 5)
;; Griff eines Bereichs: so weit vom Rand greift der Zeiger noch Anfang oder Ende.
(local EDGE-HIT 4)
;; Zoom in Einheiten je Sekunde; die Grenzen gelten je Bild (fps), damit 24 und 60 Bilder dasselbe Gefühl haben.
(local ZOOM-MIN 0.5)
(local FRAME-ZOOM-MAX 64)
;; Abstand der Beschriftungen des Lineals und der feinen Striche (mindestens).
(local LABEL-GAP 56)
(local TICK-GAP 6)
;; Rand beim Einpassen.
(local FIT-MARGIN 16)
;; Ausdünnen beim Zeichnen: Schlüssel einer Spur, die näher als so viele Einheiten am zuletzt gezeichneten liegen, deckt die
;; Raute ohnehin; sie werden übersprungen (nur sichtbare zeichnen, auch bei sehr kleinem Zoom).
(local CULL 2)

(fn round [value]
  (math.floor (+ value 0.5)))

(fn clamp [value low high]
  (math.max low (math.min high value)))

(fn code [t]
  "Name eines Schlüssels in seiner Spur: die Zeit in Mikrosekunden."
  (round (* t 1000000)))

;; --- Anlegen und Daten ---

(fn new [options]
  (let [o (or options {})]
    {:fps (or o.fps 30) :units (or o.units :frames) :head (or o.head HEAD)
     :zoom (or o.zoom 100) :start (or o.start 0) :scroll 0 :width 0 :height 0
     :min-time (if (= o.min-time false) nil (or o.min-time 0))
     :tracks [] :all-tracks [] :by-id {} :groups [] :group-by-id {} :group-open {} :has-groups false
     :ranges [] :markers nil :marker-by-id {} :marker-sel nil :marker-drag nil :marker-serial 0
     :selected {} :selected-count 0 :selected-tracks {}
     :playhead 0 :drag nil :range-drag nil}))

(fn band-height [m]
  "Höhe der Zeilen der Bereiche unter dem Lineal."
  (* ROW (length m.ranges)))

(fn top [m]
  "Oberkante der ersten Spur."
  (+ RULER (band-height m)))

(fn body-width [m] (math.max 0 (- m.width m.head)))

(fn marker-height [m]
  "Höhe der Markenspur (0 ohne :markers in den Daten)."
  (if m.markers MARKER-ROW 0))

(fn marker-top [m]
  "Oberkante der Markenspur (Lage relativ zum Widget; ohne Markenspur die Unterkante)."
  (- m.height (marker-height m)))

(fn body-height [m] (math.max 0 (- m.height (top m) (marker-height m))))

(fn content-height [m] (* ROW (length m.tracks)))

(fn clamp-scroll [m]
  (set m.scroll (clamp m.scroll 0 (math.max 0 (- (content-height m) (body-height m)))))
  m)

(fn zoom-max [m] (* FRAME-ZOOM-MAX m.fps))

(fn clamp-start [m]
  "Der linke Rand darf höchstens eine halbe Ansicht vor die kleinste Zeit rücken (nicht ins Endlose)."
  (when m.min-time
    (let [span (/ (body-width m) m.zoom)]
      (set m.start (math.max m.start (- m.min-time (* 0.5 span))))))
  m)

(fn set-size [m width height]
  (set m.width width)
  (set m.height height)
  (clamp-scroll m)
  (clamp-start m))

(fn sorted-copy [keys]
  "Schlüssel des Aufrufers als aufsteigende Liste (eine Kopie: der Aufrufer behält seine Tabelle)."
  (let [out []]
    (each [_ t (ipairs (or keys []))] (table.insert out t))
    (var ordered true)
    (for [i 2 (length out)]
      (when (< (. out i) (. out (- i 1))) (set ordered false)))
    (when (not ordered) (table.sort out))
    out))

(fn normalize-holds [holds]
  "Gehaltene Abschnitte einer Spur ([[t0 t1] …] oder [{:from t0 :to t1} …]) als aufsteigende Liste {:t0 :t1}; ungültige
  (keine Zahlen, t1 <= t0) fallen weg. nil, wenn keiner bleibt (Spuren ohne Angabe bleiben ohne Kosten)."
  (var out nil)
  (each [_ hold (ipairs (or holds []))]
    (let [t0 (or (. hold 1) hold.from)
          t1 (or (. hold 2) hold.to)]
      (when (and (= (type t0) :number) (= (type t1) :number) (> t1 t0))
        (when (not out) (set out []))
        (table.insert out {: t0 : t1}))))
  (when out (table.sort out (fn [a b] (if (= a.t0 b.t0) (< a.t1 b.t1) (< a.t0 b.t0)))))
  out)

(fn marker-color-index [color]
  "Farbe einer Marke als Index in MARKER-COLORS: Zahl (gerundet, auf 1 bis 8 geklemmt), Name (Text oder Schlüsselwort)
  oder nichts (1, das Grau)."
  (if (= (type color) :number)
      (clamp (round color) 1 (length MARKER-COLORS))
      (= (type color) :string)
      (let [name (string.gsub color "^:" "")]
        (var found 1)
        (each [index candidate (ipairs MARKER-COLORS)] (when (= candidate name) (set found index)))
        found)
      1))

(fn normalize-markers [list]
  "Marken des Aufrufers ([{:id :start :end :text :color}]) als Kopie mit Vorgaben: Ende gleich Anfang (Punktmarke), Text
  leer, Farbe als Index; Anfang und Ende in der richtigen Folge. Einträge ohne Zahl als Anfang fallen weg."
  (let [out []
        by-id {}
        given {}]
    ;; Ersatzkennungen „marker-N“ nur, wo der Aufrufer keine nennt, und nie eine, die er nennt (sonst stießen sich
    ;; „marker-1“ einer Marke ohne :id und die ausdrückliche „marker-1“); gezählt wie new-marker-id.
    (each [_ marker (ipairs list)] (when marker.id (tset given marker.id true)))
    (var serial 0)
    (fn fallback []
      (var id nil)
      (while (not id)
        (set serial (+ serial 1))
        (let [candidate (.. "marker-" serial)]
          (when (not (or (. given candidate) (. by-id candidate))) (set id candidate))))
      id)
    (each [_ marker (ipairs list)]
      (when (= (type marker.start) :number)
        (let [index (+ 1 (length out))
              e (if (= (type marker.end) :number) marker.end marker.start)
              entry {:id (or marker.id (fallback)) :start (math.min marker.start e) :end (math.max marker.start e)
                     :text (or marker.text "") :color (marker-color-index marker.color) : index :label-w 0}]
          (table.insert out entry)
          (tset by-id entry.id entry))))
    (values out by-id)))

(fn union-keys [members]
  "Zeiten aller Schlüssel der Spuren in members, ohne Doppelte (nach Mikrosekunden), aufsteigend."
  (let [seen {}
        out []]
    (each [_ member (ipairs members)]
      (each [_ t (ipairs member.keys)]
        (let [c (code t)]
          (when (not (. seen c))
            (tset seen c true)
            (table.insert out t)))))
    (table.sort out)
    out))

(fn rebuild-rows [m]
  "Sichtbare Zeilen: je Gruppe ihre Zeile und, wenn sie offen ist, ihre Spuren, danach die Spuren ohne Gruppe. Ohne
  Gruppen sind die Zeilen die Spuren selbst. `:index` einer Zeile ist ihre Lage in m.tracks; eine Spur einer
  zugeklappten Gruppe hat keine."
  (if (not m.has-groups)
      (do
        (set m.tracks m.all-tracks)
        (each [index track (ipairs m.tracks)] (set track.index index)))
      (let [rows []]
        (each [_ group (ipairs m.groups)]
          (table.insert rows group)
          (set group.index (length rows))
          (each [_ member (ipairs group.members)]
            (if group.open
                (do (table.insert rows member) (set member.index (length rows)))
                (set member.index nil))))
        (each [_ track (ipairs m.all-tracks)]
          (when (not track.group)
            (table.insert rows track)
            (set track.index (length rows))))
        (set m.tracks rows)))
  m)

(fn make-track [track serial group position]
  {:id (or track.id (tostring serial)) :name (or track.name track.id (tostring serial))
   :keys (sorted-copy track.keys) :holds (normalize-holds track.holds) :index nil :group group :position position
   :sel-key (or track.id (tostring serial))
   ;; Schlüssel dieser Spur ziehbar und löschbar, auch wenn :editable :keys nicht nennt; Ton der Rauten.
   :editable (= track.editable true) :tone track.tone})

(fn build-tracks [m d]
  "Spuren und Gruppen aus den Daten: `:groups [{:id :name :kind :renamable :open :tracks [...]}]` zuerst, danach die
  Spuren ohne Gruppe aus `:tracks`. Ob eine Gruppe offen ist, merkt das Modell je Kennung (die Angabe `:open` gilt,
  solange es sie nicht kannte)."
  (let [all []
        by-id {}
        groups []
        group-by-id {}]
    (var serial 0)
    (each [gi group (ipairs (or d.groups []))]
      (let [id (or group.id (.. "group-" gi))
            known (. m.group-open id)
            open (if (not= nil known) known (not= group.open false))
            entry {:id id :name (or group.name id) :kind group.kind :renamable (= group.renamable true) : open
                   :group-row true :members [] :keys [] :depth 0 :position gi :index nil :sel-key (.. "group/" id)}]
        (tset m.group-open id open)
        (each [position track (ipairs (or group.tracks []))]
          (set serial (+ serial 1))
          (let [member (make-track track serial id position)]
            (table.insert all member)
            (table.insert entry.members member)
            (tset by-id member.id member)))
        (set entry.keys (union-keys entry.members))
        (table.insert groups entry)
        (tset group-by-id id entry)))
    (each [position track (ipairs (or d.tracks []))]
      (set serial (+ serial 1))
      ;; Kennung ohne :id aus der laufenden Nummer über Gruppen und lose Spuren (mit der Lage stieße die erste lose Spur
      ;; auf die erste Spur der ersten Gruppe); ohne :groups ist sie dieselbe wie die Lage.
      (let [entry (make-track track serial nil position)]
        (table.insert all entry)
        (tset by-id entry.id entry)))
    (set m.all-tracks all)
    (set m.by-id by-id)
    (set m.groups groups)
    (set m.group-by-id group-by-id)
    (set m.has-groups (> (length groups) 0))
    (rebuild-rows m)))

(fn set-data [m data]
  "Neuer Stand: Spuren, Gruppen, Bereiche, fps. Auswahl, gewählte Spuren, auf- und zugeklappte Gruppen und Ansicht bleiben
  über Kennung und Zeit; was fehlt, fällt aus der Auswahl."
  (let [d (or data {})]
    (when d.fps (set m.fps d.fps))
    (build-tracks m d)
    (set m.ranges [])
    (each [index range (ipairs (or d.ranges []))]
      ;; :handles (:both Vorgabe, :start, :end, :none) sagt, welche Ränder sich ziehen lassen, :min und :max begrenzen
      ;; die Ränder im Zug (Ausschnitt innerhalb der Animation, Naht innerhalb des Ausschnitts).
      (table.insert m.ranges {:id (or range.id (tostring index)) :label (or range.label "")
                              :start range.start :end range.end :shade range.shade :kind range.kind :index index
                              :handles (or range.handles :both) :min range.min :max range.max
                              :label-outside range.label-outside}))
    ;; Markenspur nur mit :markers in den Daten (auch leer); die gewählte Marke bleibt über ihre Kennung.
    (if (= (type d.markers) :table)
        (let [(list by) (normalize-markers d.markers)]
          (set m.markers list)
          (set m.marker-by-id by))
        (do (set m.markers nil) (set m.marker-by-id {})))
    (when (and m.marker-sel (not (. m.marker-by-id m.marker-sel))) (set m.marker-sel nil))
    (set m.marker-drag nil)
    ;; Auswahl nur für Schlüssel, die es noch gibt.
    (let [kept {}]
      (var count 0)
      (each [_ track (ipairs m.all-tracks)]
        (let [old (. m.selected track.id)]
          (when old
            (let [now {}]
              (each [_ t (ipairs track.keys)]
                (when (. old (code t))
                  (when (not (. now (code t))) (set count (+ count 1)))
                  (tset now (code t) true)))
              (when (next now) (tset kept track.id now))))))
      (set m.selected kept)
      (set m.selected-count count))
    (let [tracks-kept {}]
      (each [id _ (pairs m.selected-tracks)]
        (when (or (. m.by-id id) (and (string.match id "^group/") (. m.group-by-id (string.sub id 7))))
          (tset tracks-kept id true)))
      (set m.selected-tracks tracks-kept))
    (set m.drag nil)
    (set m.range-drag nil)
    (clamp-scroll m)
    m))

;; --- Zeit und Lage ---

(fn x-of [m t]
  "Waagerechte Lage einer Zeit (relativ zum Widget)."
  (+ m.head (* (- t m.start) m.zoom)))

(fn time-at [m x]
  (+ m.start (/ (- x m.head) m.zoom)))

(fn frame-of [m t] (round (* t m.fps)))

(fn snap [m t]
  "Zeit auf das nächste ganze Bild."
  (/ (round (* t m.fps)) m.fps))

(fn floor-time [m t]
  (if m.min-time (math.max m.min-time t) t))

(fn row-y [m index]
  "Oberkante der Spur index (ab 1) relativ zum Widget."
  (- (+ (top m) (* ROW (- index 1))) m.scroll))

(fn row-at [m y]
  "Spur unter der Lage y oder nil."
  (let [inside (- (+ y m.scroll) (top m))]
    (when (and (>= y (top m)) (>= inside 0) (or (not m.markers) (< y (marker-top m))))
      (let [index (+ 1 (math.floor (/ inside ROW)))]
        (when (<= index (length m.tracks)) index)))))

(fn region [m x y]
  "Teil des Widgets unter (x, y): :corner, :ruler, :band, :header, :body, bei Markenspur :marker-head und :markers, oder
  nil außerhalb."
  (if (or (< x 0) (< y 0) (>= x m.width) (>= y m.height)) nil
      (< y RULER) (if (< x m.head) :corner :ruler)
      (< y (top m)) (if (< x m.head) :corner :band)
      (and m.markers (>= y (marker-top m))) (if (< x m.head) :marker-head :markers)
      (< x m.head) :header
      :body))

(fn range-row-at [m y]
  "Bereich der Zeile unter y (nur im Band) oder nil."
  (when (and (>= y RULER) (< y (top m)))
    (. m.ranges (+ 1 (math.floor (/ (- y RULER) ROW))))))

(fn visible-time [m]
  "Erste und letzte sichtbare Zeit."
  (values m.start (+ m.start (/ (body-width m) m.zoom))))

(fn visible-rows [m]
  "Erste und letzte sichtbare Spur (auch angeschnitten); nil, wenn keine sichtbar ist."
  (let [n (length m.tracks)]
    (when (and (> n 0) (> (body-height m) 0))
      (let [first (+ 1 (math.floor (/ m.scroll ROW)))
            last (math.min n (+ 1 (math.floor (/ (- (+ m.scroll (body-height m)) 0.001) ROW))))]
        (when (<= first n) (values first last))))))

(fn lower-bound [keys t]
  "Erster Index mit keys[i] >= t (Länge + 1, wenn keiner)."
  (var low 1)
  (var high (+ (length keys) 1))
  (while (< low high)
    (let [mid (math.floor (/ (+ low high) 2))]
      (if (< (. keys mid) t) (set low (+ mid 1)) (set high mid))))
  low)

(fn key-range [keys t0 t1]
  "Indizes der Schlüssel in [t0, t1]: erster und letzter (erster > letzter, wenn keiner)."
  (let [i0 (lower-bound keys t0)
        i1 (- (lower-bound keys (+ t1 1e-9)) 1)]
    (values i0 i1)))

;; --- Gehaltene Abschnitte ---

(fn hold-range [holds t0 t1]
  "Indizes der Abschnitte, die [t0, t1] berühren: erster und letzter (erster > letzter, wenn keiner). Zwei Binärsuchen;
  setzt voraus, dass die Abschnitte einer Spur einander nicht überlappen (zwischen aufeinanderfolgenden Schlüsseln)."
  (var low 1)
  (var high (+ (length holds) 1))
  (while (< low high)
    (let [mid (math.floor (/ (+ low high) 2))]
      (if (< (. (. holds mid) :t1) t0) (set low (+ mid 1)) (set high mid))))
  (var a 1)
  (var b (+ (length holds) 1))
  (while (< a b)
    (let [mid (math.floor (/ (+ a b) 2))]
      (if (<= (. (. holds mid) :t0) t1) (set a (+ mid 1)) (set b mid))))
  (values low (- a 1)))

(fn hold-kind [m track-id hold]
  "Wie ein Abschnitt im laufenden Zug liegt: :still (kein Ende gezogen, auch ohne Zug), :moves (beide Enden gezogen: der
  Abschnitt läuft ganz mit) oder :stretch (ein Ende gezogen: er wird länger oder kürzer)."
  (let [chosen (and m.drag (. m.selected track-id))]
    (if (not chosen) :still
        (let [a (. chosen (code hold.t0))
              b (. chosen (code hold.t1))]
          (if (and a b) :moves (or a b) :stretch :still)))))

(fn hold-ends [m track-id hold]
  "Anfang und Ende eines Abschnitts, wie sie jetzt gezeigt werden (gezogene Enden um den Versatz des Zugs verschoben)."
  (let [chosen (and m.drag (. m.selected track-id))]
    (if chosen
        (let [delta m.drag.delta]
          (values (if (. chosen (code hold.t0)) (+ hold.t0 delta) hold.t0)
                  (if (. chosen (code hold.t1)) (+ hold.t1 delta) hold.t1)))
        (values hold.t0 hold.t1))))

;; --- Ansicht ---

(fn zoom-at [m factor x]
  "Zoom um den Punkt x (relativ zum Widget): Die Zeit unter x bleibt dort. Liefert, ob sich etwas geändert hat."
  (let [anchor (time-at m x)
        wanted (clamp (* m.zoom factor) ZOOM-MIN (zoom-max m))]
    (if (= wanted m.zoom)
        false
        (do
          (set m.zoom wanted)
          (set m.start (- anchor (/ (- x m.head) wanted)))
          (clamp-start m)
          true))))

(fn pan-by [m dx dy]
  "Verschieben um dx, dy Einheiten (Inhalt folgt dem Zeiger)."
  (set m.start (- m.start (/ dx m.zoom)))
  (set m.scroll (- m.scroll dy))
  (clamp-start m)
  (clamp-scroll m))

(fn scroll-rows [m dy]
  (set m.scroll (+ m.scroll dy))
  (clamp-scroll m))

(fn frame-times [m t0 t1]
  "Zoom und Rand so, dass [t0, t1] mit etwas Rand in die Spurfläche passt."
  (let [span (math.max (/ 1 m.fps) (- t1 t0))
        room (math.max 1 (- (body-width m) (* 2 FIT-MARGIN)))]
    (set m.zoom (clamp (/ room span) ZOOM-MIN (zoom-max m)))
    (set m.start (- t0 (/ FIT-MARGIN m.zoom)))
    (clamp-start m)
    m))

(fn extent [m]
  "Kleinste und größte Zeit aller Schlüssel und Bereiche; nil ohne beides."
  (var (low high) (values nil nil))
  (fn take [t]
    (set low (if low (math.min low t) t))
    (set high (if high (math.max high t) t)))
  (each [_ track (ipairs m.all-tracks)]
    (let [n (length track.keys)]
      (when (> n 0)
        (take (. track.keys 1))
        (take (. track.keys n)))))
  (each [_ range (ipairs m.ranges)]
    (take range.start)
    (take range.end))
  (each [_ marker (ipairs (or m.markers []))]
    (take marker.start)
    (take marker.end))
  (values low high))

(fn selected-extent [m]
  (var (low high) (values nil nil))
  (each [_ track (ipairs m.all-tracks)]
    (let [chosen (. m.selected track.id)]
      (when chosen
        (each [_ t (ipairs track.keys)]
          (when (. chosen (code t))
            (set low (if low (math.min low t) t))
            (set high (if high (math.max high t) t)))))))
  (values low high))

(fn frame-all [m]
  "Gewählte Schlüssel ins Bild, ohne Auswahl alles (Unity F, Blender Pos1)."
  (let [(s0 s1) (selected-extent m)
        (a0 a1) (if s0 (values s0 s1) (extent m))]
    (if a0
        (frame-times m a0 a1)
        (frame-times m 0 1))))

;; --- Lineal ---

(local SECOND-STEPS [0.5 1 2 5 10 15 30 60 120 300 600 1800 3600])
(local FRAME-STEPS [1 2 5 10 20 50 100 200 500 1000 2000 5000 10000 20000 50000 100000])

(fn major-frames [m]
  "Abstand der Beschriftungen in Bildern: der kleinste, der LABEL-GAP Einheiten Platz lässt. In Sekunden zuerst Bilder
  (1, 2, 5, 10 unter einer Sekunde), dann halbe und ganze Sekunden; in Bildern 1, 2, 5, 10, 20, 50 …"
  (let [per-frame (/ m.zoom m.fps)
        candidates []]
    (if (= m.units :seconds)
        (do
          (each [_ f (ipairs [1 2 5 10])]
            (when (< f (* 0.5 m.fps)) (table.insert candidates f)))
          (each [_ s (ipairs SECOND-STEPS)]
            (let [f (round (* s m.fps))]
              (when (and (>= f 1) (> f (or (. candidates (length candidates)) 0)))
                (table.insert candidates f)))))
        (each [_ f (ipairs FRAME-STEPS)] (table.insert candidates f)))
    (var chosen (. candidates (length candidates)))
    (var found false)
    (each [_ f (ipairs candidates)]
      (when (and (not found) (>= (* f per-frame) LABEL-GAP))
        (set chosen f)
        (set found true)))
    chosen))

(fn minor-frames [m major]
  "Feine Striche zwischen den Beschriftungen: ein Zehntel, Fünftel oder die Hälfte, solange es ganze Bilder sind und
  mindestens TICK-GAP Einheiten Platz bleiben; nil ohne feine Striche."
  (let [per-frame (/ m.zoom m.fps)]
    (var chosen nil)
    (each [_ divisor (ipairs [10 5 2])]
      (when (and (not chosen) (= 0 (% major divisor)) (>= (* (/ major divisor) per-frame) TICK-GAP))
        (set chosen (/ major divisor))))
    (when (and (not chosen) (> major 1) (>= per-frame TICK-GAP)) (set chosen 1))
    chosen))

(fn label [m t]
  "Beschriftung einer Zeit: Bildnummer, in Sekunden „Sekunden:Bilder“ wie Unity und Blender (1:15)."
  (let [frame (frame-of m t)]
    (if (= m.units :seconds)
        (let [fps (round m.fps)
              negative (< frame 0)
              f (math.abs frame)
              seconds (math.floor (/ f fps))
              rest (- f (* seconds fps))]
          (string.format "%s%d:%02d" (if negative "-" "") seconds rest))
        (tostring frame))))

(fn ticks [m out]
  "Striche des sichtbaren Lineals in out: je Strich drei Felder Zeit, Bildnummer, beschriftet (true/false). Liefert die
  Zahl der Striche. Ein wiederverwendetes Feld statt einer Tabelle je Strich."
  (let [major (major-frames m)
        minor (or (minor-frames m major) major)
        (t0 t1) (visible-time m)
        f0 (* minor (math.floor (/ (* t0 m.fps) minor)))
        f1 (* minor (math.ceil (/ (* t1 m.fps) minor)))]
    (var count 0)
    (var f f0)
    (while (<= f f1)
      (tset out (+ (* 3 count) 1) (/ f m.fps))
      (tset out (+ (* 3 count) 2) f)
      (tset out (+ (* 3 count) 3) (= 0 (% f major)))
      (set count (+ count 1))
      (set f (+ f minor)))
    count))

;; --- Gruppen ---

(fn chosen-of [m entry]
  "Gewählte Schlüssel einer Zeile als Tabelle Kennung der Zeit → true oder nil, wenn keiner gewählt ist. Bei einer Spur die
  eigene Auswahl; bei einer Gruppenzeile gelten die Zeiten, deren Schlüssel in allen Spuren der Gruppe gewählt sind, die
  sie dort haben."
  (if (not entry.group-row)
      (. m.selected entry.id)
      (let [has {}
            sel {}
            out {}]
        (each [_ member (ipairs entry.members)]
          (let [chosen (. m.selected member.id)]
            (each [_ t (ipairs member.keys)]
              (let [c (code t)]
                (tset has c (+ 1 (or (. has c) 0)))
                (when (and chosen (. chosen c)) (tset sel c (+ 1 (or (. sel c) 0))))))))
        (each [c n (pairs has)]
          (when (= n (or (. sel c) 0)) (tset out c true)))
        (when (next out) out))))

(fn key-selected? [m entry t]
  "Ob der Schlüssel zur Zeit t der Zeile (Spur oder Gruppe) gewählt ist."
  (let [chosen (chosen-of m entry)]
    (and chosen (= true (. chosen (code t))))))

(fn row-key [entry] entry.sel-key)

(fn renamable? [entry]
  "Umbenennen gibt es nur an Gruppen mit :renamable und an Spuren ohne Gruppe; Spuren in Gruppen zeigen fest, was
  animiert wird (der Name kommt vom Aufrufer)."
  (if entry.group-row entry.renamable (not entry.group)))

(fn row-of-track [m track]
  "Zeile einer Spur: die eigene, bei zugeklappter Gruppe die der Gruppe."
  (or track.index (and track.group (. (. m.group-by-id track.group) :index))))

(fn group-of [m entry]
  "Gruppe, zu der die Zeile gehört (die Gruppe selbst, die der Spur), oder nil."
  (if entry.group-row entry (and entry.group (. m.group-by-id entry.group))))

(fn set-group-open [m id open]
  "Klappt die Gruppe auf oder zu. Liefert, ob sich etwas geändert hat."
  (let [group (. m.group-by-id id)]
    (when (and group (not= group.open open))
      (set group.open open)
      (tset m.group-open id open)
      (rebuild-rows m)
      (clamp-scroll m)
      true)))

(fn members-at [group t]
  "Spuren der Gruppe mit einem Schlüssel zur Zeit t, jede mit der Zeit ihres Schlüssels: [{:track :time}]."
  (let [c (code t)
        out []]
    (each [_ member (ipairs group.members)]
      (let [(i0 i1) (key-range member.keys (- t 1e-6) (+ t 1e-6))]
        (for [i i0 i1]
          (when (= (code (. member.keys i)) c)
            (table.insert out {:track member :time (. member.keys i)})))))
    out))

;; --- Treffer ---

(fn hit-key [m x y]
  "Schlüssel unter (x, y) in der Spurfläche: Spur (Index), Schlüssel (Index); der nächste innerhalb HIT, sonst nil."
  (let [row (and (>= x m.head) (row-at m y))]
    (when row
      (let [track (. m.tracks row)
            keys track.keys
            t (time-at m x)
            reach (/ HIT m.zoom)
            (i0 i1) (key-range keys (- t reach) (+ t reach))]
        (var best nil)
        (var distance math.huge)
        (when (<= i0 i1)
          (for [i i0 i1]
            (let [d (math.abs (- (. keys i) t))]
              ;; Bei Gleichstand der gewählte: Er liegt oben.
              (when (or (< d distance)
                        (and (= d distance) (. (or (chosen-of m track) {}) (code (. keys i)))))
                (set best i)
                (set distance d)))))
        (when best (values row best))))))

(fn handle? [range side]
  "Ob sich dieser Rand des Bereichs ziehen lässt (:handles :both, :start, :end oder :none)."
  (let [h (or range.handles :both)]
    (or (= h :both) (= h side))))

(fn hit-range [m x y]
  "Griff eines Bereichs im Band: Index des Bereichs und :start oder :end; sonst nil. Liegen beide Ränder unter dem Zeiger,
  gewinnt der nähere. Ein Rand ohne Griff (:handles) greift nicht."
  (let [range (and (>= x m.head) (range-row-at m y))]
    (when range
      (let [ds (math.abs (- x (x-of m range.start)))
            de (math.abs (- x (x-of m range.end)))
            start? (and (handle? range :start) (<= ds EDGE-HIT))
            end? (and (handle? range :end) (<= de EDGE-HIT))]
        (if (and start? (or (not end?) (<= ds de))) (values range.index :start)
            end? (values range.index :end)
            nil)))))

;; --- Auswahl ---

(fn selected? [m track-id t]
  (let [chosen (. m.selected track-id)]
    (and chosen (= true (. chosen (code t))))))

(fn mark [m track-id t on]
  (let [chosen (or (. m.selected track-id) {})
        c (code t)
        was (= true (. chosen c))]
    (when (not= was on)
      (tset chosen c (if on true nil))
      (set m.selected-count (+ m.selected-count (if on 1 -1))))
    (if (next chosen) (tset m.selected track-id chosen) (tset m.selected track-id nil))))

(fn clear-selection [m]
  (let [any (> m.selected-count 0)]
    (set m.selected {})
    (set m.selected-count 0)
    any))

(fn select-key [m row index mode]
  "Wählt den Schlüssel; mode :only (Vorgabe), :add (Umschalt: dazu) oder :toggle (Strg: umschalten)."
  (let [track (. m.tracks row)
        t (. track.keys index)
        set-key (fn [on]
                  (if track.group-row
                      (each [_ hit (ipairs (members-at track t))] (mark m hit.track.id hit.time on))
                      (mark m track.id t on)))]
    (case (or mode :only)
      :only (do (clear-selection m) (set-key true))
      :add (set-key true)
      :toggle (set-key (not (key-selected? m track t))))))

(fn select-all [m]
  (clear-selection m)
  (each [_ track (ipairs m.all-tracks)]
    (each [_ t (ipairs track.keys)] (mark m track.id t true))))

(fn select-rect [m x0 y0 x1 y1 mode]
  "Rechteckauswahl in der Spurfläche (Lagen relativ zum Widget): :only ersetzt, :add nimmt dazu, :toggle schaltet um.
  Ein Schlüssel zählt, wenn seine Mitte im Rechteck liegt und seine Zeile es schneidet."
  (when (= (or mode :only) :only) (clear-selection m))
  (let [ta (time-at m (math.min x0 x1))
        tb (time-at m (math.max x0 x1))
        ya (math.min y0 y1)
        yb (math.max y0 y1)]
    (let [todo []
          seen {}
          take (fn [track t]
                 ;; Mit Gruppen kann ein Schlüssel in zwei Zeilen liegen (seine und die der Gruppe): einmal vermerken,
                 ;; damit „Umschalten“ ihn nicht zweimal umschaltet.
                 (let [k (.. track.id "#" (code t))]
                   (when (not (. seen k))
                     (tset seen k true)
                     (table.insert todo {: track : t}))))]
      (each [row track (ipairs m.tracks)]
        (let [ry (row-y m row)]
          (when (and (< ya (+ ry ROW)) (> yb ry))
            (let [(i0 i1) (key-range track.keys ta tb)]
              (when (<= i0 i1)
                (for [i i0 i1]
                  (let [t (. track.keys i)]
                    (if track.group-row
                        (each [_ hit (ipairs (members-at track t))] (take hit.track hit.time))
                        (take track t)))))))))
      (each [_ entry (ipairs todo)]
        (if (= mode :toggle)
            (mark m entry.track.id entry.t (not (selected? m entry.track.id entry.t)))
            (mark m entry.track.id entry.t true))))))

(fn selection-list [m]
  "Gewählte Schlüssel in der Folge der Spuren und Zeiten: [{:track :index :time}]."
  (let [out []]
    (each [_ track (ipairs m.all-tracks)]
      (let [chosen (. m.selected track.id)]
        (when chosen
          (each [index t (ipairs track.keys)]
            (when (. chosen (code t))
              (table.insert out {:track track.id :index index :time t}))))))
    out))

(fn select-track [m row mode]
  "Zeile in der Kopfspalte wählen (Spur oder Gruppe): :only, :add oder :toggle. Liefert die gewählten Kennungen der Spuren in
  der Folge der Spuren und die der Gruppen."
  (let [track (. m.tracks row)
        key (row-key track)]
    (case (or mode :only)
      :only (set m.selected-tracks {key true})
      :add (tset m.selected-tracks key true)
      :toggle (tset m.selected-tracks key (if (. m.selected-tracks key) nil true))))
  (let [out []
        groups []]
    (each [_ group (ipairs m.groups)]
      (when (. m.selected-tracks (row-key group)) (table.insert groups group.id)))
    (each [_ track (ipairs m.all-tracks)]
      (when (. m.selected-tracks track.id) (table.insert out track.id)))
    (values out groups)))

(fn select-track-and-keys [m row mode]
  "Klick auf einen Namen (wie Unity): wählt die Zeile samt ihren Schlüsseln (bei einer Gruppe die ihrer Spuren). :only ersetzt
  Zeilen und Schlüssel, :add nimmt beides dazu, :toggle schaltet die Zeile um und ihre Schlüssel mit. Liefert die gewählten
  Kennungen wie select-track."
  (let [track (. m.tracks row)
        (ids groups) (select-track m row mode)
        on (= true (. m.selected-tracks (row-key track)))]
    (when (= (or mode :only) :only) (clear-selection m))
    (each [_ target (ipairs (if track.group-row track.members [track]))]
      (each [_ t (ipairs target.keys)] (mark m target.id t on)))
    (values ids groups)))

(fn scroll-to-row [m row]
  "Rollt so wenig wie nötig, bis die Spur row ganz sichtbar ist (Umbenennen). Liefert, ob sich der Bildlauf geändert hat."
  (let [y (* ROW (- row 1))
        before m.scroll
        height (body-height m)]
    (if (< y m.scroll) (set m.scroll y)
        (> (+ y ROW) (+ m.scroll height)) (set m.scroll (- (+ y ROW) height)))
    (clamp-scroll m)
    (not= before m.scroll)))

;; --- Umordnen ---

(fn insert-gap [m y]
  "Fuge unter der Lage y beim Umordnen: 1 vor der ersten Spur bis Zahl der Spuren + 1 nach der letzten (die nächste Fuge)."
  (let [inside (- (+ y m.scroll) (top m))]
    (clamp (+ 1 (math.floor (+ (/ inside ROW) 0.5))) 1 (+ (length m.tracks) 1))))

(fn reorder-index [from gap]
  "Neuer Index einer Spur, die von from an die Fuge gap gezogen wird (gleich from: keine Änderung)."
  (if (> gap from) (- gap 1) gap))

(fn reorder-info [m row]
  "Was sich beim Umordnen der Zeile row bewegen darf: eine Spur nur innerhalb ihrer Gruppe (Spuren ohne Gruppe
  untereinander), eine Gruppe nur als Ganzes zwischen den Gruppen. {:kind :track|:group :id :group :from (Lage im
  Behälter) :count :lo :hi (Zeilen des Behälters, bei Spuren) :gaps (Fugen zwischen den Gruppen, bei Gruppen)}."
  (let [entry (. m.tracks row)]
    (if entry.group-row
        (let [gaps []]
          (each [_ group (ipairs m.groups)] (table.insert gaps group.index))
          (let [last (. m.groups (length m.groups))]
            (table.insert gaps (+ last.index (if last.open (length last.members) 0) 1)))
          {:kind :group :id entry.id :from entry.position :count (length m.groups) : gaps})
        (let [group (and entry.group (. m.group-by-id entry.group))]
          (if group
              {:kind :track :id entry.id :group group.id :from entry.position :count (length group.members)
               :lo (+ group.index 1) :hi (+ group.index (length group.members))}
              (let [loose (accumulate [n 0 _ track (ipairs m.all-tracks)] (if track.group n (+ n 1)))]
                {:kind :track :id entry.id :from entry.position :count loose
                 :lo (+ (- (length m.tracks) loose) 1) :hi (length m.tracks)}))))))

(fn reorder-gap [m info y]
  "Fuge (in Zeilen) unter der Lage y beim Umordnen, auf das beschränkt, was info erlaubt: innerhalb des Behälters der Spur,
  bei einer Gruppe die nächste Fuge zwischen den Gruppen."
  (let [inside (- (+ y m.scroll) (top m))
        real (+ 1 (/ inside ROW))]
    (if (= info.kind :group)
        (do
          (var best (. info.gaps 1))
          (each [_ gap (ipairs info.gaps)]
            (when (< (math.abs (- gap real)) (math.abs (- best real))) (set best gap)))
          best)
        (clamp (math.floor (+ real 0.5)) info.lo (+ info.hi 1)))))

(fn reorder-target [info gap]
  "Neue Lage im Behälter, wenn die Zeile an die Fuge gap gezogen wird (gleich info.from: keine Änderung)."
  (if (= info.kind :group)
      (let [k (accumulate [found 1 index candidate (ipairs info.gaps)] (if (= candidate gap) index found))]
        (reorder-index info.from k))
      (reorder-index info.from (+ (- gap info.lo) 1))))

;; --- Züge ---

(fn begin-drag [m movable?]
  "Merkt die gewählten Schlüssel mit ihrer Ausgangszeit; der Zug verschiebt sie gemeinsam um denselben Versatz. Die
  kleinste Zeit der Auswahl begrenzt den Versatz nach links (keiner rückt vor m.min-time). movable? (Spur → wahr) lässt
  nur die Schlüssel dieser Spuren ziehen; ohne Angabe alle gewählten."
  (let [entries (icollect [_ entry (ipairs (selection-list m))]
                  (when (or (not movable?) (movable? (. m.by-id entry.track))) entry))
        moving {}]
    (each [_ entry (ipairs entries)] (tset moving entry.track true))
    (var low nil)
    (each [_ entry (ipairs entries)]
      (set low (if low (math.min low entry.time) entry.time)))
    (set m.drag {: entries :raw 0 :delta 0 :snap true :low low :tracks moving})
    ;; Ob ein Abschnitt nur an einem Ende gezogen wird: Dann zeichnet die Überlagerung ihn je Schritt neu.
    (each [_ track (ipairs m.all-tracks)]
      (when (and track.holds (. m.selected track.id))
        (each [_ hold (ipairs track.holds)]
          (when (= (hold-kind m track.id hold) :stretch) (set m.drag.stretch true)))))
    m.drag))

(fn drag-to [m raw snapping]
  "Verschiebung des laufenden Zugs (Sekunden, ungerastet) und ob eingerastet wird. Eingerastet wird der Versatz in ganzen
  Bildern (wie Blender: Schlüssel auf Bildern bleiben auf Bildern), Strg schaltet es ab. Liefert den Versatz."
  (let [drag m.drag]
    (when drag
      (var delta (if snapping (snap m raw) raw))
      (when (and m.min-time drag.low (< (+ drag.low delta) m.min-time))
        (set delta (- m.min-time drag.low)))
      (set drag.raw raw)
      (set drag.delta delta)
      (set drag.snap snapping))
    (and drag drag.delta)))

(fn drag-time-of [m entry]
  (+ entry.time m.drag.delta))

(fn end-drag [m]
  "Beendet den Zug: liefert die Verschiebungen [{:track :index :from :to}] (nur geänderte) und wählt die neuen Zeiten, damit
  die Auswahl den Stand des Aufrufers übersteht."
  (let [drag m.drag
        moves []]
    (set m.drag nil)
    (when drag
      (each [_ entry (ipairs drag.entries)]
        (let [to (+ entry.time drag.delta)]
          (when (not= (code to) (code entry.time))
            (table.insert moves {:track entry.track :index entry.index :from entry.time :to to}))))
      (when (> (length moves) 0)
        (each [_ move (ipairs moves)] (mark m move.track move.from false))
        (each [_ move (ipairs moves)] (mark m move.track move.to true))))
    moves))

(fn cancel-drag [m]
  (set m.drag nil))

(fn begin-range-drag [m index side]
  (let [range (. m.ranges index)]
    (set m.range-drag {:index index :side side :start range.start :end range.end})
    m.range-drag))

(fn range-drag-to [m t snapping]
  "Neuer Rand des gezogenen Bereichs; Anfang bleibt mindestens ein Bild vor dem Ende, beide Ränder zwischen :min und
  :max des Bereichs. Liefert Anfang und Ende."
  (let [drag m.range-drag
        range (. m.ranges drag.index)
        frame (/ 1 m.fps)
        raw (floor-time m (if snapping (snap m t) t))
        low (if range.min (math.max raw range.min) raw)
        value (if range.max (math.min low range.max) low)]
    (if (= drag.side :start)
        (set drag.start (math.min value (- drag.end frame)))
        (set drag.end (math.max value (+ drag.start frame))))
    (values drag.start drag.end)))

(fn end-range-drag [m]
  (let [drag m.range-drag]
    (set m.range-drag nil)
    drag))

(fn range-shown [m range]
  "Anfang und Ende eines Bereichs, wie er gerade gezeichnet wird (während eines Zugs die gezogene Fassung)."
  (let [drag m.range-drag]
    (if (and drag (= drag.index range.index))
        (values drag.start drag.end)
        (values range.start range.end))))

;; --- Marken ---

(fn marker-shown [m marker]
  "Anfang und Ende einer Marke, wie sie gerade gezeichnet wird (während eines Zugs die gezogene Fassung)."
  (let [drag m.marker-drag]
    (if (and drag (not= drag.mode :new) (= drag.id marker.id))
        (values drag.start drag.end)
        (values marker.start marker.end))))

(fn marker-section? [marker] (> marker.end marker.start))

(fn marker-at [m x y]
  "Marke unter (x, y) in der Markenspur: die Marke (Eintrag) und der Teil :body, :start oder :end; sonst nil. Abschnitte
  greifen an den Rändern (EDGE-HIT, höchstens ein Drittel der Breite), Punktmarken am Stiel und an ihrem Schild (die
  beim Zeichnen gemerkte Breite des Texts). Die oberste gewinnt: die gewählte, sonst die zuletzt gelistete."
  (when (and m.markers (= (region m x y) :markers))
    (fn part-of [marker]
      (let [(s e) (marker-shown m marker)
            xs (x-of m s)
            xe (x-of m e)]
        (if (marker-section? marker)
            (when (and (>= x (- xs EDGE-HIT)) (<= x (+ xe EDGE-HIT)))
              (let [reach (math.min EDGE-HIT (/ (- xe xs) 3))]
                (if (<= (math.abs (- x xs)) reach) :start (<= (math.abs (- x xe)) reach) :end :body)))
            (when (and (>= x (- xs HIT)) (<= x (+ xs marker.label-w HIT))) :body))))
    ;; Die gewählte liegt gezeichnet oben (draw-marks, zweiter Durchgang): Sie gewinnt zuerst.
    (let [chosen (and m.marker-sel (. m.marker-by-id m.marker-sel))]
      (var found (and chosen (part-of chosen) chosen))
      (var part (and found (part-of found)))
      (for [i (length m.markers) 1 -1 &until found]
        (let [marker (. m.markers i)
              hit (part-of marker)]
          (when hit
            (set found marker)
            (set part hit))))
      (when found (values found part)))))

(fn select-marker [m id]
  "Wählt die Marke (nil: keine). Liefert, ob sich die Wahl geändert hat. Schlüssel bleiben dem Aufrufer überlassen
  (eine Auswahl gilt entweder Schlüsseln oder einer Marke)."
  (let [now (and id (. m.marker-by-id id) id)]
    (when (not= now m.marker-sel)
      (set m.marker-sel now)
      true)))

(fn new-marker-id [m]
  "Neue Kennung „marker-N“, die keine Marke trägt."
  (var id nil)
  (while (not id)
    (set m.marker-serial (+ m.marker-serial 1))
    (let [candidate (.. "marker-" m.marker-serial)]
      (when (not (. m.marker-by-id candidate)) (set id candidate))))
  id)

(fn begin-marker-new [m t]
  "Beginnt das Aufziehen einer neuen Marke an der Zeit t (eingerastet)."
  (let [at (floor-time m (snap m t))]
    (set m.marker-drag {:mode :new :id nil :anchor at :start at :end at :moved false})
    m.marker-drag))

(fn begin-marker-drag [m marker part t]
  "Beginnt einen Zug an einer Marke: :body verschiebt (Länge bleibt), :start oder :end ändern die Länge."
  (set m.marker-drag {:mode (if (= part :body) :move part) :id marker.id :start marker.start :end marker.end
                      :from-start marker.start :from-end marker.end :press t :moved false})
  m.marker-drag)

(fn marker-drag-to [m t snapping]
  "Zeit t (Sekunden) unter dem Zeiger im laufenden Zug an einer Marke: neue Marke (Anker bis t), Verschieben (um einen
  Versatz in ganzen Bildern, Strg: roh) oder ein Rand (mindestens ein Bild Länge). Liefert Anfang und Ende."
  (let [drag m.marker-drag
        frame (/ 1 m.fps)]
    (when drag
      (set drag.moved true)
      (case drag.mode
        :new (let [value (floor-time m (if snapping (snap m t) t))]
               (set drag.start (math.min drag.anchor value))
               (set drag.end (math.max drag.anchor value)))
        :move (let [raw (- t drag.press)
                    delta (if snapping (snap m raw) raw)
                    delta (if m.min-time (math.max delta (- m.min-time drag.from-start)) delta)]
                (set drag.start (+ drag.from-start delta))
                (set drag.end (+ drag.from-end delta)))
        :start (let [value (floor-time m (if snapping (snap m t) t))]
                 (set drag.start (math.min value (- drag.from-end frame))))
        :end (let [value (floor-time m (if snapping (snap m t) t))]
               (set drag.end (math.max value (+ drag.from-start frame))))))
    (values drag.start drag.end)))

(fn end-marker-drag [m]
  "Beendet den Zug. Liefert die Meldung {:kind :new|:move|:resize :id :start :end (:side) (:old-start :old-end)} oder nil,
  wenn sich nichts geändert hat. Eine neue Marke bekommt ihre Kennung hier; sie ist danach gewählt."
  (let [drag m.marker-drag]
    (set m.marker-drag nil)
    (when drag
      (case drag.mode
        :new {:kind :new :id (new-marker-id m) :start drag.start :end drag.end}
        :move (when (or (not= (code drag.start) (code drag.from-start)) (not= (code drag.end) (code drag.from-end)))
                {:kind :move :id drag.id :start drag.start :end drag.end :old-start drag.from-start :old-end drag.from-end})
        _ (when (or (not= (code drag.start) (code drag.from-start)) (not= (code drag.end) (code drag.from-end)))
            {:kind :resize :side drag.mode :id drag.id :start drag.start :end drag.end
             :old-start drag.from-start :old-end drag.from-end})))))

(fn cancel-marker-drag [m]
  (set m.marker-drag nil))


;; --- Abspielmarke ---

;; --- Wiedergabe ---

(fn playback-range-of [m]
  "Der Bereich der Wiedergabe: der erste mit :kind :playback, sonst der erste mit :shade, sonst der erste, der kein
  Schleifenbereich ist."
  (var explicit nil)
  (var shaded nil)
  (var plain nil)
  (each [_ range (ipairs m.ranges)]
    (when (not= range.kind :loop)
      (when (and (not explicit) (= range.kind :playback)) (set explicit range))
      (when (and (not shaded) range.shade) (set shaded range))
      (when (not plain) (set plain range))))
  (or explicit shaded plain))

(fn play-range [m]
  "Wiedergabebereich (Anfang und Ende, siehe playback-range-of); ohne Bereich von der kleinsten Zeit bis zum letzten
  Schlüssel (mindestens ein Bild lang)."
  (let [range (playback-range-of m)]
    (if range
        (values range.start range.end)
        (let [(_ high) (extent m)
              low (or m.min-time 0)]
          (values low (math.max (+ low (/ 1 m.fps)) (or high 0)))))))

(fn loop-range [m]
  "Schleifenbereich (der erste mit :kind :loop), auf den Wiedergabebereich zugeschnitten; Anfang, Ende und die Kennung
  oder nil (keiner, oder er liegt ganz außerhalb)."
  (var found nil)
  (each [_ range (ipairs m.ranges)]
    (when (and (not found) (= range.kind :loop)) (set found range)))
  (when found
    (let [(ps pe) (play-range m)
          s (math.max found.start ps)
          e (math.min found.end pe)]
      (when (> e s) (values s e found.id)))))

(fn active-loop [m loop]
  "Schleifenbereich, wenn die Schleife an ist (Endstellung: mehrere Werte)."
  (if loop (loop-range m)))

(fn play-start [m loop]
  "Wo Abspielen beginnt: an der Marke, außer sie steht vor dem Wiedergabebereich oder an seinem Ende (dann an seinem
  Anfang, wie Unreal und Unity). Mit Schleife und Schleifenbereich zählt dieser: steht die Marke außerhalb, beginnt es
  an seinem Anfang."
  (let [(s e) (play-range m)
        (ls le) (active-loop m loop)]
    (if ls
        (if (or (< m.playhead ls) (>= m.playhead (- le 1e-6))) ls m.playhead)
        (if (or (< m.playhead s) (>= m.playhead (- e 1e-6))) s m.playhead))))

(fn play-step [m dt loop]
  "Rückt die Marke beim Abspielen um dt Sekunden vor. Mit Schleife springt sie am Ende des Schleifenbereichs (ohne
  einen: des Wiedergabebereichs) an dessen Anfang (der Rest läuft dort weiter), sonst hält sie am Ende des
  Wiedergabebereichs. Steht die Marke schon hinter dem Schleifenbereich (gezogen), läuft sie bis zum Ende des
  Wiedergabebereichs und springt dann an den Anfang des Schleifenbereichs. Liefert die neue Zeit und :wrap, :end oder nil."
  (let [(s e) (play-range m)
        (ls le) (active-loop m loop)
        low (or ls s)
        bound (if (and ls (< m.playhead le)) le e)
        span (if ls (- le ls) (- e s))
        t (+ m.playhead dt)]
    (if (< t bound) (do (set m.playhead t) (values t nil))
        (and loop (> span 0)) (let [w (+ low (% (- t bound) span))]
                                (set m.playhead w)
                                (values w :wrap))
        (do (set m.playhead e) (values e :end)))))

(fn set-playhead [m t snapping]
  (set m.playhead (floor-time m (if snapping (snap m t) t)))
  m.playhead)

(fn neighbour-key [m t direction]
  "Nächster Schlüssel aller Spuren nach (direction 1) oder vor (-1) der Zeit t; nil, wenn es keinen gibt (Blender: Pfeil
  hoch und runter)."
  (var best nil)
  (let [eps (/ 0.5 m.fps 1000)]
    (each [_ track (ipairs m.all-tracks)]
      (let [keys track.keys]
        (if (> direction 0)
            (let [i (lower-bound keys (+ t eps))]
              (when (<= i (length keys))
                (set best (if best (math.min best (. keys i)) (. keys i)))))
            (let [i (- (lower-bound keys (- t eps)) 1)]
              (when (>= i 1)
                (set best (if best (math.max best (. keys i)) (. keys i)))))))))
  best)

{: chosen-of : key-selected? : row-key : renamable? : row-of-track : group-of : set-group-open : members-at
 : reorder-info : reorder-gap : reorder-target
 : MARKER-ROW : MARKER-COLORS : ROW : RULER : HEAD : KEY-HALF : HIT : EDGE-HIT : CULL : LABEL-GAP : TICK-GAP : FIT-MARGIN
 : new : set-size : set-data : band-height : top : body-width : body-height : content-height : zoom-max
 : x-of : time-at : frame-of : snap : row-y : row-at : region : range-row-at : visible-time : visible-rows
 : lower-bound : key-range : code : hold-range : hold-kind : hold-ends : normalize-holds
 : zoom-at : pan-by : scroll-rows : frame-times : frame-all : extent
 : major-frames : minor-frames : label : ticks
 : hit-key : hit-range : handle?
 : selected? : clear-selection : select-key : select-all : select-rect : selection-list : select-track
 : select-track-and-keys : scroll-to-row : insert-gap : reorder-index
 : begin-drag : drag-to : drag-time-of : end-drag : cancel-drag
 : begin-range-drag : range-drag-to : end-range-drag : range-shown
 : floor-time : marker-height : marker-top : marker-color-index : marker-shown : marker-section? : marker-at : select-marker
 : new-marker-id : begin-marker-new : begin-marker-drag : marker-drag-to : end-marker-drag : cancel-marker-drag
 : playback-range-of : play-range : loop-range : active-loop : play-start : play-step : set-playhead : neighbour-key}
