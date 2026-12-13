;; Reines Modell des Kurvenfensters (ui_widgets_curves.fnl), ohne Engine. Ansicht mit zwei Achsen (Zeit waagerecht, Wert
;; senkrecht, je eigener Zoom), Lage ↔ Zeit und Wert, Treffer an Schlüsseln, Tangentengriffen und Kurven, Auswahl, Züge
;; an Schlüsseln (Zeit in ganzen Bildern, Wert frei) und an Griffen (Steigung), Wechsel der Tangentenart und der
;; Interpolation, Einpassen, Teilstriche. Die Werte rechnet keyframes.fnl, dieselbe Datei wie die Laufzeit der
;; Zeitleisten: was das Fenster zeichnet, spielt das Spiel.
;;
;; Lagen sind Einheiten der Oberfläche relativ zur linken oberen Ecke der Kurvenfläche (ohne Liste, Achse und Lineal).
;; Daten: {:curves [{:id :name :tone :group :editable :keys [{:at :value :ease :tangent :slope :in :out}]}]}. Kurven
;; derselben :group teilen ihre Schlüsselzeilen (Anteile x, y, z eines Vektors): Ein Zug in der Zeit nimmt die Schlüssel
;; derselben Zeit der Geschwister mit.
(local keyframes (require :keyframes))

(local HANDLE 36)       ; Länge eines Tangentengriffs in Einheiten der Oberfläche (wie Unity und Blender: fest am Bild)
(local MIN-ZOOM 1e-6)
(local MAX-ZOOM 1e7)
(local SAMPLES 64)      ; Stützstellen je Kurve beim Einpassen (Überschwingen gehört dazu)

(fn code [t]
  "Zeit als genaue Kennung der Auswahl (17 signifikante Stellen). Keine Rundung auf Mikrosekunden: 1 und 1.0000004 s
  sind zwei Schlüssel, und der Text der Zeitleiste schreibt Zahlen so, dass sie beim Zurücklesen dieselbe sind."
  (string.format "%.17g" t))

(fn sel-key [id at]
  "Schlüssel der Auswahl aus Kurve und Zeit."
  (.. (tostring id) "\t" (code at)))

(fn copy-key [k origin]
  "Kopie eines Schlüssels; origin: seine Stelle in der Kurve (Vorschau im Zug, die neu sortiert). Die Angaben :editable
  false und :dim eines geerbten Schlüssels bleiben (nur ansehen)."
  {:at k.at :value k.value :ease k.ease :tangent k.tangent :slope k.slope :in k.in :out k.out
   :editable k.editable :dim k.dim : origin})

(fn key-editable? [curve k]
  "Ob ein Schlüssel bearbeitet werden darf (Kurve und Schlüssel selbst). Geerbte Schlüssel einer zusammengelegten Kurve
  sind nur zum Ansehen; sie sind im Fenster blass und nicht wählbar."
  (and curve.editable (not= k.editable false)))

(fn by-time [a b] (< a.at b.at))

(fn prepare-curve [curve keys]
  "Ordnet keys (Kopien) nach der Zeit und rechnet sie mit keyframes (Steigungen, Tangenten)."
  (let [list (icollect [_ k (ipairs keys)] (copy-key k k.origin))]
    (table.sort list by-time)
    (set curve.keys list)
    (set curve.track (keyframes.prepare list 1))
    curve))

(fn new [options]
  "Neues Modell; options :fps (Raster der Zeit), :handle (Länge der Griffe)."
  (let [o (or options {})]
    {:curves [] :by-id {} :fps (or o.fps 30) :w 400 :h 200
     :t0 0 :tz 100 :v0 1 :vz 100 :sel {} :playhead 0 :drag nil :handle-length (or o.handle HANDLE)}))

(fn set-data [m data]
  "Neuer Stand. Die Auswahl übersteht ihn nach Kurve und Zeit; was fehlt, fällt heraus. :fps im Stand führt das Raster
  nach."
  (when (and data data.fps (> data.fps 0)) (set m.fps data.fps))
  (set m.curves [])
  (set m.by-id {})
  (each [index given (ipairs (or (and data data.curves) []))]
    (let [curve {:id (or given.id index) :name (or given.name (tostring (or given.id index))) :tone given.tone
                 :group given.group :editable (not= given.editable false) :index index}]
      (prepare-curve curve (or given.keys []))
      (table.insert m.curves curve)
      (tset m.by-id curve.id curve)))
  (let [kept {}
        pending m.pending]
    (set m.pending nil)
    ;; Ein Zug, den der neue Stand übernommen hat (jedes Ziel da, jeder Ausgang, der kein Ziel ist, fort): die Auswahl
    ;; wandert mit; sonst bleibt sie.
    (when pending
      (let [present {}
            targets {}]
        (each [_ curve (ipairs m.curves)]
          (each [_ k (ipairs curve.keys)] (tset present (sel-key curve.id k.at) true)))
        (each [_ move (ipairs pending)] (tset targets (sel-key move.curve move.to) true))
        (when (accumulate [ok true _ move (ipairs pending)]
                (and ok (. present (sel-key move.curve move.to))
                     (or (. targets (sel-key move.curve move.from)) (not (. present (sel-key move.curve move.from))))))
          (each [_ move (ipairs pending)] (tset m.sel (sel-key move.curve move.from) nil))
          (each [_ move (ipairs pending)] (tset m.sel (sel-key move.curve move.to) true)))))
    (each [_ curve (ipairs m.curves)]
      (each [_ k (ipairs curve.keys)]
        (let [key (sel-key curve.id k.at)]
          ;; Ein geerbter Schlüssel ist nicht wählbar (key-editable?).
          (when (and (. m.sel key) (key-editable? curve k)) (tset kept key true)))))
    (set m.sel kept))
  (set m.drag nil)
  m)

(fn set-size [m w h]
  "Größe der Kurvenfläche in Einheiten der Oberfläche."
  (set m.w (math.max 1 w))
  (set m.h (math.max 1 h))
  m)

;;; Ansicht

(fn x-of [m t]
  "Lage einer Zeit (waagerecht, relativ zur Kurvenfläche)."
  (* (- t m.t0) m.tz))
(fn t-of [m x]
  "Zeit an einer waagerechten Lage."
  (+ m.t0 (/ x m.tz)))
(fn y-of [m v]
  "Lage eines Werts (senkrecht, nach unten wachsend)."
  (* (- m.v0 v) m.vz))
(fn v-of [m y]
  "Wert an einer senkrechten Lage."
  (- m.v0 (/ y m.vz)))

(fn sample [curve t]
  "Wert einer Kurve zur Zeit, wie keyframes ihn rechnet."
  (keyframes.sample curve.track t))

(fn extent [m only-selected]
  "Zeit- und Wertbereich der Schlüssel (nur gewählte, wenn es welche gibt und only-selected) samt der Kurven dazwischen;
  nil ohne Schlüssel."
  (var t0 nil) (var t1 nil) (var v0 nil) (var v1 nil)
  (let [any-selected (and only-selected (next m.sel))]
    (each [_ curve (ipairs m.curves)]
      (each [_ k (ipairs curve.keys)]
        (when (or (not any-selected) (. m.sel (sel-key curve.id k.at)))
          (set t0 (math.min (or t0 k.at) k.at))
          (set t1 (math.max (or t1 k.at) k.at))
          (set v0 (math.min (or v0 k.value) k.value))
          (set v1 (math.max (or v1 k.value) k.value)))))
    (when (and t0 (> t1 t0))
      ;; Kurven zwischen den Schlüsseln (Überschwingen freier Tangenten) gehören dazu.
      (each [_ curve (ipairs m.curves)]
        (when (or (not any-selected)
                  (accumulate [hit false _ k (ipairs curve.keys) &until hit] (. m.sel (sel-key curve.id k.at))))
          (for [i 0 SAMPLES]
            (let [v (sample curve (+ t0 (* (- t1 t0) (/ i SAMPLES))))]
              (when v
                (set v0 (math.min v0 v))
                (set v1 (math.max v1 v)))))))))
  (when t0 (values t0 t1 v0 v1)))

(fn frame [m only-selected]
  "Einpassen (F): Auswahl oder alles, beide Achsen je für sich, mit Rand. Liefert true, wenn sich etwas änderte."
  (let [(t0 t1 v0 v1) (extent m only-selected)]
    (when t0
      (let [tspan (if (> t1 t0) (- t1 t0) 1)
            vspan (if (> v1 v0) (- v1 v0) (math.max 1 (math.abs v0)))
            tmid (* 0.5 (+ t0 t1))
            vmid (* 0.5 (+ v0 v1))
            tz (/ m.w (* tspan 1.2))
            vz (/ m.h (* vspan 1.25))]
        (set m.tz (math.max MIN-ZOOM (math.min MAX-ZOOM tz)))
        (set m.vz (math.max MIN-ZOOM (math.min MAX-ZOOM vz)))
        (set m.t0 (- tmid (/ (* 0.5 m.w) m.tz)))
        (set m.v0 (+ vmid (/ (* 0.5 m.h) m.vz)))
        true))))

(fn zoom-at [m fx fy x y]
  "Zoom um den Punkt (x, y): Zeit und Wert darunter bleiben. fx, fy: Faktoren je Achse (1: unverändert)."
  (let [t (t-of m x)
        v (v-of m y)]
    (set m.tz (math.max MIN-ZOOM (math.min MAX-ZOOM (* m.tz fx))))
    (set m.vz (math.max MIN-ZOOM (math.min MAX-ZOOM (* m.vz fy))))
    (set m.t0 (- t (/ x m.tz)))
    (set m.v0 (+ v (/ y m.vz)))
    m))

(fn pan-by [m dx dy]
  "Verschiebt die Ansicht um dx, dy Einheiten der Oberfläche (Inhalt folgt dem Zeiger)."
  (set m.t0 (- m.t0 (/ dx m.tz)))
  (set m.v0 (+ m.v0 (/ dy m.vz)))
  m)

(fn nice-step [per-unit min-gap]
  "Abstand der Teilstriche: 1, 2 oder 5 mal eine Zehnerpotenz, mindestens min-gap Einheiten der Oberfläche weit;
  per-unit: Einheiten der Oberfläche je Einheit der Achse."
  (let [raw (/ min-gap per-unit)
        mag (^ 10 (math.floor (/ (math.log raw) (math.log 10))))]
    (accumulate [found nil _ f (ipairs [1 2 5 10]) &until found]
      (when (>= (* f mag) (* raw 0.999999)) (* f mag)))))

(fn ticks [m axis min-gap]
  "Teilstriche einer Achse (:time oder :value) im Bild: Liste von Werten und der Abstand."
  (let [time? (= axis :time)
        per (if time? m.tz m.vz)
        step (nice-step per min-gap)
        first (if time? m.t0 (v-of m m.h))
        last (if time? (t-of m m.w) m.v0)
        out []]
    (for [i (math.ceil (/ first step)) (math.floor (/ last step))]
      (table.insert out (* i step)))
    (values out step)))

;;; Griffe

(fn handles-of [m curve index]
  "Griffe eines Schlüssels: Lage des Schlüssels und der Griffe links und rechts (nil, wo die Seite nicht wirkt: nur an
  Abschnitten mit smooth)."
  (let [k (. curve.keys index)
        before (. curve.keys (- index 1))
        kx (x-of m k.at)
        ky (y-of m k.value)
        point (fn [slope sign]
                (let [dx m.tz
                      dy (- (* slope m.vz))
                      len (math.sqrt (+ (* dx dx) (* dy dy)))
                      f (/ (* sign m.handle-length) (math.max len 1e-12))]
                  (values (+ kx (* dx f)) (+ ky (* dy f)))))]
    (var ix nil) (var iy nil) (var ox nil) (var oy nil)
    (when (and before (= before.ease :smooth))
      (set (ix iy) (point (keyframes.in-slope k 1) -1)))
    (when (and (< index (length curve.keys)) (= k.ease :smooth))
      (set (ox oy) (point (keyframes.out-slope k 1) 1)))
    (values kx ky ix iy ox oy)))

;;; Auswahl

(fn selected? [m curve k]
  "Ob ein Schlüssel der Kurve gewählt ist."
  (= true (. m.sel (sel-key curve.id k.at))))

(fn select-keys [m list mode]
  "list: [[Kurve Index] …]; mode :only (ersetzt), :add, :toggle. Liefert true bei einer Änderung."
  (let [before (accumulate [n 0 _ (pairs m.sel)] (+ n 1))]
    (when (= mode :only) (set m.sel {}))
    (each [_ [curve index] (ipairs list)]
      (let [k (. curve.keys index)]
        (when (and k (key-editable? curve k))
          (let [key (sel-key curve.id k.at)]
            (if (= mode :toggle) (tset m.sel key (if (. m.sel key) nil true))
                (tset m.sel key true))))))
    (or (= mode :toggle) (not= before (accumulate [n 0 _ (pairs m.sel)] (+ n 1))) (> (length list) 0) (= mode :only))))

(fn select-rect [m x0 y0 x1 y1 mode]
  "Wählt die Schlüssel im Rechteck (Lagen der Kurvenfläche); mode :only, :add oder :toggle."
  (let [left (math.min x0 x1) right (math.max x0 x1) top (math.min y0 y1) bottom (math.max y0 y1)
        list []]
    (each [_ curve (ipairs m.curves)]
      (each [index k (ipairs curve.keys)]
        (let [x (x-of m k.at) y (y-of m k.value)]
          (when (and (>= x left) (<= x right) (>= y top) (<= y bottom))
            (table.insert list [curve index])))))
    (select-keys m list mode)))

(fn select-curve [m id mode]
  "Wählt alle Schlüssel einer Kurve (Klick auf ihren Namen, wie Unity)."
  (let [curve (. m.by-id id)]
    (when curve
      (select-keys m (icollect [index _ (ipairs curve.keys)] [curve index]) mode))))

(fn select-all [m]
  "Wählt alle Schlüssel aller Kurven."
  (select-keys m (let [out []]
                   (each [_ curve (ipairs m.curves)]
                     (each [index _ (ipairs curve.keys)] (table.insert out [curve index])))
                   out)
               :only))

(fn clear [m]
  "Wählt alles ab."
  (set m.sel {}) m)

(fn selection-list [m]
  "Gewählte Schlüssel in der Folge der Kurven: [{:curve :index :at :value}]."
  (let [out []]
    (each [_ curve (ipairs m.curves)]
      (each [index k (ipairs curve.keys)]
        (when (and (selected? m curve k) (key-editable? curve k))
          (table.insert out {:curve curve.id : index :at k.at :value k.value}))))
    out))

(fn common [m field fallback]
  "Gemeinsamer Wert eines Felds der gewählten Schlüssel (tangent, ease) oder nil, wenn er abweicht oder nichts gewählt
  ist; fallback für fehlende Werte (auto, smooth)."
  (var seen nil)
  (var mixed false)
  (each [_ curve (ipairs m.curves)]
    (each [_ k (ipairs curve.keys)]
      (when (selected? m curve k)
        (let [value (or (. k field) fallback)]
          (if (= seen nil) (set seen value) (not= seen value) (set mixed true))))))
  (when (not mixed) seen))

;;; Treffer

(fn hit [m x y radius no-handles]
  "Was unter (x, y) liegt: {:kind :handle :curve :index :side} (Griffe gewählter Schlüssel zuerst), {:kind :key :curve
  :index}, {:kind :curve :curve :t :value} oder nil. Bei mehreren Schlüsseln gilt der nächste. no-handles: Griffe zählen nicht
  (Fenster ohne Tangenten oder nur zum Ansehen; sie sind dort unsichtbar)."
  (let [r2 (* radius radius)]
    (var best nil)
    (var best-d r2)
    (each [_ curve (ipairs m.curves)]
      (when (and curve.editable (not no-handles))
        (each [index k (ipairs curve.keys)]
          (when (and (selected? m curve k) (key-editable? curve k))
            (let [(_ _ ix iy ox oy) (handles-of m curve index)]
              (each [_ [hx hy side] (ipairs [[ix iy :in] [ox oy :out]])]
                (when hx
                  (let [d (+ (* (- hx x) (- hx x)) (* (- hy y) (- hy y)))]
                    (when (<= d best-d)
                      (set best-d d)
                      (set best {:kind :handle :curve curve.id : index : side}))))))))))
    (when (not best)
      (each [_ curve (ipairs m.curves)]
        (each [index k (ipairs curve.keys)]
          (when (key-editable? curve k)
            (let [dx (- (x-of m k.at) x)
                  dy (- (y-of m k.value) y)
                  d (+ (* dx dx) (* dy dy))]
              (when (<= d best-d)
                (set best-d d)
                (set best {:kind :key :curve curve.id : index})))))))
    (when (not best)
      (let [t (t-of m x)]
        (var nearest radius)
        (each [_ curve (ipairs m.curves)]
          (let [v (sample curve t)]
            (when v
              (let [d (math.abs (- (y-of m v) y))]
                (when (<= d nearest)
                  (set nearest d)
                  (set best {:kind :curve :curve curve.id : t :value v}))))))))
    best))

;;; Züge an Schlüsseln

(fn begin-move [m]
  "Beginnt den Zug der gewählten Schlüssel (nur Kurven mit :editable). Geschwister derselben Gruppe und Zeit ziehen in
  der Zeit mit, wenn sie bearbeitbar sind (ein gesperrter Geschwisterschlüssel, etwa geerbt in einer zusammengelegten
  Kurve, bleibt auch in der Vorschau stehen). Liefert false ohne bewegliche Auswahl."
  (let [moving []
        times {}]
    (each [_ curve (ipairs m.curves)]
      (when curve.editable
        (each [index k (ipairs curve.keys)]
          (when (and (selected? m curve k) (key-editable? curve k))
            (table.insert moving {:curve curve :index index :at k.at :value k.value :moving true})
            (when curve.group (tset times (.. curve.group "\t" (code k.at)) true))))))
    (when (> (length moving) 0)
      (let [followers []]
        (each [_ curve (ipairs m.curves)]
          (when (and curve.group curve.editable)
            (each [index k (ipairs curve.keys)]
              (when (and (not (selected? m curve k)) (key-editable? curve k)
                         (. times (.. curve.group "\t" (code k.at))))
                (table.insert followers {:curve curve :index index :at k.at :value k.value})))))
        (var lowest math.huge)
        (each [_ item (ipairs moving)] (set lowest (math.min lowest item.at)))
        (set m.drag {:kind :keys : moving : followers :dt 0 :dv 0 : lowest :preview {}})
        true))))

(fn rebuild-preview [m]
  "Kurven mit verschobenen Schlüsseln für die Zeichnung (je betroffene Kurve eine neu gerechnete Kopie)."
  (let [d m.drag
        changed {}]
    (each [_ list (ipairs [d.moving d.followers])]
      (each [_ item (ipairs list)]
        (let [entry (or (. changed item.curve.id) {:curve item.curve :moves {}})]
          (tset entry.moves item.index item)
          (tset changed item.curve.id entry))))
    (set d.preview {})
    (each [id entry (pairs changed)]
      (let [keys (icollect [index k (ipairs entry.curve.keys)]
                   (let [item (. entry.moves index)
                         copy (copy-key k index)]
                     (when item
                       (set copy.at (+ item.at d.dt))
                       (when item.moving (set copy.value (+ item.value d.dv))))
                     copy))]
        (tset d.preview id (prepare-curve {:id id :editable true} keys))))))

(fn move-to [m dx dy snap axis]
  "Zug um dx, dy Einheiten der Oberfläche seit dem Druck. snap: Zeit in ganzen Bildern (gemeinsamer Versatz wie Blender:
  Schlüssel auf Bildern bleiben dort); axis :time oder :value hält die andere Achse fest (Umschalt im Zug, Unity)."
  (let [d m.drag]
    (when (and d (= d.kind :keys))
      (var dt (if (= axis :value) 0 (/ dx m.tz)))
      (when (and snap (> m.fps 0)) (set dt (/ (math.floor (+ (* dt m.fps) 0.5)) m.fps)))
      ;; Keiner rückt vor 0.
      (when (< (+ d.lowest dt) 0) (set dt (- d.lowest)))
      (set d.dt dt)
      (set d.dv (if (= axis :time) 0 (- (/ dy m.vz))))
      (rebuild-preview m)
      true)))

(fn end-move [m]
  "Ende des Zugs: Liste der Verschiebungen [{:curve :index :from :to :value-from :value}] (nur die gewählten; die
  Geschwister folgen beim Aufrufer über die Zeile) oder nil ohne Wirkung. Die Auswahl folgt den neuen Zeiten."
  (let [d m.drag]
    (set m.drag nil)
    (when (and d (= d.kind :keys) (or (not= d.dt 0) (not= d.dv 0)))
      (let [moves (icollect [_ item (ipairs d.moving)]
                    {:curve item.curve.id :index item.index :from item.at :to (+ item.at d.dt)
                     :value-from item.value :value (+ item.value d.dv)})]
        ;; Die Auswahl folgt erst dem neuen Stand (set-data): Lehnt der Aufrufer ab, bleibt sie, wo sie war (sonst
        ;; wählte ein abgelehnter Zug auf einen Nachbarn diesen).
        (set m.pending moves)
        moves))))

(fn cancel-drag [m]
  "Bricht einen Zug ab (die Vorschau entfällt)."
  (set m.drag nil) m)

;;; Züge an Griffen

(fn effective [curve index]
  "Steigungen links und rechts eines Schlüssels, wie die Kurve sie rechnet."
  (let [k (. curve.keys index)]
    (values (keyframes.in-slope k 1) (keyframes.out-slope k 1))))

(fn begin-handle [m id index side]
  "Fasst den Griff side (:in oder :out) des Schlüssels index der Kurve id; false ohne bearbeitbare Kurve oder Schlüssel
  (geerbte Schlüssel einer zusammengelegten Kurve sind nur zum Ansehen)."
  (let [curve (. m.by-id id)
        k (and curve (. curve.keys index))]
    (when (and curve k (key-editable? curve k))
      (set m.drag {:kind :handle : curve : index : side :change nil :preview {}})
      true)))

(fn handle-to [m x y]
  "Griff an (x, y): Steigung aus der Richtung vom Schlüssel. Ein gebrochener Schlüssel ändert nur diese Seite, jeder
  andere wird frei (beide Seiten in einer Linie, wie Unity und Blender beim Ziehen eines automatischen Griffs)."
  (let [d m.drag]
    (when (and d (= d.kind :handle))
      (let [curve d.curve
            k (. curve.keys d.index)
            kx (x-of m k.at)
            ky (y-of m k.value)
            raw (- x kx)
            ;; Ein Griff bleibt auf seiner Seite (mindestens eine Einheit), sonst kippte die Steigung.
            dx (if (= d.side :out) (math.max 1 raw) (math.min -1 raw))
            slope (- (/ (/ (- y ky) m.vz) (/ dx m.tz)))
            (in out) (effective curve d.index)
            change (if (= k.tangent :broken)
                       {:tangent :broken :in (if (= d.side :in) slope in) :out (if (= d.side :out) slope out)}
                       {:tangent :free :slope slope})
            keys (icollect [i other (ipairs curve.keys)]
                   (let [copy (copy-key other i)]
                     (when (= i d.index)
                       (set copy.tangent change.tangent)
                       (set copy.slope change.slope)
                       (set copy.in change.in)
                       (set copy.out change.out))
                     copy))]
        (set change.curve curve.id)
        (set change.index d.index)
        (set change.at k.at)
        (set d.change change)
        (set d.preview {curve.id (prepare-curve {:id curve.id :editable true} keys)})
        true))))

(fn end-handle [m]
  "Ende des Griffzugs: die Änderung {:curve :index :at :tangent :slope :in :out} oder nil."
  (let [d m.drag]
    (set m.drag nil)
    (and d (= d.kind :handle) d.change)))

;;; Art der Tangente und Interpolation

(fn tangent-changes [m mode]
  "Wechsel der Tangentenart der gewählten Schlüssel (Kurven mit :editable): Liste [{:curve :index :at :tangent :slope :in
  :out}]. free übernimmt die Steigung rechts, broken beide Seiten, wie die Kurve sie jetzt rechnet (das Bild bleibt)."
  (let [out []]
    (each [_ curve (ipairs m.curves)]
      (when curve.editable
        (each [index k (ipairs curve.keys)]
          (when (and (selected? m curve k) (key-editable? curve k))
            (let [(in o) (effective curve index)
                  last? (= index (length curve.keys))]
              (table.insert out {:curve curve.id : index :at k.at :tangent mode
                                 :slope (when (= mode :free) (if last? in o))
                                 :in (when (= mode :broken) in) :out (when (= mode :broken) o)}))))))
    out))

(fn ease-changes [m ease]
  "Interpolation des Abschnitts nach jedem gewählten Schlüssel: Liste [{:curve :index :at :ease}]."
  (let [out []]
    (each [_ curve (ipairs m.curves)]
      (when curve.editable
        (each [index k (ipairs curve.keys)]
          (when (and (selected? m curve k) (key-editable? curve k))
            (table.insert out {:curve curve.id : index :at k.at : ease})))))
    out))

(fn shown [m curve]
  "Die Kurve, wie sie gezeichnet wird (im Zug die Vorschau)."
  (or (and m.drag (. m.drag.preview curve.id)) curve))

(fn snap-time [m t]
  "Zeit auf das nächste Bild gerundet."
  (if (> m.fps 0) (/ (math.floor (+ (* t m.fps) 0.5)) m.fps) t))

{: new : set-data : set-size : x-of : t-of : y-of : v-of : sample : extent : frame : zoom-at : pan-by : nice-step : ticks
 : handles-of : selected? : select-keys : select-rect : select-curve : select-all : clear : selection-list : common
 : hit : begin-move : move-to : end-move : cancel-drag : begin-handle : handle-to : end-handle : effective
 : tangent-changes : ease-changes : shown : snap-time : sel-key : code}
