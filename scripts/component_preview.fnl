;; Vorschau einer Komponente in der Szenenansicht des Editors: Formen aus Linien, abgeleitet aus den Feldern. Eine
;; Komponente beschreibt ihre Vorschau als Liste fester Werte; die
;; Spielkomponente im Kopf ihrer Form (component Name … :preview [{:shape "sphere" :radius "reach"}] [feld …]), die
;; Komponenten der Engine hier in ENGINE. Der Editor liest beides, ohne Skripte auszuführen, und zeichnet die gewählte
;; Entity über die Debug-Linien der Engine (draw-line, draw-box, draw-sphere, draw-point); dieser Teil rechnet nur und
;; braucht keine Engine.
;;
;; Formen (Felder nennen ein Feld derselben Komponente; :when und :both sind Bedingungen, siehe holds?):
;;   {:shape "capsule" :radius "r" :height "h" :origin "feet"|"center" :settle true}  stehende Kapsel;
;;                                         settle: auf den Boden darunter wie npcs (place.ground), mit
;;                                         einer Lotlinie von der Lage der Datei; die übrigen Formen gelten dann dort;
;;                                         :facing true: ein kurzer Pfeil in halber Höhe in Blickrichtung (die
;;                                         Vorderseite +z der Entity, nur die Richtung um die Hochachse wie
;;                                         controllers.upright; Npc und PlayerFigure)
;;   {:shape "sphere" :radius "r"}         Drahtkugel um die Lage
;;   {:shape "circle" :radius "r"}         Kreis am Boden um die Lage (48 Strecken)
;;   {:shape "move" :offset ["dx" "dy" "dz"]}   Strecke mit Pfeil zur Endlage (in den Achsen der Entity) und der
;;                                         Rahmen dort
;;   {:shape "swing" :angle "a" :hinge ["hx" "hz"] :both Bedingung}   Bogen der äußeren Kante einer Drehtür um die
;;                                         Angel, das offene Blatt als Rahmen; mit :both und Angel neben der Mitte
;;                                         (hx ≠ 0, wie movers.sense-for) auch zur anderen Seite, gestrichelt und blasser
;;   {:shape "target" :entity "goal"}      Linie zum Ort der genannten Entity, Punkt dort
;;   {:shape "route" :entities "waypoints" :loop "loop"}   Linien durch die genannten Orte (Text mit Kennungen und
;;                                         Komma, oder ein Feld der Art list mit items "entity")
;;   {:shape "frame"}                      Rahmen der Entity als zwölf Kanten und acht Eckpunkte (Hülle einer Zone);
;;                                         kein Feld, folgt Größe und Drehung der Entity
;;   {:shape "hull"}                       wie frame, aber achsenparallel (die Drehung zählt nicht): die Hülle, wie
;;                                         scene_bindings sie für eine Reflexionsprobe bindet
;;   {:shape "area"}                       Bereich eines Wegnetzes: Quadrat aus der längeren waagerechten Seite des
;;                                         Rahmens, so hoch wie er (nur Engine: navigation); mit place.secondary (eine
;;                                         weitere Marke, die das Spiel übergeht) blass und ohne Zellen
;;   {:shape "cells"}                      begehbare Zellen des Wegnetzes (nur Engine: der Editor baut das Netz)
;; Jede Form nimmt :color [r g b] (linear) und :when.
;;
;;   (preview.spec-of name schema)                 ; Liste der Formen oder nil
;;   (preview.problem preview by-name)             ; nil oder der Grund, warum eine Angabe nicht gilt (nur der Editor
;;                                                 ; prüft; das Spiel legt die Angabe ungeprüft ab)
;;   (preview.draw spec value place resolve emit)  ; ruft emit je Strecke, Rahmen, Kugel, Punkt; liefert unbekannte
;;                                                 ; Kennungen (resolve: Ort, nil für unbekannt, false für noch nicht da)
;;
;; Ohne Tabellen je Aufruf außer der Liste unbekannter Kennungen (nur wenn es welche gibt).

;; Farben je Bedeutung aus den Tönen des Editors (neun Töne im Abstand von rund 40 Grad, keiner am Bernstein des Akzents, der der Auswahl gehört), linear: Körper violett (wie
;; Verhalten), Reichweite türkis, Ferne rosa (wie Klang), Wege rosarot (wie Szene), Fahrt lachs (wie Modell), Bereich
;; des Netzes grau (wie Marke). Kein Ton gleicht dem gelben Auswahlrahmen oder den roten, grünen, blauen Achsen des Griffs.
(fn linear [hex]
  (let [channel (fn [c] (let [v (/ c 255)] (if (<= v 0.04045) (/ v 12.92) (^ (/ (+ v 0.055) 1.055) 2.4))))]
    [(channel (math.floor (/ hex 65536))) (channel (% (math.floor (/ hex 256)) 256)) (channel (% hex 256))]))
(local BODY (linear 0xa58ff0))
(local REACH (linear 0x5fc4b8))
(local FAR (linear 0xd08fe0))
(local PATH (linear 0xe88fb0))
(local MOTION (linear 0xe0806a))
(local NET (linear 0xbcbcaa))

(local ENGINE
  {:audio [{:shape "sphere" :radius "near" :color REACH :when {:field "spatial" :values [true]}}
           {:shape "sphere" :radius "far" :color FAR :when {:field "spatial" :values [true]}}]
   :navigation [{:shape "area" :color NET} {:shape "cells"}]
   ;; Die Hülle der Reflexionsprobe ist der Rahmen der Entity (Lage ± halbe Größe mal Skalierung), achsenparallel wie
   ;; die Bindung; ein gedrehter Kasten zeigte eine andere Hülle als die gebundene.
   :reflection-probe [{:shape "hull"}]})

;; Welche Felder eine Form nennt und welcher Art sie sein müssen.
(local NUMBER {:number true :integer true :angle true})
(local SHAPES {:capsule {:radius NUMBER :height NUMBER}
               :sphere {:radius NUMBER}
               :circle {:radius NUMBER}
               :frame {}
               :hull {}
               :move {:offset NUMBER}
               :swing {:angle NUMBER :hinge NUMBER}
               :target {:entity {:entity true :text true}}
               :route {:entities {:text true :entity true :list true} :loop {:boolean true}}})
(local ORIGINS {:feet true :center true})
(local SEGMENTS 48)

(fn condition-problem [condition by-name]
  (if (and (= (type condition) :table) (= (type condition.field) :string))
      (if (not (. by-name condition.field)) (.. "Bedingung nennt das Feld " condition.field ", das es nicht gibt")
          (not (and (= (type condition.values) :table) (> (length condition.values) 0)))
          (.. "Bedingung an " condition.field ": values ist eine Liste von Werten")
          nil)
      (= (type condition) :table)
      (accumulate [why nil _ inner (ipairs condition) &until why]
        (if (and (= (type inner) :table) (= (type inner.field) :string))
            (condition-problem inner by-name)
            "eine Bedingung ist {:field \"name\" :values [...]} oder eine Liste davon"))
      "eine Bedingung ist {:field \"name\" :values [...]} oder eine Liste davon"))

(fn shape-problem [item by-name]
  (let [shape (and (= (type item) :table) item.shape)
        wanted (. SHAPES (tostring shape))]
    (if (not= (type item) :table) "jede Form ist eine Tabelle {:shape …}"
        (or (= shape "area") (= shape "cells")) (.. "Form " shape " gibt es nur für Komponenten der Engine")
        (not wanted) (.. "unbekannte Form " (tostring shape))
        (or (accumulate [why nil key kinds (pairs wanted) &until why]
              (let [given (. item key)
                    names (if (= (type given) :table) given [given])]
                (if (= given nil)
                    (when (not= key :loop) (.. shape ": " key " fehlt"))
                    (accumulate [inner nil _ name (ipairs names) &until inner]
                      (let [field (. by-name name)]
                        (if (not field) (.. shape "." key ": Feld " (tostring name) " gibt es nicht")
                            (not (. kinds field.type)) (.. shape "." key ": Feld " name " hat die Art " field.type)
                            (and (= field.type :list) (not= field.items "entity"))
                            (.. shape "." key ": Feld " name " ist eine Liste ohne items \"entity\"")
                            nil))))))
            (when (and item.origin (not (. ORIGINS item.origin))) "capsule.origin ist feet oder center")
            (when (and (not= item.facing nil) (not= (type item.facing) :boolean)) "capsule.facing ist true oder false")
            (and item.when (condition-problem item.when by-name))
            (and item.both (condition-problem item.both by-name))
            (when (and item.color (not (and (= (type item.color) :table) (= (length item.color) 3))))
              "color ist eine Liste aus drei Zahlen")))))

(fn problem [preview by-name]
  "Warum die Angabe :preview einer Spielkomponente nicht gilt (nil, wenn sie gilt); by-name: Felder nach Namen."
  (if (= preview nil) nil
      (or (not= (type preview) :table) (= (. preview 1) nil)) "preview ist eine Liste von Formen in eckigen Klammern"
      (accumulate [why nil index item (ipairs preview) &until why]
        (let [reason (shape-problem item by-name)]
          (when reason (.. "preview " index ": " reason))))))

(fn spec-of [name schema]
  "Die Formen der Komponente: die der Engine aus ENGINE, sonst die Angabe :preview ihres Schemas, sonst nil."
  (or (. ENGINE name) (and schema schema.preview)))

(fn holds? [condition value]
  "Ob die Bedingung gilt: {:field :values} trifft, wenn der Wert des Felds einer der values ist; eine Liste von
  Bedingungen gilt, wenn alle gelten; ohne Bedingung immer."
  (if (= condition nil) true
      condition.field
      (let [actual (value condition.field)]
        (accumulate [found false _ wanted (ipairs condition.values) &until found] (= actual wanted)))
      (accumulate [all true _ inner (ipairs condition) &until (not all)] (holds? inner value))))

(fn color-of [item fallback]
  (let [c (or item.color fallback)] (values (. c 1) (. c 2) (. c 3))))

(fn turn [yaw x z]
  "Ein Vektor in den Achsen der Entity (um yaw gedreht, wie rotation-y der Engine) in Weltachsen."
  (let [c (math.cos yaw) s (math.sin yaw)]
    (values (+ (* c x) (* s z)) (+ (- (* s x)) (* c z)))))

(fn shape-shift [place]
  "Wo die Mitte der Form vom Ort aus liegt, in Weltachsen (place.offset: Formversatz in den Achsen der Entity, mit der
  Hochachse gedreht wie die Körperwelt): bei einem Modell mit dem Ursprung neben der Mitte. 0 0 0 ohne Angabe."
  (let [o place.offset]
    (if o
        (let [(dx dz) (turn (or place.yaw 0) (. o 1) (. o 3))] (values dx (. o 2) dz))
        (values 0 0 0))))

(fn ring [emit x y z radius count r g b]
  (for [i 0 (- count 1)]
    (let [a (/ (* 2 math.pi i) count)
          c (/ (* 2 math.pi (+ i 1)) count)]
      (emit :line (+ x (* radius (math.cos a))) y (+ z (* radius (math.sin a)))
            (+ x (* radius (math.cos c))) y (+ z (* radius (math.sin c))) r g b))))

(fn arc [emit x y z radius along-x from to count r g b]
  "Halbkreis in der senkrechten Ebene entlang x (along-x) oder z, Winkel von from bis to (0 waagerecht, π/2 oben)."
  (for [i 0 (- count 1)]
    (let [a (+ from (* (- to from) (/ i count)))
          c (+ from (* (- to from) (/ (+ i 1) count)))
          (ha va) (values (* radius (math.cos a)) (* radius (math.sin a)))
          (hc vc) (values (* radius (math.cos c)) (* radius (math.sin c)))]
      (if along-x
          (emit :line (+ x ha) (+ y va) z (+ x hc) (+ y vc) z r g b)
          (emit :line x (+ y va) (+ z ha) x (+ y vc) (+ z hc) r g b)))))

(fn arrow [emit ax ay az bx by bz r g b]
  "Strecke von a nach b mit zwei Strichen der Spitze (ein Fünftel lang, höchstens 0,4)."
  (emit :line ax ay az bx by bz r g b)
  (let [dx (- bx ax) dy (- by ay) dz (- bz az)
        span (math.sqrt (+ (* dx dx) (* dy dy) (* dz dz)))]
    (when (> span 1e-6)
      (let [head (math.min 0.4 (* 0.2 span))
            ux (/ dx span) uy (/ dy span) uz (/ dz span)
            ;; Quer zur Strecke: waagerecht, bei senkrechter Strecke entlang x.
            flat (math.sqrt (+ (* ux ux) (* uz uz)))
            (sx sz) (if (> flat 1e-3) (values (/ (- uz) flat) (/ ux flat)) (values 1 0))]
        (each [_ side (ipairs [1 -1])]
          (emit :line bx by bz
                (+ bx (* head (- (* side 0.5 sx) ux))) (- by (* head uy)) (+ bz (* head (- (* side 0.5 sz) uz)))
                r g b))))))

(fn facing [place]
  "Waagerechte Blickrichtung der Entity (x z, Länge 1): wohin ihre Vorderseite (+z) nach der ganzen Drehung zeigt, wie
  controllers.upright (Spalte z: Gier, Nick, Roll; ein Nick über 90 Grad kehrt sie um). Steht +z senkrecht, gilt die
  Gier allein (wie upright)."
  (let [yaw (or place.yaw 0)
        cx (math.cos (or place.pitch 0))
        sign (if (< cx -1e-6) -1 1)]
    (values (* sign (math.sin yaw)) (* sign (math.cos yaw)))))

(fn capsule-size [item value place]
  "Halbmesser und Höhe der Kapsel aus den Feldern, mal der Größe der Entity (place.size, geometrisches Mittel ihrer
  Skalierung; 7.1 von components-uniform: wie PlayerFigure und Npc im Spiel)."
  (let [size (or place.size 1)
        radius (math.max 0 (or (tonumber (value item.radius)) 0))]
    (values (* size radius) (* size (math.max (or (tonumber (value item.height)) 0) (* 2 radius))))))

(fn capsule [emit item value place]
  (let [(radius height) (capsule-size item value place)
        origin (or item.origin "feet")
        feet (if (= origin "feet") place.y (- place.y (* 0.5 height)))
        low (+ feet radius)
        high (- (+ feet height) radius)
        (r g b) (color-of item BODY)
        {: x : z} place]
    (when (> radius 0)
      (ring emit x low z radius 16 r g b)
      (ring emit x high z radius 16 r g b)
      (each [_ [dx dz] (ipairs [[radius 0] [(- radius) 0] [0 radius] [0 (- radius)]])]
        (emit :line (+ x dx) low (+ z dz) (+ x dx) high (+ z dz) r g b))
      (arc emit x high z radius true 0 math.pi 8 r g b)
      (arc emit x high z radius false 0 math.pi 8 r g b)
      (arc emit x low z radius true math.pi (* 2 math.pi) 8 r g b)
      (arc emit x low z radius false math.pi (* 2 math.pi) 8 r g b)
      (when item.facing
        (let [(dx dz) (facing place)
              mid (+ feet (* 0.5 height))
              reach (+ radius 0.5)]
          (arrow emit (+ x (* radius dx)) mid (+ z (* radius dz)) (+ x (* reach dx)) mid (+ z (* reach dz)) r g b))))))

(fn move [emit item value place]
  (let [[fx fy fz] item.offset
        (ox oz) (turn place.yaw (or (tonumber (value fx)) 0) (or (tonumber (value fz)) 0))
        oy (or (tonumber (value fy)) 0)
        (r g b) (color-of item MOTION)
        [hx hy hz] place.half
        ;; Strecke und Rahmen gehören zur Form: um die Mitte des Modells (Formversatz), ohne ihn um den Ort.
        (sx sy sz) (shape-shift place)
        x (+ place.x sx) y (+ place.y sy) z (+ place.z sz)]
    (when (> (+ (math.abs ox) (math.abs oy) (math.abs oz)) 0)
      (arrow emit x y z (+ x ox) (+ y oy) (+ z oz) r g b)
      ;; Die Fahrt verschiebt nur: der Rahmen behält die ganze Drehung der Entity (Neigung um x und z eingeschlossen).
      (emit :box (+ x ox) (+ y oy) (+ z oz) hx hy hz place.yaw r g b (or place.pitch 0) (or place.roll 0)))))

(fn swing-side [emit place pivot-x pivot-z hx hz angle far-x dashed r g b]
  "Bogen der äußeren Kante, Linie Angel–Kante und das offene Blatt für einen Schwenk um angle (Bogenmaß). Ein Punkt q
  des Blatts (in den Achsen der Entity) liegt nach dem Schwenk bei Angel + Drehung(yaw + angle)·(q − Angel), wie
  movers.advance die Mitte setzt; die äußere Kante ist q = (far-x, 0). dashed: nur jede zweite Teilstrecke."
  (let [{: yaw : half} place
        ;; Das Blatt liegt um die Mitte der Form (Formversatz, Achsen der Entity), die Angel zählt vom Ort.
        o place.offset
        ox (if o (. o 1) 0)
        oz (if o (. o 3) 0)
        y (if o (+ place.y (. o 2)) place.y)
        steps 24
        (kx kz) (values (- far-x hx) (- oz hz))]
    (for [i 0 (- steps 1)]
      (when (or (not dashed) (= 0 (% i 2)))
        (let [(ax az) (turn (+ yaw (* angle (/ i steps))) kx kz)
              (bx bz) (turn (+ yaw (* angle (/ (+ i 1) steps))) kx kz)]
          (emit :line (+ pivot-x ax) y (+ pivot-z az) (+ pivot-x bx) y (+ pivot-z bz) r g b))))
    (let [open (+ yaw angle)
          (ex ez) (turn open kx kz)
          (cx cz) (turn open (- ox hx) (- oz hz))]
      (emit :line pivot-x y pivot-z (+ pivot-x ex) y (+ pivot-z ez) r g b)
      ;; movers.advance setzt nur die Drehung um die Hochachse: Neigung um x und z bleibt.
      (emit :box (+ pivot-x cx) y (+ pivot-z cz) (. half 1) (. half 2) (. half 3) open r g b
            (or place.pitch 0) (or place.roll 0)))))

(fn swing [emit item value place]
  (let [degrees (or (tonumber (value item.angle)) 0)
        [hx-name hz-name] item.hinge
        hx (or (tonumber (value hx-name)) 0)
        hz (or (tonumber (value hz-name)) 0)
        (px pz) (turn place.yaw hx hz)
        pivot-x (+ place.x px)
        pivot-z (+ place.z pz)
        ;; Angel von der Mitte des Blatts aus (Formversatz; wie movers.lever-x).
        ox (if place.offset (. place.offset 1) 0)
        lever (- hx ox)
        ;; Die äußere Kante liegt am Ende des Blatts, das der Angel gegenüberliegt.
        far-x (+ ox (if (< lever 0) (. place.half 1) (- (. place.half 1))))
        (r g b) (color-of item MOTION)]
    (when (not= degrees 0)
      ;; Auf der Höhe des Blatts (mit Formversatz seine Mitte), wo auch Bogen und Linie liegen.
      (emit :point pivot-x (if place.offset (+ place.y (. place.offset 2)) place.y) pivot-z 0.25 r g b)
      (swing-side emit place pivot-x pivot-z hx hz (math.rad degrees) far-x false r g b)
      ;; Die Seite wechselt im Spiel nur mit einer Angel neben der Mitte (movers.sense-for, hinge-x ≠ 0).
      (when (and item.both (not= lever 0) (holds? item.both value))
        (swing-side emit place pivot-x pivot-z hx hz (- (math.rad degrees)) far-x true
                    (* r 0.45) (* g 0.45) (* b 0.45))))))

(fn note [unknown text]
  (let [list (or unknown [])] (table.insert list text) list))

(fn target [emit item value place resolve unknown]
  (let [key (value item.entity)
        (r g b) (color-of item PATH)]
    (if (or (= key nil) (= key "")) unknown
        (let [(gx gy gz) (resolve key)]
          ;; nil: die Kennung gibt es nicht; false: es gibt sie, aber sie steht noch nicht (nichts zu zeichnen).
          (if gx
              (do
                (emit :line place.x (+ place.y 0.1) place.z gx (+ gy 0.1) gz r g b)
                (emit :point gx (+ gy 0.1) gz 0.4 r g b)
                unknown)
              (= gx nil) (note unknown (.. item.entity "=" key))
              unknown)))))

(fn route [emit item value place resolve unknown]
  (let [(r g b) (color-of item PATH)]
    (var list unknown)
    (var (fx fy fz) (values place.x place.y place.z))
    (var (sx sy sz) nil)
    (var stops [])
    (let [given (value item.entities)]
      ;; Eine Liste (Feldart list, items "entity") der Reihe nach, ein Text mit Komma; Leerraum und leere Einträge zählen nicht.
      (if (= (type given) :table)
          (each [_ stop (ipairs given)]
            (let [text (: (tostring stop) :match "^%s*(.-)%s*$")]
              (when (not= text "") (table.insert stops text))))
          (each [stop (string.gmatch (tostring (or given "")) "[^,%s]+")]
            (table.insert stops stop))))
    (each [_ stop (ipairs stops)]
      (let [(px py pz) (resolve stop)]
        (if px
            (do
              (emit :line fx (+ fy 0.1) fz px (+ py 0.1) pz r g b)
              (emit :point px (+ py 0.1) pz 0.3 r g b)
              (when (not sx) (set (sx sy sz) (values px py pz)))
              (set (fx fy fz) (values px py pz)))
            (when (= px nil) (set list (note list (.. item.entities " " stop)))))))
    (when (and sx item.loop (= (value item.loop) true))
      (emit :line fx (+ fy 0.1) fz sx (+ sy 0.1) sz r g b))
    list))

(fn frame [emit item place aligned]
  "Der Rahmen der Entity: zwölf Kanten und acht Eckpunkte um die Mitte des Modells (Formversatz), mit der ganzen
  Drehung der Entity (Hülle einer Zone). aligned (Form hull, Reflexionsprobe): ohne Drehung, achsenparallel wie
  scene_bindings.probe-records (Mitte, halbe Größe mal |scale|)."
  (let [[hx hy hz] place.half
        (ox oy oz) (shape-shift place)
        x (+ place.x ox) y (+ place.y oy) z (+ place.z oz)
        yaw (if aligned 0 (or place.yaw 0)) pitch (if aligned 0 (or place.pitch 0)) roll (if aligned 0 (or place.roll 0))
        (r g b) (color-of item BODY)
        (cy sy) (values (math.cos yaw) (math.sin yaw))
        (cx sx) (values (math.cos pitch) (math.sin pitch))
        (cz sz) (values (math.cos roll) (math.sin roll))
        corner (fn [u v w]
                 ;; Folge z, x, y wie die Entity (dieselbe Rechnung wie tilted-box in editor_scene_preview).
                 (let [x1 (- (* cz u) (* sz v)) y1 (+ (* sz u) (* cz v)) z1 w
                       y2 (- (* cx y1) (* sx z1)) z2 (+ (* sx y1) (* cx z1))
                       x3 (+ (* cy x1) (* sy z2)) z3 (+ (- (* sy x1)) (* cy z2))]
                   (values (+ x x3) (+ y y2) (+ z z3))))]
    (emit :box x y z hx hy hz yaw r g b pitch roll)
    (each [_ [u v w] (ipairs [[-1 -1 -1] [1 -1 -1] [1 -1 1] [-1 -1 1]
                              [-1 1 -1] [1 1 -1] [1 1 1] [-1 1 1]])]
      (let [(px py pz) (corner (* u hx) (* v hy) (* w hz))]
        (emit :point px py pz 0.2 r g b)))))

(fn area [emit item place]
  "Quader wie scene_navigation.settle: die längere waagerechte Seite als Quadrat, so hoch wie der Rahmen."
  (let [[hx hy hz] place.half
        half (math.max hx hz)
        (r g b) (if place.secondary
                    (let [(r g b) (color-of item NET)] (values (* r 0.35) (* g 0.35) (* b 0.35)))
                    (color-of item NET))
        ;; Um die Mitte des Modells wie scene_navigation.plan (ohne Versatz der Ort).
        (sx sy sz) (shape-shift place)
        x (+ place.x sx) y (+ place.y sy) z (+ place.z sz)
        x0 (- x half) x1 (+ x half) z0 (- z half) z1 (+ z half) y0 (- y hy) y1 (+ y hy)]
    (each [_ yy (ipairs [y0 y1])]
      (emit :line x0 yy z0 x1 yy z0 r g b)
      (emit :line x1 yy z0 x1 yy z1 r g b)
      (emit :line x1 yy z1 x0 yy z1 r g b)
      (emit :line x0 yy z1 x0 yy z0 r g b))
    (each [_ [cx cz] (ipairs [[x0 z0] [x1 z0] [x1 z1] [x0 z1]])]
      (emit :line cx y0 cz cx y1 cz r g b))))

(fn draw [spec value place resolve emit]
  "Zeichnet die Formen spec der gewählten Entity. value: Feldname → Wert (gesetzt, aus der Datei oder Vorgabe);
  place: {:x :y :z :yaw :pitch :roll (Bogenmaß, Drehung der Entity) :half [hx hy hz] (Rahmen mal Skalierung)
  :size (geometrisches Mittel der Skalierung, freiwillig; vergrößert die Kapsel) :offset [ox oy oz] (freiwillig: Mitte des Modells vom Ort aus in den Achsen der Entity, model_bounds.body-offset)
  :model (ob sie ein Modell trägt) :ground (fn [x y z] → Höhe des Bodens oder nil, freiwillig) :secondary};
  resolve: Kennung → x y z oder nil; emit: (emit :line ax ay az bx by bz r g b),
  (:box x y z hx hy hz yaw r g b pitch roll),
  (:sphere x y z radius r g b), (:point x y z size r g b), (:cells). Liefert die Liste unbekannter Kennungen
  (Texte wie „goal=x“) oder nil."
  (var unknown nil)
  ;; NPC: die Kapsel und alles Übrige stehen, wo das Spiel ihn hinstellt (Boden unter der Mitte der Kapsel, höchstens
  ;; 4 m tiefer, wie npcs mit :settle); weicht das ab, eine Lotlinie von der Lage der Datei.
  (each [_ item (ipairs spec)]
    (when (and (= item.shape "capsule") item.settle place.ground (holds? item.when value))
      (let [(_ height) (capsule-size item value place)
            floor (place.ground place.x (+ place.y (* 0.5 height)) place.z)]
        (when (and floor (> (math.abs (- floor place.y)) 1e-3))
          (let [(r g b) (color-of item BODY)]
            (emit :line place.x place.y place.z place.x floor place.z r g b)
            (emit :point place.x place.y place.z 0.2 r g b))
          (set place.y floor)))))
  (each [_ item (ipairs spec)]
    (when (holds? item.when value)
      (case item.shape
        "capsule" (capsule emit item value place)
        "sphere" (let [radius (tonumber (value item.radius))
                       (r g b) (color-of item REACH)]
                   (when (and radius (> radius 0)) (emit :sphere place.x place.y place.z radius r g b)))
        "circle" (let [radius (tonumber (value item.radius))
                       (r g b) (color-of item PATH)]
                   (when (and radius (> radius 0)) (ring emit place.x (+ place.y 0.1) place.z radius SEGMENTS r g b)))
        "frame" (frame emit item place false)
        "hull" (frame emit item place true)
        "move" (move emit item value place)
        "swing" (swing emit item value place)
        "target" (set unknown (target emit item value place resolve unknown))
        "route" (set unknown (route emit item value place resolve unknown))
        "area" (area emit item place)
        "cells" (when (not place.secondary) (emit :cells)))))
  unknown)

(fn colors []
  "Die Farben je Bedeutung (linear, je drei Zahlen): :body :reach :far :path :motion :net (für Drehbücher, die Linien
  einer Bedeutung zählen)."
  {:body BODY :reach REACH :far FAR :path PATH :motion MOTION :net NET})

{: spec-of : problem : holds? : draw : ENGINE : SHAPES : colors}
