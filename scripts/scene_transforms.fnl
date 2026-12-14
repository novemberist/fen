;; Lagen einer Szenendatei für das Umhängen im Editor. Ein Kind soll beim Umhängen sichtbar an seinem Platz
;; bleiben: neue relative Lage = Kehrwert der Weltlage des neuen Elternteils mal bisherige Weltlage. Matrizen wie
;; scene_nodes.fnl (R = Ry Rx Rz, Zerlegen wie math3d.f90). Rein, ohne Engine: Die Weltlagen kommen aus dem Dokument
;; (Kette über parent) oder, wenn der Aufrufer sie kennt, aus den aufgestellten Knoten (`:world-of`), denn Eltern aus
;; einer glb (@Knoten) tragen ihre Lage nicht im Dokument.
;;
;;   (local tf (require :scene_transforms))
;;   (tf.reparent-commands doc.data "laterne" "kiste" {})      ; Befehle oder nil und Grund
;;   (tf.reset-commands doc.data "laterne")                     ; Lage auf den Elternteil (0, 0, 1)
;;
;; Die Befehle laufen als eine Gruppe des Dokumentmodells (ein Schritt der Geschichte). Kann die Lage unter dem neuen
;; Elternteil nicht genau dargestellt werden (ungleichmäßig skaliert und gedreht: Scherung), liefern die Funktionen
;; nil und eine Meldung statt einer still verzerrten Lage.
(local sn (require :scene_nodes))

;; Toleranz des Vergleichs einer zerlegten und wieder zusammengesetzten Matrix (einfache Genauigkeit der Datei).
(local EXACT 1e-4)

(fn rad [degrees] (* degrees (/ math.pi 180)))
(fn deg [radians] (* radians (/ 180 math.pi)))

(fn tidy [value digits]
  "Rundet auf digits Nachkommastellen (wie der Griff: Ort und Größe 6, Winkel 4) über den Text, damit die Datei
  die kürzeste Zahl bekommt (5.732051, nicht 5.732050999999999); -0 wird 0."
  (let [rounded (tonumber (string.format (.. "%." digits "f") value))]
    (if (= rounded 0) 0 rounded)))

(fn triple [value fallback]
  (if (and (= (type value) :table) (= (type (. value 1)) :number) (= (type (. value 2)) :number)
           (= (type (. value 3)) :number))
      [(. value 1) (. value 2) (. value 3)]
      (= (type value) :number) [value value value]
      [(. fallback 1) (. fallback 2) (. fallback 3)]))

(fn block-of [data key] (and key (. data.by-key key)))

(fn parent-key [data key]
  "Kennung des Elternteils im Dokument (Feld parent.entity) oder nil."
  (let [block (block-of data key)
        parent (and block (. block.by-component :parent))]
    (and parent (. parent.values :entity))))

(fn has-parent? [data key]
  "Ob die Entity key einen Elternteil hat: die eine Bedingung für „Eltern lösen“ und „Auf Eltern zurücksetzen“ im Menü
  Szene und im Kontextmenü des Baums. Immer true oder false, nie nil: Ein Menüeintrag mit :enabled nil gilt als
  bedienbar (ui_widgets_menu_model.normalize), sonst wäre der Baum an einer Wurzel bedienbar."
  (and (not= key nil) (not= nil (parent-key data key))))

(fn local-values [data key]
  "Ort, Drehung (Grad) und Größe aus transform des Blocks; Vorgaben, wo nichts steht."
  (let [block (block-of data key)
        component (and block (. block.by-component :transform))
        given (or (and component component.values) {})]
    (values (triple given.position [0 0 0]) (triple given.rotation [0 0 0]) (triple given.scale [1 1 1]))))

(fn local-matrix [data key]
  (let [(p r s) (local-values data key)]
    (sn.matrix-of p [(rad (. r 1)) (rad (. r 2)) (rad (. r 3))] s)))

(fn world-matrix [data key options]
  "Weltlage eines Blocks: aus options.world-of (aufgestellte Knoten), sonst die Kette der Eltern im Dokument."
  (let [given (and options options.world-of (options.world-of key))]
    (if given given
        (do
          (var matrix (local-matrix data key))
          (var current (parent-key data key))
          (var guard 0)
          (while (and current (block-of data current) (< guard 64))
            (set matrix (sn.multiply (local-matrix data current) matrix))
            (set current (parent-key data current))
            (set guard (+ guard 1)))
          matrix))))

(fn close? [m n]
  (var same true)
  (for [index 1 12]
    (let [a (. m index) b (. n index)]
      (when (> (math.abs (- a b)) (* EXACT (math.max 1 (math.abs a) (math.abs b))))
        (set same false))))
  same)

(fn split [matrix]
  "Ort, Drehung (Grad) und Größe einer Matrix, gerundet wie der Griff; nil, wenn sie sich so nicht darstellen lässt."
  (let [(p r s) (sn.decompose matrix)
        position [(tidy (. p 1) 6) (tidy (. p 2) 6) (tidy (. p 3) 6)]
        rotation [(tidy (deg (. r 1)) 4) (tidy (deg (. r 2)) 4) (tidy (deg (. r 3)) 4)]
        scale [(tidy (. s 1) 6) (tidy (. s 2) 6) (tidy (. s 3) 6)]
        again (sn.matrix-of position [(rad (. rotation 1)) (rad (. rotation 2)) (rad (. rotation 3))] scale)]
    (when (close? again matrix)
      (values position rotation scale))))

(fn same-triple? [a b]
  (and (= (. a 1) (. b 1)) (= (. a 2) (. b 2)) (= (. a 3) (. b 3))))

(fn transform-commands [data key position rotation scale]
  "set-field je geänderter Angabe (der Text ändert nur, was sich ändert)."
  (let [(p r s) (local-values data key)
        result []]
    (when (not (same-triple? p position))
      (table.insert result {:do :set-field :entity key :component :transform :field :position :value position}))
    (when (not (same-triple? r rotation))
      (table.insert result {:do :set-field :entity key :component :transform :field :rotation :value rotation}))
    (when (not (same-triple? s scale))
      (table.insert result {:do :set-field :entity key :component :transform :field :scale :value scale}))
    result))

(fn descendant? [data from to]
  "Ob to unter from liegt (Umhängen wäre dann ein Kreis)."
  (var current to)
  (var found false)
  (var guard 0)
  (while (and current (not found) (< guard 256))
    (if (= current from) (set found true) (set current (parent-key data current)))
    (set guard (+ guard 1)))
  found)

(fn reparent-commands [data key target options]
  "Befehle, die key unter target hängen (nil: Eltern lösen) und die Weltlage behalten: set-parent und die geänderten
  Felder von transform. nil und Grund, wenn es nicht geht (Kreis, Scherung, unbekannte Kennung)."
  (let [block (block-of data key)]
    (if (not block) (values nil (.. (tostring key) " steht nicht in der Datei"))
        (= key target) (values nil "derselbe Knoten")
        (and target (descendant? data key target)) (values nil "das Ziel liegt unter dem Knoten")
        (= (parent-key data key) target) (values nil "hängt schon dort")
        (let [world (world-matrix data key options)
              base (if target (world-matrix data target options) [1 0 0 0 1 0 0 0 1 0 0 0])
              wanted (sn.multiply (sn.inverse base) world)
              (position rotation scale) (split wanted)]
          (if (not position)
              (values nil "Die Lage lässt sich unter dem neuen Elternteil nicht genau darstellen (ungleichmäßig skaliert und gedreht); nicht umgehängt.")
              (let [result [{:do :set-parent :entity key :parent target}]]
                (each [_ command (ipairs (transform-commands data key position rotation scale))]
                  (table.insert result command))
                result))))))

(fn reset-commands [data key]
  "Befehle, die die relative Lage auf den Elternteil setzen (Ort 0, Drehung 0, Größe 1); nil und Grund ohne Eltern
  (dann wäre es ein Sprung an den Ursprung der Szene) oder wenn schon alles so steht."
  (if (not (block-of data key)) (values nil (.. (tostring key) " steht nicht in der Datei"))
      (not (parent-key data key)) (values nil "keine Eltern: Auf Eltern zurücksetzen gilt nur für Kinder")
      (let [result (transform-commands data key [0 0 0] [0 0 0] [1 1 1])]
        (if (= (length result) 0) (values nil "steht schon auf den Eltern") result))))

(fn reset-transform-commands [data key]
  "Befehle, die Ort, Drehung und Größe auf die Vorgabe setzen (0, 0, 1); bei einem Kind ist das die Lage auf dem Elternteil.
  nil und Grund, wenn die Entity nicht in der Datei steht oder schon so steht (transform ist Pflicht, es gibt
  kein Entfernen, nur Zurücksetzen)."
  (if (not (block-of data key)) (values nil (.. (tostring key) " steht nicht in der Datei"))
      (let [result (transform-commands data key [0 0 0] [0 0 0] [1 1 1])]
        (if (= (length result) 0) (values nil "steht schon auf den Vorgaben") result))))

{: reparent-commands : reset-commands : reset-transform-commands : world-matrix : local-values : parent-key : has-parent? : descendant? : split}
