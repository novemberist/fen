;; Hinweis (Tooltip). Ein Hinweis ist eine eigene Wurzel ohne Zeiger und ohne Fokus: Er nimmt keine Treffer
;; und keine Tasten, er liegt nur im Bild. Der Kasten wächst mit Text und Kopfzeile (Umbruch durch das native Layout),
;; seine Lage folgt dem sichtbaren Rechteck des Ankers und weicht an den Rändern nach oben beziehungsweise in die
;; Fläche aus (ui_widgets_place). Die Verzögerung führt ui_widgets_basic; dieses Modul baut, misst und stellt hin.
;;
;;   (local hint (require :ui_widgets_hint))
;;   (let [entry (hint.open {:anchor ids.knopf :area [1280 720] :text "Speichert die Szene"
;;                           :header "Speichern" :max-width 280})]
;;     (hint.place entry)   ; je Schritt, solange er offen ist
;;     (hint.close entry))
;;
;; Die Maße entstehen einmal je Öffnen aus dem nativen Layout (kein Messen je Schritt); das Stellen je Schritt kostet
;; nur ein Rechteck-Setzen. Ohne Hinweis ändert sich kein Bild.
(local engine (require :engine))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local schema (require :ui_widgets_schema))
(local place (require :ui_widgets_place))

(local DEFAULT-WIDTH 280)
(local MIN-WIDTH 40)
(local MIN-HEIGHT 24)

;; Das Schema des Hinweises steht im reinen Katalog ui_widgets_catalog.fnl. Option :headers: ein zweites Schema mit
;; einem Behälter für Kopfzeilen aus farbigen Abschnitten statt der einen Kopfzeile; es steht nicht im Katalog (keine
;; Zeile in .ui), nur dieses Modul baut es.
(schema.define :hint-lines
  {:parts [[:root {:element :free :props {:owner :window :layer 7}}]
           [:panel {:element :box :parent :root :role :tooltip
                    :props {:layout :line :dir :column :gap [:metric :gap]}}]
           [:lines {:element :free :parent :panel
                    :props {:layout :line :dir :column :gap 2 :align-x :start :align-y :start}}]
           [:rule {:element :box :parent :panel :role :separator :props {:align-y :start}}]
           [:body {:element :text :parent :panel :role :tooltip
                   :props {:padding 0 :wrap true :align-x :start :align-y :start} :bind :text}]]
   :props {:text {:type :string :default ""}}})


(fn rect-of [id]
  "Rechteck eines Elements als vier Werte."
  (engine.element-rect id))

(fn root-of [id]
  "Oberste Wurzel über der Elternkette."
  (var current id)
  (var top id)
  (for [_ 1 (engine.element-count) &until (not current)]
    (set top current)
    (set current (engine.element-parent current)))
  top)

(fn measure [instance maximum has-header]
  "Setzt die Maße des Kastens aus Kopfzeile und Text; liefert Breite und Höhe. maximum ist die größte Breite.
  Erst breit messen (ohne Umbruch), dann die endgültige Breite setzen und die Höhe bei dieser Breite lesen."
  (let [panel (widgets.part instance :panel)
        header (or (widgets.part instance :lines) (widgets.part instance :header))
        rule (widgets.part instance :rule)
        body (widgets.part instance :body)]
    (engine.set-element-rect panel 0 0 2000 400)
    (engine.ui-layout)
    (let [(bx _ bw _) (rect-of body)
          (hx _ hw _) (rect-of header)
          content (if has-header (math.max hw bw) bw)
          padding (math.max 0 bx)
          width (math.min maximum (math.max MIN-WIDTH (+ content (* 2 padding))))]
      (engine.set-element-rect panel 0 0 width 400)
      (engine.ui-layout)
      (let [(bx2 by2 _ bh2) (rect-of body)
            (hx2 hy2 _ hh2) (rect-of header)
            (rx2 ry2 _ rh2) (rect-of rule)
            top (if has-header hy2 by2)
            bottom (if has-header
                       (math.max (+ hy2 hh2) (+ ry2 rh2) (+ by2 bh2))
                       (+ by2 bh2))
            natural (+ bottom top)]
        ;; Ist der Inhalt niedriger als die Mindesthöhe, steht er senkrecht mittig (der Rest verteilt sich oben und
        ;; unten).
        (when (< natural MIN-HEIGHT)
          (let [extra (- MIN-HEIGHT natural)
                above (math.floor (/ extra 2))]
            (engine.set-element-padding panel padding (+ top above) padding (+ top (- extra above)))
            (engine.ui-layout)))
        (values width (math.max MIN-HEIGHT natural))))))

(fn open [options]
  "Öffnet einen Hinweis. options:
    :anchor    Kennung des Ankers (Pflicht)
    :area      Fläche der Wurzel [Breite Höhe] (Vorgabe aus der Wurzel des Ankers)
    :text      Text des Hinweises (darf leer sein)
    :header    Kopfzeile (Vorgabe keine)
    :max-width größte Breite des Kastens (Vorgabe 280)
    :place     :gap, :margin (wie ui_widgets_place)
    :headers   Kopfzeilen aus farbigen Abschnitten: Liste von Zeilen, jede eine Liste von {:text :color}
               (:color vier lineare Zahlen, ohne Angabe die Farbe der Rolle); ersetzt :header. Ein Abschnitt darf
               auch :role (Rolle statt :tooltip, etwa :dim) und :font/:size tragen (Code-Hilfe: Kopf in Mono)
    :rect      Ankerrechteck [x y w h] statt des Rechtecks des Ankers (Code-Hilfe: ein Name im Zellraster; der
               Anker bleibt für Fenster und Fläche)
  Liefert den Eintrag."
  (let [opts (or options {})
        anchor opts.anchor
        _ (assert (and anchor (engine.element? anchor)) "ui_widgets_hint: Anker fehlt")
        lines? (and opts.headers (> (length opts.headers) 0))
        has-header (or lines? (> (length (or opts.header "")) 0))
        instance (if lines?
                     (widgets.build :hint-lines {:text (or opts.text "")} {})
                     (widgets.build :hint {:text (or opts.text "") :header (or opts.header "")} {}))
        panel (widgets.part instance :panel)
        header (or (widgets.part instance :lines) (widgets.part instance :header))
        rule (widgets.part instance :rule)
        body (widgets.part instance :body)
        area (or opts.area
                 (let [top (root-of anchor)
                       (_ _ rw rh) (engine.element-rect top)]
                   [rw rh]))]
    (when lines?
      (each [row-index row (ipairs opts.headers)]
        (let [description [:free {:id (.. instance.prefix ".zeile" row-index) :layout :line :dir :row
                                  :align-x :start :align-y :start :gap 0}]]
          (each [span-index span (ipairs row)]
            (table.insert description [:text {:id (.. instance.prefix ".zeile" row-index ".teil" span-index)
                                              :style :tooltip :text (or span.text "") :padding 0}]))
          (let [ids {}]
            (ui.build-under description {:parent header :ids ids})
            (each [span-index span (ipairs row)]
              (let [span-id (. ids (.. instance.prefix ".zeile" row-index ".teil" span-index))]
                (when span.role (engine.set-element-style span-id (or (engine.style-role (tostring span.role)) 0)))
                (when span.font (engine.set-element-font span-id span.font (or span.size 13))))
              (when span.color
                (engine.set-element-style-property (. ids (.. instance.prefix ".zeile" row-index ".teil" span-index))
                                                   4 (. span.color 1) (. span.color 2) (. span.color 3)
                                                   (or (. span.color 4) 1))))))))
    (engine.set-element-hidden header (not has-header))
    (engine.set-element-hidden rule (not has-header))
    (when (= (length (or opts.text "")) 0) (engine.set-element-hidden body true))
    (engine.set-element-rect instance.root 0 0 (. area 1) (. area 2))
    (engine.set-element-size rule nil 1)
    (let [(width height) (measure instance (or opts.max-width DEFAULT-WIDTH) has-header)
          entry {:instance instance :root instance.root :panel panel :anchor anchor
                 :body body :header header :rule rule :area area
                 :place (or opts.place {}) :width width :height height :open true :rect opts.rect}]
      (engine.set-element-rect panel 0 0 width height)
      entry)))

(fn place-entry [entry]
  "Stellt den Kasten an seinen Anker; liefert false, wenn der Anker verschwunden ist."
  (if (not (engine.element? entry.anchor))
      false
      (let [(ax ay aw ah) (if entry.rect (table.unpack entry.rect) (engine.element-rect entry.anchor))
            (x y _side) (place.at [ax ay aw ah] [entry.width entry.height]
                                  (. entry.area 1) (. entry.area 2) entry.place)]
        (engine.set-element-rect entry.panel x y entry.width entry.height)
        true)))

(fn close [entry]
  "Entfernt den Hinweis samt Wurzel aus dem Speicher."
  (when (engine.element? entry.root) (widgets.remove entry.instance))
  (set entry.open false))

{:open open :place place-entry :close close}
