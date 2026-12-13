;; Bindung von ui-Elementen an Daten. Eine Bindung ist eine Zeile in einer dichten Liste: Element, Quelle, Art des Werts
;; und ein gemerkter Stand. Gelesen wird je Schritt nur, was sich geändert hat (Änderungszähler des Dokuments oder
;; Vergleich des Werts); es entstehen dabei keine Tabellen. Schreiben aus dem Element wird bei einem Dokument genau ein
;; Befehl des Dokumentmodells, in einer offenen Gruppe ersetzt er den vorigen desselben Felds. Damit gelten Rückgängig
;; und Wiederholen des Dokuments; das Element folgt im nächsten Schritt.
;;
;;   (local bind (require :ui_bind))
;;   (require :scene_document)                              ; meldet das Format :scene an
;;   (bind.use-engine)                                      ; Gerät der Engine; ohne Engine: install mit Ersatz
;;   (local doc (documents.open-file :scene "scenes/yard.scene" engine.asset-file))
;;   (set state.b (bind.add state.bindings {:kind :number
;;                                          :source {:kind :document :doc doc :unit "kiste"
;;                                                   :component :body :field :mass}}))
;;   ;; nach ui.build:
;;   (set state.b.element state.ids.mass)
;;   (bind.attach-text state.b state.routes callbacks)
;;   ;; je Schritt nach ui.step:
;;   (bind.step state.bindings)
;;
;; Quellen (:kind):
;;   :document  :doc :unit :component :field   Wert eines Felds im Dokument (Kennung, @Knoten oder Kind eines
;;                                              Exemplars; gelesen über documents.value-at, geschrieben :set-field);
;;                                              :command (Quelle Wert → Befehl) für ein Format mit anderer Befehlsform
;;   :entity    :component (Instanz) oder :entity :type :field   Laufzeitwert einer Skriptkomponente
;;   :table     :table :key                     einfache Fennel-Tabelle des Spiels
;;   :ui        :element :property (:text oder :selected)   Wert eines anderen Elements
;;
;; Arten des Elements (:kind, sonst aus dem Schema des Felds): :number (Zahlenfeld als Text mit dem Zahlencodec), :text
;; (Textfeld), :switch (Schalter), :color (Farbfeld/Kasten), :choice (Auswahl). Werte in Dokumenten und Komponenten sind
;; Zahlen, Texte, Wahrheitswerte und Listen; Vektoren und Farben als Liste aus drei Zahlen. Ohne Angabe an der Bindung
;; entstehen keine Zeichenmittel und kein Bild ändert sich.
;;
;; Ohne Engine lauffähig, wenn vorher install mit einem Ersatzgerät aufgerufen wurde.
(local documents (require :documents))
(local nc (require :number_codec))

;; Der Vorgabecodec für Zahlen; Ganzzahlfelder nehmen den des Zahlencodecs.
(local scalar-codec (nc.scalar-codec "%.6g"))

;; Schemaart eines Felds -> Art des Elements. Unbekanntes wird Text.
(local control-kinds {:number :number :integer :number :angle :number
                      :text :text :asset :text :entity :text
                      :boolean :switch :color :color
                      :enum :choice :list :choice})

(fn control-kind [field]
  "Die Art des Elements, das ein Feld nach seinem Schema zeigt (:number, :text, :switch, :color oder :choice).
  Ohne Schema Text."
  (if (= field nil) :text (or (. control-kinds field.type) :text)))

(local element-kinds {:number true :text true :switch true :color true :choice true :tags true})
(local none [])

;;; Gerät: Lesen und Setzen am Element. Die Engine setzt es über use-engine; Prüfungen setzen ein Ersatzgerät.

(var device nil)

(fn install [given]
  "Setzt das Gerät der Elemente: {:text :set-text :selected :set-selected :set-color}. Liefert es."
  (set device given)
  given)

(fn use-engine []
  "Setzt das Gerät der Engine: Text, Auswahl (Zustandsbit SELECTED) und Füllfarbe eines Kastens."
  (let [engine (require :engine)
        bit (require :bit)]
    (install {:text (fn [id] (or (engine.element-text id) ""))
              :set-text (fn [id content] (engine.set-element-text id content))
              :selected (fn [id] (not= 0 (bit.band (engine.element-state id) 32)))
              :set-selected (fn [id state] (engine.set-element-selected id state))
              ;; ui setzt beim Bau die Füllfarbe auch als Stil-Überschreibung; die gilt beim Zeichnen nach dem
              ;; Kastenpinsel. Ein gebundener Farbwert muss deshalb beide Stellen setzen.
              :set-color (fn [id r g b]
                            (let [box (engine.element-visual id)]
                              (when box (engine.set-box-color box r g b 1)))
                            (engine.set-element-style-property id 0 r g b 1))})))

;;; Gemerkter Stand: Zahlen, Texte und Wahrheitswerte brauchen einen Platz, Vektoren und Farben drei. Kein Feld je
;; Wert, damit der Vergleich je Schritt nichts anlegt.

(fn remember [b value]
  "Merkt den zuletzt gelesenen oder geschriebenen Wert ohne neue Tabelle."
  (if (= b.kind :tags)
      (let [copy []]
        (each [_ tag (ipairs (or value none))] (table.insert copy tag))
        (set b.last-tags copy)
        (set b.last-count (length copy)))
      (if (= (type value) :table)
          (do
            (set b.last-count (length value))
            (set b.last-1 (. value 1))
            (set b.last-2 (. value 2))
            (set b.last-3 (. value 3)))
          (do
            (set b.last-count 0)
            (set b.last-1 value)))))

(fn same? [b value]
  "Ob value dem gemerkten Stand gleicht (ohne neue Tabelle)."
  (if (= b.kind :tags)
      (and (= (length (or b.last-tags none)) (length (or value none)))
           (accumulate [same true index tag (ipairs (or value none)) &until (not same)]
             (= tag (. (or b.last-tags none) index))))
      (if (= (type value) :table)
          (and (> b.last-count 0) (= b.last-count (length value))
               (= b.last-1 (. value 1)) (= b.last-2 (. value 2)) (= b.last-3 (. value 3)))
          (and (= b.last-count 0) (= b.last-1 value)))))

;;; Werte nach der Art des Elements

(fn codec-of [b]
  (or b.codec (if (and b.field (= b.field.type :integer)) nc.integer-codec scalar-codec)))

(fn text-of-value [b value]
  "Der Text, den ein Textfeld für den Wert zeigt."
  (if (= value nil) ""
      (= b.kind :number) (if (= (type value) :number) (nc.print-number (codec-of b) value) (tostring value))
      (tostring value)))

(fn in-range? [b value]
  (let [field b.field]
    (not (or (and field field.min (< value field.min)) (and field field.max (> value field.max))))))

(fn choice-of-text [b text]
  "Ein Wort aus der Liste der Auswahl (ohne umgebende Leerzeichen); ohne Liste der Text selbst."
  (let [choices b.choices]
    (if (and (= (type choices) :table) (> (length choices) 0))
        (let [trimmed (text:match "^%s*(.-)%s*$")]
          (var found nil)
          (each [_ choice (ipairs choices) &until (not= found nil)]
            (when (= (tostring choice) trimmed) (set found choice)))
          found)
        text)))

(fn value-of-text [b text]
  "Der Wert zu einem Text des Elements, oder nil, wenn der Text keiner ist. Zahlen nach dem Codec und innerhalb der
  Grenzen des Schemas; Auswahlen nur Wörter ihrer Liste."
  (if (= b.kind :number)
      (let [value (nc.parse-number (codec-of b) text)]
        (when (and value (in-range? b value)) value))
      (= b.kind :choice) (choice-of-text b text)
      (= b.kind :text) text
      nil))

;;; Quellen lesen und schreiben

(fn component-of [source]
  (or source.component
      (when (and source.entity source.type)
        (let [component-types (require :component_types)]
          (component-types.component-of source.entity source.type)))))

(fn source-value [b]
  "Der Wert der Quelle, ohne neue Tabelle; nil, wenn es ihn nicht gibt."
  (let [source b.source]
    (if (= source.kind :document)
        (documents.value-at source.doc source.unit source.component source.field source.occurrence)
        (= source.kind :entity)
        (let [found (component-of source)]
          (when found (. found source.field)))
        (= source.kind :table) (. source.table source.key)
        (= source.kind :ui)
        (do
          (assert device "ui_bind: Gerät fehlt (install oder use-engine)")
          (if (= source.property :selected) (device.selected source.element)
              (device.text source.element)))
        nil)))

(fn write-source [b value]
  "Schreibt den Wert in die Quelle. Bei einem Dokument ein Befehl (in einer offenen Gruppe ein Ersatz); liefert
  dessen Einheiten oder true, sonst nil und den Grund."
  (let [source b.source]
    (if (= source.kind :document)
        (let [command (if source.command
                          (source.command source value)
                          {:do :set-field :entity source.unit :component source.component :field source.field
                           :occurrence source.occurrence :value value})
              (units reason) (documents.replace source.doc command)]
          (if units
              (do
                (set b.seen (documents.changed-at source.doc source.unit))
                units)
              (values nil reason)))
        (= source.kind :entity)
        (let [found (component-of source)]
          (if found (do (tset found source.field value) true)
              (values nil "die Entity hat diese Komponente nicht")))
        (= source.kind :table)
        (do (tset source.table source.key value) true)
        (= source.kind :ui)
        (do
          (assert device "ui_bind: Gerät fehlt (install oder use-engine)")
          (if (= source.property :selected) (device.set-selected source.element (= value true))
              (device.set-text source.element (tostring value)))
          true)
        (values nil (.. "unbekannte Quelle " (tostring source.kind))))))

(fn set-element-value [b value]
  "Zeigt den Wert am Element (Text, Auswahl oder Füllfarbe)."
  (when (and device (not= b.element nil))
    (if (= b.kind :switch) (device.set-selected b.element (= value true))
        (= b.kind :color)
        (when (= (type value) :table)
          (device.set-color b.element (. value 1) (. value 2) (. value 3)))
        (device.set-text b.element (text-of-value b value)))))

;;; Bindung anlegen, lesen, schreiben

(fn add [bindings spec]
  "Legt eine Bindung an der dichten Liste an und liefert sie. spec: :element, :source, dazu freiwillig :kind (sonst
  aus :field), :field (Schema des Felds), :codec, :choices."
  (let [b {:element spec.element
           :source spec.source
           :kind (or spec.kind (control-kind spec.field))
           :field spec.field
           :codec spec.codec
           :choices spec.choices
           :seen -1
           :last-count 0
           :last-1 nil
           :last-2 nil
           :last-3 nil}]
    (assert (= (type b.source) :table) "ui_bind: Bindung braucht eine Quelle")
    (assert (. element-kinds b.kind) (.. "ui_bind: unbekannte Art " (tostring b.kind)))
    (table.insert bindings b)
    b))

(fn step [bindings]
  "Gleicht je Bindung die Quelle mit dem Element ab: ein Dokument über changed-at, alle anderen über den Wert. Läuft
  je Schritt über die dichte Liste und legt nichts an."
  (for [index 1 (length bindings)]
    (let [b (. bindings index)
          source b.source]
      (if (= source.kind :document)
          (let [at (documents.changed-at source.doc source.unit)]
            (when (> at b.seen)
              (set b.seen at)
              (let [value (source-value b)]
                (when (and (not= value nil) (not (same? b value)))
                  (set-element-value b value)
                  (remember b value)))))
          (let [value (source-value b)]
            (when (and (not= value nil) (not (same? b value)))
              (set-element-value b value)
              (remember b value)))))))

(fn element-value [b given]
  "Der Wert, den ein Element liefert, als Wert der Quelle: Text für Text und Auswahl (Auswahl nur ein Wort ihrer
  Liste), Wahrheitswert für den Schalter, drei Zahlen für die Farbe, Zahl oder Text für das Zahlenfeld. nil, wenn
  given keine passende Form hat."
  (if (= b.kind :switch)
      (when (= (type given) :boolean) given)
      (= b.kind :text)
      (when (= (type given) :string) given)
      (= b.kind :tags)
      (when (= (type given) :table) given)
      (= b.kind :color)
      (when (and (= (type given) :table) (= (length given) 3)
                 (= (type (. given 1)) :number) (= (type (. given 2)) :number)
                 (= (type (. given 3)) :number))
        given)
      (= b.kind :number)
      (if (= (type given) :number) (when (in-range? b given) given)
          (when (= (type given) :string) (value-of-text b given)))
      (= b.kind :choice)
      (if (= (type given) :string) (value-of-text b given)
          (let [choices b.choices]
            (if (and (= (type choices) :table) (> (length choices) 0))
                (let [wanted given]
                  (var found nil)
                  (each [_ choice (ipairs choices) &until (not= found nil)]
                    (when (= choice wanted) (set found choice)))
                  found)
                given)))
      nil))

(fn set-from-element [b given]
  "Schreibt einen Wert vom Element in die Quelle, wenn er sich ändert: bei einem Dokument genau ein Befehl. Liefert
  die Einheiten des Befehls oder true, sonst nil und den Grund."
  (let [value (element-value b given)]
    (if (= value nil) (values nil "kein gültiger Wert")
        (same? b value) (values nil "unverändert")
        (let [(units reason) (write-source b value)]
          (if units (do (remember b value) units) (values nil reason))))))

(fn toggle [b]
  "Kehrt einen Wahrheitswert um (Schalter): schreibt zuerst, dann zeigt das Element den neuen Stand."
  (let [value (not (= (source-value b) true))
        (units reason) (set-from-element b value)]
    (if units (do (set-element-value b value) units) (values nil reason))))

(fn cycle [b]
  "Geht zur nächsten Stufe einer Auswahl (Auswahl durch Drücken). Ohne Liste der Stufen nichts."
  (let [choices b.choices]
    (when (and (= (type choices) :table) (> (length choices) 0))
      (let [current (source-value b)]
        (var at 0)
        (each [index choice (ipairs choices)]
          (when (= choice current) (set at index)))
        (let [value (. choices (+ 1 (% at (length choices))))
              (units reason) (set-from-element b value)]
          (if units (do (set-element-value b value) units) (values nil reason)))))))

(fn begin-group [b label]
  "Öffnet beim Dokument eine Gruppe (Ziehen: ein Rückgängig); andere Quellen brauchen sie nicht."
  (let [source b.source]
    (when (and (= source.kind :document) source.doc)
      (documents.begin-group source.doc (or label (.. "Bindung " (tostring b.element)))))))

(fn end-group [b]
  "Schließt die Gruppe der Bindung (ein Schritt der Geschichte)."
  (let [source b.source]
    (when (and (= source.kind :document) source.doc) (documents.end-group source.doc))))

(fn cancel-group [b]
  "Nimmt die offene Gruppe ganz zurück (Abbruch eines Zugs)."
  (let [source b.source]
    (when (and (= source.kind :document) source.doc) (documents.cancel-group source.doc))))

(fn value-of [b]
  "Der aktuelle Wert der Quelle (für Drehbücher und Anzeigen)."
  (source-value b))

(fn remember-source [b]
  "Merkt den aktuellen Wert der Quelle als zuletzt gesehenen: Nach Rückgängig gälte sonst der zuletzt geschriebene Wert
  als gemerkt, und derselbe Wert noch einmal getippt hieße „unverändert“."
  (remember b (source-value b)))

;;; Elementbeschreibung und Anhängen an ui

(fn element-for [b opts]
  "Eine ui-Beschreibung für die Bindung: ein Textfeld (Zahl, Text, Auswahl), ein Schalter oder ein Farbkasten.
  opts: :id, :rect, dazu freiwillig :size, :color, :style, :on-change (Name des Rückrufs am Textfeld),
  :on-event (Drücken bei Schalter und Auswahl) und :focusable."
  (let [value (source-value b)
        id opts.id
        rect opts.rect]
    (remember b value)
    (if (= b.kind :switch)
        [:box {:id id :rect rect :selected (= value true) :style opts.style :color opts.color
               :focusable true :pointer {:hit true} :on-event opts.on-event}]
        (= b.kind :color)
        [:box {:id id :rect rect
               :color [(if (and (= (type value) :table) (. value 1)) (. value 1) 0)
                       (if (and (= (type value) :table) (. value 2)) (. value 2) 0)
                       (if (and (= (type value) :table) (. value 3)) (. value 3) 0) 1]}]
        (let [props {:id id :rect rect :text (text-of-value b value) :size (or opts.size 24) :color opts.color}]
          ;; Ein Feld mit on-change nimmt Getipptes an und braucht dafür Fokus und Pfeile.
          (when (or opts.focusable opts.on-change)
            (tset props :focusable true)
            (tset props :takes-arrows true))
          (when opts.on-change (tset props :text-edit {:on-change opts.on-change}))
          (when (and (= b.kind :choice) opts.on-event)
            (tset props :pointer {:hit true})
            (tset props :on-event opts.on-event))
          [:text props]))))

(fn attach-text [b routes callbacks]
  "Hängt ein Textfeld an: sein :on-change schreibt in die Quelle (eine Änderung, ein Befehl). routes und callbacks
  sind die Tabellen von ui.build und ui.step."
  (let [options (and routes.edits (. routes.edits b.element))
        name (and options options.on-change)]
    (assert options "ui_bind: das Element braucht :text-edit")
    (assert name "ui_bind: :text-edit braucht :on-change")
    (tset callbacks name (fn [id content] (when (= id b.element) (set-from-element b content))))))

(fn attach-press [b routes callbacks]
  "Hängt den Druck an: Schalter kehren um, Auswahlen gehen eine Stufe weiter. routes und callbacks wie bei
  attach-text."
  (let [name (. routes b.element)]
    (assert name "ui_bind: das Element braucht :on-event")
    (tset callbacks name
          (fn [current kind]
            (when (and (= current b.element) (= kind :press))
              (if (= b.kind :switch) (toggle b) (cycle b)))))))

{:control-kind control-kind :install install :use-engine use-engine :add add :step step
 :set-from-element set-from-element :toggle toggle :cycle cycle
 :begin-group begin-group :end-group end-group :cancel-group cancel-group :value-of value-of
 :remember-source remember-source
 :element-for element-for :attach-text attach-text :attach-press attach-press}
