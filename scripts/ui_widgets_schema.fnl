;; Schema eines Widgets. Ein Widget ist eine Beschreibung seiner Teile (Elemente mit ihren ui-Eigenschaften),
;; seiner Eigenschaften mit Vorgaben und Prüfung, seines Anfangszustands und der Rückrufnamen, die es weiterreicht.
;; Dieses Modul ist reine Daten und Rechnung ohne Engine; gebaut wird der Plan in ui_widgets.fnl über ui.
;;
;;   (schema.define :probe
;;     {:parts [[:root {:element :free :props {:layout :stack :padding 6}}]
;;              [:background {:element :box :role :panel :props {:pointer {:hit true}} :event :on-click}]
;;              [:label {:element :text :role :body :bind :label}]]
;;      :props {:label {:type :string :default ""}
;;              :on-click {:type :string}}
;;      :state {:count 0}})
;;   (schema.plan (schema.lookup :probe) {:label "Hallo"} "w1")
;;     → [:free {:layout :stack :padding 6 :id "w1.root"}
;;         [:box {:pointer {:hit true} :style :panel :id "w1.background"}]
;;         [:text {:style :body :text "Hallo" :id "w1.label"}]]
;;
;; Teile: :element (Art von ui), :role (Stilrolle), :props (feste Eigenschaften), :parent (Name eines anderen Teils,
;; Vorgabe die Wurzel), :bind (Eigenschaft, deren Text ins :text des Teils geht) und :event (Eigenschaft mit dem
;; Rückrufnamen, die als :on-event am Teil steht). Eigenschaften: :type (:string :number :boolean :color :keyword
;; :any), :default und :required. Jedes Teil bekommt die Kennung "<Präfix>.<Teil>" und ist damit stabil zu finden.
;;
;; Für Widgets in .ui-Dateien gibt es zwei rein lesende Angaben, die nur der Textleser setzt (Option :ui am Plan):
;;   :props-from     [["selected" "checked"] ["pointer.disabled" "enabled" true]]  Ziel, Eigenschaft, Umkehren
;;                   (:rest statt Umkehren setzt 1 minus die Zahl, den Rest eines Anteils; Balken `bar`)
;;   :text-edit-from {:on-change :on-change :on-submit :on-submit}               Angabe der Textbearbeitung
;; Dazu :ui {:children :content} am Schema (der Teil, der eingerückte Zeilen aufnimmt) und die Plan-Optionen
;; :root-id (Kennung des Wurzelteils), :root-props (gemeinsame Eigenschaften der .ui-Zeile), :children (fertige
;; Teilbäume), :children-part und :nested (kein owner/layer/units an einem eingerückten Widget).
(local {: t} (require :lang))
(local {: sorted-keys} (require :keys))
(local catalog (require :ui_widgets_catalog))
(local metrics (require :ui_metrics))
(local kinds {:free true :box true :text true :drawing true :viewport true :cells true
              :line true :row true :column true :screen true :stack true :grid true :anchor true :scroll true
              :spacer true})
(local types {:string true :number true :boolean true :color true :keyword true :any true})
(local edit-keys {:multiline true :max-length true :on-change true :on-submit true})
(local registry {})

(fn finite? [value]
  (and (= (type value) :number) (= value value) (<= (math.abs value) 1e12)))

(fn check-value [label spec value]
  "Prüft einen Wert gegen den Typ der Eigenschaft; label nennt Widget und Eigenschaft in der Meldung."
  (case (or spec.type :any)
    :string (assert (= (type value) :string) (.. "ui_widgets: " label " braucht einen Text"))
    :number (assert (finite? value) (.. "ui_widgets: " label " braucht eine endliche Zahl"))
    :boolean (assert (= (type value) :boolean) (.. "ui_widgets: " label " braucht einen Wahrheitswert"))
    :keyword (assert (= (type value) :string) (.. "ui_widgets: " label " braucht ein Schlüsselwort oder einen Text"))
    :color (do
             (assert (and (= (type value) :table) (= (length value) 4))
                     (.. "ui_widgets: " label " braucht vier Zahlen von 0 bis 1"))
             (each [_ part (ipairs value)]
               (assert (and (finite? part) (>= part 0) (<= part 1))
                       (.. "ui_widgets: " label " braucht vier Zahlen von 0 bis 1"))))
    _ nil))

(fn validate-property [widget prop spec]
  (assert (= (type spec) :table) (.. "ui_widgets: " widget "." (tostring prop) " braucht eine Angabe"))
  (assert (. types (or spec.type :any))
          (.. "ui_widgets: " widget "." (tostring prop) " hat einen unbekannten Typ"))
  (when (not= spec.default nil) (check-value (.. widget "." (tostring prop)) spec spec.default)))

(fn check-part-from [widget part p parts properties]
  (each [_ entry (ipairs (or p.props-from []))]
    (assert (and (= (type entry) :table) (= (type (. entry 1)) :string)
                 (= (type (. entry 2)) :string) (<= (length entry) 3))
            (.. "ui_widgets: " widget "." (tostring part) " braucht props-from als [Ziel Eigenschaft Umkehren]"))
    (assert (. properties (. entry 2))
            (.. "ui_widgets: " widget "." (tostring part) " bindet eine unbekannte Eigenschaft")))
  (when p.text-edit-from
    (assert (= (type p.text-edit-from) :table)
            (.. "ui_widgets: " widget "." (tostring part) " braucht text-edit-from als Tabelle"))
    (each [key prop (pairs p.text-edit-from)]
      (assert (. edit-keys key)
              (.. "ui_widgets: " widget "." (tostring part) " hat eine unbekannte Textangabe"))
      (assert (. properties prop)
              (.. "ui_widgets: " widget "." (tostring part) " bindet eine unbekannte Eigenschaft")))))

(fn check-part [widget part p parts properties]
  (assert (and (= (type p) :table) (= (type p.element) :string) (. kinds p.element))
          (.. "ui_widgets: " widget "." (tostring part) " braucht eine bekannte Art"))
  (when (not= p.role nil)
    (assert (= (type p.role) :string)
            (.. "ui_widgets: " widget "." (tostring part) " braucht einen Rollennamen")))
  (when (not= p.props nil) (assert (= (type p.props) :table) (.. "ui_widgets: " widget " props als Tabelle")))
  (when (not= p.props-ui nil)
    (assert (= (type p.props-ui) :table) (.. "ui_widgets: " widget " props-ui als Tabelle")))
  (each [key _ (pairs (or p.props {}))]
    ;; :text ist ein fester Text eines Textelements (Pfeil, Werkzeugbeschriftung); sonst setzt der Plan es.
    (assert (and (not= key :id) (not= key :style) (not= key :on-event)
                 (or (not= key :text) (= p.element :text)))
            (.. "ui_widgets: " widget "." (tostring part) " setzt " (tostring key) " selbst")))
  (each [key _ (pairs (or p.props-ui {}))]
    (assert (and (not= key :id) (not= key :text) (not= key :on-event))
            (.. "ui_widgets: " widget "." (tostring part) " setzt " (tostring key) " selbst")))
  (when (not= p.parent nil)
    (assert (and (= (type p.parent) :string) (. parts p.parent))
            (.. "ui_widgets: " widget "." (tostring part) " nennt ein unbekanntes Elternteil")))
  (when (not= p.bind nil)
    (assert (and (= (type p.bind) :string) (. properties p.bind))
            (.. "ui_widgets: " widget "." (tostring part) " bindet eine unbekannte Eigenschaft"))
    (assert (= p.element :text)
            (.. "ui_widgets: " widget "." (tostring part) " bindet Text an ein Textelement")))
  (when (not= p.event nil)
    (assert (and (= (type p.event) :string) (. properties p.event))
            (.. "ui_widgets: " widget "." (tostring part) " nennt eine unbekannte Rückrufeigenschaft")))
  (check-part-from widget part p parts properties))

(fn validate-spec [name spec]
  (assert (= (type name) :string) "ui_widgets: der Widgetname ist ein Text")
  (assert (= (type spec) :table) "ui_widgets: das Schema ist eine Tabelle")
  (assert (and (= (type spec.parts) :table) (> (length spec.parts) 0))
          (.. "ui_widgets: " (tostring name) " braucht Teile"))
  (when (not= spec.props nil) (assert (= (type spec.props) :table) "ui_widgets: props als Tabelle"))
  (when (not= spec.state nil) (assert (= (type spec.state) :table) "ui_widgets: state als Tabelle"))
  (local parts {})
  (local properties (or spec.props {}))
  (each [key value (pairs properties)] (validate-property (tostring name) key value))
  (each [_ entry (ipairs spec.parts)]
    (assert (and (= (type entry) :table) (= (type (. entry 1)) :string) (= (type (. entry 2)) :table))
            (.. "ui_widgets: " (tostring name) " braucht Teile als [Name Eigenschaften]"))
    (let [part (. entry 1)]
      (assert (not (. parts part)) (.. "ui_widgets: doppeltes Teil " (tostring part)))
      (tset parts part (. entry 2))))
  (var roots 0)
  (each [_ part (ipairs (sorted-keys parts))]
    (let [p (. parts part)]
      (check-part (tostring name) part p parts properties)
      (when (not= p.parent nil)
        (assert (not= p.parent part) "ui_widgets: ein Teil ist nicht sein eigenes Elternteil"))
      (when (= p.parent nil) (set roots (+ roots 1)))))
  (assert (= roots 1) (.. "ui_widgets: " (tostring name) " braucht genau ein Teil ohne Elternteil"))
  ;; Kein Kreis: Die Elternkette endet nach höchstens so vielen Schritten, wie es Teile gibt.
  (each [_ part (ipairs (sorted-keys parts))]
    (var steps 0)
    (var current (. parts part))
    (while (and (not= current.parent nil) (< steps (length spec.parts)))
      (set steps (+ steps 1))
      (set current (. parts current.parent)))
    (assert (= current.parent nil) (.. "ui_widgets: Kreis im Schema " (tostring name))))
  (when spec.ui
    (assert (= (type spec.ui) :table) (.. "ui_widgets: " (tostring name) " braucht ui als Tabelle"))
    (when spec.ui.children
      (assert (and (= (type spec.ui.children) :string) (. parts spec.ui.children))
              (.. "ui_widgets: " (tostring name) " nennt einen unbekannten Anker")))
    (when spec.ui.style-part
      (assert (and (= (type spec.ui.style-part) :string) (. parts spec.ui.style-part))
              (.. "ui_widgets: " (tostring name) " nennt einen unbekannten Aussehensteil"))))
  spec)

(fn copy [table]
  (let [result {}]
    (each [key value (pairs (or table {}))] (tset result key value))
    result))

(fn define [name spec]
  "Meldet ein Schema an. Ein zweiter Name desselben Widgets im selben Lauf ist ein Fehler."
  (assert (not (. registry name)) (.. "ui_widgets: Schema doppelt angemeldet: " (tostring name)))
  (tset registry name (validate-spec name spec))
  (. registry name))

(fn lookup [name]
  "Schema eines Widgets oder nil."
  (. registry name))

(fn catalog? [name]
  "Ob der Name eine Widgetart der .ui-Dateien ist."
  (and (= (type name) :string) (not= nil (. catalog.types name))))

(fn catalog-entry [name]
  "Schema und Textangaben (:ui) einer Widgetart oder nil."
  (let [spec (. catalog.types name)]
    (when spec (values spec (or spec.ui {})))))

(fn properties-with [spec props]
  "Prüft die Angaben und füllt die Vorgaben des Schemas. Liefert die Einstellungen und die ausdrücklich genannten
  Eigenschaften (für props-from/text-edit-from, die keine Vorgaben anwenden)."
  (let [schema-props (or spec.props {})
        settings {}
        explicit {}]
    (each [key value (pairs (or props {}))]
      (assert (. schema-props key) (.. "ui_widgets: unbekannte Eigenschaft " (tostring key)))
      (check-value (tostring key) (. schema-props key) value)
      (tset settings key value)
      (tset explicit key true))
    (each [key entry (pairs schema-props)]
      (when (and (= (. settings key) nil) (or entry.default-key (not= entry.default nil)))
        (tset settings key (if entry.default-key (t entry.default-key) entry.default)))
      (when (and (= (. settings key) nil) entry.required)
        (assert false (.. "ui_widgets: Eigenschaft fehlt: " (tostring key)))))
    (values settings explicit)))

(fn properties [spec props]
  "Prüft die Angaben und füllt die Vorgaben des Schemas. Unbekannte Angaben sind ein Fehler."
  (properties-with spec props))

(fn nested-copy [table key]
  (let [value (and table (. table key))]
    (if (= (type value) :table)
        (copy value)
        value)))

(fn set-target [result target value]
  "Setzt eine Eigenschaft, auch mit Punkt (pointer.disabled); verschachtelte Tabellen werden kopiert."
  (let [dot (string.find target "." 1 true)]
    (if (not dot)
        (tset result target value)
        (let [head (string.sub target 1 (- dot 1))
              rest (string.sub target (+ dot 1))
              inner (or (nested-copy result head) {})]
          (tset result head inner)
          (tset inner rest value)))))

(fn element-props [widget p settings explicit prefix part opts is-root?]
  "Die ui-Eigenschaften eines Teils: feste Angaben, Kennung, Stilrolle, gebundener Text und Rückrufname. Die
  .ui-Angaben (props-from, text-edit-from, gemeinsame Eigenschaften der Zeile) gelten nur mit opts.ui. Maßverweise
  [:metric :name] (etwa :height) werden hier zur Zahl aus ui_metrics; der Katalog bleibt damit reine Daten."
  (let [result {}]
    (each [key value (pairs (or p.props {}))]
      (tset result key (if (and (= (type value) :table) (= (. value 1) :t))
                            (t (. value 2))   ;; Text aus der Sprachtabelle, erst beim Bauen aufgelöst
                            (metrics.resolve value))))
    (tset result :id (if (and is-root? opts.root-id)
                         opts.root-id
                         (.. prefix "." (tostring part))))
    (when p.role (tset result :style p.role))
    (when p.bind
      (let [value (. settings p.bind)]
        (when (not= value nil) (tset result :text value))))
    (when (and p.event (not= (. settings p.event) nil) (not= (. settings p.event) ""))
      (tset result :on-event (. settings p.event)))
    (when opts.ui
      ;; Nur in der .ui-Zeile gesetzte Maße/Anordnungen; die Module setzen ihre Rechtecke selbst.
      (each [key value (pairs (or p.props-ui {}))]
        (tset result key (metrics.resolve value)))
      (each [_ entry (ipairs (or p.props-from []))]
        (let [target (. entry 1)
              prop (. entry 2)
              value (. settings prop)]
          ;; Auch Vorgaben des Schemas gelten (etwa checked=false → Marke verborgen); leere Texte nicht.
          (when (and (not= value nil)
                     (not (and (= (type value) :string) (= (length value) 0))))
            (let [mode (. entry 3)]
              (set-target result target (if (= mode :rest) (math.max 0 (- 1 value)) mode (not value) value))))))
      (when p.text-edit-from
        (let [edit (if (= result.text-edit true) {} (copy (or result.text-edit {})))]
          (each [edit-key prop (pairs p.text-edit-from)]
            (let [value (. settings prop)]
              (when (and (. explicit prop) (not= value nil))
                (tset edit edit-key value))))
          (when (> (length (sorted-keys edit)) 0) (tset result :text-edit edit)))))
    (when (and is-root? opts.root-props)
      (each [key value (pairs opts.root-props)]
        (when (not= key :id) (tset result key value))))
    (when (and is-root? opts.nested)
      (tset result :owner nil)
      (tset result :layer nil)
      (tset result :units nil))
    result))

(fn plan-nodes [spec props prefix options]
  "Baut aus Schema und Angaben die ui-Beschreibung. Liefert Wurzel und die Tabelle Teil → Beschreibung."
  (assert (and (= (type prefix) :string) (> (length prefix) 0)) "ui_widgets: Präfix als nicht leerer Text")
  (let [opts (or options {})
        (settings explicit) (properties-with spec props)
        nodes {}]
    (var root nil)
    (each [_ entry (ipairs spec.parts)]
      (let [part (. entry 1)
            p (. entry 2)
            is-root? (= p.parent nil)
            element [(or p.element :free)
                     (element-props (tostring part) p settings explicit prefix part opts is-root?)]]
        (tset nodes part element)
        (when is-root? (set root element))))
    (each [_ entry (ipairs spec.parts)]
      (let [part (. entry 1)
            p (. entry 2)]
        (when p.parent
          (let [parent (. nodes p.parent)]
            (assert parent (.. "ui_widgets: Elternteil fehlt: " (tostring p.parent)))
            (table.insert parent (. nodes part))))))
    (assert root "ui_widgets: kein Wurzelteil")
    (when (and opts.ui opts.style-props opts.style-part)
      (let [node (and (. nodes opts.style-part))]
        (assert node "ui_widgets: für Aussehensangaben fehlt der Teil")
        (each [key value (pairs opts.style-props)]
          (tset (. node 2) key value))))
    (when (and opts.children (> (length opts.children) 0))
      (let [anchor (and opts.children-part (. nodes opts.children-part))]
        (assert anchor "ui_widgets: für Kinder fehlt der Anker")
        (each [_ child (ipairs opts.children)] (table.insert anchor child))))
    (values root nodes)))

(fn plan [spec props prefix options]
  "Baut aus Schema und Angaben die ui-Beschreibung. prefix wird der Anfang jeder Kennung (\"<präfix>.<teil>\").
  options (nur für .ui-Dateien): siehe plan-nodes."
  (plan-nodes spec props prefix options))

(fn state [spec]
  "Kopie des Anfangszustands eines Schemas."
  (copy (or spec.state {})))

;; Die Widgetarten der .ui-Dateien sind beim Laden angemeldet; die Widgetmodule bauen sie über widgets.build
;; unverändert. Die Reihenfolge ist fest, damit Meldungen wiederholbar sind.
(each [_ name (ipairs (sorted-keys catalog.types))]
  (define name (. catalog.types name)))

{:define define :lookup lookup :catalog? catalog? :catalog-entry catalog-entry
 :validate-spec validate-spec :properties properties :properties-with properties-with
 :plan plan :plan-nodes plan-nodes :state state}
