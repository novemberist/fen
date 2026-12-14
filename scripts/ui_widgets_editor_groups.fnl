;; Gruppen der Felder im Inspektor: Eine Spielkomponente nennt im Kopf ihrer Form
;; component einklappbare Gruppen (:groups [[name "Überschrift" feld …] …], Folge frei von der Folge im Struct; wie
;; @export_group in Godot 4, Category in Unreal). ui_widgets_editor_model.fields-of liefert die Felder schon in der
;; Folge der Gruppen, je mit :group und :group-label; hier entstehen die Zwischenüberschriften und ihr Klappzustand.
;; Eingehängt in ui_widgets_editor über das Makro group-ui (ohne eigenen lokalen Namen dort).
(local ui (require :ui))
(local basic (require :ui_widgets_basic))
(local metrics (require :ui_metrics))

(fn state-key [component group]
  "Schlüssel des Klappzustands in der Tabelle :collapsed des Aufrufers: Komponentenart und Gruppe („Npc/movement“).
  Wie beim Abschnitt (section-key) ohne Nummer des Vorkommens: Die Vorkommen einer Art klappen gemeinsam."
  (.. (tostring component) "/" group))

(fn collapsed? [record component group]
  "Ob eine Gruppe zugeklappt ist. Anfangs offen, außer das Schema nennt sie collapsed (layout trägt es ein); bei
  laufendem Filter immer offen, damit ein Treffer nicht in einer zugeklappten Gruppe verschwindet."
  (and (= (or record.filter "") "")
       (= true (. record.collapsed (state-key component group)))))

(fn layout [record group heights row-height]
  "Die Zeilen eines offenen Abschnitts in Folge: {:head true :group :label :height} vor dem ersten Feld jeder Gruppe,
  {:field :index :height} je Feld; die Felder einer zugeklappten Gruppe fehlen. heights nennt die Höhe je Feld
  (Index wie group.fields). Eine Gruppe, deren Felder alle ausgeblendet sind (only), kommt in group.fields nicht vor
  und hat deshalb auch keine Überschrift. Ohne Gruppen genau die Felder."
  (let [items []
        head-height (metrics.get :row-height)]
    (var current nil)
    (each [index field (ipairs group.fields)]
      ;; Eine Gruppe mit collapsed im Schema (Lichtwelle des Lichts) ist anfangs zu; der erste
      ;; Bau trägt das in :collapsed ein, danach gilt, was der Nutzer klappt.
      (when (and field.group field.group-collapsed record.collapsed (not= field.group current))
        (let [key (state-key group.component field.group)]
          (when (= nil (. record.collapsed key)) (tset record.collapsed key true))))
      (when (and field.group (not= field.group current))
        (table.insert items {:head true :group field.group :label (or field.group-label field.group)
                             :height head-height}))
      (set current field.group)
      (when (not (and field.group (collapsed? record group.component field.group)))
        (table.insert items {: field : index :height (or (. heights index) row-height)})))
    items))

(fn build-head [record group item x y w h index]
  "Baut die Zwischenüberschrift einer Gruppe: Winkel und Name, eine Stufe eingerückt unter dem Kopf des Abschnitts,
  ohne eigenen Flächenton (Rolle :table-row, Überfahren hebt sie); ein Klick auf die ganze Zeile klappt die Gruppe
  (heading-action). Legt sie in heading-elements (Umlegen über place-header, Klick) und sections (Abräumen)."
  (let [ids {}
        prefix (.. record.prefix ".group" index "." item.group)
        gap (metrics.get :gap-small)
        twisty-width (metrics.get :number-step-symbol)
        inset (+ (or (and record.cols record.cols.inner-x) (metrics.get :padding)) (metrics.get :tree-indent))
        name-x (+ x inset twisty-width gap)
        collapsed (collapsed? record group.component item.group)
        head (ui.build-under
              ;; Rolle der Baumzeilen (:table-row): im Editor ohne eigene Fläche, Überfahren hebt sie eine Stufe (wie
              ;; Godots Inspektorgruppen); ohne Rolle zeichnete die Engine eine helle Fläche.
              [:box {:id (.. prefix ".row") :style :table-row :rect [x y w h] :layout :free
                     :pointer {:hit true :cursor :pointer}}
               [:box {:id (.. prefix ".twisty")
                      :rect [(+ x inset) (+ y (math.floor (/ (- h twisty-width) 2))) twisty-width twisty-width]
                      :style :symbol :align-y :center :symbol (if collapsed "chevron-right" "chevron-down")
                      :symbol-size twisty-width :pointer {:ignore true}}]]
              {:parent (or record.body record.root) :ids ids})
        name (basic.label {:parent head :rect [name-x y (math.max 24 (- w (- name-x x) gap)) h] :text item.label
                           :elide true :font record.font :size record.size})]
    (table.insert record.sections {:kind :group-head :root head :rel-y (- y (or record.viewport-y 0)) :height h})
    (table.insert record.heading-elements
                  {:element head :component group.component :occurrence group.occurrence :group item.group
                   :name-record name :label item.label :collapsed collapsed
                   :twisty (. ids (.. prefix ".twisty")) :twisty-off inset :twisty-width twisty-width
                   :symbol-off 0 :symbol-size 0 :name-off (- name-x x) :gap gap :source-size 0 :tool-room 0
                   :rel-y (- y (or record.viewport-y 0)) :height h})
    head))

(fn toggle [record component group]
  "Klappt eine Gruppe auf oder zu (der Aufrufer baut die Zeilen neu). Bei laufendem Filter sind alle Gruppen offen;
  ein Klick ändert dann nichts (sonst wäre die Gruppe nach dem Leeren des Filters unerwartet zu)."
  (when (= (or record.filter "") "")
    (let [key (state-key component group)]
      (tset record.collapsed key (not (= true (. record.collapsed key)))))))

(fn heads [record component]
  "Die Zwischenüberschriften im Inspektor, wahlweise nur einer Komponente: [{:group :label :element :collapsed
  :occurrence}] in Folge (für Prüfungen und echte Klicks)."
  (icollect [_ entry (ipairs (or (and record record.heading-elements) []))]
    (when (and entry.group (or (not component) (= (tostring entry.component) (tostring component))))
      {:group entry.group :label entry.label :element entry.element :collapsed entry.collapsed
       :occurrence entry.occurrence})))

{: state-key : collapsed? : layout : build-head : toggle : heads}
