;; Reine Rechnung der Editorwerkzeuge. Ohne Engine: Schemaart → Widgetart, Werte zu Text und zurück,
;; Zeilen des Inspektors, Baum aus einem Dokument, Pfadprüfung der Ressourcenliste, Filter der Konsole und die
;; Abbildung Wert ↔ Regleranteil. Die Module mit Engine (ui_widgets_editor, -tree, -resources, -console) bauen
;; daraus ihre Widgets; hier entstehen keine Elemente.
;;
;;   (local model (require :ui_widgets_editor_model))
;;   (model.editor-kind (cv.field-of :body :mass))          ; => :number
;;   (model.value-text :vector (cv.field-of :transform :position) [1 0 -2])
;;   (model.tree-rows doc.data {})                          ; => Zeilen {:id :label :depth ...}
;;
;; Keine Tabellen je Schritt: Die Funktionen legen nur an, wo der Aufrufer neu aufbaut (Auswahl, Dokumentstand).
(local cv (require :component_values))
(local ct (require :component_types))
(local nc (require :number_codec))
(local form-model (require :ui_widgets_form_model))
(local lang (require :lang))
(local t lang.t)

(local scalar-codec (nc.scalar-codec "%.6g"))
(local kinds {:model [".glb" ".gltf" ".obj"] :image [".png" ".jpg" ".jpeg"]
              :scene [".scene"] :script [".fnl" ".lua"] :ui [".ui"] :audio [".wav" ".ogg"]
              :video [".mp4" ".webm"] :environment [".environment"] :material [".material"] :nodegroup [".nodegroup"] :animgraph [".animgraph"]
              :lightmaps [".lightmaps"] :timeline [".timeline"]})
(local kind-labels {:model "w.editor_model.kind_model" :image "w.editor_model.kind_image"
                    :scene "w.editor_model.kind_scene" :script "w.editor_model.kind_script"
                    :ui "w.editor_model.kind_ui" :audio "w.editor_model.kind_audio"
                    :video "w.editor_model.kind_video"
                    :environment "w.editor_model.kind_environment" :material "w.editor_model.kind_material"
                    :nodegroup "w.editor_model.kind_nodegroup"
                    :animgraph "w.editor_model.kind_animgraph" :lightmaps "w.editor_model.kind_lightmaps"
                    :timeline "w.editor_model.kind_timeline" :other "w.editor_model.kind_other"})

;; --- Schemaart → Widgetart und Texte ---

(fn editor-kind [field]
  "Die Widgetart einer Schemaart: :number, :switch, :choice, :color, :vector, :entity, :entities (Liste von Verweisen),
  :asset, :text, :tags, :list oder
  :material (eine Zeile der Materialien je Teil; der Wert kommt aus dem Plan, nicht aus dem Dokument)."
  (if (= field nil) :text
      (case field.type
        :number :number
        :integer :number
        :angle :number
        :boolean :switch
        :enum :choice
        :color :color
        :vector3 :vector
        ;; Zwei Zahlen (Godots Vector2-Eigenschaft; Perioden eines Musterknotens), dasselbe Vektorfeld mit zwei
        ;; Komponenten (vector-count).
        :vector2 :vector
        :entity :entity
        :asset :asset
        :material :material
        :preview :preview
        ;; Eine Zeile mit einem Knopf und dem Text seines Standes (etwa „Backen“ der Reflexionsprobe).
        :action :action
        ;; Liste von Verweisen (items entity, etwa waypoints des Npc): Einträge einzeln mit Wähler (:entities).
        :list (if (and field (= field.items :entity)) :entities (and field field.items) :tags :list)
        _ :text)))

(fn codec-of [field]
  "Der Zahlenformatierer einer Schemaart (Ganzzahlfelder und Felder mit :whole ganz, sonst sechs gültige Stellen)."
  (if (and field (or (= field.type :integer) field.whole)) nc.integer-codec scalar-codec))

(fn vector-count [field]
  "Die Zahl der Komponenten eines Vektorfelds: 2 für :vector2, sonst 3."
  (if (and field (= field.type :vector2)) 2 3))

(fn triple-text [value]
  "Drei Zahlen als „1, 0.5, -2“ (zwei Zahlen eines :vector2 als „8, 4“); sonst der Text selbst."
  (if (and (= (type value) :table) (>= (length value) 3))
      (.. (tostring (. value 1)) ", " (tostring (. value 2)) ", " (tostring (. value 3)))
      (and (= (type value) :table) (= (length value) 2))
      (.. (tostring (. value 1)) ", " (tostring (. value 2)))
      (tostring (or value ""))))

(fn parse-pair [field text]
  "Zwei Zahlen aus „8, 4“ für ein :vector2 (genau ein Komma), in den Grenzen des Felds: die Liste oder nil und der
  Grund."
  (let [comma (string.find text "," 1 true)
        x (and comma (tonumber (string.sub text 1 (- comma 1))))
        y (and comma (not (string.find text "," (+ comma 1) true)) (tonumber (string.sub text (+ comma 1))))
        finite (fn [v] (and v (= v v) (not= v math.huge) (not= v (- math.huge))))
        low field.min
        high field.max]
    (if (not (and (finite x) (finite y))) (values nil (.. "„" text "“ sind nicht zwei Zahlen mit Komma"))
        (or (and low (or (< x low) (< y low))) (and high (or (> x high) (> y high))))
        (values nil (.. text ": erwartet "
                        (if (and low high) (.. (tostring low) " bis " (tostring high))
                            low (.. "mindestens " (tostring low))
                            (.. "höchstens " (tostring high)))))
        [x y])))

(fn value-text [kind field value]
  "Der Text, den das Widget zu einem Wert zeigt (Feld für den Zahlen- und Vektorweg; Tags mit Komma)."
  (if (= value nil) ""
      (or (= kind :tags) (= kind :entities)) (if (= (type value) :table) (table.concat value ", ") (tostring value))
      (= kind :number) (if (= (type value) :number) (nc.print-number (codec-of field) value) (tostring value))
      (or (= kind :vector) (= kind :color)) (triple-text value)
      (= kind :switch) (if (= value true) "true" "false")
      (tostring value)))

(fn parse-field [field text]
  "Ein Wert aus dem Text eines Widgets, geprüft nach dem Schema: der Wert oder nil und der Grund. Ohne Schema gilt der
  Text (Spielkomponenten und freie Felder)."
  (if (= field nil) (values nil (t :w.editor_model.not_editable))
      (= field.type :list) (if field.items (cv.from-text field (or text ""))
                               (values nil (t :w.editor_model.not_editable)))
      (= field.type :text) (values (or text "") nil)
      (= field.type :vector2) (parse-pair field (or text ""))
      (cv.from-text field (or text ""))))

(fn parse-widget-text [kind field text]
  "Wert zu einem Text des Widgets; für den Zahlenweg mit dem Codec, für Vektoren und Farben als drei Zahlen."
  (if (= kind :number)
      (let [value (nc.parse-number (codec-of field) (or text ""))]
        (if value (values value nil) (values nil (t :w.editor_model.not_number))))
      (parse-field field text)))

(fn choices [field]
  "Die Wörter einer Auswahl (leer ohne Schema)."
  (or (and field field.choices) []))

(fn choice-items [field]
  "Die Einträge des Auswahlfelds: die Wörter von choices, mit Beschriftung aus der Tabelle field.labels (Wort → Text),
  wo das Feld eine nennt (Materialeditor: „Klarlack“ für coat); die Bindung rechnet weiter mit den Wörtern."
  (let [labels (and field field.labels)]
    (if labels
        (icollect [_ word (ipairs (choices field))] {:id word :label (or (. labels word) word)})
        (choices field))))

;; --- Dokument: Block, Feld, Überschreiben ---

(fn split-key [key]
  "(values Kopf Pfad) einer Kennung: „lampe-2/licht“ → „lampe-2“ „licht“; ohne Schrägstrich nur der Kopf."
  (let [slash (key:find "/" 1 true)]
    (if slash (values (key:sub 1 (- slash 1)) (key:sub (+ slash 1))) key)))

(fn block-of [data unit]
  "(values Block Pfad in der Vorlage) zu einer Einheit; der Block ist nil, wenn es sie nicht gibt."
  (let [(head inner) (split-key unit)]
    (values (. data.by-key head) inner)))

(fn block-name [data key]
  "Name des Blocks zu einer Kennung für Meldungen und Statuszeile (eine Kennung wie „cb511ab2e7fe“ ist kein Text für
  Menschen); ohne Block oder Namen die Kennung selbst."
  (let [block (and data key (block-of data key))]
    (or (and block block.name (not= block.name "") block.name) key)))

(fn field-text [component key]
  "Der Text eines Felds einer gelesenen Komponente (nil, wenn es fehlt; Feld auch mit _ statt -)."
  (var found nil)
  (when component
    (each [_ field (ipairs component.fields) &until (not= found nil)]
      (when (or (= field.key key) (= (field.key:gsub "_" "-") (key:gsub "_" "-")))
        (set found field.text))))
  found)

(fn override-entry [block target component]
  "Die Zeile override target component im Block eines Exemplars oder nil."
  (var found nil)
  (when block
    (each [_ override (ipairs (or block.overrides [])) &until found]
      (when (and (= override.target target) (= override.component.name component))
        (set found override))))
  found)

(fn component-occurrence [block component occurrence]
  "Die Komponente der Einheit: ohne occurrence die erste Zeile, sonst das genannte Vorkommen in Dateifolge.
  Ein Vorkommen außerhalb der Zeilen gibt es nicht: nil (kein stiller Rückfall auf die erste Zeile)."
  (if (not block) nil
      (not occurrence) (. block.by-component component)
      (let []
        (var count 0)
        (var found nil)
        (each [_ other (ipairs (or block.components [])) &until found]
          (when (= (tostring other.name) (tostring component))
            (set count (+ count 1))
            (when (= count occurrence) (set found other))))
        found)))

(fn component-of [data unit component occurrence]
  "(values Komponente Pfad): die gelesene Komponente der Einheit (eigene Zeile oder override); Pfad nil für eine
  eigene Kennung. occurrence wählt bei mehreren Exemplaren derselben Art das Vorkommen in Dateifolge; an einem Kind
  eines Exemplars gibt es je Komponente nur eine Zeile override, ein zweites Vorkommen hat dort keine."
  (let [(block inner) (block-of data unit)]
    (if inner
        (if (and occurrence (> occurrence 1))
            (values nil inner)
            (let [override (override-entry block inner component)]
              (values (and override override.component) inner)))
        (values (component-occurrence block component occurrence) nil))))

(fn present-field? [data unit component field occurrence]
  "Ob das Feld in der Datei steht (eigene Zeile oder override) — dann lässt es sich zurücksetzen. occurrence zählt
  mehrfache Exemplare derselben Art einzeln."
  (let [(entry _) (component-of data unit component occurrence)]
    (if (not= (field-text entry field) nil) true false)))

(fn template-value [template component field occurrence]
  "Der Wert eines Felds im Block der Vorlage (scene_edit.template-block) im genannten Vorkommen der Art: Quelle und
  Exemplar schichten Rang gegen Rang, wie die Laufzeit es tut (scene_nodes.layer). nil, wenn die Vorlage dieses
  Vorkommen nicht hat oder es nicht setzt; ohne occurrence gilt die erste Zeile."
  (let [entry (component-occurrence template component occurrence)]
    (when entry
      (let [text (field-text entry field)
            found (. entry.values field)]
        (if (not= found nil) found
            (let [other (. entry.values (pick-values 1 (field:gsub "_" "-")))]
              (if (not= other nil) other text)))))))

(fn override-field? [data unit component field template occurrence]
  "Ob das Feld eine Überschreibung der Vorlage ist: aus einer Zeile override (Kind eines Exemplars) oder aus dem
  Block eines Exemplars (seine eigenen Zeilen überschreiben die Vorlage). template (freiwillig, Block der Vorlage):
  Eine Komponente, die die Vorlage gar nicht hat (parent eines Exemplars), überschreibt nichts. occurrence zählt
  mehrfache Exemplare derselben Art einzeln."
  (let [(block inner) (block-of data unit)]
    (if (not block) false
        (and template (= nil (. template.by-component component))) false
        inner
        ;; Ein Kind hat eine Zeile override je Komponente; ein zweites Vorkommen der Vorlage überschreibt dort nichts.
        (if (and occurrence (> occurrence 1)) false
            (let [override (override-entry block inner component)]
              (if (and override (not= (field-text override.component field) nil)) true false)))
        (if (and (or block.prefab block.node)
                 (not= (field-text (component-occurrence block component occurrence) field) nil)) true false))))

(fn visible? [block]
  "Ob eine Entity sichtbar ist (look.visible fehlt oder ist true)."
  (let [look (and block (. block.by-component :look))]
    (not= (and look (. look.values :visible)) false)))

(fn custom-icon [block]
  "Das Symbol, das jemand der Entity ausdrücklich gegeben hat (Komponente editor, Feld icon), sonst nil."
  (let [entry (and block (. block.by-component :editor))
        text (and entry (. entry.values :icon))]
    (and (= (type text) :string) (> (length text) 0) text)))

(fn start-marker? [block]
  "Ob eine Marke (Entity nur mit Lage) ein Startpunkt ist: Kennung oder Name beginnt mit „start“ oder „spawn“
  (Start, Startpunkt, Spawn-1 …), wie Unreals PlayerStart; die übrigen Marken bleiben der Pin."
  (let [words [(string.lower (tostring (or block.key ""))) (string.lower (tostring (or block.name "")))]]
    (accumulate [found false _ word (ipairs words) &until found]
      (or (not= nil (word:match "^start")) (not= nil (word:match "^spawn"))))))

(fn node-symbol [block game-icons]
  "Symbol einer Baumzeile, in fester Rangfolge: 1. die eigene Wahl (Komponente editor), 2. das Symbol einer
  Spielkomponente (game-icons: Name → Symbol aus dem Makro component, die erste in Dateifolge), 3. Exemplar einer
  Vorlage, 4. die Komponente der Engine mit dem kleinsten Rang (api/components.json: Kamera, Licht, Gelände, Zone,
  …, zuletzt das Modell), 5. sonst eine Marke (eine Entity nur mit Lage): die Fahne `flag`, wenn Kennung oder Name mit
  „start“ oder „spawn“ beginnt, sonst der Pin.
  Zweiter Wert: :game, wenn das Symbol von einer Spielkomponente kommt (Farbe der Art Skript)."
  (let [custom (custom-icon block)]
    (var found custom)
    (var origin nil)
    (when (and (not found) block game-icons)
      (each [_ component (ipairs (or block.components [])) &until found]
        (let [icon (. game-icons (tostring component.name))]
          (when icon (set found icon) (set origin :game)))))
    (when (and (not found) block block.prefab) (set found "prefab"))
    (when (and (not found) block)
      (var best nil)
      (each [_ component (ipairs (or block.components []))]
        (let [rank (cv.rank component.name)]
          (when (and rank (or (= best nil) (< rank best.rank)))
            (set best {: rank :icon (cv.icon component.name)}))))
      (when best (set found best.icon)))
    (values (or found (if (and block (start-marker? block)) "flag" "marker")) origin)))

(fn component-names-of [block]
  "Die Komponentennamen eines Blocks in Dateifolge (für den Filter „Name oder Komponente“), dazu der Anzeigename
  einer Komponente der Engine („modell“ für model) und der Name in der Sprache der Oberfläche aus
  schema.<name>.label („model“ auf Englisch, „spielfigur“ für PlayerFigure), dazu die Tags der Entity, alles klein."
  (let [names []]
    (each [_ component (ipairs (or block.components []))]
      (let [name (tostring component.name)
            label (cv.label name)
            key (.. "schema." name ".label")
            shown (if (lang.has? key) (t key) label)]
        (table.insert names (string.lower name))
        (when (not= label name) (table.insert names (string.lower label)))
        (when (and (not= shown label) (not= shown name)) (table.insert names (string.lower shown)))
        ;; Tags (Komponente tags): Der Filter des Szenenbaums findet Entities auch über ihre Etiketten.
        (when (= name "tags")
          (let [list (or (and component.values (. component.values :list)) [])]
            (each [_ tag (ipairs list)] (table.insert names (string.lower (tostring tag))))))))
    names))

(fn template-filter-names [data unit block]
  "Die Namen für den Filter einer Zeile, die aus einer Vorlage kommt: die Komponenten und Tags des Vorlagenblocks
  und die einer Überschreibung, die die Vorlage gar nicht hat (eine override-Zeile kann eine Komponente ergänzen)."
  (let [names (component-names-of block)
        (root inner) (split-key unit)
        document (and data (. data.by-key root))]
    (when (and inner document)
      (each [_ override (ipairs (or document.overrides []))]
        (when (= override.target inner)
          (let [name (tostring override.component.name)]
            (when (not (. (or block.by-component {}) override.component.name))
              (let [label (cv.label name)
                    key (.. "schema." name ".label")
                    shown (if (lang.has? key) (t key) label)]
                (table.insert names (string.lower name))
                (when (not= label name) (table.insert names (string.lower label)))
                (when (and (not= shown label) (not= shown name)) (table.insert names (string.lower shown)))))
            ;; Tags auch dann, wenn die Vorlage schon welche hat: Die Zeile ersetzt ihre Liste.
            (when (= name "tags")
              (each [_ tag (ipairs (or (and override.component.values (. override.component.values :list)) []))]
                (table.insert names (string.lower (tostring tag)))))))))
    names))

(fn template-visible [data unit block]
  "Ob eine Zeile aus einer Vorlage sichtbar ist: der Wert der Vorlage, den eine override-Zeile der Szene (look.visible
  am Kind) ersetzt; ohne look sichtbar."
  (let [(root inner) (split-key unit)
        document (and data (. data.by-key root))
        override (and inner document (override-entry document inner :look))
        text (and override (field-text override.component :visible))]
    (if (not= text nil)
        (not= text "false")
        (visible? block))))

(fn filter-rows [rows query]
  "Filtert die Baumzeilen nach Name oder Komponente (Groß-/Kleinschreibung gleich). Ein Treffer zeigt seine
  Vorfahren und alle seine Kinder; die gespeicherte Aufklappung bleibt unberührt (während des Filters offen)."
  (if (= query "")
      rows
      (let [self {}
            below {}
            inside {}
            keeps []]
        (each [_ row (ipairs rows)]
          (var hit? false)
          (when (not= nil (string.find (string.lower (tostring row.label)) query 1 true))
            (set hit? true))
          (each [_ name (ipairs (or row.components [])) &until hit?]
            (when (not= nil (string.find name query 1 true)) (set hit? true)))
          (tset self row.id (= hit? true)))
        ;; Nachkommen eines Treffers: von unten nach oben mitführen.
        (for [index (length rows) 1 -1]
          (let [row (. rows index)]
            (when (or (. self row.id) (. below row.id))
              (tset below row.id true)
              (when row.parent (tset below row.parent true)))))
        ;; Treffer und alles unter einem Treffer; die Vorfahren eines Treffers bleiben sichtbar.
        (each [_ row (ipairs rows)]
          (let [parent-inside (. inside (or row.parent ""))]
            (when (or (. self row.id) parent-inside)
              (tset inside row.id true))))
        (each [_ row (ipairs rows)]
          (when (or (. inside row.id) (. below row.id))
            (let [copy {}]
              (each [key value (pairs row)] (tset copy key value))
              (set copy.expanded true)
              (table.insert keeps copy))))
        keeps)))

(fn glb-keys-of [imports]
  "Die Kennungen @Knoten aller Knoten unter den Zeilen import (Menge)."
  (let [keys {}]
    (var walk nil)
    (set walk (fn [specs]
                (each [_ spec (ipairs (or specs []))]
                  (tset keys spec.id true)
                  (walk spec.children))))
    (each [_ entry (ipairs (or imports []))] (walk entry.children))
    keys))

(fn tree-rows [data locked expanded query game-icons template-children import-children]
  "Zeilen des Dokumentbaums in Dateifolge, Tiefe über parent. locked nennt Kennungen, die gesperrt sind (Zustand des
  Editors, keine Angabe im Dokument); expanded sagt je Kennung, ob ein Zweig offen ist (ohne Eintrag offen).
  query filtert nach Name oder Komponente (leer: alle Zeilen). game-icons: Symbole der Spielkomponenten.
  template-children (freiwillig, Funktion Kennung → Baum aus {:id :label :block :children}) führt die Kinder eines
  Exemplars einer Vorlage als Zeilen, geschachtelt, mit dem Vorlagensymbol; ohne Angabe oder ohne Exemplare
  bleibt der Baum ohne sie. import-children (freiwillig, Liste je Zeile import {:id :label :line :children} mit
  Knoten {:id \"@Name\" :label :block :children}) führt die Knoten einer glb an der Stelle ihrer Zeile
  import; ein Block entity @Knoten steht dann in der Zeile seines Knotens, nicht noch einmal für sich."
  (let [blocks data.entities
        imports (or import-children [])
        glb-keys (glb-keys-of imports)
        children {}
        roots []
        locked (or locked {})
        expanded (or expanded {})
        position {}]
    (each [index line (ipairs (or data.lines []))] (tset position line index))
    (each [_ block (ipairs blocks)]
      (let [parent (. block.by-component :parent)
            key (and parent (. parent.values :entity))
            target (and key (. data.by-key key))]
        (if (. glb-keys block.key) nil
            (and key (. glb-keys key) (not= key block.key))
            (do
              (when (not (. children key)) (tset children key []))
              (table.insert (. children key) block))
            (and target (not= target block))
            (do
              (when (not (. children target.key)) (tset children target.key []))
              (table.insert (. children target.key) block))
            (table.insert roots {: block :at (or (. position block.line) 0)}))))
    (each [_ entry (ipairs imports)]
      (table.insert roots {:import entry :at (or (. position entry.line) 0)}))
    (table.sort roots (fn [left right] (< left.at right.at)))
    (let [rows []
          stack []
          seen {}]
      (fn push-template [specs depth parent hidden]
        "Legt die Zeilen eines Vorlagenzweigs samt seiner Kinder auf den Stapel (in Folge)."
        (for [index (length specs) 1 -1]
          (table.insert stack {:spec (. specs index) :depth depth :parent parent :hidden hidden})))
      (fn push-glb [specs depth parent hidden]
        (for [index (length specs) 1 -1]
          (table.insert stack {:glb (. specs index) :depth depth :parent parent :hidden hidden})))
      (fn push-blocks [key depth hidden]
        (let [kids (or (. children key) [])]
          (for [index (length kids) 1 -1]
            (table.insert stack {:block (. kids index) :depth depth :parent key :hidden hidden}))))
      (fn template-of-block [block]
        (and template-children block.prefab (template-children block.key)))
      (for [index (length roots) 1 -1]
        (let [root (. roots index)]
          (if root.import
              (table.insert stack {:import root.import :depth 0 :parent nil :hidden false})
              (table.insert stack {:block root.block :depth 0 :parent nil :hidden false}))))
      (while (> (length stack) 0)
        (let [entry (table.remove stack)]
          (if entry.import
              (let [spec entry.import]
                ;; Die Zeile import: die Datei selbst, keine Entity; ihre Knoten darunter.
                (table.insert rows {:id spec.id :label spec.label :depth entry.depth :parent nil :visible true
                                    :locked false :enabled true :expanded (not= (. expanded spec.id) false)
                                    :components [] :symbol "cube" :import spec.path :node false :prefab false})
                (push-glb (or spec.children []) (+ entry.depth 1) spec.id false))
              entry.glb
              (let [spec entry.glb
                    own (. data.by-key spec.id)
                    block (or own spec.block)
                    visible (visible? (if (and own (. own.by-component :look)) own spec.block))
                    is-locked (= (. locked spec.id) true)]
                (when (not (. seen spec.id))
                  (tset seen spec.id true)
                  ;; Erbe: ein Knoten der glb; trägt die Szene eine Abweichung (Block entity @Knoten oder remove), ist
                  ;; sie markiert (:overridden).
                  (table.insert rows {:id spec.id :label spec.label :depth entry.depth :parent entry.parent
                                      :visible visible :locked is-locked :enabled true
                                      :inherited-hidden (and visible entry.hidden)
                                      :dim (if (not visible) :own entry.hidden :inherited nil)
                                      :toggles [{:symbol (if visible "eye" "eye-off") :strong (not visible)}
                                                {:symbol (if is-locked "lock-closed" "lock-open") :strong is-locked}]
                                      :expanded (not= (. expanded spec.id) false)
                                      :components (component-names-of block)
                                      :symbol (node-symbol (if (and own (custom-icon own)) own spec.block) game-icons)
                                      :symbol-game (= :game (select 2 (node-symbol (if (and own (custom-icon own)) own spec.block)
                                                                                   game-icons)))
                                      :prefab false :node true
                                      :glb true :overridden (or (not= own nil) spec.changed)})
                  (push-blocks spec.id (+ entry.depth 1) (or entry.hidden (not visible)))
                  (push-glb (or spec.children []) (+ entry.depth 1) spec.id (or entry.hidden (not visible)))))
              entry.spec
              (let [spec entry.spec
                    visible (template-visible data spec.id spec.block)
                    is-locked (= (. locked spec.id) true)]
                (when (not (. seen spec.id))
                  (tset seen spec.id true)
                  ;; Ein Kind einer Vorlage trägt das Vorlagensymbol; so ist der Zweig als Vorlage zu erkennen.
                  (table.insert rows {:id spec.id :label (or spec.label spec.id) :depth entry.depth
                                      :parent entry.parent
                                      :visible visible :locked is-locked :enabled true
                                      :inherited-hidden (and visible entry.hidden)
                                      :dim (if (not visible) :own entry.hidden :inherited nil)
                                      :toggles [{:symbol (if visible "eye" "eye-off") :strong (not visible)}
                                                {:symbol (if is-locked "lock-closed" "lock-open") :strong is-locked}]
                                      :expanded (not= (. expanded spec.id) false)
                                      :components (template-filter-names data spec.id spec.block)
                                      :symbol "prefab" :prefab true :template true :node false})
                  (push-template (or spec.children []) (+ entry.depth 1) spec.id
                                 (or entry.hidden (not visible)))))
              (let [block entry.block
                    visible (visible? block)
                    is-locked (= (. locked block.key) true)]
                (when (not (. seen block.key))
                  (tset seen block.key true)
                  ;; Die Sperre gilt nur im 3D-Fenster; im Baum bleibt jede Zeile wählbar. Auge und Schloss stehen
                  ;; als Umschalter in jeder Zeile: „aus“ (unsichtbar, gesperrt) kräftig, „an“ blass. Unsichtbar macht den
                  ;; Namen deutlich blasser, durch den Elternteil verborgen nur blass (das eigene Auge bleibt).
                  (table.insert rows {:id block.key :label (or block.name block.key) :depth entry.depth
                                      :parent entry.parent
                                      :visible visible :locked is-locked :enabled true
                                      :inherited-hidden (and visible entry.hidden)
                                      :dim (if (not visible) :own entry.hidden :inherited nil)
                                      :toggles [{:symbol (if visible "eye" "eye-off") :strong (not visible)}
                                                {:symbol (if is-locked "lock-closed" "lock-open") :strong is-locked}]
                                      :expanded (not= (. expanded block.key) false)
                                      :components (component-names-of block)
                                      :symbol (node-symbol block game-icons) :prefab (not= block.prefab nil)
                                      :symbol-game (= :game (select 2 (node-symbol block game-icons)))
                                      :node (not= block.node nil)})
                  (let [templ (template-of-block block)]
                    ;; Die Zeilen der Vorlage stehen vor den eigenen Kindern des Blocks; der Stapel kehrt die Folge um.
                    (push-blocks block.key (+ entry.depth 1) (or entry.hidden (not visible)))
                    (when templ
                      (push-template templ (+ entry.depth 1) block.key
                                     (or entry.hidden (not visible))))))))))
      (filter-rows rows (string.lower (or query ""))))))

(fn unit-label [data unit]
  "Der Name einer Einheit: der Blockname, bei einem Kind einer Vorlage die Kennung selbst."
  (let [(block inner) (block-of data unit)]
    (if inner unit
        (or (and block (or block.name block.key)) unit))))

(fn component-names [data unit explicit template]
  "Die Komponenten einer Einheit in Dateifolge; explicit nennt sie für ein Kind einer Vorlage, dessen Block sie nicht
  führt (dort steht nur, was überschrieben ist). Am Kind eines Exemplars kommen die Komponenten der Vorlage dazu
  (template: der aufgelöste Block, `scene_edit.template-block`), auch ohne eigene Zeile (I3); ihre Folge ist die der
  Vorlage, danach eine nur in einer Überschreibung ergänzte Komponente. Die Zeilen parent und prefab der Vorlage sind
  keine Felder der Entity (die Eltern ändert die Vorlage), eine mit `remove <Kind> <Komponente>` herausgenommene gilt
  nicht. Komponenten nur für den Editor (hidden, etwa editor) fehlen."
  (let [result []
        seen {}
        structural {:parent true :prefab true}]
    (if explicit
        (each [_ name (ipairs explicit)]
          (when (not (cv.hidden? name)) (table.insert result name)))
        (let [(block inner) (block-of data unit)]
          (if inner
              (do
                (each [_ remove (ipairs (or (and block block.removes) []))]
                  (when (and (= remove.target inner) remove.component) (tset seen remove.component true)))
                (each [_ component (ipairs (or (and template template.components) []))]
                  (when (and (not (cv.hidden? component.name)) (not (. structural (tostring component.name)))
                             (not (. seen component.name)))
                    (tset seen component.name true)
                    (table.insert result component.name)))
                (when block
                  (each [_ override (ipairs (or block.overrides []))]
                    (when (and (= override.target inner)
                               (not (cv.hidden? override.component.name))
                               (not (. seen override.component.name)))
                      (tset seen override.component.name true)
                      (table.insert result override.component.name)))))
              ;; Erbe (Knoten einer glb, Wurzel eines Exemplars): erst die Komponenten der Quelle, ohne die mit
              ;; `remove @Knoten komp` herausgenommenen, dann die nur im eigenen Block ergänzten.
              (let [node (and (= (unit:sub 1 1) "@") (unit:sub 2))]
                (when node
                  (each [_ remove (ipairs (or data.removes []))]
                    (when (and (= remove.node node) remove.component) (tset seen remove.component true))))
                (when (and template (or node (and block block.prefab)))
                  (each [_ component (ipairs (or template.components []))]
                    (when (and (not (cv.hidden? component.name)) (not (. structural (tostring component.name)))
                               (not (. seen component.name)))
                      (tset seen component.name true)
                      (table.insert result component.name))))
                (when block
                  (each [_ component (ipairs block.components)]
                    (when (and (not (cv.hidden? component.name)) (not (. seen component.name)))
                      (tset seen component.name true)
                      (table.insert result component.name))))))))
    result))

(fn schema-text [key fallback]
  "Der Text zu einem Schlüssel der Überlagerung `schema.…` (assets/lang), sonst der Text des Schemas."
  (if (and fallback (lang.has? key)) (t key) fallback))

(fn readable-name [name]
  "Lesbare Vorgabe aus einem Feldnamen, wenn weder Schema noch Sprachdatei eine Beschriftung nennen:
  „move-speed“ → „Move speed“ (nur das erste Wort groß, Bindestriche zu Leerzeichen)."
  (let [text (tostring name)
        rest (text:sub 2)
        (spaced _) (rest:gsub "-" " ")]
    (.. (string.upper (text:sub 1 1)) spaced)))

(fn field-label [component field]
  "Die Beschriftung eines Felds: der Schlüssel `label-key` des Schemas (oder `schema.<component>.<feld>.label`)
  in der gewählten Sprache, sonst der Text des Schemas, sonst die lesbare Vorgabe aus dem Namen."
  (schema-text (or (and field field.label-key)
                   (and component field (.. "schema." (tostring component) "." (tostring field.name) ".label")))
               (or (and field field.label) (readable-name (and field field.name)))))

(fn unit-text-of [unit]
  (let [word (and unit (unit:match "^%a+$") (unit:lower))]
    (if word (schema-text (.. "schema.unit." word) unit) unit)))

(fn choice-key [word]
  "Teil eines Sprachschlüssels zu einem Wort der Auswahl: + wird `plus` (Schlüssel kennen nur Buchstaben, Ziffern,
  `.`, `-` und `_`; Ausgang `+x` der Leiter)."
  (pick-values 1 (string.gsub (tostring word) "%+" "plus")))

(fn localize-field [component field]
  "Eine Kopie des Schemafelds mit Beschriftung, Beschreibung und Einheit in der gewählten Sprache (Überlagerung
  `schema.<component>.<feld>.label|description`, `schema.unit.<einheit>`); ohne Eintrag bleibt der Text des Schemas.
  Ohne Feld nil."
  (when field
    (let [copy {}]
      (each [key value (pairs field)] (tset copy key value))
      (set copy.label (field-label component field))
      (set copy.description (schema-text (.. "schema." (tostring component) "." (tostring field.name) ".description")
                                         field.description))
      (set copy.unit (unit-text-of field.unit))
      ;; Wörter einer Auswahl in der gewählten Sprache (`schema.<component>.<feld>.choice.<word>`); ohne Eintrag
      ;; bleibt das Wort. Die Bindung rechnet weiter mit den Wörtern (choice-items). Die Engine-Komponenten tragen Namen für alle Wörter, Spielkomponenten über die Sprachdatei ihres Projekts
      ;; (lang.set-overlay); der Hinweis des Felds nennt die Wörter der Datei.
      (when (and field.choices (not field.labels))
        (let [labels {}
              pairs-text []]
          (var any false)
          (each [_ word (ipairs field.choices)]
            (let [key (.. "schema." (tostring component) "." (tostring field.name) ".choice." (choice-key word))]
              (when (lang.has? key)
                (set any true)
                (tset labels word (t key))
                (table.insert pairs-text (t :w.editor_model.choice_pair {:label (t key) :word word})))))
          (when any
            (set copy.labels labels)
            (set copy.description (.. (or copy.description "") (if (and copy.description (not= copy.description ""))
                                                                    "\n" "")
                                      (t :w.editor_model.choice_words {:list (table.concat pairs-text ", ")}))))))
      copy)))

(var localized-revision -1)
(local localized {})

(fn component-info [name project]
  "Anzeige einer Komponente im Inspektor: {:label :icon :description :engine}. Eine Komponente der Engine nimmt
  Anzeigename, Symbol und Beschreibung aus dem Schema; eine Spielkomponente trägt sie aus dem Makro component
  (project: Name → {:label :icon :description}, aus den Skripten des Projekts gelesen), sonst ihren Namen."
  (let [entry (cv.component name)
        game (and project (. project (tostring name)))]
    (if entry
        {:label (schema-text (.. "schema." (tostring name) ".label") entry.label) :icon entry.icon
         :description (schema-text (.. "schema." (tostring name) ".description") entry.description) :engine true}
        ;; Eine mitgelieferte Spielkomponente (Mover) übersetzt Name und Beschreibung über dieselbe Überlagerung;
        ;; ohne Eintrag gilt, was ihre Form component nennt.
        (let [label (or (and game game.label) (tostring name))
              description (and game game.description)]
          {:label (schema-text (.. "schema." (tostring name) ".label") label) :icon (and game game.icon)
           :description (if description (schema-text (.. "schema." (tostring name) ".description") description)
                            (and (lang.has? (.. "schema." (tostring name) ".description"))
                                 (t (.. "schema." (tostring name) ".description"))))
           :engine false}))))

;; Feldoption only (ein Feld gilt nur bei bestimmten Werten eines enum-Felds derselben Komponente).
(fn current-value [data unit component template occurrence field]
  "Der Wert eines Felds der Komponente, wie er für die Einheit gilt: eigene Zeile, sonst Vorlage, sonst die Vorgabe."
  (let [(entry _) (component-of data unit component occurrence)
        own (and entry (or (. (or entry.values {}) field.name) (field-text entry field.name)))]
    (if (not= own nil) own
        (let [inherited (and template (template-value template component field.name occurrence))]
          (if (not= inherited nil) inherited field.default)))))

(fn applies? [data unit component template occurrence field fields]
  "Ob ein Feld mit only (etwa light nur beim Feuer, range nur bei der Tür) für den gewählten Wert seines
  Bezugsfelds gilt; ohne only immer."
  (let [only field.only]
    (if (not only) true
        (let [target (accumulate [found nil _ other (ipairs fields) &until found]
                       (when (= other.name only.field) other))
              ;; Auch ein Wahrheitswert als Bezug (audio.near nur bei spatial true); aus der Datei kommt er
              ;; als Text, aus Vorgabe und Wert als true/false, beides zählt über den Text gleich.
              value (and target (current-value data unit component template occurrence target))
              ;; Zahlenfeld als Bezug: „0“ und „0.0“ aus der Datei gleichen der Zahl 0.
              numeric (and target (or (= target.type :number) (= target.type :integer) (= target.type :angle)))
              hit (accumulate [found false _ wanted (ipairs (or only.except only.values [])) &until found]
                    (if numeric (= (tonumber value) (tonumber wanted)) (= (tostring value) (tostring wanted))))]
          ;; except: gilt bei allen anderen Werten (Mover.hinge-x nur bei swing ungleich 0).
          (if only.except (not hit) hit)))))

(fn schema-fields-of [component]
  "Die Felder des Schemas: Engine-Komponente aus components.json, sonst Spielkomponente aus ihrer Form component."
  (let [schema (or (cv.component component) (ct.schema-of (tostring component)))]
    (or (and schema schema.fields) [])))

(fn hidden-fields [data unit component template occurrence]
  "Die Felder der Komponente, die für den gewählten Wert ihres Bezugsfelds nicht gelten, als Text (für den Schlüssel
  des Inspektors: ändert sich die Art, baut er neu); leer, wenn alle gelten."
  (let [fields (schema-fields-of component)]
    (table.concat (icollect [_ field (ipairs fields)]
                    (when (not (applies? data unit component template occurrence field fields)) field.name))
                  "+")))

;; Übersetzte Felder der Spielkomponenten je Schema (schwach: ein neues Schema nach F5 bekommt neue Kopien) und
;; Sprachstand.
(local localized-games (setmetatable {} {:__mode :k}))

(fn grouped [component schema fields]
  "Die Felder in der Folge der Gruppen des Inspektors (:groups im Kopf der Form component): erst die ungenannten in
  Schemafolge ohne Gruppe, dann je Gruppe ihre Felder in genannter Folge; jedes trägt :group (Name) und :group-label
  (schema.<Art>.group.<name> der Sprachdatei, sonst die Überschrift der Form, sonst der lesbare Name). Ohne Gruppen
  die Felder unverändert."
  (if (not schema.groups)
      fields
      (let [by-name {}
            placed {}
            result []]
        (each [_ field (ipairs fields)] (tset by-name field.name field))
        (each [_ group (ipairs schema.groups)]
          (each [_ name (ipairs group.fields)] (tset placed name true)))
        (each [_ field (ipairs fields)]
          (when (not (. placed field.name)) (table.insert result field)))
        (each [_ group (ipairs schema.groups)]
          (let [label (schema-text (.. "schema." (tostring component) ".group." group.name)
                                   (or group.label (readable-name group.name)))]
            (each [_ name (ipairs group.fields)]
              (let [field (. by-name name)]
                (when field
                  (set field.group group.name)
                  (set field.group-label label)
                  ;; Anfangs zugeklappt (Lichtwelle des Lichts, wie Godots eingeklappte Kategorien).
                  (set field.group-collapsed (and group.collapsed true))
                  (table.insert result field))))))
        result)))

(fn localized-game [component schema]
  "Die Felder eines Spielschemas mit Beschriftung, Beschreibung und Einheit in der gewählten Sprache (wie
  localize-field), in der Folge seiner Gruppen (grouped), einmal je Schema und Sprachstand gebildet."
  (let [known (. localized-games schema)]
    (if (and known (= known.revision (lang.revision)))
        known.fields
        (let [fields (grouped component schema
                              (icollect [_ field (ipairs schema.fields)] (localize-field (tostring component) field)))]
          (tset localized-games schema {:revision (lang.revision) : fields})
          fields))))

;; Die Felder der Komponente param kommen aus den Parametern der Materialien des Modells der
;; Entity (wie Godots Instance Shader Parameters). Der Editor meldet die Quelle an (set-param-source); ohne sie zeigt der
;; Inspektor nur die Felder der Zeile als Text.
(var param-source nil)
(fn set-param-source [source]
  "source: (fn [data unit] [{:name :type :default :label} …]) oder nil."
  (set param-source source))

(fn fields-of [data unit component template occurrence]
  "Die Felder einer Komponente in Schemafolge (Spielkomponente: wie @export bei Godot aus ihrer Form component, mit
  :groups in der Folge der Gruppen, dazu was die Zeile sonst noch nennt); ohne Schema die Felder der Zeile (freie Felder), am Kind eines Exemplars ohne eigene Zeile
  die der Vorlage (template). occurrence wählt bei mehreren Exemplaren derselben Art die Zeile ihrer Felder."
  (let [(entry _) (component-of data unit component occurrence)
        schema (cv.component component)
        game (and (not schema) (ct.schema-of (tostring component)))]
    (if game
        ;; Beschriftung, Beschreibung und Einheit über die Überlagerung schema.<Art>.<feld> (etwa Mover); ohne Eintrag
        ;; bleibt der Text der Form component.
        (let [result (icollect [_ field (ipairs (localized-game component game))]
                       (when (applies? data unit component template occurrence field game.fields) field))
              entry (or entry (component-occurrence template component occurrence))
              ;; Was die Zeile sonst nennt, steht ohne Gruppe vor der ersten Gruppe (nicht unter deren Überschrift).
              at (accumulate [found nil index field (ipairs result) &until found] (when field.group index))]
          (var insert-at (or at (+ (length result) 1)))
          (each [_ field (ipairs (or (and entry entry.fields) []))]
            (let [name (pick-values 1 (field.key:gsub "_" "-"))]
              (when (not (. game.by-name name))
                (table.insert result insert-at {: name :type :text})
                (set insert-at (+ insert-at 1)))))
          result)
        (and schema (not (cv.free? component)))
        (do
          ;; Pro Sprachstand einmal gebildet: der Inspektor fragt jedes Mal, die Kopien sollen nicht je Aufruf entstehen.
          (when (not= localized-revision (lang.revision))
            (set localized-revision (lang.revision))
            (each [key _ (pairs localized)] (tset localized key nil)))
          (let [name (tostring component)]
            ;; Gruppen des Inspektors auch für Komponenten der Engine (groups in components.json).
            (when (not (. localized name))
              (tset localized name (grouped component schema
                                            (icollect [_ field (ipairs schema.fields)] (localize-field name field)))))
            ;; Felder mit only zeigt der Inspektor nur, wenn sie für den gewählten Wert gelten.
            (if (= (hidden-fields data unit component template occurrence) "")
                (. localized name)
                (icollect [_ field (ipairs (. localized name))]
                  (when (applies? data unit component template occurrence field schema.fields) field)))))
        (let [entry (or entry (component-occurrence template component occurrence))
              result []
              known {}]
          (when (and (= (tostring component) "param") param-source)
            (each [_ field (ipairs (or (param-source data unit) []))]
              (tset known field.name true)
              (table.insert result field)))
          ;; Was die Zeile sonst nennt (kein Material kennt den Namen), steht als Text dahinter.
          (each [_ field (ipairs (or (and entry entry.fields) []))]
            ;; Namen der Parameter bleiben roh (eigener Namensraum, `_` gilt dort nicht als `-`).
            (let [name (if (= (tostring component) "param") field.key (pick-values 1 (field.key:gsub "_" "-")))]
              (when (not (. known name))
                (table.insert result {: name :type :text}))))
          result))))

(fn contains? [text query]
  "Ob der Text den Suchtext enthält (Groß-/Kleinschreibung gleich; leerer Suchtext trifft alles)."
  (or (= query "") (not= nil (string.find (string.lower (tostring (or text ""))) query 1 true))))

(fn filter-plan [plan query value-text project]
  "Der Plan des Inspektors nach einem Filter: Eine Komponente bleibt, wenn ihr Name oder Anzeigename trifft (dann mit
  allen Feldern) oder wenigstens ein Feld trifft (Name, Beschriftung oder gezeigter Wert; dann nur die treffenden Felder).
  Komponenten ohne Treffer fehlen. Jede Gruppe trägt :hits (Feldname → true) und :component-hit. value-text ist eine
  Funktion Gruppe Feld → Text des gezeigten Werts (die Gruppe nennt das Vorkommen); project die Angaben der
  Spielkomponenten (component-info)."
  (let [query (string.lower (or query ""))]
    (if (= query "")
        plan
        (let [result []]
          (each [_ group (ipairs plan)]
            (let [info (component-info group.component project)
                  ;; Die Kopfzeile zählt mit: „Dreher 2“ findet sein Vorkommen.
                  head (if group.duplicate (.. info.label " " (tostring group.occurrence)) info.label)
                  component-hit (or (contains? group.component query) (contains? info.label query)
                                    (contains? head query))
                  hits {}
                  kept []]
              (each [_ field (ipairs group.fields)]
                (let [hit (or (contains? field.name query) (contains? (or field.label (readable-name field.name)) query)
                              (contains? (value-text group field) query))]
                  (when hit (tset hits field.name true))
                  (when (or hit component-hit) (table.insert kept field))))
              (when (or (> (length kept) 0) component-hit)
                ;; Vorkommen, Zählung und Sperre bleiben am gefilterten Abschnitt:
                ;; sonst zeigten zwei Exemplare derselben Art den Wert der ersten Zeile und wären ungesperrt.
                (table.insert result {:component group.component :occurrence group.occurrence :count group.count
                                      :duplicate group.duplicate :fields kept : hits : component-hit}))))
          result))))

(local structural {:parent true :prefab true})

(fn source-count [template name]
  "Wie oft die Art in der Quelle (Block der Vorlage oder der glb) steht."
  (accumulate [count 0 _ component (ipairs (or (and template template.components) []))]
    (if (= (tostring component.name) (tostring name)) (+ count 1) count)))

(fn component-rows [data unit explicit template]
  "Die Abschnitte des Inspektors in Zeilenfolge, je Vorkommen: {:component :occurrence :count :duplicate}. Erlaubt sind
  mehrere Exemplare derselben Verhaltensart; der Inspektor zeigt sie alle, jedes bearbeitbar. Gezählt werden die
  eigenen Zeilen und die Vorkommen der Quelle (Vorlage, glb) — die Laufzeit schichtet Rang gegen Rang, ein Vorkommen
  der Quelle ist auch ohne eigene Zeile da (scene_nodes.layer); so zeigt auch das Kind eines Exemplars mehrere. Ein
  einzelnes Vorkommen trägt kein :occurrence (nil), damit Befehle und Ausgangswerte dort unverändert bleiben. Frühere
  Fassungen zählten je Art einmal (`component-names`)."
  (let [(block inner) (block-of data unit)
        names (component-names data unit explicit template)
        counts {}
        result []
        seen {}]
    (when (and block (not inner))
      (each [_ component (ipairs (or block.components []))]
        (when (and (not (. structural component.name)) (not (cv.hidden? component.name)))
          (tset counts component.name (+ (or (. counts component.name) 0) 1)))))
    (each [_ name (ipairs names)]
      (when (not (. seen name))
        (tset seen name true)
        (let [count (math.max 1 (or (. counts name) 0) (source-count template name))]
          (if (> count 1)
              (for [occurrence 1 count]
                (table.insert result {:component name :occurrence occurrence :count count :duplicate true}))
              (table.insert result {:component name :count 1})))))
    result))

(fn row-plan [data unit explicit template]
  "Der Plan des Inspektors: je Vorkommen einer Komponente ihre Felder in Folge, ohne Werte (die liest die Bindung).
  template ist der aufgelöste Block einer Vorlage (Kind eines Exemplars)."
  (icollect [_ row (ipairs (component-rows data unit explicit template))]
    {:component row.component :occurrence row.occurrence :count row.count :duplicate row.duplicate
     :fields (fields-of data unit row.component template row.occurrence)}))

;; --- Ressourcenliste ---

(fn dot-part [path]
  "Ein Glied „..“ oder „.“ eines Pfads, sonst nil."
  (var found nil)
  (each [part (path:gmatch "[^/]+") &until found]
    (when (or (= part "..") (= part ".")) (set found part)))
  found)

(fn path-problem [path root]
  "Warum ein Pfad nicht in der Wurzel liegt, oder nil. Kein absoluter Pfad, kein .., und der Pfad muss unter root
  bleiben (Text bleibt die Quelle; die Liste öffnet nichts außerhalb des Projekts)."
  (if (not= (type path) :string) (t :w.editor_model.path_not_path {:path (tostring path)})
      (= path "") (t :w.editor_model.path_empty)
      (= (path:sub 1 1) "/") (t :w.editor_model.path_absolute {:path path})
      (= (path:sub 1 1) "\\") (t :w.editor_model.path_absolute {:path path})
      (not= nil (path:find "\\" 1 true)) (t :w.editor_model.path_backslash {:path path})
      (dot-part path) (t :w.editor_model.path_dots {:path path :part (dot-part path)})
      (< (length path) (length root)) (t :w.editor_model.path_outside {:path path :root root})
      (and (not= path root) (not= (path:sub 1 (+ (length root) 1)) (.. root "/")))
      (t :w.editor_model.path_outside {:path path :root root})
      nil))

(fn kind-of [path]
  "Die Art einer Datei nach ihrer Endung: :model, :material, :image, :scene, :script, :ui, :audio, :video,\n  :environment, :animgraph, :lightmaps, :timeline oder :other."
  (let [lower (string.lower (or path ""))]
    (var found :other)
    (each [kind suffixes (pairs kinds) &until (not= found :other)]
      (each [_ suffix (ipairs suffixes) &until (not= found :other)]
        (when (and (>= (length lower) (length suffix))
                   (= (lower:sub (- (length lower) (length suffix) -1)) suffix))
          (set found kind))))
    found))

(fn kind-label [kind]
  "Der Name einer Dateiart in der gewählten Sprache."
  (t (or (. kind-labels kind) "w.editor_model.kind_other")))

(fn text-suffix? [lower]
  "Ob eine Endung zu einer Textdatei gehört (Notiz, Tabelle, Projektangabe); sie bekommt das Textsymbol."
  (var found false)
  (each [_ suffix (ipairs [".txt" ".game" ".lang" ".lightmaps" ".md" ".json" ".ini" ".cfg" ".toml" ".yml" ".yaml" ".csv" ".log"])
         &until found]
    (when (and (>= (length lower) (length suffix))
               (= (lower:sub (- (length lower) (length suffix) -1)) suffix))
      (set found true)))
  found)

(fn file-symbol [path]
  "Symbol einer Datei nach ihrer Endung (Reiter, Projektbaum, Ressourcenliste): Szene, Skript, Oberfläche,
  Modell, Bild, Text, Klang/Video; Unbekanntes bleibt das Blatt."
  (let [lower (string.lower (or path ""))
        kind (kind-of path)]
    (if (not= kind :other)
        ;; Material ist die halbflache Kugel (wie die Vorschaukugeln, Unity, Unreal), Klang der Lautsprecher.
        (case kind :model "cube" :image "image" :scene "scene" :script "script" :ui "ui" :material "material" :nodegroup "material"
              :audio "speaker" :video "play" :environment "environment" :lightmaps "text"
              _ "file")
        (if (text-suffix? lower) "text" "file"))))

(fn kind-suffixes [kind]
  "Die Endungen einer Dateiart (für den Filter)."
  (or (. kinds kind) []))

(fn sort-entries [entries]
  "Kopie der Einträge: Ordner zuerst, dann Namen byteweise (die Folge des Dateisystems entscheidet nichts)."
  (let [result (fcollect [index 1 (length (or entries []))] (. entries index))]
    (table.sort result (fn [left right]
                         (let [left-dir (= left.kind :directory)
                               right-dir (= right.kind :directory)]
                           (if (not= left-dir right-dir) left-dir
                               (< (or left.name "") (or right.name ""))))))
    result))

(fn entry-accepted? [entry kind query]
  "Ob ein Eintrag zum Artfilter und zum Suchtext passt (Name oder Pfad, Groß-/Kleinschreibung gleich)."
  (and (or (= kind nil) (= kind :all) (not= entry.kind :file) (= (kind-of entry.path) kind))
       (let [query (string.lower (or query ""))]
         (or (= query "") (not= nil (string.find (string.lower (or entry.name entry.label entry.path "")) query 1 true))
             (not= nil (string.find (string.lower (or entry.path "")) query 1 true))))))

;; --- Konsole ---

(fn log-match? [text filter]
  "Ob eine Zeile jeden Begriff des Filters enthält (Groß-/Kleinschreibung gleich, Begriffe durch Leerraum)."
  (let [filter (string.lower (or filter ""))]
    (if (= filter "") true
        (let [lower (string.lower (or text ""))]
          (accumulate [matches true term (filter:gmatch "%S+") &until (not matches)]
            (not= nil (string.find lower term 1 true)))))))

;; --- Parameter ---

(fn fraction [value low high]
  "Der Anteil eines Werts zwischen den Grenzen (0 bis 1)."
  (if (or (not= (type value) :number) (not= (type low) :number) (not= (type high) :number) (<= high low))
      0
      (math.max 0 (math.min 1 (/ (- value low) (- high low))))))

(fn value-of-fraction [part low high step]
  "Der Wert zu einem Anteil, geklemmt, gerastet und auf die Grenzen gelegt."
  (let [raw (+ low (* (math.max 0 (math.min 1 (or part 0))) (- high low)))]
    (form-model.quantize raw (or step 0) low high)))

(fn parameter-text [field value codec]
  "Der Text eines Parameters: mit Codec, sonst nach dem Schema."
  (if codec (nc.print-number codec value)
      (value-text :number field value)))

{:editor-kind editor-kind :codec-of codec-of :value-text value-text :triple-text triple-text :vector-count vector-count
 :parse-field parse-field
 :parse-widget-text parse-widget-text :choices choices :choice-items choice-items
 :split-key split-key :block-of block-of :field-text field-text :component-of component-of
 :component-occurrence component-occurrence
 :present-field? present-field? :override-field? override-field? :template-value template-value :visible? visible?
 :template-visible template-visible :template-filter-names template-filter-names
 :tree-rows tree-rows :unit-label unit-label :component-names component-names :component-rows component-rows :fields-of fields-of :localize-field localize-field :unit-text unit-text-of
 :readable-name readable-name :field-label field-label
 :row-plan row-plan :hidden-fields hidden-fields :filter-plan filter-plan :contains? contains? :component-info component-info :custom-icon custom-icon :node-symbol node-symbol
 :path-problem path-problem :kind-of kind-of :kind-label kind-label :kind-suffixes kind-suffixes
 :file-symbol file-symbol
 :sort-entries sort-entries :entry-accepted? entry-accepted?
 :log-match? log-match? :fraction fraction :value-of-fraction value-of-fraction
 :parameter-text parameter-text :block-name block-name :set-param-source set-param-source}
