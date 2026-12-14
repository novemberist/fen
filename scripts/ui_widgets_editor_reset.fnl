;; Zurücksetzen je Eigenschaft im Inspektor (Erbe je Feld): Vergleich mit Vorgabe, Ausgangswert und Erbe, das Ziel
;; des Pfeils (reset-mode), sein Hinweis und sein Aussehen (show-reset-state). Eigene Datei wegen der Grenze von 200
;; lokalen Namen je Lua-Datei in ui_widgets_editor.fnl; ui_widgets_editor ruft sie über sein Makro reset-ui (kein
;; lokaler Name) und gibt beim Laden same-row? mit link herein.
(local engine (require :engine))
(local {: t} (require :lang))
(local basic (require :ui_widgets_basic))
(local bind (require :ui_bind))
(local documents (require :documents))
(local model (require :ui_widgets_editor_model))

;; Von ui_widgets_editor beim Laden gesetzt (link): ob eine Zeile einen Wert schon zeigt. F5 lädt beide Module neu,
;; und ui_widgets_editor ruft link wieder.
(local deps {})
(fn same-row? [row value] (deps.same-row? row value))

(fn near? [a b]
  "Gleichheit zweier Feldwerte; Zahlen mit relativer Toleranz 1e-6 (wie Godots is_equal_approx: ein Zug, der auf der
  Vorgabe endet, zeigt keinen Pfeil wegen einer Rundung der letzten Stelle)."
  (if (and (= (type a) :number) (= (type b) :number))
      (<= (math.abs (- a b)) (* 1e-6 (math.max 1 (math.abs a) (math.abs b))))
      (= a b)))

(fn same-as-default? [value default kind stored-count]
  "Ob ein Wert der Vorgabe des Schemas gleicht. Vektoren je Zahl, eine Farbe nur ihre drei Kanäle, Listen (Tags) Eintrag
  für Eintrag über die ganze Länge; eine Zahl als Vorgabe eines Vektors (uniform) gilt für jede Komponente."
  (if (and (= (type value) :table) (= (type default) :table))
      (let [count (if (= kind :color) 3 (length default))]
        (and (if (= kind :color) (>= (length value) 3) (= (length value) (or stored-count count)))
             (accumulate [ok true index item (ipairs value) &until (not ok)]
               (if (> index count) true (near? item (. default index))))))
      (and (= (type value) :table) (= (type default) :number))
      (accumulate [ok true _ item (ipairs value) &until (not ok)] (near? item default))
      (near? value default)))

(fn same-value? [a b]
  "Gleichheit zweier Feldwerte (Zahl, Text, Wahrheitswert) oder zweier Vektoren/Farben aus drei Zahlen (Ausgangswert-
  Modus)."
  (if (and (= (type a) :table) (= (type b) :table))
      (and (= (length a) (length b))
           (= (. a 1) (. b 1)) (= (. a 2) (. b 2)) (= (. a 3) (. b 3)))
      (= a b)))

(fn row-baseline [row]
  "Ausgangswert-Modus: beim Dokument der Wert beim Öffnen bzw. letzten Speichern, bei einer Tabelle der
  Vorgabewert des Felds."
  (if row.doc
      (documents.baseline-value row.doc row.unit row.component row.name row.occurrence)
      (and row.field row.field.default)))

(fn file-value [row]
  "Der Wert, den die Datei (oder die Tabelle) für die Zeile nennt; nil, wenn sie ihn nicht nennt (dann gilt die
  Vorgabe oder das Erbe). Ein Vektor als Text wird nach dem Schema gelesen."
  (let [value (if row.doc (and row.bind (bind.value-of row.bind)) row.table (. row.table row.key) nil)]
    (if (and (= (type value) :string) (or (= row.kind :vector) (= row.kind :color)) row.field)
        (let [(parsed) (model.parse-field row.field value)] parsed)
        value)))

(fn default-differs? [row]
  "Ob der Wert der Zeile von der Vorgabe des Schemas abweicht. Felder ohne Vorgabe und Felder,
  die die Datei nicht nennt, weichen nie ab (für die ersten: named-derived?)."
  (let [default (when row.field row.field.default)
        value (when (not= default nil) (file-value row))]
    (and (not= default nil) (not= value nil) (not (same-as-default? value default row.kind row.field.stored-count)))))

(fn named-derived? [row]
  "Ein freiwilliges Feld ohne Vorgabe (`default: null`, die Engine leitet den Wert ab, etwa light.shadow), das die
  Datei nennt: Zurücksetzen nimmt die Angabe heraus, dann wählt wieder die Engine. Pflichtfelder nie."
  (and row.field (= row.field.default nil) (not row.field.required) (not= nil (file-value row))))

(fn baseline-differs? [row]
  "Ausgangswert-Modus (Inspektoren ohne Schema mit echten Vorgaben): ob der Wert vom Stand beim Öffnen bzw.
  letzten Speichern abweicht."
  (if row.doc
      (not (same-value? (bind.value-of row.bind) (row-baseline row)))
      (not (same-row? row (and row.field row.field.default)))))

(fn field-state [row]
  "Erbe (glb-Material zuerst, später @Knoten und Vorlagen): Liefert das Schema :field-state, ist das der Zustand des
  Felds, :inherited (der Wert kommt aus der Quelle des Erbes) oder :overridden (das Dokument nennt ihn selbst), sonst
  nil."
  (let [record row.record
        scheme (and record record.scheme)
        source (or (and record record.field-state) (and scheme scheme.field-state))]
    (when (and source row.doc (not= row.kind :material))
      (source row.doc.data row.unit row.component row.name row.occurrence))))

(fn reset-mode [row]
  "Worauf der Pfeil der Zeile zurücksetzt. Erbe zuerst (`field-state`): :inherit, wenn das Feld ein Erbe überschreibt
  (glb, Vorlage, Elternmaterial, Ablaufquelle), sonst kein Pfeil, auch wenn der geerbte Wert von der Vorgabe abweicht
  (Vorrang wie in Godot: `property_get_revert` fragt zuerst die instanzierte Szene, dann die Klasse).
  Mit `:reset-to-default` (Inspektoren mit echten Vorgaben im Schema: Szene, Material,
  Umgebung, Modell): :inherit am Kind einer Vorlage ohne `field-state`, :default bei Abweichung von der Vorgabe,
  :clear bei einem genannten Feld ohne Vorgabe (named-derived?). Ohne die Option (Animationsgraph, Abläufe des
  Modells, Oberfläche, Tabellen; ihre Vorgaben sind Platzhalter): :changed bei Abweichung vom Ausgangswert,
  Zurücksetzen nimmt die Angabe heraus."
  (if (or (= row.kind :material) (= row.kind :preview) (not row.bind))
      nil
      (let [state (field-state row)
            defaults? (and row.record row.record.reset-to-default)]
        (if state (if (= state :overridden) :inherit nil)
            (not defaults?) (if (baseline-differs? row) :changed nil)
            row.overridden :inherit
            (default-differs? row) :default
            (named-derived? row) :clear
            nil))))

(fn row-changed? [row]
  "Ob die Zeile einen Pfeil trägt (reset-mode)."
  (not= nil (reset-mode row)))

(fn default-text [row]
  "Die Vorgabe des Schemas als Text für den Hinweis am Pfeil („Auf Vorgabe zurücksetzen: 0, 0, 0“)."
  (let [field row.field
        default (and field field.default)
        kind row.kind]
    (if (= default nil) ""
        (= kind :switch) (t (if (= default true) :w.editor.switch_on :w.editor.switch_off))
        (= kind :color) (let [fm (require :ui_widgets_form_model)]
                          (fm.color-text [(. default 1) (. default 2) (. default 3) 1]))
        (= kind :choice) (let [word (tostring default)]
                           (or (accumulate [found nil _ item (ipairs (model.choice-items field)) &until found]
                                 (when (= (tostring item.id) word) item.label))
                               word))
        ;; So viele Zahlen wie das Feld (:vector2 zwei).
        (and (= kind :vector) (= (type default) :number))
        (model.value-text kind field (fcollect [_ 1 (model.vector-count field)] default))
        (= (type default) :string) (if (= default "") (t :w.editor.reset_empty) default)
        (and (= (type default) :table) (= (length default) 0)) (t :w.editor.reset_empty)
        (model.value-text kind field default))))

(fn reset-hint-of [row mode]
  "Hinweis am Pfeil: beim Erbe der des Aufrufers („Auf glb zurücksetzen“), bei der Vorgabe des Schemas der Wert."
  (let [record row.record
        given (and record (or record.reset-hint (and record.scheme record.scheme.reset-hint)))
        inherited (if (= (type given) :function) (given row.unit row.component) given)]
    (if (= mode :inherit) (or inherited (t :w.editor.reset_inherit))
        (= mode :clear) (t :w.editor.reset_clear)
        (t :w.editor.reset_default {:value (default-text row)}))))

(fn show-reset-state [row]
  "Abweichung: ↺ in der Spalte des Zurücksetzens, sonst gar kein Knopf (die Spalte bleibt frei; zehn
  graue Pfeile je Seite rauschten). Erbe überschrieben: Symbol in der Akzentfarbe (eine Aussage über die Datei: sie weicht von
  ihrer Quelle ab); Abweichung von der Vorgabe: Symbol in der Symbolfarbe wie in Godot (viele Felder einer Szene
  weichen gewollt ab, ein Akzent an jedem rauschte). Der Hinweis nennt das Ziel. Eine Materialzeile trägt keinen
  Zurücksetzen-Knopf (verborgen)."
  (let [mode (reset-mode row)
        changed (not= mode nil)
        background (engine.style-role :button-flat)
        ink (engine.style-role :symbol)
        enabled changed]
    (set row.changed changed)
    ;; Ohne :reset-to-default bleibt der Hinweis des Aufrufers, den der Bau der Zeile setzt (wie vor 4e).
    (when (and changed (not= mode row.reset-mode) (not= row.kind :material) (not= row.kind :preview)
               row.record row.record.reset-to-default)
      (basic.hint row.reset (reset-hint-of row mode) {:header (or row.label-text row.name)}))
    (set row.reset-mode mode)
    (when (engine.element? (. row.reset :root))
      ;; Ein verkabelter Eingang hat keinen Wert, den man zurücksetzen könnte (die Quelle ist das Kabel).
      (engine.set-element-hidden (. row.reset :root) (or (not changed) (= row.kind :connected))))
    (when background
      (when (engine.element? (. row.reset :root))
        (engine.set-element-style (. row.reset :root) background))
      (when (and (. row.reset :label) (engine.element? (. row.reset :label)))
        (engine.set-element-style (. row.reset :label) background)))
    (when (and ink (. row.reset :icon) (engine.element? (. row.reset :icon)))
      (engine.set-element-style (. row.reset :icon) ink)
      ;; Akzent: Erbe überschrieben und (ohne :reset-to-default) jede Abweichung vom Ausgangswert wie vor 4e.
      (engine.set-element-selected (. row.reset :icon) (or (= mode :inherit) (= mode :changed)))
      ;; Gesperrt dämpft das Symbol (Rolle :symbol, Zustand disabled) und nimmt ihm den Treffer.
      (engine.set-element-pointer (. row.reset :icon) {:ignore true :disabled (not enabled)}))
    (basic.set-enabled row.reset enabled))
  row)

(fn link [given]
  (each [key value (pairs given)] (tset deps key value)))

{: link : field-state : reset-mode : row-changed? : show-reset-state}
