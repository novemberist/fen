;; Grundelemente der Widgets auf der Werkzeugschicht (ui_widgets). Jedes Widget ist ein Schema aus
;; ui_widgets_schema mit stabilen Teilkennungen; gebaut wird über ui_widgets.build. Aussehen und Zustände kommen aus
;; den Rollen des Themas (ui_widgets_theme): hover, pressed, focused und disabled färben ohne Lua, der Fokusring
;; gehört zur Rolle, der Haken ist ein Symbol aus assets/icons/. Die Bedienung (Klick, Leertaste, Eingabe, Pfeile in
;; einer Optionsgruppe) liest der Wächter dieses Moduls aus der Ereignisliste; kein Rückruf je Teil, keine Tabelle je
;; Schritt.
;;
;;   (local basic (require :ui_widgets_basic))
;;   (basic.add-root :haupt root routes)          ; Wurzel mit dem Wächter :basic
;;   (local knopf (basic.button {:parent root :rect [20 20 160 40] :text "Sichern"
;;                               :symbol "save" :on-click "gesichert"}))
;;   (basic.hint knopf "Speichert die Szene" {:header "Speichern"})
;;   (basic.set-value fortschritt 0.75)
;;
;; Rückrufe stehen als Namen in der Beschreibung und werden je Ereignis aus der Tabelle des aktuellen Skripts geholt
;; (F5): (callback widget aktion), aktion :click oder :key. Den neuen Zustand liest der Rückruf über
;; basic.selected? beziehungsweise das Feld widget.state.selected (Umschaltknopf, Kontrollkästchen, Schalter) oder
;; widget.state.value (Fortschritt).
(local engine (require :engine))
(local widgets (require :ui_widgets))
(local tooltip (require :ui_widgets_hint))
(local metrics (require :ui_metrics))
(local widgets-theme (require :ui_widgets_theme))

(local KEY-SPACE 44)
(local KEY-RETURN 40)
(local KEY-LEFT 80)
(local KEY-RIGHT 79)
(local KEY-UP 82)
(local KEY-DOWN 81)
(local DEFAULT-HINT-DELAY 30)

;; --- Schemata ---
;; Die Schemata der Grundelemente stehen im reinen Katalog ui_widgets_catalog.fnl, damit der .ui-Leser sie ohne
;; Engine kennt; ui_widgets_schema meldet sie beim Laden an.
;; --- Gemeinsame Hilfen ---

(fn store []
  "Zustand der Grundelemente (Einträge, Wurzeln, Gruppen, offener Hinweis) in engine.state."
  (when (not engine.state.ui-widgets-basic)
    (set engine.state.ui-widgets-basic {:records [] :by-root {} :groups {} :step -1
                                         :tip nil :tip-record nil}))
  engine.state.ui-widgets-basic)

(fn role-of [name]
  (or (engine.style-role (tostring name)) 0))

(fn set-style [id name]
  (engine.set-element-style id (role-of name)))

(fn unit-scale []
  (if (= (engine.ui-units) :dp) (engine.ui-scale) 1))

(fn rounded [value]
  (math.floor (+ 0.5 value)))

(fn rect-of [id]
  (engine.element-rect id))

(fn set-place [id x y w h]
  (engine.set-element-rect id x y w h))

(fn remember [kind instance options]
  "Legt den Eintrag eines Widgets im Zustand ab (F5) und trägt ihn in seine Gruppe ein."
  (let [state (store)
        opts (or options {})
        record {:kind kind :name opts.name :instance instance :root instance.root
                :parts instance.parts :state instance.state :enabled (not= opts.enabled false)
                :on (or opts.on-click opts.on-change) :text (or opts.text "")
                :group opts.group :exclusive (= opts.exclusive true) :focus opts.focus
                :label opts.label :icon opts.icon :hint nil :hint-at nil :hint-open false}]
    (table.insert state.records record)
    (tset state.by-root instance.root record)
    (when record.group
      (when (not (. state.groups record.group)) (tset state.groups record.group []))
      (table.insert (. state.groups record.group) record))
    record))

;; --- Text ---

(fn char-boundaries [text]
  "Bytepositionen der Zeichenanfänge (1, …, Länge+1)."
  (let [result []]
    (var i 1)
    (let [n (length text)]
      (while (<= i n)
        (table.insert result i)
        (let [byte (string.byte text i)]
          (set i (+ i (if (>= byte 240) 4 (>= byte 224) 3 (>= byte 192) 2 1))))))
    (table.insert result (+ (length text) 1))
    result))

(fn gap-before [text boundary]
  (if (<= boundary 1) "" (string.sub text 1 (- boundary 1))))

(fn shown-width [record text size font]
  "Breite des Texts in Schrift und Größe des Etiketts: dasselbe Maß, das das native Layout für ein Textelement ohne
  Umbruch nimmt (Breite der Zeile, Schrift und Größe des Elements nach seiner Rolle). Bis zur Behebung der
  Laufzeitkosten setzte die Kürzung dafür den Text und ließ das Layout über den ganzen Baum laufen, je Probe einmal
  (4 + 2·log2(n) Läufe je Text)."
  (engine.text-width text (or size 0) (or font 0)))

(fn elide [record w]
  "Kürzt den Text am Ende mit „…“, bis er in die Breite der Wurzel passt. Nur ohne Umbruch; einmal je Textsetzung.
  Die Breite kommt von set-rect; ohne Angabe wird sie einmal gelesen. Sind Text, Breite und
  Sichtbarkeit gleich geblieben, geschieht nichts: Das Layout wird nicht erzwungen und der Text nicht neu gesetzt."
  (var width w)
  (let [source record.text
        hidden (or (engine.element-hidden? record.root) (engine.element-hidden? record.label))
        ;; Ein verborgenes Etikett wird nicht gekürzt (das Layout ordnet es nicht an); so etwa der Hinweis
        ;; „überschrieben“, dessen Text beim Setzen noch verborgen steht. Erscheint es, kürzt der nächste Schritt.
        _ (when (and (not width) (not hidden))
            (let [(_ _ w0 _) (engine.element-rect record.root)] (set width w0)))
        ;; Schrift und Größe gehören zum Schlüssel: Nach einem Schriftwechsel bliebe sonst die alte Kürzung stehen,
        ;; obwohl das Maß mit der neuen Schrift anders ausfällt. Gezeigte Größe (mal Faktor der Textgröße); ein neuer
        ;; Faktor kürzt neu.
        size (* (or (engine.element-font-size record.label) 0) (engine.ui-text-scale))
        font (engine.element-font record.label)]
    (set record.elide-scale (engine.ui-text-scale))
    (when (or (not= source record.elide-source) (not= width record.elide-width) (not= hidden record.elide-hidden)
              (not= size record.elide-size) (not= font record.elide-font))
      (set record.elide-source source)
      (set record.elide-width width)
      (set record.elide-hidden hidden)
      (set record.elide-size size)
      (set record.elide-font font)
      (let [shown
            (if (or hidden (<= (shown-width record source size font) width))
                source
                (let [bounds (char-boundaries source)
                      count (length bounds)]
                  ;; Größter Zeichenanfang, dessen Präfix mit „…“ noch passt.
                  (var low 1)
                  (var high count)
                  (while (< low high)
                    (let [middle (math.floor (/ (+ low high 1) 2))
                          prefix (gap-before source (. bounds middle))]
                      (if (<= (shown-width record (.. prefix "…") size font) width)
                          (set low middle)
                          (set high (- middle 1)))))
                  (.. (gap-before source (. bounds low)) "…")))]
        (engine.set-element-text record.label shown)))))

(fn put-text [record text w]
  "Setzt den Text eines Widgets (Quelltext); Kürzung nur beim Etikett. Die Breite w (aus set-rect) geht an elide,
  damit die Kürzung kein Layout über den ganzen Baum erzwingt; der Text wird dabei nur einmal gesetzt."
  (set record.text (or text ""))
  (when (and record.label (engine.element? record.label))
    (if (and (= record.kind :label) record.elide)
        (elide record w)
        (engine.set-element-text record.label (or text "")))
    (when (or (= record.kind :button) (= record.kind :toggle))
      (engine.set-element-hidden record.label (= (length (or text "")) 0))))
  record)

(fn label [options]
  "Text: Anzeige mit Umbruch, Kürzung am Ende und Ausrichtung links/mittig/rechts."
  (let [opts (or options {})
        instance (widgets.build :label {} {:parent opts.parent})
        part (widgets.part instance :text)
        align (or opts.align :left)]
    (set-place instance.root (table.unpack (or opts.rect [0 0 200 20])))
    (when opts.role (set-style part opts.role))
    (engine.set-element-wrap part (= opts.wrap true))
    ;; Einzeilige Beschriftungen stehen senkrecht mittig in ihrem Kasten (Mitte der Zeilenbox, nicht der Tinte);
    ;; ein umbrochener Text beginnt oben. `:valign :start` nimmt die Mitte ausdrücklich zurück.
    (engine.set-element-align part (if (= opts.wrap true)
                                        :fill
                                        (if (= align :center) :center (if (= align :right) :end :start)))
                              (or opts.valign (if (= opts.wrap true) :start :center)))
    (let [record (remember :label instance {:text (or opts.text "") :label part})
          rect (or opts.rect [0 0 200 20])]
      (set record.elide (and (= opts.elide true) (not= opts.wrap true)))
      (put-text record (or opts.text "") (. rect 3))
      record)))

;; --- Symbol und Trenner ---

(fn icon [options]
  "Symbol aus assets/icons/, getönt von der Rolle :symbol; :size in dp, :rect aus der Anordnung."
  (let [opts (or options {})
        instance (widgets.build :icon {:symbol (or opts.symbol "")} {:parent opts.parent})
        size (or opts.size (metrics.get :icon-size))
        visual (engine.element-visual instance.root)
        pixels (rounded (* size (unit-scale)))]
    (set-place instance.root (table.unpack (or opts.rect [0 0 size size])))
    (if visual
        (assert (engine.set-box-symbol visual opts.symbol pixels)
                (.. "ui_widgets_basic: Symbol nicht ladbar: " (tostring opts.symbol)))
        (assert false "ui_widgets_basic: Symbol ohne Kasten"))
    (remember :icon instance {:enabled (not= opts.enabled false) :focus instance.root})))

(fn separator [options]
  "Trenner: waagerecht oder senkrecht, ohne Treffer (pointer.ignore)."
  (let [opts (or options {})
        instance (widgets.build :separator {} {:parent opts.parent})]
    (set-place instance.root (table.unpack (or opts.rect [0 0 100 1])))
    (remember :separator instance {})))

;; --- Aussehen der Zustände ---

(fn draw-progress [record]
  (let [(x y w h) (rect-of record.root)
        value (math.max 0 (math.min 1 (or record.state.value 0)))]
    (set record.state.value value)
    (engine.set-element-rect record.fill x y (rounded (* w value)) h)
    (when record.label
      ;; Das Textkind steht im Stapel seiner Fläche senkrecht mittig.
      (engine.set-element-rect record.label-area (+ x w 8) y 320 h))))

(fn draw-push [record]
  (let [on (= record.state.selected true)]
    (engine.set-element-selected record.root on)
    (when record.label (engine.set-element-selected record.label on))
    (when record.icon (engine.set-element-selected record.icon on))))

(fn draw-check [record]
  (let [on (= record.state.selected true)]
    (engine.set-element-selected record.box on)
    (engine.set-element-selected record.mark on)
    (engine.set-element-hidden record.mark (not on))))

(fn draw-radio [record]
  (engine.set-element-hidden record.dot (not (= record.state.selected true))))

(fn draw-switch [record]
  (let [on (= record.state.selected true)
        (x y w _) (engine.element-rect record.root)
        size record.thumb-size
        inset 2]
    (engine.set-element-selected record.track on)
    (engine.set-element-rect record.thumb (if on (+ x (- w size inset)) (+ x inset)) (+ y inset) size size)))

(fn set-enabled [record on]
  "Schaltet ein Widget scharf oder gesperrt: Zeigerangaben (disabled färbt den Stil) und Beschriftung."
  (set record.enabled (= on true))
  (let [off (not record.enabled)
        root record.root]
    (if (= record.kind :icon)
        (engine.set-element-pointer root {:hit true :disabled off})
        (= record.kind :button)
        (engine.set-element-pointer root {:hit true :disabled off})
        (= record.kind :toggle)
        (engine.set-element-pointer root {:hit true :disabled off})
        (= record.kind :check)
        (do (engine.set-element-pointer root {:hit true :disabled off})
            (engine.set-element-pointer record.box {:hit true :disabled off})
            ;; Der Haken ist ein eigenes Kind und erbt die Sperre des Quadrats nicht: ohne DISABLED bliebe seine
            ;; gewählte Akzent-Tinte auf der Ruhefläche fast unsichtbar. :ignore erhält ihm den Zustand „nimmt keinen
            ;; Treffer“.
            (engine.set-element-pointer record.mark {:ignore true :disabled off}))
        (= record.kind :radio)
        (do (engine.set-element-pointer root {:hit true :disabled off})
            (engine.set-element-pointer record.circle {:hit true :disabled off})
            (engine.set-element-pointer record.dot {:disabled off}))
        (= record.kind :switch)
        (do (engine.set-element-pointer root {})
            (engine.set-element-pointer record.track {:hit true :disabled off})
            (engine.set-element-pointer record.thumb {:disabled off}))
        nil)
    (when (and record.label (engine.element? record.label))
      (if (or (= record.kind :button) (= record.kind :toggle))
          (engine.set-element-pointer record.label {:disabled off})
          (if (or (= record.kind :check) (= record.kind :radio))
              (let [target-role (if off :dim :body)]
                (engine.set-element-pointer record.label {:disabled off})
                (set-style record.label target-role))
              nil)))
    ;; Gesperrt dämpft auch das Symbol eines Knopfs auf die Deckkraft „gesperrt“ der Symbolrolle und zeigt nie den
    ;; Akzent (sonst sähen gesperrte Werkzeugknöpfe aus wie scharfe). Das Symbol bleibt ohne Treffer.
    (when (and record.icon (or (= record.kind :toggle) (= record.kind :button)))
      (engine.set-element-pointer record.icon {:disabled off :ignore (= record.kind :button)})))
  record)

(fn set-symbol [record name]
  "Wechselt das Symbol eines Symbolknopfs (etwa Abspielen und Pause in einem Knopf); nur beim Wechsel."
  (when (and record.icon (> (length (or record.symbol "")) 0) (not= record.symbol name))
    (let [visual (engine.element-visual record.icon)]
      (assert (and visual (engine.set-box-symbol visual name (rounded (* record.symbol-size (unit-scale)))))
              (.. "ui_widgets_basic: Symbol nicht ladbar: " (tostring name)))
      (set record.symbol name)))
  record)

(fn set-selected [record on]
  "Setzt den Zustand eines Umschaltknopfs, Kontrollkästchens, Optionsfelds oder Schalters."
  (set record.state.selected (= on true))
  (if (or (= record.kind :button) (= record.kind :toggle))
      (draw-push record)
      (= record.kind :check)
      (draw-check record)
      (= record.kind :radio)
      (draw-radio record)
      (= record.kind :switch)
      (draw-switch record)
      nil)
  record)

(fn select-only [record]
  "Wählt dieses Optionsfeld und nimmt die Wahl bei den anderen seiner Gruppe zurück."
  (let [state (store)
        group (and record.group (. state.groups record.group))]
    (when group
      (for [i 1 (length group)]
        (let [other (. group i)]
          (when (not= other record)
            (set other.state.selected false)
            (draw-radio other))))))
  (set record.state.selected true)
  (draw-radio record))

(fn toggle-in-group [record]
  "Umschaltknopf mit :exclusive: Die Gruppe lässt nur einen gewählten zu; sonst wechselt der Knopf."
  (if (and record.group record.exclusive)
      (let [state (store)
        group (. state.groups record.group)]
        (for [i 1 (length group)]
          (let [other (. group i)]
            (when (not= other record)
              (set other.state.selected false)
              (draw-push other))))
        (set record.state.selected true)
        (draw-push record))
      (set-selected record (not record.state.selected)))
  record)

(fn set-value [record value]
  "Setzt den Wert eines Fortschritts (0 bis 1, geklemmt)."
  (when (= record.kind :progress)
    (set record.state.value value)
    (draw-progress record))
  record)

(fn set-text [record text]
  "Setzt den Text eines Etiketts, Knopfs, Kontrollkästchens, Optionsfelds oder Fortschritts."
  (put-text record text)
  record)

(fn selected? [record]
  "Ob der Eintrag gewählt ist (Umschaltknopf, Kästchen, Optionsfeld, Schalter)."
  (= record.state.selected true))

(fn set-rect [record x y w h]
  "Setzt das Rechteck eines Grundelements um, ohne es neu zu bauen (etwa bei jeder Flächenänderung). Etikett,
  Fortschritt, Kästchen und Schalter führen ihre Teile nach; ein gekürztes Etikett kürzt an der neuen Breite neu. Die
  Breite geht an elide, ohne sie zu lesen."
  (when (and record record.root (engine.element? record.root))
    (set-place record.root x y w h)
    (let [kind record.kind]
      (if (= kind :label)
          (put-text record record.text w)
          (or (= kind :check) (= kind :radio))
          (when (and record.line (engine.element? record.line))
            (set-place record.line x y w h))
          (= kind :progress)
          (draw-progress record)
          (= kind :switch)
          (draw-switch record)
          nil))
    record))

;; --- Fortschritt ---

(fn progress [options]
  "Fortschritt: Wert 0 bis 1 als Balken, optional Text rechts daneben."
  (let [opts (or options {})
        instance (widgets.build :progress {:text (or opts.text "")} {:parent opts.parent})
        root instance.root
        track (widgets.part instance :track)
        fill (widgets.part instance :fill)
        part (widgets.part instance :label)
        area (widgets.part instance :label-area)
        (x y w h) (table.unpack (or opts.rect [0 0 200 20]))]
    (set-place root x y w h)
    (engine.set-element-rect track x y w h)
    (engine.set-element-rect fill x y 0 h)
    (engine.set-element-rect area (+ x w 8) y 320 h)
    (when (= (length (or opts.text "")) 0) (engine.set-element-hidden part true))
    (let [record (remember :progress instance {:text (or opts.text "") :label part :label-area area})]
      (set record.track track)
      (set record.fill fill)
      (draw-progress record)
      (set-value record (or opts.value 0))
      record)))

;; --- Knopf und Umschaltknopf ---

(fn push-button [kind options]
  (let [opts (or options {})
        instance (widgets.build :push-button {:text (or opts.text "") :symbol (or opts.symbol "")}
                                {:parent opts.parent})
        root instance.root
        icon-part (widgets.part instance :icon)
        label-part (widgets.part instance :label)
        size (or opts.symbol-size (metrics.get :icon-size))]
    (set-place root (table.unpack (or opts.rect [0 0 120 36])))
    ;; Der Innenabstand der Knopfrolle ist für Text gedacht (waagerecht 6 + 6). In einem festen 24er-Werkzeugknopf
    ;; bliebe damit nur 12 für ein 16er-Symbol; die Zeile schrumpfte auf 12, das Symbol ragte nach rechts und säße
    ;; zwei Bildpunkte neben der Mitte der Fläche. Ein reiner Symbolknopf braucht keinen
    ;; Innenabstand; dann füllt die Zeile den Knopf und das Symbol steht mittig.
    (when (and (> (length (or opts.symbol "")) 0) (= (length (or opts.text "")) 0))
      (engine.set-element-padding root 0 0 0 0)
      ;; Ein Symbolknopf ohne Text ist im Standardthema flach (`:button-flat`, Symbol als
      ;; Tinte `:symbol-on-toggle`), wo er auch steht: Kopfzeilen, Reiterleisten, Leisten, neben Feldern (wie Godot,
      ;; Unity, Blender: Symbolknöpfe ohne Fläche, Hover legt sie unter). Erhaben bleiben Knöpfe mit Text und Segmente;
      ;; wer eine andere Rolle will, setzt sie danach.
      (when (widgets-theme.standard?)
        (engine.set-element-style root (role-of :button-flat))
        (engine.set-element-style icon-part (role-of :symbol-on-toggle))))
    (if (> (length (or opts.symbol "")) 0)
        (let [visual (engine.element-visual icon-part)]
          (engine.set-element-size icon-part size size)
          (assert (and visual (engine.set-box-symbol visual opts.symbol (rounded (* size (unit-scale)))))
                  (.. "ui_widgets_basic: Symbol nicht ladbar: " (tostring opts.symbol))))
        (do
          (engine.set-element-hidden icon-part true)
          ;; Ohne Symbol darf das verborgene Bild nicht breiter als null sein: sonst rückt der Text aus der Mitte.
          (engine.set-element-size icon-part 0 0)
          (let [row (widgets.part instance :row)]
            (when row (engine.set-element-gap row 0 0)))))
    (when (= (length (or opts.text "")) 0) (engine.set-element-hidden label-part true))
    (let [record (remember kind instance {:text (or opts.text "") :enabled (not= opts.enabled false)
                                          :on-click opts.on-click :on-change opts.on-change
                                          :group opts.group :exclusive opts.exclusive
                                          :focus root :label label-part :icon icon-part})]
      (set record.state.selected (= opts.selected true))
      (set record.symbol opts.symbol)
      (set record.symbol-size size)
      (set record.on-right opts.on-right-click)
      (draw-push record)
      (set-enabled record record.enabled)
      record)))

(fn button [options]
  "Knopf: Text, Symbol oder beides; Klick, Leertaste und Eingabe lösen aus (Rückruf :on-click)."
  (push-button :button options))

(fn toggle [options]
  "Umschaltknopf: bleibt gewählt; links wechselt, rechts tut nichts, außer mit :on-right-click (Name eines Rückrufs
  (eintrag :right-click), auch am Knopf; ändert den Zustand nicht). :group mit :exclusive wählt nur einen."
  (push-button :toggle (or options {})))

;; --- Kontrollkästchen und Optionsfeld ---

(fn check [options]
  "Kontrollkästchen: Boolean mit Haken und Beschriftung; der ganze Streifen nimmt den Klick an."
  (let [opts (or options {})
        instance (widgets.build :check {:text (or opts.text "")} {:parent opts.parent})
        root instance.root
        line (widgets.part instance :line)
        box (widgets.part instance :box)
        mark (widgets.part instance :mark)
        label-part (widgets.part instance :label)
        size (or opts.size (metrics.get :checkbox-size))
        (x y w h) (table.unpack (or opts.rect [0 0 200 24]))]
    (set-place root x y w h)
    (set-place line x y w h)
    (engine.set-element-size box size size)
    (engine.set-element-size mark size size)
    (let [visual (engine.element-visual mark)]
      (assert (and visual (engine.set-box-symbol visual "checkmark" (rounded (* size (unit-scale)))))
              "ui_widgets_basic: Haken nicht ladbar"))
    (let [record (remember :check instance {:text (or opts.text "") :enabled (not= opts.enabled false)
                                            :on-change opts.on-change :focus box :label label-part})]
      (set record.line line)
      (set record.box box)
      (set record.mark mark)
      (set record.size size)
      (set record.state.selected (= opts.checked true))
      (draw-check record)
      (set-enabled record record.enabled)
      record)))

(fn radio [options]
  "Optionsfeld: eine Wahl aus einer Gruppe; Pfeiltasten wandern weiter, die Gruppe schließt andere aus."
  (let [opts (or options {})
        instance (widgets.build :radio {:text (or opts.text "")} {:parent opts.parent})
        root instance.root
        line (widgets.part instance :line)
        circle (widgets.part instance :circle)
        dot (widgets.part instance :dot)
        label-part (widgets.part instance :label)
        size (or opts.size (metrics.get :checkbox-size))
        dot-size (- size 10)
        (x y w h) (table.unpack (or opts.rect [0 0 200 24]))]
    (set-place root x y w h)
    (set-place line x y w h)
    (engine.set-element-size circle size size)
    (engine.set-element-style-property circle 3 (/ size 2) (/ size 2) (/ size 2) (/ size 2))
    (engine.set-element-size dot dot-size dot-size)
    (engine.set-element-style-property dot 3 (/ dot-size 2) (/ dot-size 2) (/ dot-size 2) (/ dot-size 2))
    (let [record (remember :radio instance {:text (or opts.text "") :enabled (not= opts.enabled false)
                                            :on-change opts.on-change :focus circle :label label-part
                                            :group opts.group :exclusive true})]
      (set record.line line)
      (set record.circle circle)
      (set record.dot dot)
      (set record.size size)
      (set record.state.selected (= opts.selected true))
      (draw-radio record)
      (set-enabled record record.enabled)
      (when record.state.selected (select-only record))
      record)))

;; --- Schalter ---

(fn switch [options]
  "Schalter: Boolean als Gleitknopf; Spur und Gleitknopf folgen dem Zustand."
  (let [opts (or options {})
        instance (widgets.build :switch {} {:parent opts.parent})
        root instance.root
        track (widgets.part instance :track)
        thumb (widgets.part instance :thumb)
        (x y w h) (table.unpack (or opts.rect [0 0 48 26]))
        thumb-size (- h 4)]
    (set-place root x y w h)
    (engine.set-element-rect track x y w h)
    (engine.set-element-style-property track 3 (/ h 2) (/ h 2) (/ h 2) (/ h 2))
    (engine.set-element-style-property thumb 3 (/ thumb-size 2) (/ thumb-size 2) (/ thumb-size 2) (/ thumb-size 2))
    (let [record (remember :switch instance {:enabled (not= opts.enabled false)
                                             :on-change opts.on-change :focus track})]
      (set record.track track)
      (set record.thumb thumb)
      (set record.thumb-size thumb-size)
      (set record.state.selected (= opts.on true))
      (draw-switch record)
      (set-enabled record record.enabled)
      record)))

;; --- Rückrufe, Gruppen und Ereignisse ---

(fn call [record action callbacks]
  (let [name record.on
        callback (and name callbacks (. callbacks name))]
    (when callback (callback record action))))

(fn activate [record action callbacks]
  (when (and record record.enabled)
    (if (= record.kind :button)
        (call record action callbacks)
        (= record.kind :toggle)
        (do (toggle-in-group record) (call record action callbacks))
        (= record.kind :check)
        (do (set-selected record (not record.state.selected)) (call record action callbacks))
        (= record.kind :radio)
        (do (select-only record) (call record action callbacks))
        (= record.kind :switch)
        (do (set-selected record (not record.state.selected)) (call record action callbacks))
        nil))
  record)

(fn group-neighbour [record direction]
  "Nächstes Optionsfeld der Gruppe in Richtung -1 oder +1, mit Umlauf."
  (let [state (store)
        group (and record.group (. state.groups record.group))
        count (if group (length group) 0)]
    (when (> count 1)
      (var index 0)
      (for [i 1 count &until (> index 0)] (when (= (. group i) record) (set index i)))
      (when (> index 0)
        (let [target (+ index direction)]
          (if (< target 1)
              (. group count)
              (if (> target count) (. group 1) (. group target))))))))

(fn find-widget [target]
  "Eintrag des Widgets, zu dem target gehört (über die Elternkette), oder nil."
  (let [state (store)]
    (var current target)
    (var found nil)
    (for [_ 1 (engine.element-count) &until (or found (not current))]
      (if (. state.by-root current)
          (set found (. state.by-root current))
          (set current (engine.element-parent current))))
    found))

(fn inside? [element root]
  "Ob element in der Wurzel root liegt."
  (var current element)
  (var belongs false)
  (for [_ 1 (engine.element-count) &until (or belongs (not current))]
    (if (= current root) (set belongs true) (set current (engine.element-parent current))))
  belongs)

;; --- Hinweise und Verzögerung ---

(fn close-tip []
  "Schließt den offenen Hinweis, falls es einen gibt."
  (let [state (store)]
    (when state.tip-record (set state.tip-record.hint-open false))
    (when state.tip
      (tooltip.close state.tip)
      (set state.tip nil)
      (set state.tip-record nil))))

(fn open-tip [record]
  (close-tip)
  (let [state (store)
        options record.hint
        entry (when (and options (engine.element? record.root))
                (tooltip.open {:anchor record.root :text (or options.text "")
                            :header (or options.header "") :headers options.headers
                            :max-width (or options.max-width 280)
                            :place options.place}))]
    (when entry
      (set state.tip entry)
      (set state.tip-record record)
      (set record.hint-open true)
      (tooltip.place entry))
    entry))

(fn hint-record [target]
  "Widget zu einem Anker (Eintrag oder Kennung)."
  (if (and (= (type target) :table) target.kind) target (find-widget target)))

(fn hint-for [record options]
  "Setzt den Hinweistext eines Widgets; die Verzögerung beginnt beim Überfahren oder über show-hint."
  (let [opts (or options {})]
    (set record.hint {:text (or opts.text "") :header (or opts.header "") :headers opts.headers
                      :hide-on-press opts.hide-on-press
                      :max-width (or opts.max-width 280)
                      :delay (or opts.delay DEFAULT-HINT-DELAY)
                      :place (or opts.place {})})
    record))

(fn hint [target text options]
  "Hinweis an einem Widget: Text, optionale Kopfzeile und Verzögerung (Vorgabe 30 Schritte). Optionen: :headers
  (Kopfzeilen aus farbigen Abschnitten, siehe ui_widgets_hint), :hide-on-press (ein Druck der Maus blendet den Hinweis
  aus und verwirft den wartenden)."
  (let [record (hint-record target)
        opts (or options {})]
    (assert record "ui_widgets_basic: kein Widget für den Hinweis")
    (hint-for record {:text text :header opts.header :headers opts.headers :hide-on-press opts.hide-on-press
                      :max-width opts.max-width :delay opts.delay :place opts.place})
    record))

(fn hint-element [element text options]
  "Hinweis an einem Element, das kein Widget der Basisschicht ist (etwa ein Kopfknopf des Fensters): legt einen
  schlanken Eintrag an, damit Überfahren und Verzögerung wie bei den übrigen Hinweisen laufen. Der Eintrag fällt
  mit seinem Element aus der Liste (advance)."
  (let [state (store)]
    (when (and element (engine.element? element))
      (let [record (or (. state.by-root element)
                       (let [fresh {:kind :element :root element :hint nil :hint-at nil :hint-open false}]
                         (table.insert state.records fresh)
                         (tset state.by-root element fresh)
                         fresh))]
        (hint record text options)))))

(fn show-hint [target options]
  "Startet den Hinweis jetzt; :delay 0 zeigt ihn am Ende dieses Schritts."
  (let [record (hint-record target)
        opts (or options {})
        delay (or opts.delay (and record.hint record.hint.delay) DEFAULT-HINT-DELAY)
        text (or opts.text (and record.hint record.hint.text) "")
        header (or opts.header (and record.hint record.hint.header) "")]
    (assert record "ui_widgets_basic: kein Widget für den Hinweis")
    (when (or (> (length text) 0) (> (length header) 0))
      (hint-for record {:text text :header header
                        :headers (or opts.headers (and record.hint record.hint.headers))
                        :hide-on-press (or opts.hide-on-press (and record.hint record.hint.hide-on-press))
                        :max-width (or opts.max-width (and record.hint record.hint.max-width))
                        :delay delay}))
    (set record.hint-at (+ (engine.raw.engine_step_number) delay))
    record))

(fn hide-hint [target]
  "Nimmt den Hinweis eines Widgets zurück und schließt ihn, falls er offen ist."
  (let [record (hint-record target)
        state (store)]
    (when record
      (set record.hint-at nil)
      (set record.hint-open false)
      (when (= state.tip-record record) (close-tip)))
    record))

(fn hint-pending? [target]
  "Ob ein Hinweis wartet (Verzögerung läuft) und noch nicht offen ist."
  (let [record (hint-record target)]
    (and record record.hint-at (not record.hint-open))))

;; --- Schritt und Wächter ---

(fn forget-group-member [state record]
  (let [group (and record.group (. state.groups record.group))]
    (when group
      (for [i (length group) 1 -1]
        (when (= (. group i) record) (table.remove group i)))
      (when (= (length group) 0) (tset state.groups record.group nil)))))

(fn advance []
  "Je Schritt einmal: offene Hinweise nachführen, fällige öffnen, tote Anker schließen. Einträge, deren Wurzel nicht
  mehr lebt (der Aufrufer hat den Teilbaum entfernt, etwa beim Neubau des Inspektors), fallen dabei aus Liste,
  Zuordnung und Gruppe; bis zur Behebung der Lecks wuchs die Liste mit jedem Neubau und dieser Durchlauf mit ihr.
  Zusammengeschoben wird an Ort und Stelle, ohne Tabelle je Schritt."
  (let [state (store)
        step (engine.raw.engine_step_number)
        scale (engine.ui-text-scale)
        records state.records
        count (length records)]
    (when state.tip
      (when (not (tooltip.place state.tip)) (close-tip)))
    (var kept 0)
    (for [i 1 count]
      (let [record (. records i)]
        (if (engine.element? record.root)
            (do
              (set kept (+ kept 1))
              (tset records kept record)
              ;; Ein neuer Faktor der Textgröße kürzt neu; ein verborgen geändertes Etikett (elide-hidden) kürzt
              ;; beim Erscheinen.
              (when (and record.elide (or record.elide-hidden (not= scale record.elide-scale)) (engine.element? record.label)
                         (or (not= scale record.elide-scale)
                             (not (or (engine.element-hidden? record.root) (engine.element-hidden? record.label)))))
                (elide record nil))
              (when (and record.hint-at (not record.hint-open) (>= step record.hint-at))
                (set record.hint-at nil)
                (open-tip record)))
            (do
              (when (= (. state.by-root record.root) record) (tset state.by-root record.root nil))
              (forget-group-member state record)
              (when (= state.tip-record record) (close-tip))))))
    (for [i count (+ kept 1) -1]
      (tset records i nil))))

(fn watch [entry callbacks]
  "Wächter der Wurzel :basic: Ereignisse der Widgets dieser Wurzel, einmal je Schritt die Hinweise."
  (let [state (store)
        step (engine.raw.engine_step_number)]
    (when (not= state.step step)
      (set state.step step)
      (advance))
    (for [index 1 (engine.ui-event-count)]
      (let [(kind target _related button _x _y _dx _dy _wx _wy key _mods) (engine.ui-event index)]
        (when (and target (inside? target entry.root))
          (let [record (find-widget target)]
            (when record
              (if (= kind :press)
                  (do
                    ;; Hat der Mausdruck den Fokus schon auf das Widget gesetzt (ohne Rahmen, :focus-visible),
                    ;; bleibt er so; ein erneutes focus-element machte den Rahmen sichtbar.
                    (when (and (= button 1) record.focus (not= target record.focus)
                               (not= (engine.focused-element) record.focus))
                      (engine.focus-element record.focus))
                    ;; Bei gedrückter Maus verschwindet der Hinweis (und kommt erst beim nächsten Überfahren wieder).
                    (when (and record.hint record.hint.hide-on-press)
                      (set record.hint-at nil)
                      (when (= state.tip-record record) (close-tip))))
                  (= kind :click)
                  (if (= button 1)
                      (activate record :click callbacks)
                      ;; Rechtsklick am Knopf und Umschalter ruft den eigenen Rückruf :on-right-click.
                      (when (and (= button 3) record.on-right record.enabled)
                        (let [callback (and callbacks (. callbacks record.on-right))]
                          (when callback (callback record :right-click)))))
                  (= kind :key)
                  (if (and (= record.kind :radio)
                           (or (= key KEY-LEFT) (= key KEY-RIGHT) (= key KEY-UP) (= key KEY-DOWN)))
                      (let [direction (if (or (= key KEY-LEFT) (= key KEY-UP)) -1 1)
                            next (group-neighbour record direction)]
                        (when next
                          (select-only next)
                          (engine.focus-element next.focus)
                          (call next :key callbacks)))
                      (when (or (= key KEY-SPACE) (= key KEY-RETURN))
                        (activate record :key callbacks)))
                  (= kind :pointer-enter)
                  (when (and record.hint (not record.hint-open))
                    (set record.hint-at (+ step (or record.hint.delay DEFAULT-HINT-DELAY))))
                  (= kind :pointer-leave)
                  (do
                    (when record.hint-at (set record.hint-at nil))
                    (when (= state.tip-record record) (close-tip)))
                  nil))))))
    entry))

(fn add-root [name root routes]
  "Nimmt eine Wurzel mit dem Wächter der Grundelemente in die Wurzelliste auf."
  (widgets.set-watch :basic watch)
  (widgets.add-root name root routes {:watch :basic}))

(widgets.set-watch :basic watch)

{: add-root : label : icon : separator : progress : button : toggle : check : radio : switch
 : set-enabled : set-selected : set-symbol : set-value : set-text : set-rect : selected?
 : hint : hint-element : show-hint : hide-hint : hint-pending? : close-tip
 : store}
