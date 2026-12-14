;; Dokumente des Editors als Oberfläche — eine eigene Reiterleiste (ungleiche Breiten, Schließen-Knöpfe,
;; Überlaufmenü, Schmutzpunkt), eine Zusammenfassung des aktiven Dokuments und die Dialoge (Schließen mit Rückfrage,
;; Konflikt beider Stände; „Speichern unter“ steht in editor_save_as.fnl). Die Rechnung der Sitzung steht in editor_session.fnl;
;; hier entsteht nur die Bedienung. Maße kommen aus dem Thema (ui_metrics), nicht aus festen Zahlen.
;;
;;   (local docs (require :editor_documents))
;;   (docs.install-callbacks callbacks)                 ; beim Laden (F5): Rückrufnamen für Reiter, Menü und Dialoge
;;   (local r (docs.create {:parent pane :rect [x y w h] :session s :fonts fonts :size 13
;;                          :on-message "edok-meldung"}))
;;   (docs.set-rect r [x y w h]) (docs.refresh r callbacks)
;;   (docs.request-close r entry callbacks)              ; Rückfrage bei Schmutz
;;   (docs.open-conflict r entry conflict callbacks)     ; beide Stände
;;   (docs.open-save-as r entry callbacks)               ; Speichern unter (editor_save_as)
;;
;; Der Wächter läuft einmal je Schritt über die Reiter (Ereignisse, Aufbau). Tabellen und Texte entstehen beim Bau
;; (geänderte Sitzung), nicht in ruhigen Schritten.
(local engine (require :engine))
(local bit (require :bit))
(local typo (require :ui_typo))
(local ui (require :ui))
(local metrics (require :ui_metrics))
(local tab-mark (require :ui_tab_mark))
(local widgets (require :ui_widgets))
(local basic (require :ui_widgets_basic))
(local window (require :ui_widgets_window))
(local menus (require :ui_widgets_menus))
(local form (require :ui_widgets_form))
(local session-lib (require :editor_session))
(local settle (require :editor_field_settle))
(local emodel (require :ui_widgets_editor_model))
(local {: t} (require :lang))
(local save-as (require :editor_save_as))

;; Rückrufnamen (install-callbacks legt sie in die Tabelle des aktuellen Skripts).
(local TAB-CALLBACK "edoc-tab")
(local CLOSE-CALLBACK "edoc-close")
(local OVERFLOW-CALLBACK "edoc-overflow")
(local MENU-CALLBACK "edoc-menu")
(local SAVE-CALLBACK "edoc-save")
(local DISCARD-CALLBACK "edoc-discard")
(local ABORT-CALLBACK "edoc-abort")
(local RELOAD-CALLBACK "edoc-conflict-reload")
(local OVERWRITE-CALLBACK "edoc-conflict-overwrite")
(local CONFLICT-ABORT-CALLBACK "edoc-conflict-abort")
;; Ein Rückruf für die Knopfzeile; die Kennung nennt den gewählten Knopf.
(local BUTTON-CALLBACK "edoc-button")

(fn store []
  (when (not engine.state.ui-widgets-editor-documents)
    (set engine.state.ui-widgets-editor-documents {:records [] :counter 0 :step -1}))
  engine.state.ui-widgets-editor-documents)

(fn next-prefix []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "edoc-" state.counter)))

(fn copy-map [source]
  "Flache Kopie einer Tabelle (die Anwendung führt ihre Liste weiter und ändert sie an Ort und Stelle)."
  (let [result {}]
    (each [key value (pairs (or source {}))] (tset result key value))
    result))

;; Reiter so breit wie ihr Name, zwischen Mindest- und Höchstbreite in Vielfachen der
;; Schriftgröße (bei 13 dp rund 78 und 234 dp). Godot: Breite nach Name, Höchstbreite der Szenenreiter einstellbar
;; (Vorgabe 350 bei Schrift 14); VS Code „fit“ mit 80 Mindestbreite; Unity und Unreal nach Name. Ein längerer Name
;; endet mit „…“, der volle Pfad steht im Hinweis.
(local TAB-MIN-EMS 6)
(local TAB-MAX-EMS 18)

(fn title-width [title size font]
  "Breite eines Reitertitels, gemessen in der Schrift des Reiters (aus der Zeichenzahl geschätzt wäre er für
  „test.fnl“ und „arena.environment“ zu breit)."
  (math.ceil (engine.text-width title size (or font 0))))

(fn elide-title [title width size font]
  "Kürzt einen Titel am Ende mit „…“ auf width (UTF-8 nie mitten im Zeichen); passt er, bleibt er. Das Ergebnis passt
  immer: Ist kein Zeichen mit „…“ breit genug, bleibt „…“ allein, und passt auch das nicht, der leere Text (sonst
  lieferte die Schleife bei Mindestbreite „W…“ mit 18,84 dp in 7 dp)."
  (if (<= (title-width title size font) width)
      title
      (do
        (var shown title)
        (while (and (> (length shown) 0) (> (title-width (.. shown "…") size font) width))
          (var last (length shown))
          (while (and (> last 1) (>= (shown:byte last) 128) (< (shown:byte last) 192))
            (set last (- last 1)))
          (set shown (shown:sub 1 (- last 1))))
        (if (<= (title-width (.. shown "…") size font) width) (.. shown "…") ""))))

(fn top-root [element]
  (var current element)
  (var top element)
  (for [_ 1 (engine.element-count) &until (not current)]
    (set top current)
    (set current (engine.element-parent current)))
  top)

(fn attach-watch [parent]
  (let [top (top-root parent)
        entry (and top (widgets.entry-of-root top))]
    (when entry
      (widgets.ensure-root entry.name top entry.routes {:watches [:editor-documents]}))
    entry))

(fn first-record []
  (var found nil)
  (each [_ record (ipairs (. (store) :records)) &until found]
    (when (engine.element? record.root) (set found record)))
  found)

(fn record-of [element]
  (var found nil)
  (each [_ record (ipairs (. (store) :records)) &until found]
    (when (and (engine.element? record.root) (. record.by-element element))
      (set found record)))
  found)

(fn say [record callbacks text]
  (let [name record.on-message
        handler (and name callbacks (. callbacks name))]
    (when handler (handler text))))

;;; Aufbau der Reiter

(fn tab-description [record tab x y]
  (let [prefix (.. record.prefix ".tab" (tostring tab.index))
        ;; Ungespeichert zeigt im Reiter nur der Punkt (wie Unreal und VS Code);
        ;; das „*“ hinter dem Titel entfällt hier, Fenstertitel und Überlaufliste behalten es.
        label tab.title
        description [:box {:id (.. prefix ".box") :rect [x y tab.width record.row-height] :style :tab
                           :pointer {:hit true :drag true} :focusable true :takes-arrows true
                           :on-event TAB-CALLBACK}
                     ;; Kleines Symbol links im Reiter nach der Dokumentart (Szene, Fennel, Text, .ui,
                     ;; Werkzeugfenster). Dieselben Symbole trägt der Projektbaum.
                     [:box {:id (.. prefix ".symbol") :style :tab :symbol tab.symbol
                            :symbol-size record.icon-size :pointer {:ignore true}}]
                     [:text {:id (.. prefix ".title") :text label :style :tab :padding 0
                             ;; Reiter in der Oberflächenschrift (Adwaita Sans), nicht in der eingebauten
                             ;; Pixelschrift; die Breite wurde schon immer mit dieser Schrift gemessen.
                             :font record.font :size record.size
                             :align-y :center :pointer {:ignore true}}]
                     [:box {:id (.. prefix ".new") :style :symbol :symbol "reload"
                            :symbol-size record.size :pointer {:ignore true} :hidden true}]
                     ;; Merker „ungespeichert“: eine kleine Markierung im Fokusring des Akzents (`:tab-mark`, wie die
                     ;; Linie des gewählten Reiters), nicht die Auswahlrolle `:selection` (eine Auswahlfarbe).
                     [:box {:id (.. prefix ".dot") :style :tab-mark :radius record.gap
                            :pointer {:ignore true}}]
                     [:box {:id (.. prefix ".close") :style :symbol :symbol "window-close"
                            :symbol-size record.size :pointer {:hit true} :on-event CLOSE-CALLBACK}]]]
    description))

(fn clear-tabs [record]
  (each [_ tab (ipairs record.tabs)]
    (when (and tab.box (engine.element? tab.box)) (engine.remove-element tab.box)))
  (set record.tabs [])
  (set record.by-element {})
  record)

(fn add-tab [record tab]
  (set tab.index (+ (length record.tabs) 1))
  (table.insert record.tabs tab))

(fn mount-tab [record tab x y]
  (let [description (tab-description record tab x y)
        ids {}
        box (ui.build-under description {:parent record.strip :ids ids :routes record.routes})
        prefix (.. record.prefix ".tab" (tostring tab.index))]
    (set tab.box box)
    (set tab.label (. ids (.. prefix ".title")))
    (set tab.icon (. ids (.. prefix ".symbol")))
    (set tab.close (. ids (.. prefix ".close")))
    (set tab.dot (. ids (.. prefix ".dot")))
    (set tab.reload (. ids (.. prefix ".new")))
    ;; Gestaltungssystem: Akzentlinie oben am gewählten Reiter (ui_tab_mark), Kind des Reiters.
    (set tab.mark (tab-mark.create box))
    (set tab.label-text tab.title)
    ;; Voller Pfad im Hinweis (gekürzte Namen, gleichnamige Dateien in anderen Ordnern).
    (basic.hint-element box (if tab.entry tab.entry.path tab.title))
    (tset record.by-element box tab)
    (tset record.by-element tab.close tab)))

(fn cancel-drag [record]
  "Bricht einen Zug ab: Marke weg, nichts umlegen, kein hängender Zug."
  (when (and record.marker (engine.element? record.marker))
    (engine.set-element-hidden record.marker true))
  (set record.drag-tab nil)
  (set record.drag-reorder false)
  (set record.drag-slot nil)
  (set record.drag-before nil)
  (set record.drag-after nil))

(fn unmount-tab [record tab]
  ;; Verschwindet die Zugquelle in die Überlaufliste, endet der Zug sauber, bevor ihre Zuordnung fortfällt (sonst
  ;; blieben Marke und drag-reorder stehen).
  (when (= tab record.drag-tab) (cancel-drag record))
  (tset record.by-element tab.box nil)
  (tset record.by-element tab.close nil)
  (engine.remove-element tab.box)
  (each [_ key (ipairs [:box :close :label :icon :dot :reload :mark])]
    (tset tab key nil)))

(fn build-tabs [record]
  (clear-tabs record)
  (let [entries (session-lib.entries record.session)
        active (session-lib.active record.session)
        hidden (or record.hidden {})]
    (each [index entry (ipairs entries)]
      (set entry.index index)
      ;; Ein versteckt geöffnetes Dokument (Einstellungsfenster) steht erst nach seinem bewussten Aktivieren
      ;; in der Reiterleiste.
      (when (and (not (. hidden entry.path)) (not entry.hidden))
        (add-tab record {:entry entry :extra nil :id entry.path :kind :document
                         :title entry.title :symbol (emodel.file-symbol entry.path)
                         :dirty (session-lib.tab-dirty? record.session entry)
                         :reloaded (session-lib.reloaded? record.session entry)
                         :selected (= entry active)})))
    ;; Werkzeugreiter (angedockte Werkzeugfenster) stehen hinter den Dokumenten.
    (each [_ extra (ipairs (or record.extras []))]
      (add-tab record {:entry nil :extra extra :id extra.id :kind :extra
                       :title extra.title :symbol (or extra.symbol "tool")
                       :dirty false :reloaded false :selected (= extra.active true)})))
  record)

;;; Aufteilung und Rechnung

(fn state-width [record]
  "Platz für den Zustand des Reiters: Merker „ungespeichert“ (rechts im Platz) oder Ladesymbol nach fremder Änderung
  (füllt ihn). Immer vorgehalten, damit der Reiter beim Ändern und Neuladen nicht springt."
  record.size)

(fn chrome-width [record]
  "Alles am Reiter außer dem Titel: Innenabstand links, Symbol, Abstand, Abstand vor dem Zustandsplatz, Zustandsplatz,
  Abstand, Schließen-Knopf, Abstand rechts."
  (+ record.padding-x record.icon-size (state-width record) record.close-size (* 4 record.gap)))

(fn extra-active? [record]
  "Ob ein Werkzeugreiter gewählt ist; sonst gilt das aktive Dokument."
  (var found false)
  (each [_ extra (ipairs (or record.extras [])) &until found]
    (when extra.active (set found true)))
  found)

(fn widths [record]
  "Breite je Reiter: Titel gemessen, dazu chrome-width, zwischen TAB-MIN-EMS und TAB-MAX-EMS mal
  der Schriftgröße, höchstens so breit wie das Band. Den Platz des Überlaufknopfs zieht erst tab-layout ab, wenn es
  wirklich einen Überlauf gibt (sonst bliebe ein Einzelreiter, der genau ins Band passt, nicht ganz)."
  (let [result []
        chrome (chrome-width record)
        minimum (* TAB-MIN-EMS record.size)
        maximum (* TAB-MAX-EMS record.size)
        ;; Unter der Mindestbreite entscheidet das Layout, welche Reiter in die Liste kommen.
        limit (math.max minimum (. record.rect 3))]
    (each [_ tab (ipairs record.tabs)]
      (let [own chrome
            natural (+ own (title-width tab.title record.size record.font))
            width (math.floor (math.min limit maximum (math.max minimum natural)))]
        (set tab.shown (elide-title tab.title (- width own) record.size record.font))
        (tset tab :width width)
        (tset result (. tab :index) width)))
    result))

(fn tab-layout [record available]
  "Wie Godot: Jeder Reiter behält seine eigene Breite aus `widths` (ganzer Titel, gekürzt nur über der Höchstbreite
  TAB-MAX-EMS). Passen nicht alle, kommen die übrigen in die Überlaufliste; der aktive Reiter und danach die Szenen
  bekommen zuerst Platz. Die sichtbaren Reiter behalten ihre Reihenfolge. Nur ein Reiter, der allein breiter als
  das Band ist, wird auf dessen Breite gekürzt."
  (let [tabs record.tabs
        count (length tabs)
        chrome (chrome-width record)
        gap record.gap
        minimum (math.max (* TAB-MIN-EMS record.size) (+ chrome (* 2 record.size)))
        natural (widths record)
        required (+ (* gap (math.max 0 (- count 1)))
                    (accumulate [sum 0 _ width (ipairs natural)] (+ sum width)))
        overflow (> required available)
        room (math.max 0 (- available (if overflow (+ record.row-height gap) 0)))
        visible {}
        tool-active (extra-active? record)
        priority (fn [tab]
                   (if (and tab.selected (or tab.extra (not tool-active))) 1
                       (= (?. tab :entry :doc :format) :scene) 2
                       3))]
    (var taken 0)
    (var free room)
    (for [rank 1 3]
      (each [i tab (ipairs tabs)]
        (when (= (priority tab) rank)
          (let [extra (if (> taken 0) gap 0)]
            ;; Der erste Reiter (der aktive) passt sich einem zu schmalen Band an, solange die Mindestbreite bleibt.
            (when (and (= taken 0) (> tab.width free) (>= free minimum))
              (set tab.width (math.floor free))
              (set tab.shown (elide-title tab.title (- tab.width chrome) record.size record.font)))
            (when (>= free (+ tab.width extra))
              (tset visible i true)
              (set free (- free tab.width extra))
              (set taken (+ taken 1)))))))
    (values visible overflow)))

(fn place-tab [record tab x y width]
  (let [height record.row-height
        close record.close-size
        gap record.gap
        dirty tab.dirty
        reloaded tab.reloaded
        mark-size gap
        close-x (- (+ x width) gap close)
        state-x (- close-x gap (state-width record))
        mark-x (- close-x gap mark-size)
        reload-x state-x
        label-end state-x]
    (engine.set-element-rect tab.box x y width height)
    (when (and tab.shown (not= tab.shown tab.label-text))
      (set tab.label-text tab.shown)
      (engine.set-element-text tab.label tab.shown))
    ;; Symbol links, danach der Titel; beide stehen senkrecht mittig im Reiter.
    (let [icon-x (+ x record.padding-x)
          icon-y (+ y (math.floor (/ (- height record.icon-size) 2)))
          label-x (+ icon-x record.icon-size gap)]
      (engine.set-element-rect tab.icon icon-x icon-y record.icon-size record.icon-size)
      ;; Der Reitertitel ist eine Zeile; sein Rechteck ist die Zeilenbox, senkrecht mittig im Reiter.
      (let [(lx ly lw lh) (typo.line-rect label-x y
                                          (math.max 1 (- label-end label-x gap)) height record.size)]
        (engine.set-element-rect tab.label lx ly lw lh)))
    (engine.set-element-rect tab.close close-x (+ y (math.floor (/ (- height close) 2))) close close)
    (engine.set-element-rect tab.dot mark-x (+ y (math.floor (/ (- height mark-size) 2))) mark-size mark-size)
    (engine.set-element-rect tab.reload reload-x (+ y (math.floor (/ (- height record.size) 2)))
                             record.size record.size)
    (set tab.dirty dirty)
    (set tab.reloaded reloaded)
    (engine.set-element-hidden tab.dot (not dirty))
    (engine.set-element-hidden tab.reload (not (and reloaded (not dirty))))
    (tab-mark.place tab.mark (and tab.selected x) y width)
    (engine.set-element-selected tab.box tab.selected)))

(fn extra-summary [record]
  "Zusammenfassung eines gewählten Werkzeugreiters."
  (var text "")
  (each [_ tab (ipairs record.tabs) &until (not= text "")]
    (when (and tab.selected tab.extra) (set text (or tab.extra.summary (t :ed.documents.tool_summary {:title tab.title})))))
  text)

(fn place [record]
  "Setzt Streifen, Reiter, Überlaufknopf und Zusammenfassung aus dem Rechteck; rechnet nur bei Änderung."
  (let [(x y w h) (table.unpack record.rect)
        strip-h record.row-height
        entries record.tabs
        (visible overflow?) (tab-layout record w)]
    (set record.overflow-on overflow?)
    (engine.set-element-rect record.strip x y w strip-h)
    (when record.summary?
      (engine.set-element-rect record.summary-band x (+ y strip-h record.gap) w record.summary-height))
    (let [button-w (math.min w strip-h)]
      (basic.set-rect record.overflow (- (+ x w) button-w) y button-w strip-h))
    (engine.set-element-hidden record.overflow.root (not overflow?))
    (var position x)
    (each [i tab (ipairs entries)]
      (if (. visible i)
          (do (when (not tab.box) (mount-tab record tab position y))
              (place-tab record tab position y tab.width)
              (set position (+ position tab.width record.gap)))
          tab.box (unmount-tab record tab)))
    (let [active (session-lib.active record.session)]
      (if (extra-active? record)
          (engine.set-element-text record.summary (extra-summary record))
          (engine.set-element-text record.summary (session-lib.summary record.session active))))
    (engine.ui-layout)
    record))

(fn set-rect [record rect]
  "Setzt das Rechteck der Reiterleiste neu. Die Wurzel muss mitwandern; place setzt nur ihre Teile."
  (set record.rect rect)
  (let [(x y w h) (table.unpack rect)]
    (engine.set-element-rect record.root x y w h))
  (place record)
  record)

(fn refresh [record callbacks]
  "Baut Reiter und Zusammenfassung neu, wenn sich Sitzung oder Merker geändert haben. Liefert true bei Änderung."
  (let [s record.session
        active (session-lib.active s)]
    (var signature (session-lib.revision s))
    (each [_ entry (ipairs (session-lib.entries s))]
      (set signature (+ (* signature 7)
                        (if (session-lib.tab-dirty? s entry) 1 0)
                        (if entry.changed 2 0)
                        (if (session-lib.reloaded? s entry) 4 0))))
    ;; Werkzeugreiter und verborgene Dokumente bauen die Leiste ebenfalls neu (eigene Revision).
    (set signature (+ (* signature 31) (* (or record.extras-revision 0) 17)))
    (if (not= signature record.signature)
        (do
          (let [focused (engine.focused-element)
                had-focus (and focused (. record.by-element focused))
                ;; Nur ein sichtbarer Fokus (Tastatur, UI_FOCUS_VISIBLE = 64)
                ;; wandert auf den neu gebauten Reiter. `focus-element` setzt den Fokus immer sichtbar; nach einem
                ;; Mausklick trug der aktive Reiter dadurch nach jedem Neubau (neues Dokument, Merker) zusätzlich zur
                ;; Akzentlinie den vollen Fokusrahmen: zwei Aktivzustände.
                visible (and had-focus (= 64 (bit.band (engine.element-state focused) 64)))]
            (set record.signature signature)
            (build-tabs record)
            (place record)
            (when visible
              (each [_ tab (ipairs record.tabs)]
                (when (and tab.box tab.entry (= tab.entry active)) (engine.focus-element tab.box)))))
          (set record.callbacks callbacks)
          true)
        (do (set record.callbacks callbacks) false))))


;;; Menüs

(fn close-menu [record callbacks]
  (when record.menu
    (menus.close-all record.menu callbacks true)
    (set record.menu nil))
  record)

(fn overflow-items [record]
  (let [items []
        active (session-lib.active record.session)
        hidden (or record.hidden {})]
    (each [_ entry (ipairs (session-lib.entries record.session))]
      (when (and (not (. hidden entry.path)) (not entry.hidden))
        ;; Kennungen der Liste: Dokumente „dokument:<Pfad>“, Werkzeuge ihre Kennung „werkzeug:…“. So wird ein Pfad
        ;; wie „werkzeug:probe.txt“ nie als Werkzeug gedeutet.
        (table.insert items {:id (.. "document:" entry.path) :path entry.path
                             :label (.. entry.title
                                        (if (session-lib.tab-dirty? record.session entry) " *" "")
                                        (if entry.changed (t :ed.documents.on_disk_suffix) ""))
                             :symbol (emodel.file-symbol entry.path)
                             :checked (= entry active)})))
    (each [_ extra (ipairs (or record.extras []))]
      (table.insert items {:id extra.id :tool extra.id :label extra.title :symbol (or extra.symbol "tool")
                           :checked (= extra.active true)}))
    items))

(fn open-overflow [record callbacks keyboard]
  "Öffnet die Überlaufliste; über die Tastatur geöffnet ist die erste Zeile gewählt (wie jedes Menü)."
  (close-menu record callbacks)
  (set record.menu-tab nil)
  (let [(x y w h) (engine.element-rect record.overflow.root)
        point [x (- (+ y h) 1)]]
    (set record.menu (menus.context {:point point :area record.area :items (overflow-items record) :keyboard keyboard
                                     :font record.font :size record.size :on-action MENU-CALLBACK})))
  record)

(fn shown? [record entry]
  "Ob das Dokument als Reiter steht (nicht versteckt geöffnet, etwa das Einstellungsfenster)."
  (not (or (. (or record.hidden {}) entry.path) entry.hidden)))

(fn open-tab-menu [record tab callbacks point]
  (close-menu record callbacks)
  (set record.menu-tab tab)
  (let [items []]
    (when tab.entry (table.insert items {:id "close" :label (t :ed.documents.menu_close)}))
    (when tab.entry (table.insert items {:id "others" :label (t :ed.documents.menu_close_others)}))
    ;; Wie Godot, VS Code, Unity und Unreal; „Rechts schließen“ gesperrt am letzten
    ;; Dokument (Werkzeugreiter zählen nicht, sie stehen immer hinten).
    (when tab.entry
      (let [last (accumulate [found nil _ entry (ipairs (session-lib.entries record.session))]
                   (if (shown? record entry) entry found))]
        (table.insert items {:id "close-right" :label (t :ed.documents.menu_close_right) :enabled (not= last tab.entry)})
        (table.insert items {:id "close-all" :label (t :ed.documents.menu_close_all)})))
    ;; Wie Godots „Im Dateisystem anzeigen“ und VS Codes „Pfad kopieren“. Nicht für
    ;; Werkzeugreiter und nur lesbare Seiten außerhalb des Projekts (Handbuch).
    (when (and tab.entry (not tab.entry.read-only))
      (when record.on-reveal (table.insert items {:id "reveal" :label (t :ed.documents.menu_reveal)}))
      (table.insert items {:id "copy-path" :label (t :ed.documents.menu_copy_path)}))
    ;; Reiter als eigenes Fenster lösen (der Rückweg ist der Griff am Fenster oder „Andocken“).
    (when record.on-detach
      (table.insert items {:id "detach" :label (if tab.extra
                                                    (or tab.extra.detach-label (t :ed.documents.menu_detach))
                                                    (t :ed.documents.menu_detach))}))
    (when (= (length items) 0) (table.insert items {:id "close" :label (t :ed.documents.menu_close)}))
    (set record.menu (menus.context {:point point :area record.area :items items
                                     :font record.font :size record.size :on-action MENU-CALLBACK})))
  record)

;;; Dialoge

(fn remove-dialog [record callbacks]
  (when record.dialog
    (let [dialog record.dialog]
      (window.dialog-close dialog nil :cancel)
      (window.dialog-remove dialog))
    (set record.dialog nil))
  (set record.pending nil)
  record)

(fn close-dialog [record]
  (when record.dialog
    (let [dialog record.dialog]
      (window.dialog-close dialog nil :cancel)
      (window.dialog-remove dialog))
    (set record.dialog nil))
  record)

(fn close-dialog-keep-pending [record]
  (close-dialog record)
  record)

(fn dialog-rect [record width height]
  (let [(area-w area-h) (table.unpack record.area)
        w (math.max (* 16 record.size) (math.min area-w (- area-w (* 2 record.pad)) width))
        h (math.max (* 7 record.row-height) (math.min area-h (- area-h (* 2 record.pad)) height))]
    [(math.floor (/ (- area-w w) 2)) (math.floor (/ (- area-h h) 2)) w h]))

(fn open-close-dialog [record entry callbacks]
  "Rückfrage bei ungespeicherten Änderungen: Speichern, Verwerfen (links in derselben Zeile) oder Abbrechen."
  (close-dialog record)
  (set record.pending {:kind :close :entry entry})
  (let [dialog (window.dialog-open {:area record.area
                                    :title (t :ed.documents.close_title)
                                    ;; Ungespeicherte Begleiter (Knotengruppen der Ebenen) nennt die Frage mit.
                                    :message (t :ed.documents.close_message
                                                {:title (table.concat
                                                         (let [names (if ((. (require :documents) :dirty?) entry.doc)
                                                                         [entry.title] [])]
                                                           (each [_ other (ipairs (session-lib.companions record.session entry))]
                                                             (when ((. (require :documents) :dirty?) other.doc)
                                                               (table.insert names other.title)))
                                                           (if (> (length names) 0) names [entry.title]))
                                                         ", ")})
                                    :font record.font :size record.size
                                    :buttons [{:id :discard :text (t :ed.documents.discard) :kind :normal :left true}
                                              {:id :cancel :text (t :ed.documents.cancel) :kind :normal}
                                              {:id :save :text (t :ed.documents.save) :kind :primary}]
                                    :on-button BUTTON-CALLBACK})]
    (set record.dialog dialog))
  record)

(fn conflict-dialog [record entry conflict callbacks pending-kind]
  "Beide Stände als schreibgeschützte Bereiche; Neu laden, Trotzdem schreiben oder Abbrechen."
  (close-dialog record)
  (set record.pending {:kind pending-kind :entry entry :conflict conflict})
  (let [(area-w area-h) (table.unpack record.area)
        dialog (window.dialog-open {:area record.area
                                    :rect (dialog-rect record (* 0.8 area-w) (* 0.72 area-h))
                                    :title (t :ed.documents.conflict_title {:path conflict.path})
                                    :font record.font :size record.size
                                    :buttons [{:id :overwrite :text (t :ed.documents.overwrite) :kind :normal
                                               :left true}
                                              {:id :cancel :text (t :ed.documents.cancel) :kind :normal}
                                              {:id :reload :text (t :ed.documents.reload) :kind :primary}]
                                    :on-button BUTTON-CALLBACK})
        (bx by bw bh) (engine.element-rect dialog.body)
        gap record.gap
        label-h record.row-height
        field-w (math.max 80 (math.floor (/ (- bw gap) 2)))
        field-h (math.max 60 (- bh label-h (* 3 gap)))
        field-y (+ by label-h)
        left-x bx
        right-x (+ bx field-w gap)]
    (form.add-root dialog.name dialog.root dialog.routes)
    (basic.label {:parent dialog.body :rect [left-x by field-w label-h]
                  :text (t :ed.documents.conflict_disk) :role :dim :font record.font :size record.size})
    (basic.label {:parent dialog.body :rect [right-x by field-w label-h]
                  :text (t :ed.documents.conflict_local) :role :dim :font record.font :size record.size})
    (form.text-area {:parent dialog.body :rect [left-x field-y field-w field-h]
                     :text (or conflict.disk "") :read-only true :font record.font :size record.size})
    (form.text-area {:parent dialog.body :rect [right-x field-y field-w field-h]
                     :text (or conflict.local "") :read-only true :font record.font :size record.size})
    (set record.dialog dialog))
  record)

(fn open-conflict [record entry conflict callbacks]
  (conflict-dialog record entry conflict callbacks :save))

;;; Ausführen der Dialoge

(fn finish-close [record entry callbacks text]
  (say record callbacks text)
  (close-dialog record)
  (refresh record callbacks))

(fn resolve-save [record callbacks]
  (let [pending record.pending
        entry (and pending pending.entry)]
    (if (not entry)
        (remove-dialog record callbacks)
        (let [(ok result) (session-lib.close record.session entry :save)]
          (if ok
              (finish-close record entry callbacks (t :ed.documents.saved_closed {:title entry.title}))
              (if (and (= (type result) :table) result.conflict)
                  ;; Der Konflikt kann an einem Begleiter liegen (Knotengruppe einer Ebene); der
                  ;; Dialog gehört dessen Eintrag, das Schließen des Reiters wird danach wiederholt.
                  (do (conflict-dialog record (or (session-lib.find-entry record.session result.path) entry) result
                                       callbacks :close)
                      (set record.pending.owner entry))
                  (do (say record callbacks (tostring (or result (t :ed.documents.not_saved))))
                      (close-dialog-keep-pending record))))))))

(fn discard-problem [s entry way]
  "Vor dem Dialogentscheid alle Plattenstände prüfen, die gemeinsam sichtbar werden.
  Geteilte und sichtbare Begleiter bleiben beim Schließen bei ihrem offenen Stand."
  (when (and s.guards (or (. s.guards entry.doc.format) (and (= way :discard) entry.companions)))
    (let [changes {}]
      (fn add [other]
        (let [format other.doc.format]
          (when (. s.guards format)
            (when (not (. changes format)) (tset changes format []))
            (table.insert (. changes format) {:path other.path :from other.path :disk other.path}))))
      (add entry)
      (when (= way :discard)
        (each [_ other (ipairs (session-lib.companions s entry))]
          (when (and other.hidden (not (session-lib.companion-elsewhere? s other entry))) (add other))))
      (accumulate [reason nil format items (pairs changes) &until reason]
        ((. s.guards format) way items)))))

(fn resolve-discard [record callbacks]
  (let [pending record.pending
        entry (and pending pending.entry)]
    (if (not entry)
        (remove-dialog record callbacks)
        (let [problem (discard-problem record.session entry :discard)
              (ok reason) (if problem (values nil problem) (session-lib.close record.session entry :discard))]
          (if ok
              (finish-close record entry callbacks (t :ed.documents.discarded_closed {:title entry.title}))
              (do (say record callbacks reason) (remove-dialog record callbacks)))))))

(fn resolve-abort [record callbacks]
  (let [pending record.pending]
    (say record callbacks (if (and pending pending.entry)
                              (t :ed.documents.aborted)))
    (remove-dialog record callbacks)
    (refresh record callbacks)))

(fn close-pending-entry [record entry callbacks]
  "Nach einem aufgelösten Konflikt beim Schließen: Der Reiter (pending.owner, sonst der Eintrag selbst) schließt mit
  :save, so werden weitere ungespeicherte Begleiter gespeichert statt verworfen.
  Liefert true, wenn ein neuer Konflikt (nächster Begleiter) seinen Dialog geöffnet hat."
  (let [pending record.pending]
    (when (and entry (= pending.kind :close))
      (let [owner (or pending.owner entry)
            (ok result) (session-lib.close record.session owner :save)]
        (if ok (do (say record callbacks (t :ed.documents.closed {:title owner.title})) false)
            (and (= (type result) :table) result.conflict)
            (do (conflict-dialog record (or (session-lib.find-entry record.session result.path) owner) result
                                 callbacks :close)
                (set record.pending.owner owner)
                true)
            (do (say record callbacks (tostring (or result (t :ed.documents.not_saved)))) false))))))

(fn resolve-conflict-reload [record callbacks]
  (let [pending record.pending
        entry (and pending pending.entry)]
    (if (not entry)
        (remove-dialog record callbacks)
        (let [problem (discard-problem record.session entry :reload)
              (ok result) (if problem (values nil problem) (session-lib.reload record.session entry true))]
          (if ok
              (do (say record callbacks (t :ed.documents.reread {:title entry.title}))
                  (when (not (close-pending-entry record entry callbacks))
                    (close-dialog record))
                  (refresh record callbacks))
              (do (say record callbacks (tostring (or result (t :ed.documents.reload_failed))))
                  (close-dialog-keep-pending record)))))))

(fn resolve-conflict-overwrite [record callbacks]
  (let [pending record.pending
        entry (and pending pending.entry)]
    (if (not entry)
        (remove-dialog record callbacks)
        (let [(ok result) (session-lib.save record.session entry true)]
          (if ok
              (do (say record callbacks (t :ed.documents.written_anyway {:title entry.title}))
                  (when (not (close-pending-entry record entry callbacks))
                    (close-dialog record))
                  (refresh record callbacks))
              (do (say record callbacks (tostring (or result (t :ed.documents.not_saved))))
                  (close-dialog-keep-pending record)))))))

(fn resolve-conflict-abort [record callbacks]
  (say record callbacks (t :ed.documents.conflict_kept))
  (remove-dialog record callbacks)
  (refresh record callbacks))

(fn resolve-dialog-button [record callbacks id]
  "Die Knopfzeile meldet die Kennung; der offene Vorgang entscheidet, was sie bedeutet."
  (let [pending record.pending]
    (if (and pending pending.conflict)
        (if (= id :reload)
            (resolve-conflict-reload record callbacks)
            (if (= id :overwrite)
                (resolve-conflict-overwrite record callbacks)
                (resolve-conflict-abort record callbacks)))
        (if (and pending (= pending.kind :close))
            (if (= id :save)
                (resolve-save record callbacks)
                (if (= id :discard)
                    (resolve-discard record callbacks)
                    (resolve-abort record callbacks)))
            (resolve-abort record callbacks)))))

;;; Öffentliche Bedienung

(fn close-entry [record entry callbacks]
  "Nur ein noch offener Eintrag schließt (beim Warten kann er fort sein)."
  (if (not (and entry (= (session-lib.find-entry record.session entry.path) entry)))
      record
      (if (session-lib.tab-dirty? record.session entry)
          (open-close-dialog record entry callbacks)
          (let [(ok result) (session-lib.close record.session entry :discard)]
            (if ok
                (do (say record callbacks (t :ed.documents.closed {:title entry.title}))
                    (refresh record callbacks))
                (say record callbacks (tostring (or result (t :ed.documents.not_closed))))))))
  record)

(fn request-close [record entry callbacks]
  "Schließt ein sauberes Dokument sofort; bei Änderungen fragt der Dialog. Getipptes im Feld gilt zuerst."
  (settle.after (fn [] (close-entry record entry callbacks)))
  record)

(fn close-entries [record callbacks closing? done done-skipped]
  "Schließt die Dokumente, für die closing? (Eintrag, Stelle in der Reiterfolge) wahr ist; solche mit Änderungen bleiben
  offen und werden gezählt (wie „Andere schließen“). Meldet done oder done-skipped (mit {n})."
  (var skipped 0)
  ;; Rückwärts: Schließen nimmt den Eintrag aus derselben Liste; vorwärts blieb jedes zweite Dokument offen.
  (let [entries (session-lib.entries record.session)]
    (for [index (length entries) 1 -1]
      (let [entry (. entries index)]
        ;; Bugjagd F4: Ein versteckter Begleiter (Knotengruppe einer Ebene) schließt mit seinem Reiter, nicht
        ;; für sich; sonst fiel die saubere Gruppe des behaltenen Materials bei „Andere schließen“ samt Ebene weg.
        (when (and entry (closing? entry index) (not (session-lib.owned-companion? record.session entry)))
          (if (session-lib.tab-dirty? record.session entry)
              (set skipped (+ skipped 1))
              (session-lib.close record.session entry :discard))))))
  (say record callbacks (if (> skipped 0) (t done-skipped {:n skipped}) (t done)))
  (refresh record callbacks)
  record)

(fn close-where [record callbacks closing? done done-skipped]
  "Hält die Einträge beim Auslösen fest; geschlossen wird vielleicht erst zwei Schritte später (editor_field_settle)."
  (let [chosen (collect [index entry (ipairs (session-lib.entries record.session))]
                 (when (closing? entry index) (values entry true)))]
    (settle.after (fn [] (close-entries record callbacks (fn [entry _index] (. chosen entry)) done done-skipped))))
  record)

(fn close-others [record tab callbacks]
  (let [keep tab.entry]
    (session-lib.activate record.session keep)
    (close-where record callbacks (fn [entry _index] (not= entry keep))
                 :ed.documents.others_closed :ed.documents.others_closed_skipped)))

(fn close-right [record tab callbacks]
  "Schließt die Dokumente rechts des Reiters (wie „Rechts schließen“ in Godot und VS Code);
  der Reiter wird aktiv. Die Folge der Reiter ist die der Sitzung (Umordnen ändert sie); versteckt geöffnete
  Dokumente bleiben."
  (let [keep tab.entry
        position (accumulate [found nil index entry (ipairs (session-lib.entries record.session)) &until found]
                   (when (= entry keep) index))]
    (when position
      (session-lib.activate record.session keep)
      (close-where record callbacks (fn [entry index] (and (> index position) (shown? record entry)))
                   :ed.documents.right_closed :ed.documents.right_closed_skipped))))

(fn close-all [record callbacks]
  "Schließt alle Reiter wie Datei → Alle schließen (Änderungen bleiben offen; versteckt
  geöffnete Dokumente bleiben)."
  (close-where record callbacks (fn [entry _index] (shown? record entry))
               :ed.documents.all_closed :ed.documents.all_closed_skipped))

;;; Ereignisse

(fn extra-call [record callbacks name id action point]
  (let [callback (and name (and callbacks (. callbacks name)))]
    (when callback (callback id action point))))

(fn tab-click [record tab button point callbacks]
  (if (= button 1)
      (do
        (if tab.entry
            (session-lib.activate record.session tab.entry)
            (extra-call record callbacks record.on-extra-select tab.id :select))
        (place record))
      (= button 3) (open-tab-menu record tab callbacks point)))

;;; Ziehen am Reiter: umordnen im Band, lösen erst beim deutlichen Herausziehen

(fn marker [record]
  "Einfügemarke des Umordnens (2 dp breit, Leistenhöhe); erst beim ersten Zug angelegt und dann verborgen. Ist sie mit
  einem neuen Reiterband fort, entsteht sie dort neu."
  (when (or (not record.marker) (not (engine.element? record.marker)))
    (let [id (engine.element :box record.strip)]
      (when id
        (engine.set-element-style id (window.role-of :button-primary))
        (engine.set-element-pointer id {:ignore true})
        (engine.set-element-hidden id true)
        (set record.marker id))))
  record.marker)

(fn hide-marker [record]
  (when (and record.marker (engine.element? record.marker))
    (engine.set-element-hidden record.marker true)))

(fn strip-out? [record x y]
  "Ob der Zeiger deutlich aus dem Reiterband gezogen ist: eine Leistenhöhe darüber oder darunter oder über den Rand
  des Bandes hinaus. In der Leiste (waagerecht) wird nur umgeordnet."
  (let [(sx sy sw sh) (engine.element-rect record.strip)]
    (if (not= (type sx) :number)
        true
        (let [row (or record.row-height sh)]
          (or (> y (+ sy sh row)) (< y (- sy row))
              (< x (- sx row)) (> x (+ sx sw row)))))))

(fn insertion-slot [record x]
  "Einfügeplatz unter den übrigen sichtbaren Reitern: Zahl der Reiter, deren Mitte links vom Zeiger liegt; 0 heißt
  ganz vorn. Ohne Treffer hinter den letzten sichtbaren. Liefert Platz, den Reiter, vor dem eingefügt wird, und ohne
  ihn den sichtbaren Reiter, hinter dem eingefügt wird (beide nil: kein sichtbarer Nachbar, kein Umlegen)."
  (let [others []]
    (each [_ tab (ipairs record.tabs)]
      (when (and (not= tab record.drag-tab) tab.box (engine.element? tab.box)
                 (not (engine.element-hidden? tab.box)))
        (table.insert others tab)))
    (var slot (length others))
    (var before nil)
    (var found false)
    (each [i tab (ipairs others) &until found]
      (let [(tx _ tw _) (engine.element-rect tab.box)]
        (when (and (= (type tx) :number) (< x (+ tx (* 0.5 tw))))
          (set found true)
          (set slot (- i 1))
          (set before tab))))
    (if (not found)
        ;; Werkzeugreiter stehen immer hinten; maßgeblich ist das letzte sichtbare Dokument.
        (values (length others) nil (accumulate [last nil _ tab (ipairs others)] (if tab.entry tab last)))
        (values slot before nil))))

(fn place-marker [record]
  "Setzt die Einfügemarke an den Platz des Zuges; ohne Zug oder mit Platz wie zuvor bleibt sie verborgen."
  (when (and record.drag-tab record.drag-slot)
    (let [id (marker record)]
      (when (and id (engine.element? id))
        (let [(sx sy _ sh) (engine.element-rect record.strip)
              before record.drag-before
              others []]
          (each [_ tab (ipairs record.tabs)]
            (when (and (not= tab record.drag-tab) tab.box (engine.element? tab.box)
                       (not (engine.element-hidden? tab.box)))
              (table.insert others tab)))
          (let [x (if before
                      (let [(tx _ _ _) (engine.element-rect before.box)] tx)
                      (if (> (length others) 0)
                          (let [last-tab (. others (length others))
                                (tx _ tw _) (engine.element-rect last-tab.box)]
                            (+ tx tw))
                          sx))
                row (or record.row-height 20)]
            (engine.set-element-rect id (- x 1) sy 2 row)
            (engine.set-element-hidden id false))))))
  record)

(fn entry-after [record entry moving]
  "Das Dokument, das in der Sitzung auf entry folgt (ohne das gezogene); nil: entry ist das letzte."
  (var seen false)
  (var result nil)
  (each [_ other (ipairs (session-lib.entries record.session)) &until result]
    (if (= other entry) (set seen true)
        (and seen (not= other moving)) (set result other)))
  result)

(fn own-slot [record]
  "Einfügeplatz, an dem der gezogene Reiter schon steht: Zahl der sichtbaren Reiter vor ihm."
  (var count 0)
  (var seen false)
  (each [_ tab (ipairs record.tabs) &until seen]
    (if (= tab record.drag-tab) (set seen true)
        (and tab.box (engine.element? tab.box) (not (engine.element-hidden? tab.box))) (set count (+ count 1))))
  count)

(fn finish-drag [record]
  "Loslassen: einen Umlegezug anwenden, Marke verbergen, Zugzustand löschen. Ein Zug ohne Ziel lässt alles, wie es
  war (Klick folgt ohnehin nicht nach einem Zug). Hinter dem letzten sichtbaren Reiter heißt: direkt hinter dessen
  Dokument, nicht ans Ende der Sitzung (dort stehen womöglich Dokumente der Überlaufliste); ohne sichtbaren Nachbarn
  bleibt die Reihenfolge. Ein Zug, der am eigenen Platz endet (im eigenen Reiter), ordnet
  nie um: Zwischen ihm und dem sichtbaren Nachbarn können Dokumente der Überlaufliste liegen."
  (let [tab record.drag-tab
        before record.drag-before
        after record.drag-after]
    (when (and record.drag-reorder tab tab.entry (not= record.drag-slot (own-slot record)))
      (if (and before before.entry)
          (session-lib.move record.session tab.entry before.entry)
          (and after after.entry (not= after tab))
          (session-lib.move record.session tab.entry (entry-after record after.entry tab.entry)))))
  (cancel-drag record))

(fn tab-detach [record tab callbacks point]
  "Zieht einen Reiter aus dem Band: ein einziges Mal lösen, am Zeiger (erst beim deutlichen
  Herausziehen, nicht beim Umordnen)."
  (when (and tab record.on-detach (not record.drag-done))
    (set record.drag-done true)
    (hide-marker record)
    (extra-call record callbacks record.on-detach tab.id :detach point)))

(fn handle-tab [element kind button key x y dx dy callbacks]
  (let [record (record-of element)]
    (when record
      (let [tab (. record.by-element element)
            scale (if (= (engine.ui-units) :dp) (math.max (engine.ui-scale) 1e-6) 1)]
        (when tab
          (if (= kind :press)
              (when (= button 1)
                (set record.drag-tab tab)
                (set record.drag-travel 0)
                (set record.drag-done false)
                (set record.drag-reorder false)
                (set record.drag-slot nil)
                (set record.drag-before nil)
                (set record.drag-x x)
                (set record.drag-y y))
              (= kind :drag-move)
              (when record.drag-tab
                (set record.drag-travel (+ (or record.drag-travel 0) (math.abs (or dx 0)) (math.abs (or dy 0))))
                (set record.drag-x (+ (or record.drag-x x) (/ (or dx 0) scale)))
                (set record.drag-y (+ (or record.drag-y y) (/ (or dy 0) scale)))
                ;; Etwa acht Bildpunkte: darunter ist es ein Klick.
                (when (> record.drag-travel (* 8 scale))
                  (if (strip-out? record record.drag-x record.drag-y)
                      (do (tab-detach record record.drag-tab callbacks [record.drag-x record.drag-y])
                          (set record.drag-tab nil))
                      (let [(slot before after) (insertion-slot record record.drag-x)]
                        (set record.drag-reorder true)
                        (set record.drag-slot slot)
                        (set record.drag-before before)
                        (set record.drag-after after)
                        (place-marker record)))))
              (or (= kind :release) (= kind :drag-end))
              (when record.drag-tab (finish-drag record))
              ;; Der Zeigerkern bricht einen Zug ab (Element fort, modale Sperre dazwischen): Marke weg, nichts
              ;; umlegen, kein hängender Zug.
              (= kind :cancel)
              (when record.drag-tab
                (hide-marker record)
                (set record.drag-tab nil)
                (set record.drag-reorder false)
                (set record.drag-slot nil)
                (set record.drag-before nil))
              (= kind :click) (tab-click record tab button [x y] callbacks)
              (= kind :key) (when (or (= key 40) (= key 44))
                              (if tab.entry
                                  (session-lib.activate record.session tab.entry)
                                  (extra-call record callbacks record.on-extra-select tab.id :select))
                              (place record))))))))

(fn handle-close [element kind button callbacks]
  "Schließt einen Reiter nur beim Loslassen eines linken Klicks auf dem X. Das X hängt am Reiter und
  bekommt jedes Ereignis; schon das Überfahren (pointer-enter) schlösse sonst den Reiter. Ein Werkzeugreiter
  wird über den Rückruf des Aufrufers geschlossen."
  (when (and (= kind :click) (= button 1))
    (let [record (record-of element)]
      (when record
        (let [tab (. record.by-element element)]
          (when tab
            (if tab.entry
                (request-close record tab.entry callbacks)
                (extra-call record callbacks record.on-extra-close tab.id :close)))))))
  true)

(fn handle-menu [record callbacks id]
  (if record.menu-tab
      (let [tab record.menu-tab]
        (set record.menu-tab nil)
        (if (= id "close")
            (if tab.entry
                (request-close record tab.entry callbacks)
                (extra-call record callbacks record.on-extra-close tab.id :close))
            (= id "others")
            (close-others record tab callbacks)
            (= id "close-right")
            (close-right record tab callbacks)
            (= id "close-all")
            (close-all record callbacks)
            (= id "detach")
            (extra-call record callbacks record.on-detach tab.id :detach)
            (= id "reveal")
            (extra-call record callbacks record.on-reveal tab.id :reveal)
            (= id "copy-path")
            (do (engine.set-clipboard-text tab.entry.path)
                (say record callbacks (t :ed.documents.path_copied {:path tab.entry.path})))))
      (let [text (tostring id)
            path (string.match text "^document:(.*)$")]
        (if path
            (let [entry (session-lib.find-entry record.session path)]
              (when entry (session-lib.activate record.session entry)))
            (accumulate [found false _ extra (ipairs (or record.extras [])) &until found]
              (when (= extra.id text) true))
            (extra-call record callbacks record.on-extra-select id :select))))
  (place record))

;;; Wächter und Aufbau

(fn step-record [record callbacks]
  (set record.callbacks callbacks)
  (when (not record.dialog)
    (refresh record callbacks))
  record)

(fn step [root-entry callbacks]
  (let [state (store)
        step-number (engine.raw.engine_step_number)]
    (when (not= state.step step-number)
      (set state.step step-number)
      (let [records state.records]
        (for [index (length records) 1 -1]
          (let [record (. records index)]
            (if (not (engine.element? record.root))
                (table.remove records index)
                (when (= (top-root record.root) root-entry.root)
                  (step-record record callbacks)))))))))

(fn create [options]
  "Baut die Reiterleiste eines Editors. options: :parent :rect [x y Breite Höhe] :session :font :size :area
  :on-message (Rückrufname). Liefert den Eintrag (F5-fest in engine.state)."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 400 44]))
        ;; Alle Maße kommen aus dem Thema (ui_metrics); der Aufrufer kann die Schriftgröße übergehen.
        size (or opts.size (metrics.get :font-body))
        row-height (metrics.get :tab-height)
        gap (metrics.get :gap)
        prefix (next-prefix)
        ids {}
        record {:prefix prefix :session opts.session :routes opts.routes
                :font opts.font :size size :area (or opts.area [1280 720])
                :row-height row-height :gap gap :pad (metrics.get :padding)
                :padding-x (metrics.get :padding)
                :summary? (not= opts.summary false)
                :summary-height (metrics.get :row-height)
                :close-size (math.max 8 (- row-height (* 2 gap)))
                :icon-size (metrics.get :icon-size-small)
                :on-message opts.on-message :rect [x y w h] :callbacks nil
                ;; Werkzeugreiter (angedockte Werkzeugfenster), verborgene (losgelöste) Dokumente und die
                ;; Rückrufe fürs Lösen/Andocken; ohne Angaben ist alles wie zuvor.
                :extras (or opts.extras []) :extras-revision 0 :hidden (copy-map opts.hidden)
                :on-detach opts.on-detach :on-extra-select opts.on-extra-select
                :on-extra-close opts.on-extra-close :on-reveal opts.on-reveal
                :drag-tab nil :drag-travel 0 :drag-done false
                :tabs [] :by-element {} :signature nil :overflow-on false
                :menu nil :menu-tab nil :dialog nil :pending nil :rect-laid nil}]
    (attach-watch opts.parent)
    (set record.root (ui.build-under [:free {:id (.. prefix ".root") :rect [x y w h]}
                                       [:box {:id (.. prefix ".strip") :style :tab-strip
                                              :pointer {:hit true}}]
                                       ;; Die Zusammenfassung steht in einem eigenen Band (Stapel), ihre Zeile mittig.
                                       [:free {:id (.. prefix ".summary-band") :layout :stack}
                                        [:text {:id (.. prefix ".summary") :style :dim :size size
                                                :align-x :start :align-y :center :wrap false
                                                :pointer {:ignore true}}]]]
                                   {:parent opts.parent :ids ids}))
    (set record.strip (. ids (.. prefix ".strip")))
    (set record.summary-band (. ids (.. prefix ".summary-band")))
    (set record.summary (. ids (.. prefix ".summary")))
    ;; Der Editor zeigt die Dateiangabe in der Statuszeile; dann bleibt das Zusammenfassungsband unsichtbar und
    ;; das Reiterband ist nur eine Zeile hoch.
    (when (not record.summary?)
      (engine.set-element-hidden record.summary-band true))
    (set record.overflow (basic.button {:parent record.strip :rect [x y row-height row-height]
                                        :symbol "arrow-right" :symbol-size size
                                        :on-click OVERFLOW-CALLBACK}))
    (table.insert (. (store) :records) record)
    (set record.signature -1)
    (refresh record opts.callbacks)
    (place record)
    record))

(fn same-extras? [left right]
  (and (= (length left) (length right))
       (let [same true]
         (var ok true)
         (for [i 1 (length left) &until (not ok)]
           (let [a (. left i) b (. right i)]
             (when (not (and (= a.id b.id) (= a.title b.title) (= a.symbol b.symbol)
                             (= a.active b.active) (= a.summary b.summary)))
               (set ok false))))
         ok)))

(fn same-hidden? [left right]
  (var ok true)
  (each [path value (pairs left) &until (not ok)]
    (when (not= value (. right path)) (set ok false)))
  (each [path value (pairs right) &until (not ok)]
    (when (not= value (. left path)) (set ok false)))
  ok)

(fn set-extras [record extras]
  "Setzt die Werkzeugreiter (Liste aus {:id :title :symbol :active :summary :detach-label}); baut nur bei
  Änderung neu, damit ein Ziehen am Reiter nicht durch einen Neubau verloren geht."
  (let [extras (or extras [])]
    (when (not (same-extras? (or record.extras []) extras))
      (set record.extras extras)
      (set record.extras-revision (+ (or record.extras-revision 0) 1))))
  record)

(fn set-hidden [record hidden]
  "Merkt losgelöste Dokumente (Pfad → true); ihre Reiter erscheinen nicht im Band. Baut nur bei Änderung neu.
  Die Tabelle wird kopiert: Der Aufrufer ändert seine Liste an Ort und Stelle."
  (let [hidden (copy-map hidden)]
    (when (not (same-hidden? (or record.hidden {}) hidden))
      (set record.hidden hidden)
      (set record.extras-revision (+ (or record.extras-revision 0) 1))))
  record)

(fn remove [record]
  (when (and record.root (engine.element? record.root)) (engine.remove-element record.root))
  (let [records (. (store) :records)]
    (for [index (length records) 1 -1]
      (when (= (. records index) record) (table.remove records index))))
  record)

;;; Rückrufnamen für das aktuelle Skript (F5 legt sie bei jedem Laden neu an)

(fn install-callbacks [callbacks]
  (tset callbacks TAB-CALLBACK
        (fn [element kind _target _related button x y dx dy _wx _wy key _mods]
          (handle-tab element kind button key x y dx dy callbacks)))
  (tset callbacks CLOSE-CALLBACK
        (fn [element kind _target _related button _x _y _dx _dy _wx _wy _key _mods]
          (handle-close element kind button callbacks)))
  (tset callbacks OVERFLOW-CALLBACK
        (fn [_button action]
          (let [record (first-record)]
            (when record (open-overflow record callbacks (= action :key))))))
  (tset callbacks MENU-CALLBACK
        (fn [id _item]
          (let [record (first-record)]
            (when record (handle-menu record callbacks id)))))
  (tset callbacks SAVE-CALLBACK
        (fn [_dialog _result]
          (let [record (first-record)]
            (when record (resolve-save record callbacks)))))
  (tset callbacks DISCARD-CALLBACK
        (fn [_button _action]
          (let [record (first-record)]
            (when record (resolve-discard record callbacks)))))
  (tset callbacks ABORT-CALLBACK
        (fn [_dialog _result]
          (let [record (first-record)]
            (when record (resolve-abort record callbacks)))))
  (tset callbacks RELOAD-CALLBACK
        (fn [_dialog _result]
          (let [record (first-record)]
            (when record (resolve-conflict-reload record callbacks)))))
  (tset callbacks OVERWRITE-CALLBACK
        (fn [_button _action]
          (let [record (first-record)]
            (when record (resolve-conflict-overwrite record callbacks)))))
  (tset callbacks CONFLICT-ABORT-CALLBACK
        (fn [_dialog _result]
          (let [record (first-record)]
            (when record (resolve-conflict-abort record callbacks)))))
  (tset callbacks BUTTON-CALLBACK
        (fn [_dialog id]
          (let [record (first-record)]
            (when record (resolve-dialog-button record callbacks id)))))
  (save-as.install-callbacks callbacks)
  callbacks)

(widgets.set-watch :editor-documents step)

(fn place-strip-only [record]
  "Setzt nur die Reiter in die vorhandene Fläche (ohne Zusammenfassung), für ein Neuladen nach geänderter Auswahl."
  (place record)
  record)

{: create : remove : widths : chrome-width : set-rect : place : refresh : install-callbacks : set-extras : set-hidden
 : place-strip-only
 : request-close : open-overflow : open-conflict
 ;; Speichern unter wählt den Ordner im Baum (editor_save_as). Einen Pfaddialog (Öffnen und Speichern unter mit
 ;; getipptem Pfad) gibt es nicht: Öffnen ist das Schnellöffnen.
 :open-save-as (fn [record entry callbacks] (save-as.open record entry callbacks))
 : close-dialog : store}
