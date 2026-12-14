;; Hilfe → „Skript-Funktionen …“ (auch in der Palette): eine durchsuchbare Liste der
;; öffentlichen Skript-Funktionen mit Name, Argumenten und Beschreibung; Eingabe oder Doppelklick fügt den Namen an der
;; Marke des Skripteditors ein, wenn ein Skript aktiv ist. Wie Godots „Hilfe durchsuchen“ (Dialog mit Suchfeld, Liste
;; und Beschreibung; dort F1, hier gehört F1 der Engine); Unity und Unreal haben keine eigene Liste (Browser).
;;
;; Quelle ist die Datentabelle `build/editor/script_function_table.lua` aus den Docstrings und `api/script_api.txt`
;; (build.sh mit tools/list_script_functions.py, nicht eingecheckt). Ohne sie meldet der Befehl, dass die Liste fehlt.
;; Die Tabelle lässt Dubletten und Interna weg (`*.raw.*`, die Teile `engine_<gebiet>`, `things.x` neben `engine.x`).
;;
;; Rund 5.000 Einträge; deshalb ein eigenes Zeilenfenster mit 14 festen Zeilen und Bildlaufleiste (das Suchmenü baut
;; je Eintrag eine Zeile). Die Suche nimmt die unscharfe Bewertung der Schnellöffnung (ui_widgets_search_menu.fuzzy-score):
;; jedes Wort muss treffen; der Teil hinter dem letzten Punkt zählt am meisten, dann der ganze Name (verstreut),
;; Argumente, Modul und Beschreibung zusammenhängend; bei Gleichstand `engine.` zuerst.
(local engine (require :engine))
(local {: t} (require :lang))
(local window (require :ui_widgets_window))
(local form (require :ui_widgets_form))
(local metrics (require :ui_metrics))
(local search-menu (require :ui_widgets_search_menu))
(local symbols (require :ui_widgets_code_symbols))

(local TABLE "build/editor/script_function_table.lua")
(local ROWS 14)
(local DESCRIPTION-LINES 3)
(local BUTTON-CALLBACK "script-functions-button")
(local SUBMIT-CALLBACK "script-functions-submit")
(local SCROLL-CALLBACK "script-functions-scroll")
(local KEY-UP 82)
(local KEY-DOWN 81)
(local KEY-PAGE-UP 75)
(local KEY-PAGE-DOWN 78)

(fn store []
  (when (not engine.state.editor-script-functions)
    (set engine.state.editor-script-functions {:entries nil :ui nil :source TABLE}))
  engine.state.editor-script-functions)

;;; Lesen

(fn parse [text]
  "Die Einträge der Datentabelle: je Zeile Name, Argumente, Modul, Quelle, Beschreibung (Tabulator). Der Leser ist
  derselbe wie für die Code-Hilfe des Skripteditors (ui_widgets_code_symbols)."
  (. (symbols.parse-table text) :entries))

(fn prepare [entries]
  "Kleingeschriebene Suchtexte je Eintrag (einmal beim Lesen)."
  (icollect [_ entry (ipairs entries)]
    (let [lower (string.lower entry.name)]
      {:full lower :tail (or (lower:match "%.([^%.]+)$") lower)
       :extra (string.lower (.. entry.args " " entry.module " " entry.description))
       :engine (= entry.module "engine")})))

(fn entries []
  "Die Einträge (einmal je Sitzung gelesen, F5-fest); leer, wenn die Datentabelle fehlt."
  (let [state (store)]
    (when (not state.entries)
      ;; Die Datei ist kein Modul (require fände sie nicht); sie liegt unter build/ im Verzeichnis der Engine (im Paket
      ;; ebenso) und wird über engine.asset-file gefunden. Gelesen einmal je Pfad, geteilt mit der Code-Hilfe des
      ;; Skripteditors (ui_widgets_code_symbols.read-table).
      (set state.entries (. (symbols.read-table state.source engine.asset-file) :entries))
      (set state.lower (prepare state.entries)))
    state.entries))

(fn set-source [path]
  "Für Drehbücher: liest die Liste aus einer anderen Datei (nil: die Vorgabe) beim nächsten Zugriff neu."
  (let [state (store)]
    (set state.source (or path TABLE))
    (symbols.forget-table state.source)
    (set state.entries nil)
    (set state.lower nil)))

(fn available? [] (> (length (entries)) 0))

(fn score-of [prepared query joined]
  (let [tail (search-menu.fuzzy-score prepared.tail query)
        full (search-menu.fuzzy-score prepared.full query)
        extra (search-menu.fuzzy-score prepared.extra query true)
        exact (if (= prepared.tail joined) 5000 0)
        own (math.max (if tail (+ exact (* 3 tail)) 0) (if full (* 2 full) 0))]
    (if (> own 0) (math.max own (or extra 0)) extra)))

(fn filter [query]
  "Nummern der Treffer für query: ohne Text alle in der Folge der Tabelle, sonst nach Bewertung; bei Gleichstand
  `engine.` vorn, dann die Folge der Tabelle."
  (let [state (store)
        all (entries)
        lower (string.lower (or query ""))]
    (if (= nil (lower:find "%S"))
        (icollect [index _ (ipairs all)] index)
        (let [joined (pick-values 1 (: (: lower :match "^%s*(.-)%s*$") :gsub "%s+" "-"))
              scores {}
              matched []]
          (each [index prepared (ipairs state.lower)]
            (let [score (score-of prepared lower joined)]
              (when score
                (tset scores index score)
                (table.insert matched index))))
          (table.sort matched
                      (fn [a b]
                        (let [sa (. scores a) sb (. scores b)]
                          (if (not= sa sb) (> sa sb)
                              (let [ea (. state.lower a :engine) eb (. state.lower b :engine)]
                                (if (not= ea eb) ea (< a b)))))))
          matched))))

;;; Ansicht

(fn ui [] (. (store) :ui))

(fn open? [] (let [u (ui)] (or (and u (not u.dialog.closed) true) false)))

(fn selected-entry []
  (let [u (ui)
        index (and u (. u.matches u.active))]
    (and index (. (entries) index))))

(fn target-editor [f]
  "Der Skripteditor, in den eingefügt wird: der beim Öffnen gemerkte, solange er noch steht."
  (let [u (ui)
        path (and u u.target)]
    (and path ((. (require :editor_code) :editor-at) f path))))

(fn ellipsis [text width size font]
  "text mit „…“ am Ende; Wörter fallen von hinten weg, bis es in width passt."
  (var words (icollect [word (text:gmatch "%S+")] word))
  (var result "…")
  (while (> (length words) 0)
    (let [candidate (.. (table.concat words " ") " …")]
      (if (<= (or (engine.text-width candidate size font) 0) width)
          (do (set result candidate) (set words []))
          (table.remove words))))
  result)

(fn wrap [text width size font lines]
  "Bricht text an Wörtern in höchstens lines Zeilen der Breite width um; was nicht passt, endet mit „…“ in der letzten
  Zeile (ganze Zeilen, keine halbe sichtbar). Liefert den Text mit Zeilenwechseln."
  (let [result []]
    (var current "")
    (var rest nil)
    (each [word (text:gmatch "%S+") &until rest]
      (let [candidate (if (= current "") word (.. current " " word))]
        (if (<= (or (engine.text-width candidate size font) 0) width)
            (set current candidate)
            (if (< (length result) (- lines 1))
                (do (table.insert result current) (set current word))
                (set rest true)))))
    (table.insert result (if rest (ellipsis current width size font) current))
    (table.concat result "\n")))

(fn source-of [entry]
  "Datei und Zeile der Quelle eines Eintrags (Spalte „Datei“ der Referenz), wenn die Datei da ist (im Paket fehlen
  die Fennel-Quellen und api/)."
  (let [(file line) (if entry (entry.source:match "^(.-):(%d+)$") nil)
        path (and file (engine.asset-file file))
        handle (and path (io.open path "rb"))]
    (when handle
      (handle:close)
      (values path (tonumber line)))))

(fn row-height [] (metrics.get :row-height))

(fn render []
  "Schreibt die Zeilen des Fensters, die Markierung, die Beschreibung und die Zahl (nur bei Änderung)."
  (let [u (ui)
        all (entries)
        size (metrics.get :font-body)]
    (each [slot row (ipairs u.rows)]
      (let [index (. u.matches (+ u.offset slot))
            entry (and index (. all index))
            selected (= (+ u.offset slot) u.active)]
        (engine.set-element-hidden row.box (not entry))
        (when entry
          (engine.set-element-text row.name entry.name)
          (engine.set-element-text row.args entry.args)
          (let [(x y _ h) (engine.element-rect row.name)
                width (+ (or (engine.text-width entry.name size u.font) 0) (metrics.get :gap))
                (bx _ bw _) (engine.element-rect row.box)]
            (engine.set-element-rect row.name x y width h)
            (engine.set-element-rect row.args (+ x width) y (math.max 1 (- (+ bx bw) x width)) h))
          (engine.set-element-selected row.name selected)
          (engine.set-element-selected row.args selected))))
    (let [slot (- u.active u.offset)
          shown (and (> u.active 0) (>= slot 1) (<= slot ROWS))]
      (engine.set-element-hidden u.band (not shown))
      (when shown
        (let [(_ y _ h) (engine.element-rect (. u.rows slot :box))
              (x _ w _) (engine.element-rect u.band)]
          (engine.set-element-rect u.band x y w h))))
    (let [entry (selected-entry)
          (_ _ w _) (engine.element-rect u.description)
          text (if entry (.. entry.module " · " (if (= entry.description "") entry.args entry.description))
                   (= (length u.matches) 0) (t :app.script_functions.empty {:query u.query})
                   "")]
      (set u.description-text text)
      (when (not= u.source-for entry)
        (set u.source-for entry)
        (window.dialog-set-enabled u.dialog :source (and (source-of entry) true)))
      (engine.set-element-text u.description (wrap text (math.max 1 w) size u.font DESCRIPTION-LINES)))
    (engine.set-element-text u.count (t :app.script_functions.count {:count (length u.matches)}))))

(fn max-offset [] (let [u (ui)] (if u (math.max 0 (- (length u.matches) ROWS)) 0)))

(fn select-index [position]
  (let [u (ui)
        count (length u.matches)]
    (set u.active (if (= count 0) 0 (math.max 1 (math.min count position))))
    (when (> u.active 0)
      (when (< u.active (+ u.offset 1)) (set u.offset (- u.active 1)))
      (when (> u.active (+ u.offset ROWS)) (set u.offset (- u.active ROWS))))
    (render)))

(fn scroll-to [offset]
  (let [u (ui)]
    (set u.offset (math.max 0 (math.min (max-offset) offset)))
    (render)))

(fn refilter [query]
  (let [u (ui)]
    (set u.query query)
    (set u.matches (filter query))
    (set u.offset 0)
    (select-index 1)))

(fn close []
  (let [u (ui)]
    (when u
      (tset (store) :ui nil)
      (when (not u.dialog.closed) (window.dialog-close u.dialog nil :cancel))
      (window.dialog-remove u.dialog))))

(fn open [f]
  "Öffnet die Liste; der Skripteditor des aktiven Dokuments nimmt die Einfügung an. Ohne Datentabelle: nil und die
  Meldung (kein leerer Dialog)."
  (close)
  (if (not (available?))
      (values nil (t :app.script_functions.missing))
      (let [code-ui (require :editor_code)
            ;; Nur der gezeigte Skripteditor des aktiven Dokuments (fokussiert oder nicht); ein früher fokussierter
            ;; hinter einer Szene nimmt nichts an.
            editor (or (code-ui.focused-editor f) (code-ui.visible-editor f))
            size (metrics.get :font-body)
            font (. f.fonts :body)
            row-h (row-height)
            field-h (metrics.get :field-height)
            gap (metrics.get :gap)
            line-h (math.ceil (* size 1.35))
            description-gap (* 2 gap)
            description-h (* DESCRIPTION-LINES line-h)
            height (+ field-h gap (* ROWS row-h) description-gap description-h)
            dialog (window.dialog-open {:area [f.width f.height] :title (t :app.script_functions.title)
                                        :width (math.min (- f.width 32) (* 60 size)) :max-width (* 72 size)
                                        :content-height height :font font :size size
                                        :buttons [{:id :source :text (t :app.script_functions.source) :kind :normal
                                                   :left true}
                                                  {:id :cancel :text (t :app.script_functions.close) :kind :normal}
                                                  {:id :accept :text (t :app.script_functions.insert) :kind :primary}]
                                        :on-button BUTTON-CALLBACK})
            (cx cy cw _) (table.unpack dialog.content-rect)
            ui-lib (require :ui)
            count-w (math.ceil (+ (or (engine.text-width (t :app.script_functions.count {:count 88888}) size font) 0)
                                  gap))
            ;; Die Zahl der Treffer steht rechts neben dem Feld, nicht darüber.
            field (form.text-field {:parent dialog.body :rect [cx cy (math.max 40 (- cw count-w gap)) field-h] :text ""
                                    :placeholder (t :app.script_functions.placeholder)
                                    :font font :size size :on-submit SUBMIT-CALLBACK})
            list-y (+ cy field-h gap)
            bar-w (metrics.get :scrollbar-width)
            list-w (- cw bar-w)
            pad (metrics.get :padding)
            ids {}
            list (ui-lib.build-under [:box {:id (.. dialog.name ".functions-list") :color [0 0 0 0]
                                            :rect [cx list-y list-w (* ROWS row-h)] :pointer {:hit true :wheel true}}]
                                     {:parent dialog.body})
            highlight (ui-lib.build-under [:box {:id (.. dialog.name ".functions-band") :style :selected-row
                                                 :selected true :rect [cx list-y list-w row-h] :pointer {:ignore true}}]
                                          {:parent dialog.body})
            rows (fcollect [slot 1 ROWS]
                   (let [y (+ list-y (* (- slot 1) row-h))
                         prefix (.. dialog.name ".function-" slot)
                         box (ui-lib.build-under
                              [:free {:id prefix :rect [cx y list-w row-h] :pointer {:hit true :wheel true} :clip true}
                               [:text {:id (.. prefix ".name") :style :body :font font :size size
                                       :rect [(+ cx pad) y 10 row-h] :align-y :center :pointer {:ignore true}}]
                               [:text {:id (.. prefix ".args") :style :dim :font font :size size
                                       :rect [(+ cx pad) y 10 row-h] :align-y :center :pointer {:ignore true}}]]
                              {:parent dialog.body :ids ids})]
                     {:box box :name (. ids (.. prefix ".name")) :args (. ids (.. prefix ".args"))}))
            description-y (+ list-y (* ROWS row-h) description-gap)
            description (ui-lib.build-under [:text {:id (.. dialog.name ".functions-description") :style :body
                                                    :font font :size size
                                                    :rect [cx description-y cw description-h]
                                                    :pointer {:ignore true}}]
                                            {:parent dialog.body})
            count (ui-lib.build-under [:text {:id (.. dialog.name ".functions-count") :style :dim :font font
                                              :size size :align-y :center
                                              :rect [(- (+ cx cw) count-w) cy count-w field-h]
                                              :pointer {:ignore true}}]
                                      {:parent dialog.body})
            scrollbar ((. (require :ui_widgets_scrollbar) :attach)
                       {:target list :parent dialog.body :wheel false :on-scroll SCROLL-CALLBACK
                        :maximum (fn [_] (* (max-offset) (row-height)))
                        :offset (fn [_] (let [u (ui)] (* (if u u.offset 0) (row-height))))
                        :set-offset (fn [_ value]
                                      (when (ui) (scroll-to (math.floor (+ 0.5 (/ value (row-height)))))))})]
        (form.add-root dialog.name dialog.root dialog.routes)
        (engine.focus-element field.field)
        (tset (store) :ui {:dialog dialog :field field :rows rows :band highlight :description description
                           :count count :list list :scrollbar scrollbar :font font :matches [] :offset 0 :active 0
                           :query "" :seen "" :opened (engine.raw.engine_step_number)
                           :target (and editor editor.path)})
        ;; Ohne Skripteditor ist „Einfügen“ gesperrt (die Liste dient zum Nachschlagen); „Quelle zeigen“ folgt dem
        ;; markierten Eintrag (render).
        (window.dialog-set-enabled dialog :accept (and editor true))
        (refilter "")
        dialog)))

(fn row-slot [target]
  (let [u (ui)]
    (var found nil)
    (var current target)
    (for [_ 1 4 &until (or found (not current))]
      (each [slot row (ipairs u.rows) &until found]
        (when (= current row.box) (set found slot)))
      (set current (engine.element-parent current)))
    found))

(fn topmost? []
  "Ob die Liste der oberste offene Dialog ist (Pfeiltasten gelten nur dann)."
  (let [u (ui)
        dialogs (or (. (window.store) :dialogs) [])]
    (var top nil)
    (each [_ dialog (ipairs dialogs)]
      (when (not dialog.closed) (set top dialog)))
    (= top u.dialog)))

(fn insert [f]
  "Fügt den Namen des markierten Eintrags an der Marke (statt einer Auswahl) des Skripteditors ein; ein Schritt der
  Geschichte des Dokuments. Liefert den Namen oder nil."
  (let [entry (selected-entry)
        editor (target-editor f)]
    (when (and entry editor)
      (let [low (math.min editor.anchor editor.caret)
            high (math.max editor.anchor editor.caret)
            code (require :ui_widgets_code)]
        (when (code.replace-range editor low high entry.name)
          (code.set-caret editor (+ low (length entry.name)))
          (when (and editor.view editor.view.grid) (engine.focus-element editor.view.grid))
          entry.name)))))

(fn show-source [f entry]
  "Öffnet die Quelle des Eintrags im Skripteditor an seiner Zeile."
  (let [(path line) (source-of entry)]
    (when path
      ((. (require :editor_code) :open-line) f {:path path :line line :inside false}))))

(fn step [f]
  "Je Schritt: Suchtext, Pfeile (auch gehalten), Rad über dem ganzen Dialog, Klick und Doppelklick in der Liste."
  (let [u (ui)]
    (when (and u (not u.dialog.closed))
      (let [text (or (engine.element-text u.field.field) "")]
        (when (not= text u.seen)
          (set u.seen text)
          (refilter text)))
      (let [keys-live (topmost?)]
        (for [index 1 (engine.ui-event-count) &until (or (not (ui)) u.dialog.closed)]
          (let [(kind target _related button _x _y _dx _dy _wx wy key _mods) (engine.ui-event index)
                inside (and target (window.inside? target u.dialog.root))
                slot (and inside (or (= kind :click) (= kind :double-click)) (row-slot target))]
            (if (and keys-live inside (or (= kind :key) (= kind :key-repeat)))
                (if (= key KEY-UP) (select-index (- u.active 1))
                    (= key KEY-DOWN) (select-index (+ u.active 1))
                    (= key KEY-PAGE-UP) (select-index (- u.active ROWS))
                    (= key KEY-PAGE-DOWN) (select-index (+ u.active ROWS))
                    nil)
                (and inside (= kind :wheel))
                (scroll-to (+ u.offset (math.floor (* -3 (or wy 0)))))
                (and slot (= kind :click) (= button 1))
                ;; Der Fokus bleibt im Suchfeld (wie in der Palette): Weitertippen sucht weiter.
                (do (select-index (+ u.offset slot))
                    (engine.focus-element u.field.field))
                (and slot (= kind :double-click) (= button 1))
                (do (select-index (+ u.offset slot))
                    (when (target-editor f)
                      (window.dialog-close u.dialog (. (store) :callbacks) :accept)))
                nil)))))))

(fn install-callbacks [callbacks frame-state message]
  "Rückrufe (beim Laden, F5): Knöpfe des Dialogs, Eingabe im Suchfeld, Bildlaufleiste."
  (tset (store) :callbacks callbacks)
  (tset callbacks BUTTON-CALLBACK
        (fn [_entry id]
          (let [u (ui)
                f (frame-state)
                entry (and u (selected-entry))
                name (and u (= id :accept) (insert f))]
            (when u
              (tset (store) :ui nil)
              (window.dialog-remove u.dialog))
            (when name (message f (t :app.script_functions.inserted {:name name})))
            (when (= id :source) (show-source f entry)))))
  (tset callbacks SUBMIT-CALLBACK
        (fn [_entry _text]
          (let [u (ui)]
            ;; Die Eingabe, die den Befehl aus der Palette auslöste, gilt nicht schon der neuen Liste.
            (when (and u (not u.dialog.closed) (> (engine.raw.engine_step_number) u.opened)
                       (target-editor (frame-state)))
              (window.dialog-close u.dialog callbacks :accept)))))
  (tset callbacks SCROLL-CALLBACK (fn [& _] nil)))

{:TABLE TABLE : open : close : open? : step : install-callbacks : parse : filter : entries : store : selected-entry
 : select-index : insert : set-source : available? : wrap : ui}
