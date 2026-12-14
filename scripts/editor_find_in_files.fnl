;; „In Dateien suchen“ (Bearbeiten → In Dateien suchen …, Strg+Umschalt+F, Palette).
;;
;; Wie Godot (Suchergebnisse unten, Klick springt), Unreal (Find in Blueprints, Strg+Umschalt+F) und VS Code (Suche
;; mit Aa, ganzen Wörtern und Dateifilter): Der Befehl öffnet im unteren Bereich den Reiter „Suche“ und setzt den Fokus
;; in sein Suchfeld; ist im Skripteditor Text einer Zeile gewählt, steht er schon darin. Tippen sucht nach einer kurzen
;; Pause, Eingabe sofort. „Aa“ beachtet Groß- und Kleinschreibung, „W“ sucht ganze Wörter (wie Strg+F im
;; Skripteditor, text_search), das Feld rechts nimmt Endungen („fnl scene“, leer: alle Textdateien). Die Treffer
;; stehen als Baum, je Datei ein Knoten mit Zahl, darunter je Treffer „Zeile: Text“ mit dem Treffer auf der Fläche der
;; Suchtreffer. Ein Klick öffnet die Datei und wählt den Treffer (Skripte und andere Texte im Skripteditor; eine Szene
;; öffnet in ihrer Ansicht und wählt die Entity, in deren Block die Zeile steht; Material, Abläufe und die übrigen Arten
;; öffnen in ihrem Reiter); Pfeiltasten wählen nur, Eingabe öffnet.
;;
;; Gesucht wird in den Dateien, die der Editor öffnet (Projektdatei, Dateien in der obersten Ebene, alle Ordner des
;; Projekts wie im Projektbrowser), ohne `build/`, Bilder, Modelle, Klänge, Videos und Binärdateien (find_in_files).
;; Offene Dokumente zählen mit ihrem Text in der Sitzung, auch ungespeichert. Die Arbeit verteilt sich über Schritte
;; (BUDGET Bytes je Schritt), höchstens LIMIT Treffer (mit Hinweis). Der Reiter entsteht erst beim ersten Aufruf (ohne
;; ihn bleibt jedes Bild des Editors wie zuvor) und verschwindet mit dem Neustart.
;;
;; Ersetzen in allen Treffern (Godots Dialog hat es) ist nicht gebaut: Szenen, Materialien und Abläufe sind Dokumente
;; mit Befehlen je Feld, kein freier Text; ein Ersetzen am Text vorbei umginge Schema und Rückgängig, und ein Schritt
;; über viele Dokumente gibt es in der Geschichte nicht.
(local engine (require :engine))
(local {: t} (require :lang))
(local metrics (require :ui_metrics))
(local frame (require :editor_frame))
(local areas (require :editor_areas))
(local form (require :ui_widgets_form))
(local basic (require :ui_widgets_basic))
(local tree (require :ui_widgets_data_tree))
(local fif (require :find_in_files))
(local session-lib (require :editor_session))
(local project (require :editor_project))
(local project-files (require :editor_project_files))
(local editor-model (require :ui_widgets_editor_model))
(local code (require :ui_widgets_code))
(local text-edit (require :ui_text))

(local BUDGET (* 512 1024))
(local LIMIT 1000)
;; Schritte ohne Tippen, bis die Suche von selbst beginnt (0,2 s).
(local SETTLE 12)
;; Während der Suche wird der Baum höchstens so oft neu aufgestellt (alle n Schritte), am Ende immer.
(local REFRESH-EVERY 10)
(local FILTER-WIDTH 150)
;; Meldung an die Statuszeile (vom Rahmen beim Laden gesetzt, install-callbacks).
(var report (fn [_f _text] nil))
(local TOGGLE-WIDTH 30)

(fn store []
  "Zustand in engine.state (F5): Oberfläche, laufende Suche, Anfrage und Schalter."
  (when (not engine.state.editor-find)
    (set engine.state.editor-find {:ui nil :job nil :query "" :case false :whole false :filter ""
                                   :pending nil :tick 0 :refreshed 0 :nodes [] :targets [] :select nil
                                   :total 0 :searched-query nil}))
  engine.state.editor-find)

(fn built? [] (let [ui (. (store) :ui)] (and ui ui.tree (engine.element? ui.tree.view.root))))

;;; Dateien

(fn excluded? [path]
  (or (= path "build") (= (path:sub 1 6) "build/")))

(fn searchable? [path]
  "Ob der Editor die Datei als Text öffnet (nicht Bild, Modell, Klang, Video)."
  (project.openable? {:folder false :kind (editor-model.kind-of path)}))

(fn candidate-files [f]
  "Pfade in der Folge des Projektbrowsers: Projektdatei, übrige Dateien der obersten Ebene, dann die Ordner."
  (let [result []
        seen {}
        add (fn [path]
              (when (and (not (. seen path)) (not (excluded? path)) (searchable? path))
                (tset seen path true)
                (table.insert result path)))
        file-name (project.project-file-name)
        (top _) (engine.list-directory ".")]
    (add file-name)
    (let [names (icollect [_ item (ipairs (or top []))]
                  (when (and (= item.kind :file) (not= (item.name:sub 1 1) "."))
                    (let [(file _) (engine.workspace-file item.name)]
                      ;; Nur Dateien des Projekts, nicht der Anwendung oder Engine (dieselbe Suchfolge wie Assets).
                      (when (and file (engine.file-info file)) item.name))))]
      (table.sort names)
      (each [_ name (ipairs names)] (add name)))
    (each [_ path (ipairs (project-files.project-files (or f.project-settings {})))] (add path))
    result))

(fn reader [f]
  "Text einer Datei: das offene Dokument der Sitzung (auch ungespeichert), sonst die Platte."
  (fn [path]
    (let [entry (and f.session (session-lib.find-entry f.session path))]
      (if (and entry (not entry.missing))
          (session-lib.text entry)
          ;; Erst Größe und Binärprobe, dann der Rest (find_in_files.read-file); sonst brächte eine 2-GB-Datei mit
          ;; unbekannter Endung „not enough memory“, und update stünde.
          (let [(file _) (engine.workspace-file path)]
            (if file (fif.read-file file) (values nil :error :outside)))))))

;;; Ergebnis als Baum

(fn count-text [job]
  (let [files (if (= job.file-count 1) (t :app.find.one_file) (t :app.find.files {:count job.file-count}))]
    (t :app.find.found {:count job.match-count :files files})))

(fn status-text [state]
  (let [job state.job]
    (if (not job) (t :app.find.hint)
        (= job.query "") (t :app.find.hint)
        job.invalid (t :app.find.invalid_filter {:word job.invalid})
        (not job.done) (t :app.find.running {:done (- job.index 1) :total (length job.files)})
        job.truncated (t :app.find.truncated {:limit LIMIT
                                              :files (if (= job.file-count 1) (t :app.find.one_file)
                                                         (t :app.find.files {:count job.file-count}))})
        (= job.match-count 0) (t :app.find.none {:query job.query})
        (count-text job))))

(fn build-nodes [state]
  "Knoten des Baums und je Knoten das Ziel {:path :line :from :to} (nil für Dateiknoten)."
  (let [nodes []
        targets []
        job state.job]
    (each [_ group (ipairs (if job job.groups []))]
      (table.insert nodes {:id (.. "f:" group.path) :label (.. group.path "  (" (length group.matches) ")")
                           :depth 0 :expanded true :symbol (editor-model.file-symbol group.path)})
      (table.insert targets {:path group.path :file true})
      (each [index hit (ipairs group.matches)]
        (let [prefix (.. hit.line ": ")
              (shown from to) (fif.excerpt hit.text hit.from hit.to 40 200)]
          (table.insert nodes {:id (.. "m:" group.path ":" index) :label (.. prefix shown) :depth 1
                               :hit [(+ (length prefix) from) (+ (length prefix) to)]})
          ;; Der Treffertext wird mitgemerkt: Beim Öffnen zeigt ein Vergleich, ob die Stelle noch stimmt.
          (table.insert targets {:path group.path :line hit.line :from hit.from :to hit.to
                                 :text (hit.text:sub hit.from hit.to)}))))
    (set state.nodes nodes)
    (set state.targets targets)
    nodes))

(fn refresh [state]
  (let [ui state.ui]
    (when ui
      (tree.set-nodes ui.tree (build-nodes state))
      (basic.set-text ui.status (status-text state)))))

;;; Oberfläche

(fn tabs-end [f]
  "Rechter Rand der Reiter des unteren Bereichs (Status steht rechts davon in der Reiterzeile)."
  (let [tabs f.bottom-tabs
        (x _y _w _h) (areas.pane-rect f :console)]
    (var right (+ x frame.PANE-INSET))
    (when tabs
      (each [_ name (ipairs [:project :console :timeline :search])]
        (let [width (. tabs.widths name)]
          (when width (set right (+ right width (metrics.get :gap-small)))))))
    right))

(fn rects [f]
  (let [(x y w h) (areas.pane-rect f :console)
        inset frame.PANE-INSET
        gap (metrics.get :gap)
        field-h (metrics.get :field-height)
        tab-h (metrics.get :tab-height)
        left (+ x inset)
        inner (math.max 1 (- w (* 2 inset)))
        top (+ y frame.PANE-PADDING tab-h gap)
        filter-w (math.max 60 (math.min FILTER-WIDTH (math.floor (* inner 0.25))))
        query-w (math.max 40 (- inner filter-w (* 2 TOGGLE-WIDTH) (* 3 gap)))
        status-x (+ (tabs-end f) 16)
        tree-y (+ top field-h gap)]
    {:query [left top query-w field-h]
     :case [(+ left query-w gap) top TOGGLE-WIDTH field-h]
     :word [(+ left query-w gap TOGGLE-WIDTH gap) top TOGGLE-WIDTH field-h]
     :filter [(- (+ left inner) filter-w) top filter-w field-h]
     :status [status-x (+ y frame.PANE-PADDING) (math.max 1 (- (+ left inner) status-x)) tab-h]
     :tree [left tree-y inner (math.max 20 (- (+ y h) inset tree-y))]}))

(fn elements [ui]
  [ui.query.root ui.case.root ui.word.root ui.filter.root ui.status.root ui.tree.view.root])

(fn build [f]
  "Baut Feld, Umschalter, Filter, Status und Baum in den unteren Bereich (einmal je Sitzung des Editors)."
  (let [state (store)
        parent (. f.pane-ids :console)
        r (rects f)
        font (. f.fonts :body)
        size (metrics.get :font-body)
        query (form.text-field {:parent parent :rect r.query :text state.query :placeholder (t :app.find.placeholder)
                                :placeholder-focused true :font font :size size
                                :on-change "fif-query" :on-submit "fif-submit"})
        case-toggle (basic.toggle {:parent parent :rect r.case :text "Aa" :on-change "fif-case"})
        word-toggle (basic.toggle {:parent parent :rect r.word :text "W" :on-change "fif-word"})
        filter (form.text-field {:parent parent :rect r.filter :text state.filter
                                 :placeholder (t :app.find.filter_placeholder) :placeholder-focused true
                                 :font font :size size :on-change "fif-filter" :on-submit "fif-submit"})
        status (basic.label {:parent parent :rect r.status :text (status-text state) :role :dim :elide true
                             :font font :size size})
        results (tree.create {:parent parent :rect r.tree :nodes [] :font font :size size
                              :mark false :drag false :twisty-symbol true :hit-role :search-hit
                              :on-select "fif-select" :on-activate "fif-activate"})]
    (basic.set-selected case-toggle state.case)
    (basic.set-selected word-toggle state.whole)
    (basic.hint case-toggle (t :app.find.case_hint))
    (basic.hint word-toggle (t :app.find.word_hint))
    (tree.add-root :frame f.root f.routes)
    (set state.ui {:query query :case case-toggle :word word-toggle :filter filter :status status :tree results})
    (refresh state)
    state.ui))

(fn shown? [f]
  (and (built?) (areas.visible? f.settings :bottom) (= f.settings.bottom-tab :search)
       (not f.settings.distraction-free)))

(fn place [f]
  "Rechtecke und Sichtbarkeit (aus place-bottom des Rahmens, bei jeder Aufteilung)."
  (when (built?)
    (let [ui (. (store) :ui)
          on (shown? f)]
      (each [_ id (ipairs (elements ui))]
        (engine.set-element-hidden id (not on)))
      (when on
        (let [r (rects f)]
          (form.set-rect ui.query (table.unpack r.query))
          (basic.set-rect ui.case (table.unpack r.case))
          (basic.set-rect ui.word (table.unpack r.word))
          (form.set-rect ui.filter (table.unpack r.filter))
          (basic.set-rect ui.status (table.unpack r.status))
          ((. (require :ui_widgets_data_view) :set-rect) ui.tree.view r.tree))))))

;;; Suche

(fn start [f]
  "Beginnt die Suche mit Anfrage, Schaltern und Filter (eine laufende endet)."
  (let [state (store)]
    (set state.pending nil)
    (set state.searched-query state.query)
    (let [(extensions invalid) (fif.parse-extensions state.filter)]
      ;; Ein ungültiger Filter sucht in keiner Datei und nennt das Wort im Status.
      (set state.job (fif.create {:query state.query :case state.case :whole state.whole :extensions extensions
                                  :files (if (or (= state.query "") invalid) [] (candidate-files f)) :limit LIMIT}))
      (set state.job.invalid invalid))
    (set state.refreshed state.tick)
    (refresh state)
    state.job))

(fn schedule [state]
  (set state.pending state.tick))

(fn selected-line [f]
  "Gewählter Text des Skripteditors mit Fokus, wenn er in einer Zeile liegt (Vorbelegung wie Godot und VS Code)."
  (let [editor ((. (require :editor_code) :focused-editor) f)]
    (when (and editor editor.anchor editor.caret (not= editor.anchor editor.caret))
      (let [low (math.min editor.anchor editor.caret)
            high (math.max editor.anchor editor.caret)
            text (editor.text:sub (+ low 1) high)]
        (when (and (> (length text) 0) (<= (length text) 200) (not (text:find "[\r\n]"))) text)))))

(fn open [f]
  "Befehl: unteren Bereich mit dem Reiter Suche öffnen, Fokus ins Suchfeld (vorbelegt mit gewähltem Text), dessen
  Inhalt im nächsten Schritt ganz gewählt ist (ein zweites Strg+Umschalt+F markiert ihn wieder, Tippen ersetzt ihn).
  Im ablenkungsfreien Modus endet der Modus wie beim Umschalten eines Bereichs von Hand (die Lage bleibt)."
  (let [state (store)
        prefill (selected-line f)
        commands (require :editor_app_commands)]
    ((. (require :editor_distraction_free) :interrupt) f "view.bottom-area")
    ((. (require :editor_app_shell) :ensure-search-tab) f)
    (when (not (built?)) (build f))
    (when prefill
      (set state.query prefill)
      (form.set-text state.ui.query prefill)
      (start f))
    (commands.select-bottom f :search)
    (form.focus-field state.ui.query)
    (set state.select-field (+ state.tick 1))
    (set f.revision (+ f.revision 1))
    true))

(fn restore [f]
  "Nach einem Neubau der Oberfläche (Sprache, Schrift): Gab es den Reiter, entsteht er neu mit Anfrage und Treffern;
  sonst bleibt alles fort."
  (let [state (store)]
    (when (and state.ui (not (built?)))
      (set state.ui nil)
      ((. (require :editor_app_shell) :ensure-search-tab) f)
      (build f)
      ;; Reiter und Inhalt an ihren Platz (die Aufteilung lief schon vor dem neuen Reiter).
      ((. (require :editor_app_shell) :place-bottom) f))))

;;; Öffnen eines Treffers

(fn entity-at [text line]
  "Kennung der Entity, in deren Block die Zeile line einer Szene steht (letzte Zeile „entity <kennung>“ davor)."
  (var number 0)
  (var key nil)
  (each [content (string.gmatch (.. text "\n") "([^\n]*)\n") &until (>= number line)]
    (set number (+ number 1))
    (let [found (content:match "^entity%s+([^%s\"#]+)")]
      (when found (set key found))))
  key)

(fn line-of [text number]
  "Zeile number eines Texts (ohne Zeilenende) oder nil."
  (var current 0)
  (var found nil)
  (each [content (string.gmatch (.. text "\n") "([^\n]*)\n") &until found]
    (set current (+ current 1))
    (when (= current number) (set found (pick-values 1 (content:gsub "\r$" "")))))
  found)

(fn current? [text target]
  "Ob an der Stelle des Treffers noch derselbe Text steht (nach Bearbeiten ohne neue Suche oft nicht)."
  (let [content (line-of (or text "") target.line)]
    (and content (<= target.to (length content)) (= (content:sub target.from target.to) target.text))))

(fn open-target [f target]
  "Öffnet die Datei des Ziels; im Skripteditor wird der Treffer gewählt, in einer Szene die Entity der Zeile. Steht der
  Treffer dort nicht mehr (Text seit der Suche geändert), steht die Marke nur am Anfang der Zeile, und die Statuszeile
  sagt „Treffer veraltet, neu suchen“; gewählt wird nie über die Zeile hinaus."
  (let [state (store)
        code-ui (require :editor_code)
        (ok cause) (code-ui.open-line f {:path target.path :line target.line :inside true})]
    (if (not ok)
        (do (report f (t :app.find.open_failed {:path target.path :cause (tostring cause)})) nil)
        (let [entry (and f.session (session-lib.find-entry f.session target.path))
              text (and entry (session-lib.text entry))
              fresh (current? text target)
              editor (code-ui.editor-at f target.path)]
          (when (and editor editor.starts)
            (let [line (math.min target.line (length editor.starts))
                  line-start (. editor.starts line)
                  start (+ line-start target.from -1)]
              ;; Erst an den Zeilenanfang (rollt nach links zurück, wenn open-line die ganze lange Zeile gewählt hat),
              ;; dann genau den Treffer wählen, wenn er noch stimmt.
              (code.select editor line-start line-start)
              (when fresh
                (code.select editor start (+ start (- target.to target.from -1))))))
          (when (and entry entry.doc (= entry.doc.format :scene))
            (let [key (and fresh (entity-at (or text "") target.line))]
              (set state.select (and key {:path target.path :key key :tries 60}))))
          (when (not fresh) (report f (t :app.find.stale)))
          true))))

(fn step [f]
  "Je Schritt: Pause nach dem Tippen abwarten, Suche fortsetzen, Baum nachführen, Auswahl in einer frisch geöffneten
  Szene setzen."
  (let [state (store)]
    (set state.tick (+ state.tick 1))
    (when (and state.pending (>= (- state.tick state.pending) SETTLE)) (start f))
    (let [job state.job]
      (when (and job (not job.done))
        (let [added (fif.step job (reader f) BUDGET)]
          (if job.done (refresh state)
              (and added (>= (- state.tick state.refreshed) REFRESH-EVERY))
              (do (set state.refreshed state.tick) (refresh state))
              (when state.ui (basic.set-text state.ui.status (status-text state)))))))
    ;; Ein zweites Strg+Umschalt+F markiert den Inhalt des Felds (die Engine setzt die Marke erst nach dem
    ;; Fokusereignis, deshalb einen Schritt später).
    (when (and state.select-field (>= state.tick state.select-field))
      (set state.select-field nil)
      (let [ui state.ui]
        (when (and ui (= (engine.focused-element) ui.query.field))
          (text-edit.select-range ui.query.field (length (or (engine.element-text ui.query.field) "")) 0))))
    (let [want state.select]
      (when want
        (let [scene-edit (require :scene_edit)
              record (scene-edit.current)]
          (if (and record (= record.path want.path) (scene-edit.entity-alive? record want.key))
              (do ((. (require :editor_scene) :select-key) f want.key) (set state.select nil))
              (<= want.tries 0) (set state.select nil)
              (set want.tries (- want.tries 1))))))))

(fn install-callbacks [callbacks frame-state message]
  "Rückrufe (Namen, F5): Felder, Umschalter, Wahl im Baum."
  (set report (or message report))
  (tset callbacks "fif-query" (fn [_field text] (let [state (store)] (set state.query (or text "")) (schedule state))))
  (tset callbacks "fif-filter" (fn [_field text] (let [state (store)] (set state.filter (or text "")) (schedule state))))
  (tset callbacks "fif-submit" (fn [_field _text] (start (frame-state))))
  (tset callbacks "fif-case" (fn [toggle _action]
                               (let [state (store)]
                                 (set state.case (basic.selected? toggle))
                                 (when (not= state.query "") (start (frame-state))))))
  (tset callbacks "fif-word" (fn [toggle _action]
                               (let [state (store)]
                                 (set state.whole (basic.selected? toggle))
                                 (when (not= state.query "") (start (frame-state))))))
  ;; Ein Klick mit der linken Taste auf einen Treffer öffnet (wie Godot); Pfeiltasten und rechte Taste wählen nur,
  ;; Eingabe und Doppelklick öffnen. Dateiknoten öffnen nie: Klick wählt, Eingabe und Doppelklick klappen (der Baum).
  ;; Die Datenansicht nennt die Quelle der Wahl.
  (tset callbacks "fif-select" (fn [_record node-index _node _mods source]
                                 (let [target (. (. (store) :targets) node-index)]
                                   (when (and target (not target.file) (= source :pointer))
                                     (open-target (frame-state) target)))))
  (tset callbacks "fif-activate" (fn [_record node-index _node]
                                   (let [target (. (. (store) :targets) node-index)]
                                     (when (and target (not target.file)) (open-target (frame-state) target)))))
  callbacks)

{: open : restore : build : place : step : start : install-callbacks : store : shown? : candidate-files : entity-at
 : current?
 :BUDGET BUDGET :LIMIT LIMIT}
