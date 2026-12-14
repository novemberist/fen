;; Skripte und Textdokumente im Editor. Je Dokument ein Skripteditor (ui_widgets_code) für `.fnl`, `.ui` (ein
;; Textdokument) und andere Texte, dazu die Gliederung (ui_widgets_code_focus) als schmaler, ausblendbarer Streifen
;; am rechten Rand des Skripteditors. Schreiben, Speichern und Konflikt laufen über die Sitzung (editor_session.fnl,
;; editor_documents.fnl), damit die editorweite Aktionsliste jede Tippfolge kennt und der gespeicherte Stand
;; nachgeführt wird. Die Dokumentart entscheidet die Endung; `.scene` hat ihre eigene Szenenansicht.
;;
;;   (local editor-code (require :editor_code))
;;   (editor-code.build f callbacks)     ; nach dem Rahmen und dem Reiterband, einmal beim Start
;;   (editor-code.step f)               ; je Schritt vor ui.step (Sichtbarkeit, fremde Änderungen)
;;   (editor-code.relayout f callbacks)  ; nach einem Größenwechsel des Fensters
;;   (editor-code.finish f)             ; vor Speichern, Schließen, Rückgängig: offene Tippgruppe schließen
;;   (editor-code.show-component f "Player" "scripts/spieler.fnl")
;;
;; Rückrufe sind Namen: "code-change", "code-saved", "code-conflict" (Konflikt beider Stände der Sitzung),
;; "focus-open" (Sprung an eine Quellstelle), "code-active" (der Editor des aktiven Dokuments für die
;; Gliederung) und "code-definition" (F12 oder Strg+Klick auf einen Namen einer Schicht: deren Quelle öffnen). Keine festen Maße außer dem Titelband des Bereichs, das auch der Rahmen setzt; Schriftgröße und
;; Abstände kommen aus dem Thema.
(local engine (require :engine))
(local {: t} (require :lang))
(local metrics (require :ui_metrics))
(local frame (require :editor_frame))
(local empty (require :editor_empty))
(local code (require :ui_widgets_code))
(local focus (require :ui_widgets_code_focus))
(local session-lib (require :editor_session))
(local rect-source (require :ui_widgets_rect))
(local md-ui (require :editor_markdown))

;; Rückrufnamen (die Anwendung legt sie in ihre Tabelle des aktuellen Skripts).
(local CHANGE-CALLBACK "code-change")
(local SAVE-CALLBACK "code-saved")
(local CONFLICT-CALLBACK "code-conflict")
(local OPEN-CALLBACK "focus-open")
(local ACTIVE-CALLBACK "code-active")
(local DEFINITION-CALLBACK "code-definition")
;; Code-Hilfe: Aufrufe und Beschreibungen für Hinweisfenster und Vorschlagsliste aus derselben Datentabelle wie
;; Hilfe → Skript-Funktionen.
(local FUNCTIONS (. (require :editor_script_functions) :TABLE))

;; Titelband eines Bereichs: dieselbe Rechnung wie place-pane und PANE-HEAD im Rahmen (aus dem Thema).
(local HEAD frame.PANE-HEAD)

(fn store [f]
  "Der Zustand dieses Moduls liegt in engine.state.editor (F5): je Pfad ein Editor, die Gliederung,
  der gezeigte Pfad und die gewählte Komponente."
  (or f.code
      (let [fresh {:editors {} :path nil :outline nil :outline-open true
                   :outline-component nil :outline-file nil}]
        (set f.code fresh)
        fresh)))

(fn editor-size []
  (metrics.get :font-body))

(fn mono-size []
  "Größe der Mono-Schrift (Skripteditor) aus dem Thema: `:font-mono` in der Größenstufe des Textes (Adwaita
  Mono, 12 dp); mit `:mono-font :fixed` ist es die Zeilenhöhe der Bitmap-Schrift (13 dp)."
  (metrics.get :font-mono))

(fn fennel-file? [path]
  "Ob eine Datei Fennel ist und damit Syntaxfarben bekommt."
  (and (= (type path) :string) (not= nil (string.match path "%.fnl$"))))

(fn code-document? [entry]
  "Ob ein Dokument im Texteditor erscheint: jedes Textdokument der Sitzung (project.game, .fnl, .ui, .md, .txt,
  .json …). Szenen behalten ihre eigene Ansicht; lässt sich eine `.scene` nicht als Szene lesen, öffnet die
  Sitzung sie als Text, und sie erscheint hier."
  (and entry entry.doc (or (= entry.doc.format :text) (= entry.doc.format :ui))
       ;; Eine gerenderte Seite (Handbuch, Vorschau einer `.md`) zeigt editor_markdown, nicht der
       ;; Skripteditor.
       (not entry.preview)
       ;; Was das Raster des Skripteditors sprengen würde, zeigt editor_markdown als Rohtext, nur lesbar (sonst bräche
       ;; der Editor mit „ui: höchstens 1.048.576 Zellen“ ab).
       (not (md-ui.oversize? entry))))

(fn same-rect? [rect x y w h]
  (and rect (= (. rect 1) x) (= (. rect 2) y) (= (. rect 3) w) (= (. rect 4) h)))

(fn inside? [element root]
  "Ob element in root liegt (oder root selbst ist); nil bei ungültigen Kennungen."
  (var current element)
  (var found false)
  (for [_ 1 (engine.element-count) &until (or found (not current))]
    (if (= current root) (set found true) (set current (engine.element-parent current))))
  found)

;;; Rechtecke

(var view-cache nil)

(fn view-key [f]
  "Schlüssel der abgeleiteten Ansichtsfläche: Schritt, Fenstermaße und Teilerlagen. Innerhalb eines Schritts lesen
  mehrere Skripteditoren dieselbe Fläche; die Rechnung läuft dann einmal."
  (let [area f.area]
    ;; Die Teilerlagen ändern sich im selben Schritt nur vor dem ersten Aufruf (Ereignisse kommen vor dem Skript);
    ;; deshalb genügen Schritt, Fenstermaße, Reiterband und die Kennung der Fläche.
    [(engine.step-number) f.width f.height (or f.doc-band 0) (. f.pane-ids :view)]))

(fn same-key? [a b]
  (var same (and a b (= (length a) (length b))))
  (when same
    (for [i 1 (length a)] (when (not= (. a i) (. b i)) (set same false))))
  same)

(fn view-rect [f]
  "Das Rechteck unter dem Reiterband im Ansichtsbereich (dieselbe Rechnung wie place-pane im Rahmen). Der
  Ansichtsbereich hat keinen Kopfstreifen; die Reiter beginnen an seiner Oberkante. Je Schritt einmal gelesen."
  (let [key (view-key f)]
    (if (and view-cache (same-key? key view-cache.key))
        (values (. view-cache.rect 1) (. view-cache.rect 2)
                (. view-cache.rect 3) (. view-cache.rect 4))
        (let [(x y w h) (rect-source.rect (. f.pane-ids :view))
              offset (or f.doc-band 0)
              ;; Bündig mit der Ansichtsleiste der Szene, ohne Einzug.
              rect [x (+ y offset) (math.max 40 w) (math.max 40 (- h offset))]]
          (set view-cache {:key key :rect rect})
          (values (. rect 1) (. rect 2) (. rect 3) (. rect 4))))))

;; Schmalste Breite des Skripteditors neben der Gliederung; in einem engeren Ansichtsbereich bleibt sie ausgeblendet.
(local EDITOR-MIN-WIDTH 320)

(fn outline-width []
  "Breite der Gliederung aus dem Thema: etwa sechzehn Zeichen der Textschrift, nie schmaler als ein Formularfeld."
  (math.max (metrics.get :inspector-label-width)
            (math.floor (* 16 (metrics.get :font-body)))))

(fn outline-rect [f]
  "Rechteck der Gliederung am rechten Rand des Skripteditors (unter dem Reiterband)."
  (let [(x y w h) (view-rect f)
        width (outline-width)]
    (values (math.max x (- (+ x w) width)) y width h)))

;;; Skripteditoren je Dokument

;; Vorwärtsverweise: Gliederung und Platzierung benutzen einander in beiden Richtungen.
(var build-outline nil)
(var place nil)
(var update-outline nil)

(fn editor-at [f path]
  (let [editors (. (store f) :editors)]
    (. editors path)))

(fn floating-of [f path]
  "Eintrag eines als Fenster gelösten Dokuments oder nil."
  (and f.dock f.dock.floating f.dock.floating path (. f.dock.floating path)))

(fn tool-tab? [f]
  "Ob ein Werkzeugreiter im Reiterband der Mitte gewählt ist; dann ruhen die Dokumentansichten."
  (and f.dock f.dock.active true))

(fn ensure-editor [f entry x y w h]
  "Der Editor eines Dokuments. Ändert sich sein Rechteck (Größenwechsel, Teilerzug), werden die Teile neu gesetzt;
  erst ein fehlender oder toter Editor wird gebaut. Ein gelöstes Fenster setzt das Rechteck aus seiner Fläche."
  (let [state (store f)
        old (. state.editors entry.path)]
    (if (and old (engine.element? old.root))
        (do
          (when (not (same-rect? old.rect x y w h))
            (code.set-rect old [x y w h])
            (set old.area [f.width f.height]))
          old)
        (do
          (when old (code.remove old))
          (let [editor (code.create {:parent (. f.pane-ids :view) :rect [x y w h]
                                     :path entry.path :session f.session :entry entry
                                     ;; Nur Fennel bekommt Syntaxfarben; andere Textdokumente erscheinen als Text.
                                     :highlight (fennel-file? entry.path)
                                     :font (. f.fonts :mono) :size (mono-size)
                                     :area [f.width f.height]
                                     ;; Werkzeugleiste und Suche stehen in einer Zeile; die Suchwerkzeuge
                                     ;; erscheinen erst mit Strg+F (Escape schließt).
                                     :search-on-demand true
                                     :on-change CHANGE-CALLBACK :on-save SAVE-CALLBACK
                                     :on-conflict CONFLICT-CALLBACK
                                     ;; Code-Hilfe (Hinweisfenster, Vorschlagsliste, Gehe zur Definition) für Fennel;
                                     ;; eine neue Lage der Marke führt wie das Tippen die Statuszeile nach.
                                     :assist (when (fennel-file? entry.path)
                                               {:functions FUNCTIONS :on-definition DEFINITION-CALLBACK})
                                     :on-status CHANGE-CALLBACK})]
            ;; Die Leisten des Editors entstehen in fester Breite; für die jetzige Fläche sofort setzen.
            (code.set-rect editor [x y w h])
            (tset state.editors entry.path editor)
            editor)))))

(fn remove-editor [state path]
  (let [editor (. state.editors path)]
    (when editor (code.remove editor) (tset state.editors path nil))))

(fn visible-editor [f]
  "Der Texteditor des aktiven Dokuments oder nil."
  (let [entry (and f.session (session-lib.active f.session))]
    (and entry (code-document? entry) (editor-at f entry.path))))

(fn focused-editor [f]
  "Der Skripteditor, dessen Quelltextgitter den Fokus hat (auch der Quelltext des Umgebungsreiters), oder nil.
  Nur dann gehören Strg+Z und Strg+Y seinem Text und nicht der editorweiten Geschichte."
  (var found nil)
  (let [state (store f)]
    (each [_ editor (pairs state.editors) &until found]
      (when (code.focused? editor) (set found editor))))
  (when (and (not found) f.environment f.environment.code (code.focused? f.environment.code))
    (set found f.environment.code))
  found)

(fn inside? [element root]
  (var current element)
  (var found false)
  (for [_ 1 64 &until (or found (not current))]
    (if (= current root) (set found true) (set current (engine.element-parent current))))
  found)

(fn passing-focus? [f]
  "Ob der Fokus gerade bei Menü oder Kopfleiste (Spielgruppe, Fensterknöpfe) liegt (oder nirgends): Diese Wege nehmen
  dem Skripteditor den Fokus, ohne dass der Bereich gewechselt wurde."
  (let [focused (engine.focused-element)
        bar f.bar
        toolbar f.frame-bar]
    (or (not focused)
        (and bar bar.open true)
        (and bar bar.box (inside? focused bar.box))
        (and toolbar toolbar.root (inside? focused toolbar.root)))))

(fn note-recent [f]
  "Je Schritt: merkt den Skripteditor, dessen Gitter den Fokus hat; ein Fokus in einem anderen Bereich vergisst ihn,
  Menü und Kopfleiste nicht."
  (let [state (store f)
        editor (focused-editor f)]
    (if editor
        (set state.recent editor)
        (when (not (passing-focus? f)) (set state.recent nil)))))

(fn target-editor [f]
  "Der Skripteditor, dem Rückgängig, Wiederholen und Suchen gelten: der fokussierte, sonst der zuletzt fokussierte,
  solange der Fokus nur bei Menü oder Kopfleiste liegt (Bearbeiten → Rückgängig über Menü oder Leistenknopf nimmt
  dem Gitter den Fokus; sonst wirkte die editorweite Liste statt des Texts). Ein versteckter Editor (anderer
  Reiter) zählt nicht."
  (or (focused-editor f)
      (let [recent (. (store f) :recent)]
        (and recent recent.root (engine.element? recent.root) (not (engine.element-hidden? recent.root))
             (passing-focus? f)
             recent))))

(fn field-editor [f]
  "Der gezeigte Skripteditor, in dessen Leiste (Suchen, Ersetzen) ein Textfeld den Fokus hat, oder nil. Ein solches
  Feld behält Strg+Z und Strg+Y immer (editor_app_documents.text-field-owns-undo?, wie VS Code und Godot): Weder der
  Text des Skripts noch die editorweite Liste macht von dort aus rückgängig."
  (let [focused (engine.focused-element)
        candidates [(visible-editor f) (and f.environment f.environment.code)]]
    (var found nil)
    (when focused
      (each [_ editor (ipairs candidates) &until found]
        (when (and editor editor.root (engine.element? editor.root) (not (engine.element-hidden? editor.root))
                   (inside? focused editor.root))
          (set found editor))))
    found))

(fn undo-focused [f]
  "Rückgängig im fokussierten Skripteditor. Liefert true, ob es einen gab, dann true und die Aktion oder false und
  den Grund. Ohne fokussierten Editor nil (dann gilt die editorweite Liste)."
  (let [editor (target-editor f)]
    (when editor
      (let [(ok action) (code.undo editor nil)]
        (values true ok action)))))

(fn redo-focused [f]
  "Wiederholen im fokussierten Skripteditor. Liefert true, ob es einen gab, dann true und die Aktion oder false und
  den Grund. Ohne fokussierten Editor nil."
  (let [editor (target-editor f)]
    (when editor
      (let [(ok action) (code.redo editor nil)]
        (values true ok action)))))

(fn local-undo? [f]
  "Ob der fokussierte Skripteditor einen eigenen Schritt zum Zurücknehmen hat (für die Menüzustände)."
  (let [editor (target-editor f)] (and editor (code.undo-available? editor) true)))

(fn local-redo? [f]
  "Ob der fokussierte Skripteditor einen eigenen Schritt zum Wiederholen hat."
  (let [editor (target-editor f)] (and editor (code.redo-available? editor) true)))

(fn search-target [f]
  "Der Skripteditor, in dem Strg+F sucht: der fokussierte (auch über Menü und Leiste, target-editor), sonst der
  gezeigte des aktiven Dokuments; nil ohne Skripteditor."
  (or (target-editor f)
      (let [focused (engine.focused-element)
            editor (visible-editor f)]
        (and editor focused (inside? focused editor.root) editor))
      (visible-editor f)))

(fn open-search [f]
  "Öffnet die Suche im Skripteditor von search-target (Fokus ins Suchfeld). Liefert true, wenn es einen gab."
  (let [editor (search-target f)]
    (when editor
      (code.open-search editor false)
      true)))

(fn finish [f]
  "Schließt eine offene Tippgruppe des gezeigten Editors (vor Speichern, Schließen und Rückgängig)."
  (let [editor (visible-editor f)]
    (when editor (code.end-run editor)))
  ;; Der Quelltext im Umgebungsreiter ist ein eigener Skripteditor.
  (let [env f.environment]
    (when (and env env.code) (code.end-run env.code)))
  f)

(fn status-line [f]
  "Zeile und Spalte der Marke für die Statuszeile, etwa „ · 3:5“; nil ohne Skripteditor (Bauarbeit je Tippen). Die
  Herkunft eines Namens steht im Hinweisfenster, nicht hier."
  (let [editor (visible-editor f)]
    (when editor
      (let [(line column) (code.position editor)
            clipped (code.clipped-columns editor)]
        ;; Abgeschnittene Spalten in sehr langen Texten nennt auch die Statuszeile des Editors.
        (.. " · " (tostring line) ":" (tostring column)
            (if clipped (t :w.code.clipped {:columns (tostring clipped)}) ""))))))

(fn show-outline [f name file]
  "Zeigt die Gliederung einer Komponente, ohne eine Datei zu öffnen (Name im Inspektor, Baummenü)."
  (let [state (store f)
        record (or state.outline (build-outline f nil))]
    (set state.outline-component name)
    (set state.outline-file file)
    (when file (focus.set-source-file record file))
    (focus.show-component record name false)
    (place f)
    (update-outline f)
    record))

(fn show-component [f name file]
  "Zeigt die Gliederung einer Komponente und öffnet ihre Definition im Skripteditor als Reiter (Quelltextsymbol im
  Inspektor). file wählt eine andere Datei als die aus der Laufzeit (etwa für Prüfungen)."
  (let [state (store f)
        record (or state.outline (build-outline f nil))]
    (set state.outline-component name)
    (set state.outline-file file)
    (when file (focus.set-source-file record file))
    (set state.outline-open true)
    (let [analysis (focus.show-component record name true)]
      (place f)
      (update-outline f)
      analysis)))

(fn show-unit [f doc unit explicit]
  "Zeigt die Komponenten einer Einheit in der Gliederung (Anschluss für Ansichten, die nur die Einheit kennen)."
  (let [record (. (store f) :outline)]
    (when record (focus.show-unit record doc unit explicit))))

;;; Gliederung statt eines eigenen Bereichs

(fn remove-outline [state]
  (let [record state.outline]
    (when (and record record.root (engine.element? record.root)) (engine.remove-element record.root))
    (set state.outline nil)
    (set state.outline-rect nil)))

(set build-outline
     (fn [f callbacks]
  "Baut die Gliederung am rechten Rand des Skripteditors. Sie zeigt dieselben Teile wie die Fokusansicht, aber
  schmal und ausblendbar; ohne gewählte Komponente bleibt sie verborgen."
  (let [state (store f)
        (x y w h) (outline-rect f)
        old state.outline
        shown (and old {:unit old.unit :components old.components :component old.component :source old.source
                        :source-file old.source-file :message old.message})]
    (remove-outline state)
    (let [record (focus.create {:parent (. f.pane-ids :view) :rect [x y w h] :outline true
                                :editor nil :editor-name ACTIVE-CALLBACK :open OPEN-CALLBACK :file-outline true
                                :font (. f.fonts :body) :size (editor-size)
                                :area [f.width f.height]})]
      (when callbacks (set record.callbacks callbacks))
      (when state.outline-component
        (when state.outline-file (focus.set-source-file record state.outline-file))
        (focus.show-component record state.outline-component false))
      ;; Was die alte zeigte (Einheit, Komponente, Quelle, Meldung), zeigt die neue wieder.
      (when (and shown (or shown.unit shown.source shown.component))
        (each [key value (pairs shown)] (tset record key value))
        (focus.refresh record))
      (engine.set-element-hidden record.root true)
      (set state.outline record)
      (set state.outline-rect [x y w h]))
    state.outline)))

(fn outline-visible? [f]
  "Ob die Gliederung Platz beansprucht: bei geöffneter Gliederung, einer Fennel-Datei als aktivem Dokument und ohne
  gelöstes Fenster oder Werkzeugreiter (auch ohne gewählte Komponente: sie zeigt immer den Aufbau der aktiven Datei)."
  (let [state (store f)
        entry (and f.session (session-lib.active f.session))
        (_ _ mw _) (view-rect f)]
    (and state.outline-open (= state.outline-open true)
         ;; Neben der Gliederung bleibt dem Skripteditor mindestens EDITOR-MIN-WIDTH (sonst Gliederung zu).
         (>= mw (+ (outline-width) (metrics.get :gap) EDITOR-MIN-WIDTH))
         entry (code-document? entry) (fennel-file? entry.path)
         (not (and f.settings f.settings.panes (= false (. f.settings.panes :view))))
         (not (floating-of f entry.path))
         (not (tool-tab? f)))))

;;; Sichtbarkeit und Schritt

(fn scene-preview? [f]
  "Ob eine eigene Ansicht (Szene, Material, Umgebung, Markdown-Seite) das Ansichtsfenster belegt; dann bleibt der
  Platzhalter der Ansicht weg."
  (let [live (fn [view element] (and view element (engine.element? element) true))]
    (or (live (and f.scene f.scene.ui) (and f.scene f.scene.ui f.scene.ui.viewport))
        (live f.material (and f.material f.material.viewport))
        ;; Der Umgebungsreiter (editor_environment.fnl).
        (live f.environment (and f.environment f.environment.view))
        ;; Die gerenderte Markdown-Seite (editor_markdown.fnl).
        (live f.markdown (and f.markdown f.markdown.root)))))

(fn focus-away [f state]
  "Nimmt den Fokus aus einem versteckten Skripteditor (er darf nicht unsichtbar weiter tippen)."
  (let [focused (engine.focused-element)]
    (when focused
      (var inside false)
      (each [_ editor (pairs state.editors) &until inside]
        (when (and editor.root (engine.element? editor.root) (inside? focused editor.root))
          (set inside true)))
      (when inside
        (if (scene-preview? f)
            ;; Die Szenenansicht belegt die Fläche; ihr Platzhalter ist versteckt und nimmt keinen Fokus. Den Fokus
            ;; lösen, damit der versteckte Editor nicht weiter tippt.
            (engine.focus-element nil)
            (engine.focus-element (. f.ids "view.text")))))))

(set place
     (fn [f]
  "Zeigt den Editor des aktiven Dokuments und versteckt die übrigen; ohne Skriptdokument steht der Platzhalter.
  Ein als Fenster gelöstes Dokument behält seinen Editor sichtbar (er hängt im Fenster) und bekommt sein
  Rechteck aus der Fensterfläche; ein gewählter Werkzeugreiter versteckt die Dokumentansichten. Die Gliederung
  steht am rechten Rand und nimmt dem Editor seinen Platz."
  (let [state (store f)
        (mx my mw mh) (view-rect f)
        entry (and f.session (session-lib.active f.session))
        path (and entry entry.path)
        floating (and path (floating-of f path))
        code? (and entry (code-document? entry))
        tool (tool-tab? f)
        outline? (and (not floating) (outline-visible? f))
        editor-width (if outline? (math.max 40 (- mw (outline-width) (metrics.get :gap))) mw)
        wanted (if (and code? (not tool)) path nil)
        changed (not= state.path wanted)]
    (when state.outline
      (engine.set-element-hidden state.outline.root (not outline?)))
    (set state.path wanted)
    (if code?
        (let [(x y w h) (if floating (table.unpack (. floating.rect))
                            (values mx my editor-width mh))
              editor (ensure-editor f entry x y w h)]
          ;; „Vorschau“ in der Leiste einer `.md`-Datei.
          (md-ui.preview-button f editor entry)
          (each [other other-editor (pairs state.editors)]
            (when (and other-editor.root (engine.element? other-editor.root))
              (let [other-floating (floating-of f other)]
                ;; Ein gelöstes Fenster bleibt sichtbar; ein angedockter Editor nur als aktiver ohne Werkzeugreiter.
                (engine.set-element-hidden other-editor.root
                                           (if other-floating false (or tool (not= other path)))))))
          ;; Der Platzhalter der Ansicht: bei gelöstem Dokument ein Hinweis, sonst verborgen.
          (let [placeholder (. f.ids "view.text")]
            (when placeholder
              (if floating
                  (do (empty.set-hint f :view nil)
                      (empty.show f :view (t :app.code.floating)))
                  (engine.set-element-hidden placeholder true))))
          (when (and changed (< 0 (length path)) (not tool) (not floating))
            (engine.focus-element (. editor.view :grid))))
        (do
          (each [other other-editor (pairs state.editors)]
            (when (and other-editor.root (engine.element? other-editor.root))
              ;; Ein gelöstes Fenster bleibt sichtbar, auch wenn ein anderes Dokument aktiv ist.
              (engine.set-element-hidden other-editor.root (not (floating-of f other)))))
          (engine.set-element-hidden (. f.ids "view.text") (or tool (scene-preview? f)))
          (when changed (focus-away f state))))
    changed)))

;; Gliederung der aktiven Datei nachführen: Aufbau bei geänderter Fassung (beim Tippen höchstens alle 8 Schritte),
;; Hervorhebung der gewählten Komponente und Zeile der Marke je Schritt (Zahlenvergleiche, keine Tabellen). Befehle
;; (Kommentieren, Ersetzen, Rückgängig) ändern den Text ohne offene Tippfolge: dann sofort (sonst zeigte
;; die Gliederung eine eben auskommentierte Definition bis zu 8 Schritte weiter).
(set update-outline (fn [f]
  (let [state (store f)
        record state.outline
        entry (and f.session (session-lib.active f.session))]
    (when (and record record.root (engine.element? record.root) entry (outline-visible? f))
      (let [editor (editor-at f entry.path)]
        (when (and editor editor.root (engine.element? editor.root))
          (set state.tick (+ (or state.tick 0) 1))
          (when (or (not= record.file-path entry.path)
                    (and (not= record.file-revision editor.revision)
                         (or (not editor.run) (>= (- state.tick (or record.file-tick 0)) 8))))
            (set record.file-revision editor.revision)
            (set record.file-tick state.tick)
            (focus.set-file record entry.path editor.text))
          (focus.set-component record state.outline-component)
          (let [(line _) (code.position editor)]
            (focus.set-cursor-line record line))))))))

(fn snapshot [f]
  "Was ein Neubau der Oberfläche (Schrift, Symbole, Sprache) vom Zustand der Skripteditoren behalten muss: ob die
  Gliederung offen ist, welche Komponente sie zeigt (Fokusansicht) und die Auswahl je Datei. Die Editoren selbst
  entstehen neu; die Texte liegen in den Dokumenten."
  (let [state (store f)
        carets {}]
    (each [path editor (pairs state.editors)]
      (when editor.caret (tset carets path [editor.anchor editor.caret])))
    (each [path caret (pairs (or state.carets {}))]
      (when (not (. carets path)) (tset carets path caret)))
    {:outline-open state.outline-open :outline-component state.outline-component
     :outline-file state.outline-file :carets carets}))

(fn fresh-store [f snap]
  "Leerer Zustand nach einem Neubau; mit snap (aus snapshot) bleiben Gliederung, Komponente und Auswahl stehen."
  (set f.code {:editors {} :path nil :outline nil :outline-open (if snap snap.outline-open true)
               :outline-component (and snap snap.outline-component) :outline-file (and snap snap.outline-file)
               :carets (or (and snap snap.carets) {})})
  f.code)

(fn step [f]
  "Je Schritt: Editoren geschlossener Dokumente abräumen, fremde Änderungen der Sitzung nachführen, Sichtbarkeit und
  Rechtecke setzen. Kostet einen Durchlauf über die offenen Dokumente, keine Tabellen."
  (let [state (store f)
        s f.session]
    (when s
      (each [path editor (pairs state.editors)]
        (let [entry (session-lib.find-entry s path)]
          (if entry
              ;; Nach einem Neuladen tauscht die Sitzung das Dokument; sync bindet neu und zeichnet.
              (do (code.sync editor)
                  ;; Nach einem Neubau der Oberfläche: Auswahl der Datei wieder setzen (einmal).
                  (let [caret (and state.carets (. state.carets path))]
                    (when caret
                      (tset state.carets path nil)
                      (code.select editor (. caret 1) (. caret 2)))))
              (remove-editor state path))))
      (note-recent f)
      (place f)
      (update-outline f))))

(fn relayout [f callbacks]
  "Nach einem Größenwechsel: die Skripteditoren setzen ihre Teile neu (Dokument, Marke und Suche bleiben); die
  Gliederung baut neu, weil ihre Zeilen beim Anlegen entstehen, und der Platz des Editors folgt in place."
  (let [state (store f)
        (x y w h) (view-rect f)]
    (each [_ editor (pairs state.editors)]
      (when (and editor.root (engine.element? editor.root))
        (code.set-rect editor [x y w h])
        (set editor.area [f.width f.height])))
    ;; Umlegen statt Neubau: Eine reine Flächenänderung legt die Gliederung um; gebaut wird nur, wenn es sie nicht
    ;; mehr gibt (sonst entstünden bei jedem Ziehschritt alle Zeilen neu, samt Neulesen der Formen).
    (let [(ox oy ow oh) (outline-rect f)]
      (if (and state.outline (engine.element? state.outline.root))
          (when (not (same-rect? state.outline-rect ox oy ow oh))
            (focus.set-rect state.outline [ox oy ow oh])
            (set state.outline-rect [ox oy ow oh]))
          (build-outline f callbacks)))
    (place f)
    f))

(fn build [f callbacks]
  "Meldet die Wächter an (Wurzelliste) und baut die Gliederung. Läuft nach dem Rahmen und dem Reiterband."
  (code.add-root :frame f.root f.routes)
  (focus.add-root :frame f.root f.routes)
  (build-outline f callbacks)
  (place f)
  f)

;;; Sprung an eine Quellstelle (aus der Gliederung, später aus Baum und Inspektor)

(fn open-part [f part]
  "Öffnet die Datei eines Teils über die Sitzung und wählt seinen Bereich im Skripteditor. Quellen außerhalb des
  Projekts (Engine-Skripte) werden über die Asset-Suche gefunden (Projekt → Anwendung → Engine)."
  (let [path (and part part.file)]
    (if (not path)
        false
        (let [(entry _cause) (session-lib.open f.session path nil engine.asset-file)]
          (if (not entry)
              false
              (do
                (place f)
                (update-outline f)
                (let [editor (editor-at f entry.path)]
                  (when editor
                    (code.select editor part.start part.stop)
                    (engine.focus-element (. (. editor :view) :grid)))
                  true)))))))

(fn file? [path]
  (let [handle (and path (not= path "") (io.open path "rb"))]
    (when handle (handle:close) true)))

(fn workspace-file? [relative]
  (let [file (and (not= relative "") (engine.workspace-file relative))]
    (and file (file? file))))

(fn resolve-source [path]
  "Pfad einer Quelle aus der Ausgabe des Spiels. Das Kind nennt Pfade unter dem Verzeichnis, mit dem
  der Editor es startete (--game <Arbeitsbereich>), oder relativ zum Projektverzeichnis der Engine. Liefert
  {:path :inside true} (Datei im Arbeitsbereich, Pfad darin), {:path :inside false} (Datei der Engine oder eines
  Spiels, Pfad wie genannt), :ambiguous (gibt es unter demselben Namen auch im Arbeitsbereich) oder nil.
  Lua kürzt lange Namen vorn auf „...“: Das Endstück zählt nur, wenn sein abgeschnittener Teil zum Ende des
  Arbeitsbereichs passt (genau eine Lesart); ein Endstück, das genau an einem Verzeichnisanfang beginnt, ist
  mehrdeutig (es könnte auch ein Skript der Engine sein)."
  (let [directory (engine.workspace-directory)
        prefix (and directory (.. directory "/"))
        tail (string.match path "^%.%.%.(.+)$")]
    (if tail
        (when prefix
          (var found nil)
          (var count 0)
          (var at (string.find tail "/" 1 true))
          (while at
            (let [head (string.sub tail 1 at)
                  relative (string.sub tail (+ at 1))]
              (when (and (= (string.sub prefix (- (length head))) head) (workspace-file? relative))
                (set count (+ count 1))
                (set found relative)))
            (set at (string.find tail "/" (+ at 1) true)))
          (if (= count 1) {:path found :inside true}
              (> count 1) :ambiguous
              (and (not= tail "") (workspace-file? tail)) :ambiguous
              nil))
        (and prefix (= (string.sub path 1 (length prefix)) prefix))
        (let [relative (string.sub path (+ (length prefix) 1))]
          (when (workspace-file? relative) {:path relative :inside true}))
        (string.find path "^/")
        nil
        (file? path)
        (if (workspace-file? path) :ambiguous {:path path :inside false})
        nil)))

(fn select-line [f entry line]
  "Wählt die Zeile line im Editor des Eintrags und gibt ihm den Fokus."
  (place f)
  (update-outline f)
  (let [editor (editor-at f entry.path)
        starts (and editor editor.starts)
        number (math.max 1 (math.min (or line 1) (if starts (length starts) 1)))]
    (when (and editor starts)
      (let [start (. starts number)
            following (. starts (+ number 1))
            stop (if following (- following 1) (length editor.text))]
        (code.select editor start (math.max start stop))
        (engine.focus-element (. (. editor :view) :grid))))
    true))

(fn open-definition [f editor]
  "Code-Hilfe: F12 oder Strg+Klick auf einen Namen einer Schicht öffnet deren Quelle (aus der Datentabelle, etwa
  scripts/engine_entities.fnl:132) als Reiter und wählt die Zeile; Quellen der Engine über die Asset-Suche wie die
  Gliederung. Liefert das Ziel {:path :line} oder nil."
  (let [target (code.definition-target editor)
        (entry _cause) (if (and target target.path f.session)
                           (session-lib.open f.session target.path nil engine.asset-file)
                           (values nil :no-target))]
    (when entry
      (select-line f entry target.line)
      target)))

(fn open-line [f link]
  "Öffnet die Quelle eines Verweises der Konsole ({:path :line :inside}, aus resolve-source) im
  Skripteditor und wählt die Zeile. Liefert true oder nil und die Ursache."
  (let [path (or link.path "")
        line link.line
        (entry cause) (if f.session
                          (session-lib.open f.session path nil (when (not link.inside) (fn [p] p)))
                          (values nil :no-session))]
    (if (not entry)
        (values nil cause)
        (select-line f entry line))))

;;; Gehe zu Zeile (Strg+L) und Zeilen kommentieren (Strg+/)

;; Zeilenkommentar je Endung; andere Texte (Markdown, Szenen) kennen keinen, dort bleibt der Befehl gesperrt.
(local COMMENT-PREFIXES {:fnl ";;" :lua "--"})

(fn comment-prefix [editor]
  "Das Zeichen des Zeilenkommentars für den Text des Editors (nach der Endung seines Pfads) oder nil."
  (let [extension (and editor editor.path (string.match editor.path "%.([%w]+)$"))]
    (and extension (. COMMENT-PREFIXES (string.lower extension)))))

(fn go-to-line [f number target]
  "Setzt die Marke im Skripteditor target (sonst dem von search-target) an den Anfang der Zeile number und gibt ihm
  den Fokus. Liefert die angesprungene Zeile oder nil ohne Skripteditor."
  (let [editor (if (and target target.root (engine.element? target.root)) target (search-target f))]
    (when editor
      (let [line (code.go-to-line editor number)]
        (engine.focus-element (. (. editor :view) :grid))
        line))))

(fn toggle-comment [f]
  "Kommentiert die Zeilen der Auswahl (oder die der Marke) im Skripteditor von search-target ein oder aus. Liefert
  :commented, :uncommented oder nil."
  (let [editor (search-target f)
        prefix (comment-prefix editor)]
    (when prefix (code.toggle-comment editor prefix))))

{:CHANGE-CALLBACK CHANGE-CALLBACK :SAVE-CALLBACK SAVE-CALLBACK :DEFINITION-CALLBACK DEFINITION-CALLBACK
 : go-to-line : toggle-comment
 :comment-target (fn [f] (let [editor (search-target f)] (and (comment-prefix editor) editor)))
 :CONFLICT-CALLBACK CONFLICT-CALLBACK :OPEN-CALLBACK OPEN-CALLBACK :ACTIVE-CALLBACK ACTIVE-CALLBACK
 :store store :snapshot snapshot :fresh-store fresh-store :build build :step step :relayout relayout :place place :finish finish :status-line status-line
 : focused-editor : target-editor : field-editor : search-target : open-search : undo-focused : redo-focused : local-undo? : local-redo?
 : show-component : show-outline : show-unit : open-part : open-line : open-definition
 :definition-name (fn [editor] (let [target (code.definition-target editor)] (and target target.name))) : resolve-source : visible-editor : editor-at
 :focus-record (fn [f] (. (store f) :outline))
 :outline-record (fn [f] (. (store f) :outline))
 :outline-open? (fn [f] (= (. (store f) :outline-open) true))
 :set-outline-open (fn [f on] (tset (store f) :outline-open (= on true)) f)
 :outline-visible? outline-visible? :outline-rect outline-rect :outline-width outline-width
 : ensure-editor : view-rect : passing-focus?}
