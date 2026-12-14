;; Reiter abdocken. Ein Reiter der Mitte (3D-Ansicht, Skript, Text, Oberfläche) lässt sich als eigenes Fenster
;; im Programm lösen — verschiebbar und in der Größe ziehbar; der Inhalt folgt in jedem Schritt.
;; Schließen oder Zurückziehen auf das Reiterband dockt ihn wieder an; die Lage steht in editor.settings.
;; Andockbare Werkzeugfenster gibt es nicht, nur Dokumente.
;;
;; Die 3D-Ansicht nutzt das eine aktive Ansichtsrechteck: Lebendig ist immer nur die Szene des aktiven
;; Dokuments; ein Fenster mit einer anderen Szene zeigt einen Hinweis.
;;
;;   (dock.install-callbacks callbacks)   ; beim Laden (F5): Rückrufe für Fenster, Reiter und Palette
;;   (dock.install f)                     ; nach dem Bau: gelöste Reiter aus den Einstellungen
;;   (dock.sync f)                        ; je Schritt: Reiterliste und mittlerer Inhalt nachführen
;;   (dock.detach f id) / (dock.attach f id)
;;   (dock.layout f entry)                ; ein Fenster bewegt/größert sich (aus editor.fnl)
;;   (dock.layout-all f)                  ; nach einer neuen Aufteilung
;;   (dock.release f roots) / (dock.restore f list)  ; vor und nach einem Neubau der Oberfläche (Sprache, Schrift)
;;
;; ids: ein Dokument ist sein Pfad.
(local engine (require :engine))
(local {: t} (require :lang))
(local ui (require :ui))
(local window (require :ui_widgets_window))
(local basic (require :ui_widgets_basic))
(local metrics (require :ui_metrics))
(local pointer-units (require :ui_pointer_units))
(local frame (require :editor_frame))
(local session-lib (require :editor_session))
(local code (require :ui_widgets_code))

;; Wege der Anwendung (Bauen, Melden, Speichern, Flächen); beim Laden gesetzt (F5).
(var hooks {})

(fn install-hooks [table]
  "Die Anwendung reicht ihre Bau- und Meldungswege herein (kein Einbinden der Anwendung von hier aus)."
  (set hooks table)
  hooks)

(fn state [f]
  (or f.dock
      (let [fresh {:floating {}
                   :active nil :hidden {} :layout-version -1 :docs-version -1}]
        (set f.dock fresh)
        fresh)))

(fn slug [path]
  "Einstellungsschlüssel eines gelösten Reiters: der Pfad mit Bindestrichen statt Trennzeichen."
  (let [text (string.lower (or path ""))
        (result _) (string.gsub text "[^%w%._%-]" "-")]
    result))

(fn window-name [id]
  (.. "tab-" (slug id)))

(fn message [f text]
  (when hooks.message (hooks.message f text)))

(fn save [f]
  (when hooks.save (hooks.save f)))

(fn content-rect [entry]
  "Rechteck des Fensterinhalts als [x y Breite Höhe]."
  (let [(x y w h) (engine.element-rect entry.content)] [x y w h]))

(fn floating-of [f id] (let [s (state f)] (. s.floating id)))

(fn doc-entry [f path]
  (and f.session path (session-lib.find-entry f.session path)))

(fn refresh-docs [f]
  "Meldet Reiterleiste und Sichtbarkeit der Dokumente an die Oberfläche (nur bei Änderung)."
  (when hooks.refresh-docs (hooks.refresh-docs f)))

(fn hint-text [f win title]
  "Hinweis im leeren Fenster (etwa eine Szene, die nicht die aktive ist)."
  (let [ids {}]
    (ui.build-under [:text {:id (.. win.name ".hint") :text title :style :dim :wrap true
                             :size (metrics.get :font-body) :pointer {:ignore true}}]
                     {:parent win.content :ids ids})
    (let [id (. ids (.. win.name ".hint"))
          (x y w h) (table.unpack (content-rect win))
          inset (metrics.get :padding)]
      (engine.set-element-rect id (+ x inset) (+ y inset) (math.max 1 (- w (* 2 inset)))
                               (math.max 1 (- h (* 2 inset))))
      id)))

(fn near-top-left? [a b]
  "Ob zwei Fenster fast aufeinander liegen (Kopf auf Kopf); dann decken sich ihre Schatten und Ränder."
  (and a b (< (math.abs (- (. a 1) (. b 1))) 48) (< (math.abs (- (. a 2) (. b 2))) 48)))

(fn occupied? [f rect name]
  "Ob ein anderes schwebendes oder gemerktes Fenster fast auf diesem Platz liegt (die eigene gemerkte Lage zählt
  nicht)."
  (var found false)
  (let [s (state f)]
    (each [_ item (pairs s.floating) &until found]
      (when (and item.window item.window.root (engine.element? item.window.root))
        (let [(x y) (engine.element-rect item.window.root)]
          (when (and (= (type x) :number) (near-top-left? rect [x y])) (set found true))))))
  (when (not found)
    (each [other-name other (pairs (or f.settings.windows {})) &until found]
      (when (and (not= other-name name) (near-top-left? rect other)) (set found true))))
  found)

(fn window-geometry [f name point]
  "Lage eines neuen gelösten Fensters: am Zeiger (Zug aus dem Band), an der gemerkten Stelle oder versetzt über der
  Mitte. Nur die Kaskade weicht einem Platz aus, auf dem schon ein Fenster liegt (sonst lägen
  mehrere Fenster versetzt übereinander und wirkten wie schwarze Rahmen); eine gemerkte Lage gilt unverändert."
  (let [known (. f.settings.windows name)
        width (math.min 520 (math.max 360 (math.floor (* 0.4 f.width))))
        height (math.min 400 (math.max 260 (math.floor (* 0.5 f.height))))]
    (if point
        (let [x (math.max 0 (math.min (- f.width width) (math.floor (- (. point 1) 40))))
              y (math.max 0 (math.min (- f.height height) (math.floor (- (. point 2) 12))))]
          [x y width height])
        (if known
            known
            (let [start-step (* 26 (length (or f.settings.detached [])))]
              (var step start-step)
              (var tries 0)
              (var rect [(math.max 40 (math.floor (- (* 0.5 f.width) (* 0.5 width)))) (+ 120 step) width height])
              (while (and (occupied? f rect name) (< tries 8))
                (set tries (+ tries 1))
                (set step (+ step 26))
                (set rect [(math.max 40 (math.floor (- (* 0.5 f.width) (* 0.5 width))))
                           (math.min (- f.height height) (+ 120 step)) width height]))
              rect)))))

(fn place-dock-button [entry]
  "Lage des Kopfknopfs eines gelösten Fensters: andocken (Platz 2 neben Schließen)."
  (when (and entry.dock-button (engine.element? entry.header))
    (let [(hx hy hw) (engine.element-rect entry.header)]
      (window.place-title-button entry.dock-button.root entry.dock-button.icon (+ hx hw) hy 2))))

(fn list-add [list id]
  (var found false)
  (each [_ other (ipairs list) &until found] (when (= other id) (set found true)))
  (when (not found) (table.insert list id))
  list)

(fn list-without [list id]
  (icollect [_ other (ipairs list)] (when (not= other id) other)))

(fn open-doc-window [f id title point]
  (let [name (window-name id)
        rect (window-geometry f name point)
        entry (window.open {:area [f.width f.height] :rect rect :title title
                            ;; Der Rand hält die Kopfleiste unter der Hauptleiste und
                            ;; im erreichbaren Bereich (sonst läge sie in den Trefferzonen des Systems).
                            :margin frame.DOCK-MARGIN
                            :min-size [(metrics.get :window-min-width) (metrics.get :window-min-height)]
                            :on-close "dock-close" :on-move "dock-moved"
                            :on-resize "dock-resize"})]
    (set entry.dock-id id)
    (engine.set-element-focus entry.root {:focus-scope true})
    (engine.set-element-clip entry.root true)
    (engine.set-element-clip entry.content true)
    ;; Der Kopfknopf eines gelösten Fensters dockt wieder an, statt ein Fenster des
    ;; Betriebssystems zu öffnen (dabei verschwand der Reiter aus dem Band). „In eigenem Fenster öffnen“ bleibt im
    ;; Fenster-Menü und im Reitermenü; der Reiter ist damit nie ohne Weg zurück.
    (let [button (window.title-button {:parent entry.root :symbol "attach" :routes entry.routes
                                       :on-click "dock-attach"})]
      (ui.note-name button.root (.. "dock.attach." (window-name id)))
      ;; Der Kopfknopf sagt beim Überfahren, was er tut.
      (basic.hint-element button.root (t :app.frame.cmd_attach))
      (set entry.dock-button button)
      (place-dock-button entry))
    entry))

;;; Dokumente lösen und andocken

(fn give-shortcuts [f item]
  "Kürzel eines gelösten Materialfensters (Umwandeln, Rückgängig, Wiederholen). Ein Fenster des Systems teilt schon
  die Liste des Rahmens, Skript- und Szenenfenster bekommen keine."
  (let [w item.window]
    (when (and (= item.kind :material) f.window-shortcuts w w.routes (engine.element? w.root))
      (tset w.routes.shortcuts w.root f.window-shortcuts))))

(fn set-window-shortcuts [f entries]
  "Neue Belegung (install-shortcuts): gilt für schon gelöste und für künftige Materialfenster."
  (set f.window-shortcuts entries)
  (each [_ item (pairs (. (state f) :floating))] (give-shortcuts f item)))

(fn ensure-editor [f entry rect]
  "Skripteditor eines Dokuments; baut ihn bei Bedarf mit diesem Rechteck und setzt es."
  (let [(x y w h) (table.unpack rect)
        editor (hooks.ensure-editor f entry x y w h)]
    (when (and editor editor.root (engine.element? editor.root))
      (code.set-rect editor rect)
      (set editor.area [f.width f.height]))
    editor))

(fn show-scene-in [f item]
  "Legt das aktive 3D-Rechteck in das Fenster (nur die aktive Szene), sonst einen Hinweis."
  (let [scene f.scene
        active (and scene scene.path (= scene.path item.id))]
    ;; Die Fläche des Fensters deckt nur den Kopf, damit das 3D-Bild im Inhalt sichtbar bleibt.
    (window.set-see-through item.window (and active scene.ui scene.ui.viewport true))
    (if (and active scene.ui scene.ui.viewport)
        (do
          (when item.hint (engine.set-element-hidden item.hint true))
          (engine.set-element-parent scene.ui.viewport item.window.content)
          (when hooks.scene-place (hooks.scene-place f)))
        (when (not item.hint)
          (set item.hint (hint-text f item.window (t :app.dock.scene_inactive)))
          (engine.set-element-hidden item.hint false)))))

(fn detach-document [f id point kept]
  "Löst ein Dokument als Fenster im Programm; point ist der Ort des Zugs aus dem Band, an dem das Fenster dann steht.
  kept ist der Eintrag vor einem Neubau (restore)."
  (let [entry (doc-entry f id)]
    (if (not entry)
        (do (message f (t :app.dock.not_detached {:id (tostring id)})) false)
        (if (floating-of f id)
            true
            (let [s (state f)
                  ;; Ein Material zeigt im Fenster seine Knotenfläche samt Vorschau (Bühne im Kasten); der Reiter
                  ;; hängt sie selbst um (material-ui.place), wie die Szene ihr Rechteck.
                  kind (case entry.doc.format :scene :scene :material :material :nodegroup :material _ :text)
                  item {:id id :kind kind :title entry.title
                        :window (open-doc-window f id entry.title point)}]
              (tset s.floating id item)
              (set item.rect (content-rect item.window))
              (give-shortcuts f item)
              (tset s.hidden id true)
              ;; Gemerkt wird das Fensterrechteck (wie bei den Werkzeugfenstern), nicht der Inhalt: sonst
              ;; schrumpfte das Fenster bei jedem Start um Kopf und Rand.
              (let [(rx ry rw rh) (engine.element-rect item.window.root)]
                (tset f.settings.windows (window-name id) [rx ry rw rh]))
              (if (= kind :scene)
                  (show-scene-in f item)
                  (= kind :material)
                  (when hooks.material-place (hooks.material-place f))
                  (let [editor (ensure-editor f entry item.rect)]
                    (when (and editor editor.root (engine.element? editor.root))
                      (engine.set-element-parent editor.root item.window.content)
                      (code.set-rect editor item.rect))))
              (list-add f.settings.detached id)
              (refresh-docs f)
              (save f)
              (when (not kept) (message f (t :app.dock.detached {:title entry.title})))
              true)))))

(fn release [f roots]
  "Vor einem Neubau der Oberfläche (rebuild-ui), der alle Wurzeln roots entfernt (hintere zuerst): merkt die Lage der
  gelösten Fenster und nimmt sie aus dem Bestand, sonst rechnete die Aufteilung mit entfernten Elementen. Liefert die
  Liste für restore, in der Folge der Wurzeln."
  (let [s (state f)
        kept []]
    (each [_ root (ipairs roots)]
      (each [id item (pairs s.floating)]
        (when (= item.window.root root)
          (tset f.settings.windows (window-name id) [(engine.element-rect root)])
          (table.insert kept item))))
    (set s.floating {})
    kept))

(fn restore [f kept]
  "Nach dem Neubau: Jeder Reiter aus release bekommt sein Fenster wieder, an seinem Platz und in seiner Folge."
  (each [_ item (ipairs kept)]
    (detach-document f item.id nil item)))

(fn attach-document [f id]
  (let [s (state f)
        item (floating-of f id)
        entry (doc-entry f id)]
    (if (not item)
        false
        (do
          (tset s.floating id nil)
          (tset s.hidden id nil)
          (when item.hint (when (engine.element? item.hint) (engine.remove-element item.hint)))
          ;; Der Inhalt kehrt in die Fläche der Mitte zurück; die Ansicht setzt Rechteck und Sichtbarkeit.
          (if (= item.kind :scene)
              (let [scene f.scene]
                ;; Nur die aktive Szene hat ein lebendes Rechteck; eine andere zeigt weiter den Hinweis.
                (when (and scene (= scene.path id) scene.ui (engine.element? scene.ui.viewport))
                  (engine.set-element-parent scene.ui.viewport (. f.pane-ids :view))
                  (when hooks.scene-place (hooks.scene-place f))))
              ;; Die Fläche des Materials kehrt in die Mitte zurück (der Eintrag ist schon fort).
              (= item.kind :material)
              (when hooks.material-place (hooks.material-place f))
              (let [editor (and entry (hooks.editor-at f id))]
                (when (and editor editor.root (engine.element? editor.root))
                  (engine.set-element-parent editor.root (. f.pane-ids :view))
                  (when hooks.code-place (hooks.code-place f)))))
          ;; Erst nach dem Umhängen des Inhalts: Das Entfernen der Fensterwurzel nähme sonst Bild, Leiste der
          ;; 3D-Ansicht oder Skripteditor mit.
          (window.remove item.window)
          (set f.settings.detached (list-without f.settings.detached id))
          (refresh-docs f)
          (save f)
          (message f (t :app.dock.attached {:title (or (and entry entry.title) (tostring id))}))
          true))))

;;; Werkzeuge andocken

(fn layout [f entry action]
  "Ein Fenster hat sich bewegt oder seine Größe geändert: der Inhalt folgt im selben Schritt. action ist die Meldung
  des Fensters (:move, :resize, :release); geschrieben wird nur außerhalb eines Zugs und beim Loslassen."
  (let [id (and entry entry.dock-id)
        item (and id (floating-of f id))]
    (when item
      (let [rect (content-rect entry)]
        (set item.rect rect)
        (let [(rx ry rw rh) (engine.element-rect entry.root)]
          (tset f.settings.windows (window-name id) [rx ry rw rh])
          (place-dock-button entry))
        (if (= item.kind :scene)
            (when hooks.scene-place (hooks.scene-place f))
            (= item.kind :material)
            (when hooks.material-place (hooks.material-place f))
            (let [editor (hooks.editor-at f id)]
              (when (and editor editor.root (engine.element? editor.root))
                (code.set-rect editor rect)
                (set editor.area [f.width f.height]))))
        (when item.hint
          (let [(x y w h) (table.unpack rect)
                inset (metrics.get :padding)]
            (engine.set-element-rect item.hint (+ x inset) (+ y inset) (math.max 1 (- w (* 2 inset)))
                                     (math.max 1 (- h (* 2 inset))))))
        ;; Geschrieben wird beim Loslassen und bei Änderungen von außen, nicht in jedem Zugschritt (die Lage steht
        ;; schon in f.settings und geht mit dem nächsten Schreiben in die Datei).
        (when (or (= action :release) (not (or entry.dragging entry.resizing)))
          (save f))))
    item))

;; Weg des Zeigers in Elementeinheiten, ab dem ein Loslassen auf dem Reiterband als Ablegen zählt (sonst ein Klick).
(local DROP-SLOP 4)

(fn over-strip? [f entry]
  "Ob der Zeiger beim Loslassen über dem Reiterband der Mitte steht (dort wird fallengelassen). Es zählt der Zeiger,
  nicht die Mitte des Fensterkopfs, wie in Godot und Unity: Der Rand hält ein gelöstes Fenster unter der Hauptleiste
  (DOCK-MARGIN), sein Kopf liegt dann auf dem Band. Mit der Kopfmitte dockte ein Zug über die Leiste hinaus das Fenster
  an, obwohl der Zeiger nie auf dem Band losließ. Ein bloßer Klick auf den Kopf (Zeiger
  seit dem Druck um höchstens DROP-SLOP bewegt) legt nicht ab, auch wenn der geklemmte Kopf auf dem Band liegt."
  (let [docs f.docs
        strip (and docs docs.rect)]
    (when (and strip (engine.element? entry.header) entry.press-x entry.press-y)
      (let [(px py) (pointer-units.pointer-in-units 0)
            ;; press-x/-y merkt das Fenster beim Druck in Einheiten der Zeichenfläche (ui-event).
            (qx qy) (pointer-units.canvas-to-units entry.press-x entry.press-y 0)
            moved (> (math.max (math.abs (- px qx)) (math.abs (- py qy))) DROP-SLOP)
            (x y w h) (table.unpack strip)]
        (and moved (>= px x) (<= px (+ x w)) (>= py y) (<= py (+ y h)))))))

(fn layout-all [f]
  "Nach einer neuen Aufteilung: Flächen der gelösten Fenster folgen der Mitte."
  (let [s (state f)]
    (each [id item (pairs s.floating)]
      (let [now (content-rect item.window)]
        (when (not (and (= (. now 1) (. item.rect 1)) (= (. now 2) (. item.rect 2))
                        (= (. now 3) (. item.rect 3)) (= (. now 4) (. item.rect 4))))
          (layout f item.window))))
    f))

(fn context [f]
  "Zustand für Register und Menü."
  (let [s (state f)
        entry (and f.session (session-lib.active f.session))
        path (and entry entry.path)]
    {:dock-floating (and path (floating-of f path) true)}))

;;; Reiterliste für die Oberfläche

(fn extras [_f]
  "Reiter der angedockten Werkzeuge für die Reiterleiste: Werkzeugreiter gibt es nicht."
  [])

(fn hidden [f]
  "Dokumente, deren Reiter nicht im Band stehen (als Fenster gelöst)."
  (let [s (state f)] s.hidden))

;;; Befehle

(fn detach [f id point]
  (detach-document f id point))

(fn attach [f id]
  (attach-document f id))

(fn toggle-active [f]
  "Menü „Als Fenster lösen“/„Andocken“: der aktive Reiter (Dokument oder Werkzeug)."
  (let [entry (and f.session (session-lib.active f.session))
        path (and entry entry.path)]
    (if (and path (floating-of f path))
        (attach-document f path)
        (when path (detach-document f path)))))

;;; Einrichtung und Schritt

(fn install [f]
  "Liest den gemerkten Zustand: gelöste Reiter als Fenster, angedockte Werkzeuge als Reiter."
  (let [s (state f)]
    (each [_ path (ipairs (or f.settings.detached []))]
      (when (not (floating-of f path))
        (if (doc-entry f path)
            (detach-document f path)
            ;; Ein gemerkter Reiter, der beim Start nicht offen ist, wird geöffnet und gelöst.
            (when hooks.open-document
              (when (hooks.open-document f path) (detach-document f path))))))
    (refresh-docs f)
    s))

(fn active-path [f kind]
  "Der Pfad, der in einem gelösten Fenster der Art kind lebt: die aktive Szene beziehungsweise das aktive
  Material (nur der Reiter vorn hat seine Fläche)."
  (if (= kind :scene)
      (and f.scene f.scene.path)
      (let [entry (and f.session (session-lib.active f.session))]
        (and entry (or (= entry.doc.format :material) (= entry.doc.format :nodegroup)) (session-lib.path entry)))))

(fn activate-pressed [f]
  "Ein Druck in ein gelöstes Szenenfenster macht dessen Szene zur aktiven: Bis dahin
  stand dort nur der Hinweis, und ein Klick tat nichts. Wie ein Reiterwechsel im Hauptfenster; andere Fenster bleiben.
  Liefert den Eintrag oder nil."
  (let [s (state f)]
    (var chosen nil)
    (let [count (engine.ui-event-count)]
      (var index 1)
      (while (and (<= index count) (not chosen))
        (let [(kind target) (engine.ui-event index)]
          (when (and (= kind :press) target)
            (each [id item (pairs s.floating) &until chosen]
              (when (and (or (= item.kind :scene) (= item.kind :material)) item.window item.window.root
                         (engine.element? item.window.root) (window.inside? target item.window.root)
                         (not= (active-path f item.kind) id))
                (set chosen item)))))
        (set index (+ index 1))))
    (when chosen
      (let [entry (doc-entry f chosen.id)]
        (when entry
          (session-lib.activate f.session entry)
          (refresh-docs f)
          (set f.revision (or (and (> f.revision 0) (+ f.revision 1)) 1))
          entry)))))

(fn sync [f]
  "Je Schritt: Reiterliste und mittleren Inhalt nachführen; eine gelöste Szene bleibt am richtigen Platz."
  (let [s (state f)
        docs-version (* (length (or f.settings.detached [])) 7)]
    (when (not= docs-version s.docs-version)
      (set s.docs-version docs-version)
      (refresh-docs f))
    ;; Vor dem Umhängen: Ein Druck in ein Szenenfenster macht dessen Szene im selben Schritt aktiv.
    (activate-pressed f)
    ;; Die aktive Szene: Fenster oder Mitte. scene-ui.place setzt das Rechteck; hier nur der Wechsel des Elternteils.
    (let [scene f.scene
          item (and scene scene.path (floating-of f scene.path))]
      (when (and item scene.ui scene.ui.viewport)
        (when (not= (engine.element-parent scene.ui.viewport) item.window.content)
          (engine.set-element-parent scene.ui.viewport item.window.content)
          (when hooks.scene-place (hooks.scene-place f)))))
    ;; Ein gelöstes Dokument, das die Sitzung nicht mehr führt (geschlossen, Projekt geöffnet), gibt sein Fenster ab.
    ;; Die Liste entsteht nur, wenn wirklich ein Fenster abzugeben ist (keine Tabelle je Schritt).
    (var any-gone false)
    (each [id _ (pairs s.floating) &until any-gone]
      (when (not (doc-entry f id)) (set any-gone true)))
    (when any-gone
      (let [gone []]
        (each [id _ (pairs s.floating)]
          (when (not (doc-entry f id))
            (table.insert gone id)))
        (table.sort gone)
        (each [_ id (ipairs gone)] (attach-document f id))))
    ;; Ein gelöstes Szenenfenster, das nicht mehr aktiv ist, zeigt den Hinweis statt eines toten Bildes.
    (each [id item (pairs s.floating)]
      (when (= item.kind :scene)
        (let [active (and f.scene (= f.scene.path id) true)]
          (window.set-see-through item.window active)
          (if active
              (when item.hint (engine.set-element-hidden item.hint true))
              (do (when (not item.hint)
                    (set item.hint (hint-text f item.window (t :app.dock.scene_inactive))))
                  (engine.set-element-hidden item.hint false)))))
      ;; Ein gelöstes Material, das nicht vorn ist, zeigt den Hinweis; vorn liegt dort seine Fläche.
      (when (= item.kind :material)
        (let [active (= (active-path f :material) id)]
          (if active
              (when item.hint (engine.set-element-hidden item.hint true))
              (do (when (not item.hint)
                    (set item.hint (hint-text f item.window (t :app.dock.material_inactive))))
                  (engine.set-element-hidden item.hint false))))))
    f))

(fn install-callbacks [callbacks]
  "Rückrufe der Fenster und Reiter (Namen; F5 legt sie neu an)."
  (set hooks.callbacks callbacks)
  (tset callbacks "dock-close"
        (fn [entry _action]
          (when (and entry entry.dock-id) (attach-document (hooks.frame) entry.dock-id))))
  (tset callbacks "dock-moved"
        (fn [entry action]
          (let [f (hooks.frame)]
            (layout f entry action)
            (when (and (= action :release) (over-strip? f entry) entry.dock-id)
              (attach-document f entry.dock-id)))))
  (tset callbacks "dock-resize"
        (fn [entry action] (layout (hooks.frame) entry action)))
  ;; Der Kopfknopf eines gelösten Fensters dockt wieder an (der Reiter kommt in das Band zurück).
  (tset callbacks "dock-attach"
        (fn [current kind]
          (when (= kind :click)
            (let [f (hooks.frame)]
              (var found nil)
              (each [id item (pairs (. (state f) :floating)) &until found]
                (when (and item.window item.window.dock-button
                           (= item.window.dock-button.root current)) (set found id)))
              (when found (attach-document f found))))
          true))
  true)

{: install-hooks : install : sync : detach : attach : toggle-active
 : extras : hidden : context : layout : layout-all : state : install-callbacks
 : release : restore : set-window-shortcuts : floating-of : over-strip? : refresh-docs : window-name}
