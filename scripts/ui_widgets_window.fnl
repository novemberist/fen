;; Fenster, Dialog und Bereich auf der Werkzeugschicht (ui_widgets) und den Grundelementen (ui_widgets_basic).
;; Ein Fenster ist eine eigene Wurzel (Besitzer window, Ebene 5) mit Rahmen, Kopfleiste, Titel, Schließen-Knopf,
;; Inhalt und Eckgriff; es lässt sich ziehen, in der Größe ziehen und nach vorn holen (raise-element). Ein Dialog ist
;; eine eigene Wurzel mit modalem Hintergrund und einem Fenster als Kind; Escape und der Abbrechen-Knopf schließen ihn,
;; Eingabe nimmt den Standard an, der Fokus kehrt zurück. Ein Bereich ist eine Fläche mit Rolle, Rand, Radius,
;; Innenabstand und optionalem Titel.
;;
;;   (local window (require :ui_widgets_window))
;;   (window.add-root :haupt root routes)             ; Wurzel mit :basic und :fenster
;;   (local win (window.open {:area [1280 720] :rect [40 40 360 220] :title "Werkzeug"
;;                            :min-size [180 120] :on-close "geschlossen"}))
;;   (basic.button {:parent win.content :rect [60 100 140 36] :text "Sichern"})
;;   (window.set-position win 80 60)
;;
;; Der Inhalt wird im Fenster frei platziert (absolute Koordinaten wie bei ui). Beim Ziehen verschiebt das Modul
;; den ganzen freien Inhaltsteilbaum mit; ein im Inhalt eingebauter, vom nativen Layout geführter Teilbaum bleibt
;; dagegen an seinem Platz und wird nicht doppelt verschoben.
(local {: t} (require :lang))
(local engine (require :engine))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local basic (require :ui_widgets_basic))
(local scrollbar (require :ui_widgets_scrollbar))
(local move (require :ui_widgets_move))

(local KEY-SPACE 44)
(local KEY-RETURN 40)
(local KEY-ESCAPE 41)
(local metrics (require :ui_metrics))
(local typo (require :ui_typo))

(fn header-height [] (metrics.get :title-height))
(fn theme-inset [] (metrics.get :padding))
(fn window-button [] (metrics.get :window-button))
(fn button-top [] (math.floor (/ (- (header-height) (window-button)) 2)))
(local MIN-MIN [120 80])

;; Wächter der Fenster, Bereiche und Dialoge: je Wurzel einmal; die Teile (Fenster, Register, Bildlauf, Leiste)
;; melden ihre eigenen Händler über window.add-handler an. Keine Tabelle und keine Closure je Schritt.
(local handlers [])

(fn symbol-pixels [size]
  "Rastergröße eines Symbols von size dp: mal Skalierung, wenn die Oberfläche in dp rechnet (Symbole zeichnet die Engine
  1:1 in ihrer Rastergröße, ohne Strecken)."
  (math.floor (+ 0.5 (* size (if (= (engine.ui-units) :dp) (engine.ui-scale) 1)))))

(fn add-handler [handler]
  "Meldet einen Händler an, der je Wurzel und Schritt die Ereignisliste liest."
  (table.insert handlers handler))

(fn watch [entry callbacks]
  (for [i 1 (length handlers)]
    (let [handler (. handlers i)]
      (handler entry callbacks))))

(fn add-root [name root routes]
  "Nimmt eine Wurzel mit dem Wächter der Grundelemente und der Fenster in die Wurzelliste auf."
  (widgets.set-watch :fenster watch)
  (widgets.add-root name root routes {:watches [:basic :fenster]}))

(fn store []
  "Zustand der Fenster und Dialoge in engine.state (F5)."
  (when (not engine.state.ui-widgets-window)
    (set engine.state.ui-widgets-window {:windows [] :dialogs [] :counter 0 :step -1}))
  engine.state.ui-widgets-window)

(fn next-prefix [kind]
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. kind "-" state.counter)))

(fn role-of [name]
  (or (engine.style-role (tostring name)) 0))

(fn rounded [value]
  (math.floor (+ 0.5 value)))

(fn unit-scale []
  (if (= (engine.ui-units) :dp) (engine.ui-scale) 1))

(fn rect-of [id]
  (engine.element-rect id))

(fn set-place [id x y w h]
  (engine.set-element-rect id x y w h))

(fn inside? [element root]
  "Ob element in der Wurzel root liegt (Kette der Eltern)."
  (var current element)
  (var belongs false)
  (for [_ 1 (engine.element-count) &until (or belongs (not current))]
    (if (= current root) (set belongs true) (set current (engine.element-parent current))))
  belongs)

(fn clamp [value low high]
  (math.min (math.max value low) high))

(fn shift-descendants [parent dx dy]
  "Verschiebt alle Elemente unter parent (ohne parent selbst) um dx/dy; freie Inhalte folgen so ihrem Fenster."
  (when (or (not= dx 0) (not= dy 0))
    ;; Der Teilbaum steht in der Vorordnung zusammenhängend hinter parent: erst parent suchen, dann bis zum ersten
    ;; Element außerhalb gehen. Bis dahin fragte jeder Zugschritt für jedes Element die ganze Elternkette ab.
    (let [count (engine.element-count)]
      (var start nil)
      (for [i 1 count &until start]
        (when (= (engine.element-at i) parent) (set start i)))
      (when start
        (var done false)
        (for [i (+ start 1) count &until done]
          (let [id (engine.element-at i)]
            (if (and id (inside? id parent))
                (let [(x y w h) (rect-of id)]
                  (set-place id (+ x dx) (+ y dy) w h))
                (set done true))))))))

(fn call [name callbacks entry result]
  (when name
    (let [callback (and callbacks (. callbacks name))]
      (when callback (callback entry result)))))

;; --- Fenster ---

;; Die Schemata von Fenster und Dialog stehen im reinen Katalog ui_widgets_catalog.fnl.

;; --- Kopfknöpfe: gemeinsam mit der eigenen Fensterleiste ---
;; Ein Kopfknopf ist ein Kasten der Rolle :button-flat (Größe :window-button) mit einem Symbol der Rolle :symbol
;; (:icon-size) darin, senkrecht mittig in der Kopfleiste (:title-height), rechts mit dem Innenabstand :padding. Der
;; Schließen-Knopf der Fenster und die Knöpfe einer eigenen Fensterleiste (etwa im Editor) nehmen dieselben
;; Funktionen, damit Maße und Farben aus denselben Rollen und Maßen kommen.

(fn title-button-rects [right top index]
  "Rechtecke des Kopfknopfs Nummer index (1: ganz rechts, 2 links daneben …) in einer Kopfleiste mit rechter Kante
  right und Oberkante top: Knopf und Symbol je als x y Breite Höhe (acht Werte). Nebeneinander liegen die Knöpfe mit
  :gap-small Abstand."
  (let [size (window-button)
        gap (metrics.get :gap-small)
        icon (metrics.get :icon-size)
        bx (- right (theme-inset) size (* (- (or index 1) 1) (+ size gap)))
        by (+ top (button-top))]
    (values bx by size size (+ bx gap) (+ by gap) icon icon)))

(fn place-title-button [button icon right top index]
  "Setzt Kopfknopf und Symbol nach title-button-rects."
  (let [(bx by bw bh ix iy iw ih) (title-button-rects right top index)]
    (set-place button bx by bw bh)
    (set-place icon ix iy iw ih)))

(fn title-button [options]
  "Ein Kopfknopf wie der Schließen-Knopf eines Fensters unter options.parent: Rolle :button-flat, Symbol
  options.symbol (Rolle :symbol, :icon-size). options.routes und options.on-click tragen den Rückrufnamen ein
  (ui.step: Rückruf current, Art, …; ein Klick ist die Art :click). Liefert {:root :icon}; Lage mit
  place-title-button."
  (let [opts (or options {})
        root (assert (engine.element :box opts.parent) "ui_widgets_window: Elementspeicher voll")
        icon (assert (engine.element :box root) "ui_widgets_window: Elementspeicher voll")]
    (engine.set-element-style root (role-of :button-flat))
    (engine.set-element-pointer root {:hit true})
    (engine.set-element-style icon (role-of :symbol))
    (engine.set-element-pointer icon {:ignore true})
    (let [visual (engine.element-visual icon)]
      (when (and visual opts.symbol) (engine.set-box-symbol visual opts.symbol (symbol-pixels (metrics.get :icon-size)))))
    (when (and opts.routes opts.on-click) (tset opts.routes root opts.on-click))
    {: root : icon :symbol opts.symbol}))

(fn set-title-symbol [button name]
  "Wechselt das Symbol eines Kopfknopfs (Maximieren gegen Wiederherstellen); nur bei geändertem Namen. button ist der
  Rückgabewert von title-button, button.symbol nennt das jetzige."
  (when (not= name button.symbol)
    (set button.symbol name)
    (let [visual (engine.element-visual button.icon)]
      (when visual (engine.set-box-symbol visual name (symbol-pixels (metrics.get :icon-size)))))))

(fn header-line-rect [x y w size]
  "Zeilenbox eines Titels der Größe size (Vorgabe :font-heading) in einer Kopfleiste ab x, y mit Breite w."
  (typo.line-rect x y w (header-height) (or size (metrics.get :font-heading))))

(fn place-parts [entry]
  "Setzt Fläche, Kopfleiste, Titel, Schließen, Inhalt und Eckgriff aus dem Rechteck des Fensters. Mit
  `set-see-through` deckt die Fläche nur den Kopf (die 3D-Ansicht im Inhalt bleibt sichtbar)."
  (let [(x y w h) (rect-of entry.root)
        head entry.header-height
        inset entry.inset]
    (when (and entry.background (engine.element? entry.background))
      (set-place entry.background x y w (if entry.see-through head h)))
    (set-place entry.header x y w head)
    ;; Der Modulbau setzt die Kopfleiste als freies Element; der Titel bekommt deshalb die Zeilenbox mittig im Kopf.
    (let [size (or (engine.element-font-size entry.title) (metrics.get :font-heading))
          (tx ty tw th) (typo.line-rect (+ x inset) y (- w (* 2 inset)) head size)]
      (set-place entry.title tx ty tw th))
    (place-title-button entry.close entry.close-icon (+ x w) y 1)
    (set-place entry.content (+ x inset) (+ y head) (math.max 1 (- w (* 2 inset)))
               (math.max 1 (- h head inset)))
    (set-place entry.resize (- (+ x w) (metrics.get :icon-size)) (- (+ y h) (metrics.get :icon-size)) (metrics.get :icon-size) (metrics.get :icon-size))))

(fn open [options]
  "Öffnet ein Fenster als eigene Wurzel. options:
    :area      Fläche der Wurzel [Breite Höhe] (Pflicht)
    :rect      Lage und Maße [x y Breite Höhe] (Vorgabe [40 40 320 200])
    :title     Titel der Kopfleiste
    :min-size  Mindestmaße [Breite Höhe]
    :resizable Eckgriff an oder aus (Vorgabe an)
    :closable  Schließen-Knopf an oder aus (Vorgabe an)
    :layer     Ebene der Wurzel 0 bis 7 (Vorgabe 5)
    :margin    Rand, den das Fenster freilässt: Zahl (rundum) oder [oben rechts unten links] (Vorgabe 0).
               Damit bleibt seine Kopfleiste immer erreichbar.
    :on-close  Rückrufname, wenn der Schließen-Knopf das Fenster schließt
    :on-move   Rückrufname nach jeder Bewegung (Eintrag, :move)
    :on-resize Rückrufname bei jeder Größenänderung (auch während des Zugs; er bekommt den Eintrag)
  Liefert den Eintrag; :content ist das freie Inhaltselement, :root die Wurzel."
  (let [opts (or options {})
        area (or opts.area [1280 720])
        (x0 y0 w0 h0) (table.unpack (or opts.rect [40 40 320 200]))
        min-size (or opts.min-size MIN-MIN)
        margin opts.margin
        (top right bottom left) (move.edges margin)
        ;; Mit Rand kommt ein Fenster schon beim Öffnen in den erreichbaren Bereich (gemerkte Lage, Kaskade);
        ;; ohne Rand gilt die gemerkte Lage unverändert.
        w0 (math.max 40 (if margin (math.min (math.max 40 w0) (math.max 40 (- (. area 1) left right))) w0))
        h0 (math.max 40 (if margin (math.min (math.max 40 h0) (math.max 40 (- (. area 2) top bottom))) h0))
        instance (widgets.build :window {:title (or opts.title "")} {:prefix (next-prefix :fenster)})
        root instance.root
        entry {:instance instance :root root :name instance.prefix :routes instance.routes
               :header (widgets.part instance :header) :title (widgets.part instance :title)
               :background (widgets.part instance :background)
               :close (widgets.part instance :close) :close-icon (widgets.part instance :close-icon)
               :content (widgets.part instance :content) :resize (widgets.part instance :resize)
               :area area :margin margin :min-width (math.max 40 (. min-size 1))
               :min-height (math.max 40 (. min-size 2))
               :header-height (header-height) :inset (theme-inset) :closed false :see-through false
               :resizable (not= opts.resizable false) :closable (not= opts.closable false)
               :on-close opts.on-close :on-move opts.on-move :on-resize opts.on-resize :callbacks nil
               :dragging false :resizing false :step -1}]
    (if margin
        (let [(x0 y0) (move.place x0 y0 w0 h0 (. area 1) (. area 2) margin)]
          (set-place root x0 y0 w0 h0))
        (set-place root x0 y0 (math.max 40 w0) (math.max 40 h0)))
    (place-parts entry)
    ;; Der Inhalt schneidet am Fensterrand ab; ein größerer Inhalt bleibt im Fenster.
    (engine.set-element-clip entry.content true)
    (let [visual (engine.element-visual entry.close-icon)]
      (when visual (engine.set-box-symbol visual "window-close" (symbol-pixels (metrics.get :icon-size)))))
    (when opts.layer (engine.set-element-layer root opts.layer))
    (engine.set-element-hidden entry.close (not entry.closable))
    (engine.set-element-hidden entry.resize (not entry.resizable))
    (table.insert (. (store) :windows) entry)
    (widgets.add-root entry.name root entry.routes {:watches [:basic :fenster]})
    entry))

(fn set-position [entry x y callbacks]
  "Setzt die Lage (geklemmt an die Fläche und ihren Rand) und verschiebt den freien Inhalt mit. Hat der Eintrag einen
  Rückruf :on-move, läuft er nach jeder Änderung (der Inhalt folgt in jedem Schritt eines Zugs)."
  (let [(old-x old-y w h) (rect-of entry.root)
        area entry.area
        ;; Dieselbe Klemmrechnung wie das ziehbare Popup (ui_widgets_move); der Rand hält die Kopfleiste im
        ;; erreichbaren Bereich (unter der Leiste des Hauptfensters, nicht im Rand des Systems).
        (new-x new-y) (move.place x y w h (. area 1) (. area 2) entry.margin)]
    (when (or (not= new-x old-x) (not= new-y old-y))
      (set-place entry.root new-x new-y w h)
      (place-parts entry)
      (shift-descendants entry.content (- new-x old-x) (- new-y old-y))
      (call entry.on-move callbacks entry :move))
    entry))

(fn set-size [entry width height callbacks]
  "Setzt die Größe (mindestens die Mindestmaße, höchstens die Fläche); der Inhalt bleibt oben links. Meldet jede
  Änderung über :on-resize, damit der Inhalt schon während eines Zugs am Griff folgt und nicht erst beim Loslassen.
  callbacks ist der Weg des Aufrufers; ohne ihn gilt der gemerkte (:callbacks aus dem Ereignis)."
  (let [(x y old-w old-h) (rect-of entry.root)
        (top right bottom left) (move.edges entry.margin)
        w (clamp width entry.min-width (math.max entry.min-width (- (. entry.area 1) x right)))
        h (clamp height entry.min-height (math.max entry.min-height (- (. entry.area 2) y bottom)))]
    (set-place entry.root x y w h)
    (place-parts entry)
    (when (or (not= w old-w) (not= h old-h))
      (call entry.on-resize (or callbacks entry.callbacks) entry :resize))
    entry))

(fn set-see-through [entry on]
  "Fläche nur hinter dem Kopf (on) oder hinter dem ganzen Fenster. Nötig für die 3D-Ansicht im Inhalt eines
  gelösten Szenenfensters: Die Engine zeichnet sie unter die Oberfläche, die volle Fensterfläche deckte sie sonst zu.
  Ohne Änderung tut es nichts."
  (when (not= (= on true) (= entry.see-through true))
    (set entry.see-through (= on true))
    (place-parts entry))
  entry)

(fn close [entry callbacks]
  "Schließt das Fenster: Die Wurzel verschwindet und fällt aus der Wurzelliste; der Fokus wird frei."
  (when (not entry.closed)
    (set entry.closed true)
    (set entry.dragging false)
    (set entry.resizing false)
    ((. (require :ui_text) :consume-typed))
    (engine.set-element-hidden entry.root true)
    (widgets.remove-root entry.name)
    (call entry.on-close callbacks entry :close))
  entry)

(fn reopen [entry]
  "Zeigt ein geschlossenes Fenster wieder; es kommt ans Ende der Wurzelliste (nach vorn)."
  (when entry.closed
    (set entry.closed false)
    (engine.set-element-hidden entry.root false)
    (widgets.add-root entry.name entry.root entry.routes {:watches [:basic :fenster]}))
  entry)

(fn remove [entry]
  "Entfernt ein Fenster samt Wurzel aus dem Speicher und aus dem Bestand. Ein laufender Zug endet dabei: Das Fenster
  kann mitten im Ziehen verschwinden (Dokument geschlossen, anderes Fenster vorn), und sein Zustand darf nicht
  weiterlaufen."
  (set entry.dragging false)
  (set entry.resizing false)
  (when (engine.element? entry.root) (engine.remove-element entry.root))
  (widgets.remove-root entry.name)
  (let [windows (. (store) :windows)]
    (for [i (length windows) 1 -1]
      (when (= (. windows i) entry) (table.remove windows i))))
  entry)

(fn raise [entry]
  "Holt das Fenster nach vorn (Wurzelliste ans Ende)."
  (when (and (not entry.closed) (engine.element? entry.root))
    (engine.raise-element entry.root))
  entry)

(fn window-handler [entry callbacks]
  "Ereignisse eines Fensters: nach vorn holen, Kopfleiste ziehen, Ecke ziehen, Schließen."
  (let [area entry.area
        _ (set entry.callbacks callbacks)]
    ;; Ein Loslassen kann ausbleiben: Der Zeiger war außerhalb des Fensters, ein anderes Fenster des Systems hatte
    ;; den Fang, oder das Fenster verschwand während des Zugs. Dann endet der Zug hier, statt am Fenster hängen zu
    ;; bleiben. Escape beendet ihn ebenfalls, ohne abzulegen.
    (when (and (or entry.dragging entry.resizing) (not (engine.mouse-down? :left)))
      (set entry.dragging false)
      (set entry.resizing false)
      (call entry.on-move callbacks entry :release))
    (for [index 1 (engine.ui-event-count)]
      (let [(kind target _related button x y dx dy _wx _wy key) (engine.ui-event index)]
        (when (and target (inside? target entry.root) (not entry.closed) (engine.element? entry.root))
          (if (= kind :press)
              (do
                (when (= button 1) (raise entry))
                (when (and (= button 1) (= target entry.header))
                  (set entry.dragging true)
                  (set entry.press-x x)
                  (set entry.press-y y)
                  (let [(rx ry _ _) (rect-of entry.root)]
                    (set entry.start-x rx)
                    (set entry.start-y ry)))
                (when (and (= button 1) (= target entry.resize) entry.resizable)
                  (set entry.resizing true)
                  (set entry.press-x x)
                  (set entry.press-y y)
                  (let [(_ _ rw rh) (rect-of entry.root)]
                    (set entry.start-w rw)
                    (set entry.start-h rh))))
              (= kind :drag-move)
              ;; dx/dy sind Pixel seit dem letzten Schritt; in Einheiten der Oberfläche umgerechnet.
              (let [scale (unit-scale)
                    ax (/ dx scale)
                    ay (/ dy scale)]
                (if entry.dragging
                    (let [(rx ry _ _) (rect-of entry.root)]
                      (when (= (type rx) :number) (set-position entry (+ rx ax) (+ ry ay) callbacks)))
                    (when entry.resizing
                      (let [(_ _ rw rh) (rect-of entry.root)]
                        (when (= (type rw) :number) (set-size entry (+ rw ax) (+ rh ay) callbacks))))))
              (= kind :release)
              (when (= button 1)
                ;; Das Loslassen meldet den letzten Stand (Ablegen auf dem Reiterband).
                (when entry.dragging (call entry.on-move callbacks entry :release))
                (when entry.resizing (call entry.on-resize callbacks entry :release))
                (set entry.dragging false)
                (set entry.resizing false))
              (= kind :drag-end)
              (do
                (when entry.dragging (call entry.on-move callbacks entry :release))
                (when entry.resizing (call entry.on-resize callbacks entry :release))
                (set entry.dragging false) (set entry.resizing false))
              (= kind :click)
              (when (and (= button 1) (= target entry.close))
                (close entry callbacks)
                (set entry.dragging false)
                (set entry.resizing false))
              ;; Escape und ein Abbruch des Zeigerkerns (Element entfernt, modale Sperre kam dazwischen) beenden einen
              ;; begonnenen Zug; sonst bliebe der Fang am Fenster hängen. :cancel hängt das Fenster nicht an, das tut
              ;; nur :release.
              (or (= kind :cancel) (= kind :key))
              (if (or (= kind :cancel) (= key KEY-ESCAPE))
                  (when (or entry.dragging entry.resizing)
                    (let [was-drag entry.dragging]
                      (set entry.dragging false)
                      (set entry.resizing false)
                      (if was-drag
                          (call entry.on-move callbacks entry :cancel)
                          (call entry.on-resize callbacks entry :cancel))))
                  (when (and (= target entry.close) (or (= key KEY-SPACE) (= key KEY-RETURN)))
                    (close entry callbacks)))
              nil)))))
  entry)

(fn cancel-drags [windows callbacks]
  "Beendet jeden begonnenen Zug ohne abzulegen (Escape, Verlust des Loslassens). Der Zug gehört dem Fenster, nicht dem
  Fokusziel; deshalb sucht ihn der Wächter selbst."
  (each [_ window (ipairs windows)]
    (when (and window (or window.dragging window.resizing))
      (let [was-drag window.dragging]
        (set window.dragging false)
        (set window.resizing false)
        (if was-drag
            (call window.on-move callbacks window :cancel)
            (call window.on-resize callbacks window :cancel))))))

(fn windows-handler [_entry callbacks]
  "Führt die Fenster einmal je Schritt über die Ereignisliste (die Wächter laufen je Wurzel). Rückwärts: Ein
  Schließen im Rückruf (Andocken, `window.remove`) nimmt den Eintrag aus der Liste; vorwärts liefe die Schleife dann
  über einen leeren Platz, und `update` bliebe mit „attempt to index local 'window' (a nil value)“ stehen."
  (let [state (store)
        step (engine.raw.engine_step_number)]
    (when (not= state.step step)
      (set state.step step)
      (let [windows state.windows]
        ;; Escape und ein verlorenes Loslassen beenden einen Zug, ehe die Ereignisse gelesen werden.
        (when (engine.key-pressed? :escape) (cancel-drags windows callbacks))
        (for [i (length windows) 1 -1]
          (let [window (. windows i)]
            (when (and window (not window.closed) (engine.element? window.root))
              (window-handler window callbacks)))))))
  nil)

(add-handler windows-handler)

;; --- Dialog ---
;; Die Größe folgt dem Inhalt (Titel, Meldung, Knopfzeile) mit Mindest- und Höchstbreite; alle Knöpfe stehen in einer
;; Zeile unten, rechtsbündig, der Hauptknopf ganz rechts, ausdrücklich linke (etwa „Verwerfen“) am linken Rand
;; derselben Zeile. Knopfbreiten kommen aus der gemessenen Beschriftung. Der Dialog bleibt mittig und im Fenster;
;; ändert sich die Fläche, rechnet der Schritt ihn neu. Der Aufbau steht hier und nicht im Katalog, weil die Knöpfe
;; Zahl und Text aus den Angaben nehmen und das Panel frei (nicht vom nativen Layout) gesetzt wird.

(fn text-pixels [text size font]
  (if (= (or text "") "") 0 (or (engine.text-width text size font) 0)))

(fn split-words [line]
  (let [words []]
    (each [word (string.gmatch line "%S+")] (table.insert words word))
    words))

(fn wrapped-line-count [line width size font]
  "Zahl der Zeilen, die ein Absatz im nativen Umbruch braucht (an Leerraum; ein zu langes Wort bleibt eine Zeile)."
  (let [words (split-words line)]
    (if (= (length words) 0)
        1
        (let [space (text-pixels " " size font)]
          (var lines 1)
          (var current 0)
          (each [_ word (ipairs words)]
            (let [w (text-pixels word size font)
                  gap (if (> current 0) space 0)]
              (if (and (> current 0) (> (+ current gap w) width))
                  (do (set lines (+ lines 1)) (set current w))
                  (set current (+ current gap w)))))
          lines))))

(fn message-line-count [text width size font]
  (var lines 0)
  (let [full (.. (or text "") "\n")]
    (each [line (string.gmatch full "([^\n]*)\n")]
      (set lines (+ lines (wrapped-line-count line width size font)))))
  (math.max 1 lines))

(fn dialog-button-width [button size font]
  (let [text (or button.text "")
        wanted (+ (text-pixels text size font) (* 4 (metrics.get :padding)))]
    (math.max (math.ceil (* 6 size)) wanted)))

(fn dialog-button-list [opts]
  "Knöpfe des Dialogs: ausdrückliche :buttons oder aus :accept/:cancel (leerer Text blendet den Knopf aus)."
  (let [list []]
    (if opts.buttons
        (each [_ button (ipairs opts.buttons)] (table.insert list button))
        (do
          (let [cancel (or opts.cancel (t :w.common.cancel))
                accept (or opts.accept (t :w.common.ok))]
            (when (> (length cancel) 0)
              (table.insert list {:id :cancel :text cancel :kind :normal}))
            (when (> (length accept) 0)
              (table.insert list {:id :accept :text accept :kind :primary})))))
    list))

(fn dialog-primary [entry]
  "Der Hauptknopf: ausdrücklich :primary, sonst der letzte nicht linke Knopf."
  (var found nil)
  (each [_ button (ipairs entry.buttons)]
    (when (not= button.kind :normal) (set found button))
    (when (= button.kind :primary) (set found button)))
  (or found (. entry.buttons (length entry.buttons))))

(fn dialog-set-enabled [entry id on]
  "Sperrt einen Knopf des Dialogs oder gibt ihn frei (Zustand „gesperrt“ des
  Themas an Fläche und Beschriftung). Ein gesperrter Knopf löst weder per Klick noch per Eingabe aus, wie in Godot
  und Unity „OK“ bei leerem Namen. Ohne Aufruf ist jeder Knopf scharf."
  (each [_ button (ipairs entry.buttons)]
    (when (= button.id id)
      (set button.disabled (not on))
      (when (engine.element? button.box)
        (engine.set-element-pointer button.box {:hit true :disabled (not on)}))
      (when (and button.label (engine.element? button.label))
        (engine.set-element-pointer button.label {:ignore true :disabled (not on)}))))
  entry)

(fn dialog-cancel-id [entry]
  (var found nil)
  (each [_ button (ipairs entry.buttons)]
    (when (or (= button.id :cancel) (= button.kind :cancel)) (set found button.id)))
  (or found :cancel))

(fn dialog-close [entry callbacks result]
  "Schließt den Dialog, fällt aus der Wurzelliste und meldet die Kennung des gewählten Knopfs."
  (when (not entry.closed)
    (set entry.closed true)
    ;; Die Taste, die den Dialog schließt (Eingabe, Escape), erreicht kein Feld darunter.
    ((. (require :ui_text) :consume-typed))
    (engine.set-element-hidden entry.root true)
    (widgets.remove-root entry.name)
    (if entry.on-button
        (call entry.on-button callbacks entry result)
        (if (= result :accept)
            (call entry.on-accept callbacks entry result)
            (call entry.on-cancel callbacks entry result))))
  entry)

(fn dialog-fits [value low high]
  (math.max 1 (math.min value (math.max low high))))

(fn content-height [entry]
  "Höhe des Inhalts unter der Meldung: :content-height in dp (etwa ein Feld in Feldhöhe) oder :content-rows
  Zeilen des Themas."
  (if entry.content-height entry.content-height
      (> entry.content-rows 0) (* entry.content-rows (metrics.get :row-height))
      0))

(fn dialog-geometry [entry]
  "Rechnet Lage, Größe und Knopfbreiten aus Inhalt und Fläche. Kein Setzen von Elementen."
  (let [(area-w area-h) (table.unpack entry.used-area)
        inset (theme-inset)
        gap (metrics.get :gap)
        header (header-height)
        button-h (metrics.get :dialog-button-height)
        size entry.size
        font entry.font
        margin inset
        title-w (text-pixels entry.title-text entry.title-size font)
        widths []
        innermost (math.max 1 (- area-w (* 2 margin)))
        min-width (math.min innermost (or entry.min-width (math.ceil (* 28 size))))
        max-width (math.min innermost (or entry.max-width (math.ceil (* 64 size))))
        buttons-w (+ (* 2 inset) (* gap (math.max 0 (- (length entry.buttons) 1))))
        base-width (math.max min-width (+ title-w (* 2 inset)) buttons-w
                             (or entry.wanted-width 0))
        width (dialog-fits (if (> base-width max-width) max-width base-width) 1 max-width)
        inner (math.max 1 (- width (* 2 inset)))
        message-h (if entry.message
                      (math.ceil (* (message-line-count entry.message inner size font)
                                    (math.ceil (* size 1.35))))
                      0)
        content-h (content-height entry)
        content-h (+ content-h (if (and entry.message (> content-h 0)) gap 0))
        ;; Mit :content-height ist der Körper genau so hoch wie Meldung und Inhalt (ohne leere Zeile vor den
        ;; Knöpfen); sonst mindestens drei Zeilen.
        body-min (if entry.content-height
                     (+ message-h content-h)
                     (math.max message-h content-h (* 3 (metrics.get :row-height))))
        wanted-height (+ header gap body-min gap button-h (* 2 inset))
        max-height (math.max 1 (- area-h (* 2 margin)))
        height (dialog-fits (math.max wanted-height (or entry.wanted-height 0)) 1 max-height)
        x (dialog-fits (or entry.wanted-x (rounded (/ (- area-w width) 2)))
                       margin (math.max margin (- area-w width margin)))
        y (dialog-fits (or entry.wanted-y (rounded (/ (- area-h height) 2)))
                       margin (math.max margin (- area-h height margin)))
        button-y (+ y height (- inset) (- button-h))
        body-y (+ y header gap)
        body-h (math.max 1 (- button-y gap body-y))]
    ;; Knopfbreiten: erst die gemessene Breite, bei zu wenig Platz gleichmäßig schrumpfen (keine Überlappung).
    (var total 0)
    (each [_ button (ipairs entry.buttons)]
      (table.insert widths (dialog-button-width button size font)))
    (each [_ w (ipairs widths)] (set total (+ total w)))
    (set total (+ total (* gap (math.max 0 (- (length entry.buttons) 1)))))
    (when (> total inner)
      (let [count (math.max 1 (length entry.buttons))
            share (math.floor (/ (math.max 0 (- inner (* gap (- count 1)))) count))]
        (for [i 1 (length widths)] (tset widths i (math.max 1 share)))))
    {:x x :y y :width width :height height :inset inset :gap gap :header header :button-h button-h
     :button-y button-y :body-y body-y :body-h body-h :inner inner :message-h message-h
     :widths widths :content-h content-h}))

(fn dialog-place-buttons [entry geometry]
  "Setzt die Knopfzeile: ausdrücklich linke Knöpfe am linken Rand, die übrigen rechtsbündig, Hauptknopf rechts.
  Reicht der Platz nicht, sind die Breiten in dialog-geometry bereits gleichmäßig geschrumpft; die Zeile bleibt
  dann lückenlos und ohne Überlappung."
  (let [x (. geometry :x)
        width (. geometry :width)
        inset (. geometry :inset)
        gap (. geometry :gap)
        button-h (. geometry :button-h)
        row-y (. geometry :button-y)
        widths (. geometry :widths)]
    (var left-x (+ x inset))
    (var right-x (- (+ x width) inset))
    (for [i (length entry.buttons) 1 -1]
      (let [button (. entry.buttons i)
            button-w (. widths i)]
        (if button.left
            (do
              (set-place button.box left-x row-y button-w button-h)
              (set-place button.label left-x row-y button-w button-h)
              (set left-x (+ left-x button-w gap)))
            (do
              (set right-x (- right-x button-w))
              (set-place button.box right-x row-y button-w button-h)
              (set-place button.label right-x row-y button-w button-h)
              (set right-x (- right-x gap)))))))
  entry)

(fn dialog-place-content [entry geometry]
  "Setzt Kopf, Titel, Meldung und Körper; der Aufrufer setzt seinen Inhalt in :content-rect. Ist der Inhalt höher als
  der Körper, wird dieser ein Rollbereich und die schmale Leiste erscheint."
  (let [x (. geometry :x)
        y (. geometry :y)
        width (. geometry :width)
        height (. geometry :height)
        inset (. geometry :inset)
        header (. geometry :header)
        gap (metrics.get :gap)
        line (math.ceil (* entry.size 1.35))
        bar (metrics.get :scrollbar-width)
        inner (. geometry :inner)
        body-h (. geometry :body-h)
        message (or entry.message "")
        message-h0 (if entry.message (math.ceil (* (message-line-count message inner entry.size entry.font) line)) 0)
        content-h (content-height entry)
        total0 (+ message-h0 content-h (if (and (> message-h0 0) (> content-h 0)) gap 0))
        overflow (> total0 body-h)
        body-w (math.max 1 (- inner (if overflow bar 0)))
        message-h (if entry.message
                      (math.ceil (* (message-line-count message body-w entry.size entry.font) line))
                      0)
        total (+ message-h content-h (if (and (> message-h 0) (> content-h 0)) gap 0))
        (area-w area-h) (table.unpack entry.used-area)]
    (set-place entry.root 0 0 area-w area-h)
    (set-place entry.backdrop 0 0 area-w area-h)
    (set-place entry.panel x y width height)
    (set-place entry.header x y width header)
    (let [(tx ty tw th) (typo.line-rect (+ x inset) y (- width (* 2 inset)) header entry.title-size)]
      (set-place entry.title tx ty tw th))
    (set-place entry.viewport (+ x inset) (. geometry :body-y) body-w body-h)
    (engine.set-element-layout entry.viewport (if overflow :scroll :free))
    (engine.set-element-pointer entry.viewport {:hit true :wheel true})
    (engine.set-element-min-size entry.body body-w (math.max body-h total))
    (set-place entry.body (+ x inset) (. geometry :body-y) body-w (math.max body-h total))
    (when entry.message-label
      (set-place entry.message-label (+ x inset) (. geometry :body-y) body-w (math.max 1 message-h)))
    (let [rest (- body-h message-h (if (> message-h 0) gap 0))]
      (set entry.content-rect [(+ x inset)
                               (+ (. geometry :body-y) message-h (if (> message-h 0) gap 0))
                               body-w (math.max 1 rest)])))
  entry)

(fn dialog-position [entry]
  "Rechnet den Dialog neu (Öffnen und geänderte Fläche). Verschiebt der Fensterwechsel den Inhalt nur, wandert
  der freie Inhalt des Körpers mit; bei anderer Größe bleibt er stehen und wird gekappt."
  (let [(old-x old-y old-w old-h) (table.unpack (or entry.panel-rect [0 0 0 0]))
        geometry (dialog-geometry entry)]
    ;; Erst den freien Inhalt des Körpers mitnehmen (die Meldung setzt dialog-place-content danach neu).
    (when (and (> old-w 0) (= old-w (. geometry :width)) (= old-h (. geometry :height))
               (or (not= old-x (. geometry :x)) (not= old-y (. geometry :y))))
      (shift-descendants entry.body (- (. geometry :x) old-x) (- (. geometry :y) old-y)))
    (dialog-place-content entry geometry)
    (dialog-place-buttons entry geometry)
    (set entry.panel-rect [(. geometry :x) (. geometry :y) (. geometry :width) (. geometry :height)])
    (set entry.placed-area [(. entry.used-area 1) (. entry.used-area 2)]))
  entry)

(fn dialog-surface []
  "Maße der Fläche, auf der ein Dialog liegt: die Oberfläche in dp; nil, solange keine bekannt ist."
  (let [w (engine.ui-width)
        h (engine.ui-height)]
    (when (and w h (> w 0) (> h 0)) (values w h))))

(fn dialog-area [dialog]
  "Fläche, an die der Dialog in diesem Schritt grenzt: Hat er beim Öffnen die ganze Oberfläche bekommen, folgt er
  ihr bei jedem Größenwechsel, bis der Aufrufer seine Tabelle :area fortschreibt; sonst gilt diese Tabelle, aber nie
  größer als die Oberfläche. Sonst lägen nach dem Verkleinern des Fensters seine Knöpfe außerhalb."
  (let [(caller-w caller-h) (table.unpack dialog.area)
        (opened-w opened-h) (table.unpack dialog.opened-area)
        (surface-w surface-h) (dialog-surface)]
    (if (not surface-w) (values caller-w caller-h)
        ;; Hat der Aufrufer seine Tabelle fortgeschrieben, gilt sie (geklemmt); sonst folgt er der Oberfläche.
        (and dialog.follow-surface (= caller-w opened-w) (= caller-h opened-h)) (values surface-w surface-h)
        (values (math.min caller-w surface-w) (math.min caller-h surface-h)))))

(fn dialog-open [options]
  "Öffnet einen modalen Dialog. options:
    :area         Fläche der Wurzel [Breite Höhe] (Pflicht; eine Tabelle, die der Aufrufer bei Größenwechsel
                  fortschreiben darf). Ist sie beim Öffnen so groß wie die Oberfläche, folgt der Dialog der
                  Oberfläche bei jedem Größenwechsel selbst; nie ist er größer als sie.
    :rect         gewünschte Lage und Maße [x y Breite Höhe] (Vorgabe mittig, Größe aus dem Inhalt)
    :width :min-width :max-width   gewünschte, kleinste und größte Breite (Vorgabe aus der Schriftgröße)
    :height       gewünschte Höhe (Vorgabe aus dem Inhalt)
    :title        Titel der Kopfleiste
    :message      Text im Körper (umbrechend)
    :content-rows Höhe für Inhalt, den der Aufrufer danach in :body setzt (Zeilen des Themas)
    :content-height  dasselbe in dp; dann ist der Körper genau Meldung plus Inhalt hoch, ohne Mindestzeilen
    :message-role Rolle der Meldung (Vorgabe :body; :dim für die Beschriftung über einem Feld)
    :buttons      Liste {:id :text :kind (:primary/:normal/:cancel) :left true}; sonst :accept/:cancel
    :accept :cancel  Beschriftungen der beiden Standardknöpfe (leer blendet aus)
    :on-button    Rückrufname (Eintrag, Kennung des Knopfs)
    :on-accept :on-cancel  Rückrufnamen der beiden Standardknöpfe
    :font :size   Schrift des Inhalts (Vorgabe der Rolle)
  Escape nimmt Abbrechen, Eingabe den Hauptknopf (auf Abbrechen: Abbrechen); ein Klick auf den Hintergrund tut
  nichts. Liefert den Eintrag; :body ist das freie Innenfeld, :content-rect der Platz unter der Meldung."
  (let [opts (or options {})
        area (or opts.area [1280 720])
        prefix (next-prefix :dialog)
        ids {}
        size (or opts.size (metrics.get :font-body))
        font opts.font
        title-size (or opts.title-size (metrics.get :font-heading))
        buttons (dialog-button-list opts)
        root-id (.. prefix ".root")
        root (ui.build-under
              [:free {:id root-id :owner :window :layer 7 :rect [0 0 (. area 1) (. area 2)]}
               [:box {:id (.. prefix ".backdrop") :color [0 0 0 (metrics.get :scrim-alpha)] :pointer {:modal true :hit true}}
                [:box {:id (.. prefix ".panel") :style :window :focusable true :focus-scope true :clip true}
                 [:box {:id (.. prefix ".header") :style :headerbar :pointer {:ignore true}}
                  [:text {:id (.. prefix ".title") :style :heading :pointer {:ignore true}}]]
                 ;; Der Körper sitzt in einem eigenen Rollbereich; die Leiste erscheint nur bei Überlauf.
                 [:box {:id (.. prefix ".rollen") :color [0 0 0 0] :pointer {:hit true :wheel true}}
                  [:free {:id (.. prefix ".body") :clip true}]]]]]
              {:ids ids})
        entry {:root root :name prefix :routes {:shortcuts {} :edits {}}
               :backdrop (. ids (.. prefix ".backdrop")) :panel (. ids (.. prefix ".panel"))
               :header (. ids (.. prefix ".header")) :title (. ids (.. prefix ".title"))
               :viewport (. ids (.. prefix ".rollen"))
               :body (. ids (.. prefix ".body"))
               :area area :opened-area [(. area 1) (. area 2)] :used-area [(. area 1) (. area 2)]
               :follow-surface (let [(w h) (dialog-surface)] (and (= w (. area 1)) (= h (. area 2))))
               :closed false :font font :size size :title-size title-size
               :title-text (or opts.title "") :message opts.message
               :content-rows (or opts.content-rows 0) :content-height opts.content-height
               :message-role (or opts.message-role :body)
               :buttons [] :on-button opts.on-button
               :on-accept opts.on-accept :on-cancel opts.on-cancel
               :wanted-width (or opts.width (and opts.rect (. opts.rect 3)))
               :wanted-height (or opts.height (and opts.rect (. opts.rect 4)))
               :wanted-x (and opts.rect (. opts.rect 1))
               :wanted-y (and opts.rect (. opts.rect 2))
               :min-width opts.min-width :max-width opts.max-width
               :panel-rect [0 0 0 0] :placed-area nil}]
    (engine.set-element-text entry.title entry.title-text)
    (when entry.message
      (set entry.message-label
           (ui.build-under [:text {:id (.. prefix ".message") :style entry.message-role :wrap true
                                    :pointer {:ignore true} :font font :size size}]
                            {:parent entry.body :ids ids}))
      (engine.set-element-text entry.message-label entry.message))
    (each [_ button (ipairs buttons)]
      (let [kind (or button.kind :normal)
            role (if (= kind :primary) :button-primary :button)
            box-id (.. prefix ".knopf-" (length entry.buttons))
            label-id (.. prefix ".knopf-text-" (length entry.buttons))
            box (ui.build-under
                 [:box {:id box-id :style role :layout :stack :align :center
                        :pointer {:hit true} :focusable true}
                  [:text {:id label-id :style role :padding 0 :text (or button.text "")
                          :pointer {:ignore true} :align-x :center :align-y :center}]]
                 {:parent entry.panel :ids ids})]
        (table.insert entry.buttons {:id (or button.id (if (= kind :primary) :accept :cancel))
                                     :text (or button.text "") :kind kind
                                     :left (= button.left true)
                                     :box box :label (. ids label-id)})))
    (let [(area-w area-h) (dialog-area entry)] (set entry.used-area [area-w area-h]))
    (dialog-position entry)
    (set entry.scroll (scrollbar.attach {:target entry.viewport :parent entry.panel}))
    (table.insert (. (store) :dialogs) entry)
    (widgets.add-root entry.name entry.root entry.routes {:watches [:basic :fenster]})
    (let [primary (dialog-primary entry)]
      (when primary (engine.focus-element primary.box)))
    entry))

(fn dialog-cancel-box [entry]
  (var found nil)
  (each [_ button (ipairs entry.buttons) &until found]
    (when (or (= button.id :cancel) (= button.kind :cancel)) (set found button.box)))
  (or found (and (. entry.buttons (length entry.buttons))
                 (. (. entry.buttons (length entry.buttons)) :box))))

(fn dialog-handler [entry callbacks]
  "Ereignisse eines Dialogs: Klick auf einen Knopf, Escape (Abbrechen), Eingabe (Hauptknopf), Leertaste (Fokus)."
  (let [primary (dialog-primary entry)
        cancel-id (dialog-cancel-id entry)
        focused (engine.focused-element)
        cancel-box (dialog-cancel-box entry)]
    (for [index 1 (engine.ui-event-count)]
      (let [(kind target _related button _x _y _dx _dy _wx _wy key _mods) (engine.ui-event index)]
        (when (and target (inside? target entry.root) (not entry.closed))
          (if (= kind :click)
              (when (= button 1)
                (var hit nil)
                (each [_ choice (ipairs entry.buttons) &until hit]
                  (when (= target choice.box) (set hit choice)))
                (when (and hit (not hit.disabled)) (dialog-close entry callbacks hit.id)))
              (= kind :key)
              (if (= key KEY-ESCAPE)
                  (dialog-close entry callbacks cancel-id)
                  (if (= key KEY-RETURN)
                      (if (and (not= focused nil) (= focused cancel-box))
                          (dialog-close entry callbacks cancel-id)
                          (when (and primary (not primary.disabled)) (dialog-close entry callbacks primary.id)))
                      (when (= key KEY-SPACE)
                        (var hit nil)
                        (each [_ choice (ipairs entry.buttons) &until hit]
                          (when (or (= focused choice.box) (= target choice.box)) (set hit choice)))
                        (when (and hit (not hit.disabled)) (dialog-close entry callbacks hit.id)))))
              nil)))))
  entry)

(fn dialogs-handler [_entry callbacks]
  "Führt die Dialoge einmal je Schritt über die Ereignisliste (eigene Schrittnummer neben den Fenstern). Ändert
  sich die Fläche, rechnet der Dialog Lage und Größe neu."
  (let [state (store)
        step (engine.raw.engine_step_number)]
    (when (not= state.dialog-step step)
      (set state.dialog-step step)
      (let [dialogs state.dialogs]
        (for [i 1 (length dialogs)]
          (let [dialog (. dialogs i)]
            (when (and (not dialog.closed) (engine.element? dialog.root))
              (let [(area-w area-h) (dialog-area dialog)
                    (placed-w placed-h) (table.unpack (or dialog.placed-area [0 0]))]
                (when (or (not= area-w placed-w) (not= area-h placed-h))
                  (set dialog.used-area [area-w area-h])
                  (dialog-position dialog)))
              (dialog-handler dialog callbacks)))))))
  nil)

(add-handler dialogs-handler)

(fn dialog-remove [entry]
  "Entfernt den geschlossenen Dialog samt Wurzel aus dem Speicher."
  (when (engine.element? entry.root) (engine.remove-element entry.root))
  (widgets.remove-root entry.name)
  (let [dialogs (. (store) :dialogs)]
    (for [i (length dialogs) 1 -1]
      (when (= (. dialogs i) entry) (table.remove dialogs i))))
  entry)

;; --- Bereich/Karte ---

(fn area [options]
  "Bereich/Karte: Fläche mit Rolle (:window, :panel, :card oder :headerbar), optionalem Titel und Innenabstand.
  :rect [x y Breite Höhe] und :parent sind Pflicht. Der Inhalt wird frei unter :root platziert; der Titel steht
  innerhalb des Innenabstands, der Inhalt darunter."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 200 120]))
        prefix (next-prefix :bereich)
        root-id (.. prefix ".root")
        ids {}
        description [:box {:id root-id :rect [x y w h] :style (or opts.role :card)}]
        root (ui.build-under description {:parent opts.parent :ids ids})
        inset (or opts.padding (metrics.get :padding))
        entry {:root root :prefix prefix :ids ids :role (or opts.role :card) :inset inset}]
    (engine.set-element-clip root true)
    (when (> (length (or opts.title "")) 0)
      (let [title-size (or opts.title-height (metrics.get :title-height))
            ;; Ein eigenes Kopfband (Stapel) führt den Titel; die Zeile liegt darin senkrecht mittig.
            header-band (engine.element :free root)
            text (engine.element :text header-band)]
        (engine.set-element-layout header-band :stack)
        (engine.set-element-rect header-band (+ x inset) (+ y inset) (math.max 1 (- w (* 2 inset))) title-size)
        (engine.set-element-style text (role-of (or opts.title-role :heading)))
        (engine.set-element-text text opts.title)
        (engine.set-element-align text :start :center)
        (set entry.title text)
        (set entry.title-band header-band)
        (set entry.title-height title-size)))
    entry))

;; Nach F5 lädt das Skript neu, ohne init erneut zu rufen; der Wächter muss deshalb schon beim Laden stehen.
(widgets.set-watch :fenster watch)

{: add-root : add-handler : watch : store : next-prefix : role-of : rounded : inside? : clamp
 : header-height : title-button : set-title-symbol : title-button-rects : place-title-button : header-line-rect
 : shift-descendants : call
 : open : set-position : set-size : close : reopen : remove : raise : set-see-through
 : dialog-open : dialog-close : dialog-set-enabled : dialog-remove
 : area}
