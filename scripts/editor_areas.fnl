;; Bereiche des Editor-Rahmens aus- und einblenden. Ein ausgeblendeter Bereich fällt samt Teiler aus dem
;; Layout; die Nachbarn füllen die Fläche, die eingeblendete Größe steht weiter in den Teilerlagen. Die Statuszeile
;; ist ein Anker der Wurzelspalte; schwebende Fenster (gelöste Reiter) sind eigene Wurzeln. Der untere
;; Bereich trägt die Reiter Projekt und Konsole; geschlossen bleibt seine Reiterleiste stehen.
;;
;;   (local areas (require :editor_areas))
;;   (areas.visible? f.settings :inspector)
;;   (areas.apply f)                                  ; nach dem Setzen der Teilerlagen
;;   (areas.toggle f :inspector "Inspektor" ctx)      ; ctx: :apply-layout :save-settings :message :touched :callbacks
;;
;; Der Rahmen hält die Funktionen in `areas-context`; das Modul kennt nur die Engine und den Teilerbaustein.
(local engine (require :engine))
(local {: t} (require :lang))
(local layout (require :ui_widgets_window_layout))
(local metrics (require :ui_metrics))
(local frame (require :editor_frame))
(local panes (require :editor_panes))
(local rect-source (require :ui_widgets_rect))

(fn visible? [settings name]
  "Ob ein Bereich sichtbar ist (Vorgabe an)."
  (not= false (. (or settings {}) :panes name)))

;; Vorwärtsverweis: `apply` fragt, ob die Textvorschau offen ist (die Abfrage steht weiter unten).
(var pane-open? nil)

(fn set-pane-mode [f key first-on second-on extent]
  "Blendet die beiden Flächen eines Teilers und den Griff; bei nur einer sichtbaren Fläche wächst sie in den freien
  Platz, bei zwei gilt die gespeicherte Lage."
  (let [entry (. f.splitters key)]
    (engine.set-element-hidden entry.first (not first-on))
    (engine.set-element-hidden entry.second (not second-on))
    ;; Linie und Trefferzone verschwinden mit dem Teiler; die Linie gibt ihren Platz im Fluss frei.
    (engine.set-element-hidden entry.gap (not (and first-on second-on)))
    (engine.set-element-hidden entry.divider (not (and first-on second-on)))
    (if (and first-on second-on)
        (do (engine.set-element-grow entry.first 0)
            (engine.set-element-grow entry.second 1)
            (layout.set-native-position entry (. f.area key :position) extent))
        (if first-on
            (do (engine.set-element-grow entry.first 1)
                (engine.set-element-size entry.first -1 -1))
            (when second-on
              (engine.set-element-grow entry.second 1)
              (engine.set-element-size entry.second -1 -1)))))
  f)

(fn apply [f]
  "Setzt die Sichtbarkeit aller Bereiche aus f.settings.panes. Sind beide Flächen eines Teilers fort, fällt auch
  sein Wurzelelement aus dem Layout. Ohne Ansicht wird das 3D-Rechteck auf null gesetzt (es hängt nicht am Element).
  Der untere Bereich bleibt mit seiner Reiterleiste stehen, auch wenn er zu ist."
  (let [content-h (. f.area :content 4)
        width f.area.width
        tree (visible? f.settings :sidebar)
        bottom (visible? f.settings :bottom)
        view (visible? f.settings :view)
        inspector (visible? f.settings :inspector)
        ;; Die zweite Fläche des Seitenteilers trägt nur die Textvorschau und erscheint nur, solange sie offen ist; sonst füllt der Inspektor die rechte Spalte.
        ;; Beim Öffnen steht der Bereich schon, bevor der Eintrag gebaut ist; `pane-open?` prüft dagegen den Eintrag
        ;; (für das Nachsetzen seiner Größe).
        preview (and f.pane-open true)
        side-on (or inspector preview)]
    (set f.console-open (and bottom (= f.settings.bottom-tab :console)))
    (set-pane-mode f :side inspector preview (. f.area :right :rect 4))
    ;; Die Mitte (Ansicht über dem unteren Bereich) bleibt immer stehen, weil die
    ;; Reiterleiste des unteren Bereichs nie verschwindet; die Seitenleiste reicht über die volle Höhe.
    (set-pane-mode f :right true side-on (or f.area.right-extent (. f.area :right :rect 3)))
    ;; Beide Flächen bleiben stehen: Die zweite ist bei geschlossenem Bereich nur die Reiterleiste (frame.layout
    ;; kürzt sie auf BOTTOM-COLLAPSED), damit ein Klick auf einen Reiter ihn wieder öffnet. Ihr Mindestmaß gilt nur offen;
    ;; sonst hielte es die geschlossene Fläche auf 120 dp und die Reiterleiste bliebe ein leerer Streifen.
    ;; Die Ansicht hält ihre 220 dp, solange das Fenster sie hergibt; im kleinsten Fenster (360 dp hoch,
    ;; frame.WINDOW-MINIMUM) gibt sie bis auf den Rest über dem unteren Bereich nach, statt den Rahmen über
    ;; die Statuszeile hinauszuschieben.
    (when (. f.splitters :bottom)
      (let [entry (. f.splitters :bottom)
            min-second (if bottom (. (. frame.minimums :bottom) 2) frame.BOTTOM-COLLAPSED)
            min-first (math.max 0 (math.min (. (. frame.minimums :bottom) 1) (- content-h frame.DIVIDER min-second)))]
        (set entry.min-first min-first)
        (set entry.min-second min-second)
        (engine.set-element-min-size entry.first 0 min-first)
        (engine.set-element-min-size entry.second 0 min-second)))
    ;; Ablenkungsfreier Modus (editor_distraction_free): Der untere Bereich fällt samt Reiterleiste fort.
    (set-pane-mode f :bottom view (not f.settings.distraction-free) content-h)
    (set-pane-mode f :main tree true width)
    (engine.set-element-hidden (. f.splitters :side :root) (not side-on))
    (engine.set-element-hidden (. f.splitters :main :first) (not tree))
    (engine.set-element-hidden (. f.ids "status-bar") (not (visible? f.settings :status-bar)))
    (when (not view) (engine.set-viewport 0 0 0 0))
    true))

(fn set-pane [f name on label ctx]
  "Setzt die Sichtbarkeit eines Bereichs, legt neu aus und schreibt die Einstellungen."
  (tset f.settings.panes name (= on true))
  (ctx.apply-layout f)
  (ctx.save-settings f)
  (when label
    (ctx.message f (t (if (= on true) :app.areas.pane_visible :app.areas.pane_hidden) {:name label})))
  (when ctx.touched (ctx.touched f))
  f)

(fn toggle [f name label ctx]
  (set-pane f name (not (visible? f.settings name)) label ctx))

;;; Rechtecke der Bereiche (aus `editor.fnl` ausgelagert, damit dessen Hauptfunktion unter der Grenze bleibt)

(fn pane-rect [f name]
  (rect-source.rect (. f.pane-ids name)))

(fn pane-area [f]
  "Rechteck der Textvorschau in der zweiten Fläche des Seitenteilers."
  (let [(x y w h) (rect-source.rect (. f.pane-ids :preview))
        pad (metrics.get :padding)]
    [(+ x frame.PANE-INSET) (+ y frame.PANE-HEAD) (math.max 40 (- w (* 2 frame.PANE-INSET)))
     (math.max 40 (- h frame.PANE-HEAD pad))]))

(set pane-open?
     (fn [f]
       (and f.pane-open (panes.alive? f.pane))))

(fn console-rect [f]
  (let [(x y w h) (pane-rect f :console)
        inset (+ (metrics.get :padding) (metrics.get :gap-small))
        top (+ frame.PANE-PADDING frame.PANE-TITLE-HEIGHT (metrics.get :padding))]
    [(+ x inset) (+ y top) (math.max 40 (- w (* 2 inset))) (math.max 40 (- h top inset))]))

{:visible? visible? :apply apply :set set-pane :toggle toggle
 :pane-rect pane-rect :pane-area pane-area :pane-open? pane-open? :console-rect console-rect}
