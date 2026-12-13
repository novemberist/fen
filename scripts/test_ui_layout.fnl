;; Drehbuch zu Layout und Text der Oberfläche: assets/ui/example.ui (mit include parts/status.ui) wird über
;; ui_source gebaut und vom nativen Layout angeordnet: Zeilen und Spalten mit Abstand, Innenabstand und grow, die
;; eingeschlossene Statuszeile, Fokusnachbarn und Kürzel. Dazu der Umbruch (ui.wrap gleich dem Layout), die
;; Typografie (ui_typo: einzeiliger Text senkrecht mittig), das Auslösen eines Kürzels der Datei (ui_focus über
;; engine.ui-shortcut) und das Neuladen nach #name (ui_source.renew: ein
;; geänderter Teilbaum wird ersetzt, unveränderte Geschwister behalten ihre Kennungen). Die Gruppe macht am Ende ein
;; Bild. Am Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))
(local ui (require :ui))
(local source (require :ui_source))
(local theme (require :ui_theme))
(local typo (require :ui_typo))
(local actions (require :actions))
(local roots (require :ui_roots))

(var passed 0)
(var failed 0)
(local state {:opened 0})
(local callbacks {:opened (fn [_ kind] (when (= kind :shortcut) (set state.opened (+ state.opened 1))) true)})

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "ui_layout: FEHLER: " text)))))

(fn near [a b] (and a b (< (math.abs (- a b)) 0.51)))
(fn rect [name] (engine.element-rect (. state.ids name)))

(fn read-file [path]
  (with-open [handle (assert (io.open path :rb))] (handle:read :*a)))

(fn _G.init []
  (theme.use)
  ;; Kürzel der Datei nennen Aktionen; die gibt es erst, wenn sie belegt sind.
  (actions.bind :open [:key :o])
  (actions.bind :save [:key :s])
  (let [(root ids routes document cause) (source.build-file "assets/ui/example.ui")]
    (check (.. "example.ui baut: " (tostring (or cause ids))) root)
    (set state.root root)
    (set state.ids ids)
    (set state.routes routes)
    (set state.document document))
  (check "die eingeschlossene Statuszeile gehört dazu" (and (. state.ids :status) (. state.ids :message)))
  (check "Rückrufe und Kürzel stehen in den Routen"
         (and (= (. state.routes (. state.ids :play)) "play") (. state.routes.shortcuts (. state.ids :root)))))

(local script
  {2 (fn []
       (let [(_ _ w h) (rect :root)]
         (check "die Wurzel hat ihr Rechteck" (and (near w 1280) (near h 720))))
       ;; Die Rolle :window gibt der Wurzel ihren Innenabstand (pad).
       (let [(hx hy hw head-h) (rect :header)
             (bx by) (rect :body)]
         (set state.pad hx)
         (check "Kopf über die ganze Breite im Innenabstand, der Körper darunter"
                (and (> hx 0) (near hy hx) (near hw (- 1280 hx hx)) (near bx hx) (near by (+ hy head-h)))))
       (let [(gx _ gw) (rect :gap)
             (px _ pw ph) (rect :play)
             (hx _ hw) (rect :header)]
         (check "grow schiebt den Knopf an den rechten Rand (Innenabstand 6, Abstand 4)"
                (and (> gw 0) (near (+ px pw) (- (+ hx hw) 6)) (near pw 32) (near ph 32) (near (+ gx gw) (- px 4)))))
       (let [(tx _ tw) (rect :tree)
             (sx _ sw) (rect :side)
             (lx _ lw lh) (rect :list)]
         (check "Zeile mit Abstand 8: Baum, Seite (grow), Liste fester Breite"
                (and (near tw 240) (near sx (+ tx tw 8)) (near lx (+ sx sw 8)) (near lw 300) (near lh 300))))
       (let [(_ sy _ sh) (rect :status)
             (_ by _ bh) (rect :body)]
         (check "die Statuszeile steht unten, 24 hoch"
                (and (near sh 24) (near sy (+ by bh)) (near (+ sy sh) (- 720 state.pad)))))
       (let [(nx ny) (rect :name)
             (sx sy) (rect :side)]
         (check "Spalte mit Innenabstand 8" (and (near nx (+ sx 8)) (near ny (+ sy 8)))))
       ;; Umbruch: dieselben Zeilen wie das Layout, ein zu langes Wort wird nicht geteilt.
       (let [lines (ui.wrap "Ein Text, der in eine schmale Spalte umbrochen wird." 20 160)]
         (check "ui.wrap bricht in mehrere Zeilen, jede passt"
                (and (> (length lines) 2) (= (table.concat lines " ") "Ein Text, der in eine schmale Spalte umbrochen wird."))))
       (check "ein Wort länger als die Breite bleibt ganz" (= (. (ui.wrap "Donaudampfschifffahrt" 20 40) 1)
                                                               "Donaudampfschifffahrt"))
       ;; Typografie: ein einzeiliger Text steht in seinem Kasten senkrecht mittig.
       (check "Zeilenlage mittig" (and (= (typo.centered-y 40 24 10) 47) (typo.centered? 47 10 40 24 1)
                                      (not (typo.centered? 40 10 40 24 1))))
       ;; Neuladen: der Text der Seite ändert sich, die Liste bleibt dieselbe.
       (let [list-before (. state.ids :list)
             text (string.gsub (read-file "assets/ui/example.ui") "text=\"Name\"" "text=\"Bezeichnung\"")
             (fresh cause) (source.renew state.document text "assets/ui/example.ui")]
         (check (.. "renew nimmt den geänderten Text: " (tostring cause)) fresh)
         (when fresh
           (set state.document fresh)
           (set state.ids fresh.native.ids))
         (check "die Liste behält ihre Kennung" (= (. state.ids :list) list-before))
         (check "der neue Text steht im Element" (= (engine.element-text (. state.ids :name)) "Bezeichnung")))
       ;; Kürzel: Mit dem Fokus im Baum löst die Taste O shortcut.open=opened der Wurzel aus.
       (roots.add-root :main state.document.native.root state.document.native.routes)
       (engine.focus-element (. state.ids :tree)))
   3 (fn [] (engine.control-key (engine.input-code :key :o) true))
   4 (fn [] (engine.control-key (engine.input-code :key :o) false))
   6 (fn []
       (check "das Kürzel der Wurzel löst seinen Rückruf einmal aus" (= state.opened 1))
       (engine.control-release)
       (print (if (= failed 0)
                  (.. "ui_layout: alle " passed " Prüfungen bestanden")
                  (.. "ui_layout: " failed " von " (+ passed failed) " Prüfungen gescheitert"))))})

(var tick 0)
(fn _G.update [_dt]
  (set tick (+ tick 1))
  (ui.step callbacks)
  (let [action (. script tick)]
    (when action (action))))
