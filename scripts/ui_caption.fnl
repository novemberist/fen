;; Untertitel über ui: ein umbrochener Text am Rand der Fläche, nach Wunsch mit einer Fläche dahinter. Die Schicht unter
;; sequences.fnl; ein Spiel ruft sie selten selbst (für Anzeigen gibt es ui_game).
;;
;;   (local captions (require :ui_caption))
;;   (local it (captions.caption {:anchor :bottom :y 70 :width 800 :size 26 :panel true :padding 10}))
;;   (captions.set-text it "Zentrale: Die Brücke wird um Mitternacht gesprengt.")
;;   (captions.show it true)
;;   (captions.follow)                     ; je Schritt: hält alle Untertitel an ihrem Rand, wenn sich die Fläche ändert
;;
;; Angaben: anchor (:top-left bis :bottom-right, Vorgabe :bottom), x und y (Abstand vom Rand; bei einer mittigen Achse
;; Versatz nach rechts beziehungsweise unten), width (Breite des Umbruchs, Vorgabe 800), size (Zeilenhöhe, 26), color
;; (Textfarbe [r g b a]; sonst die des Spielthemas), font (Schriftkennung; sonst die des Spielthemas), panel (Fläche
;; dahinter: Farbe [r g b a] oder true für die des Spielthemas), padding (wie weit die Fläche über den Text hinausragt,
;; Vorgabe 10), layer (Ebene, Vorgabe 2). Der Text steht, wo er ohne Fläche stünde; die Fläche ist so breit wie der
;; Umbruch. Das native Layout bricht um und misst, Fortran ordnet bei jeder neuen Fläche neu an.
;;
;; Ein Untertitel ist eine Wurzel der Welt: clear-world nimmt ihn mit. Die Felder text, lines und visible geben den Stand
;; wieder (lines ist die Zahl der Zeilen des letzten Texts).
(local engine (require :engine))
(local ui (require :ui))
(local game-theme (require :ui_game_theme))

(local shared (or (rawget _G :__engine-captions)
                  (let [fresh {:all [] :width -1 :height -1}]
                    (rawset _G :__engine-captions fresh)
                    fresh)))
(engine.on-clear :captions (fn [] (set shared.all []) (set shared.width -1) (set shared.height -1)))

(local right-side {:top-right true :right true :bottom-right true})
(local middle-x {:top true :center true :bottom true})
(local bottom-side {:bottom-left true :bottom true :bottom-right true})
(local middle-y {:left true :center true :right true})

(fn offsets [anchor x y edge]
  "Versatz des Rahmens am Anker: Die Fläche ragt um edge über den Text hinaus, der Text bleibt, wo er ohne sie stünde."
  (values (if (. right-side anchor) (- edge x) (. middle-x anchor) x (- x edge))
          (if (. bottom-side anchor) (- edge y)
              (. middle-y anchor) y
              (- y edge))))

(fn caption [options]
  "Legt einen Untertitel an (verborgen, ohne Text) und liefert ihn. Angaben im Kopf der Datei."
  (game-theme.ensure)
  (let [o (or options {})
        anchor (or o.anchor :bottom)
        x (or o.x 0)
        y (or o.y 70)
        width (or o.width 800)
        size (or o.size 26)
        padding (if o.panel (or o.padding 10) 0)
        (ox oy) (offsets anchor x y padding)
        text-props {:id :text :width width :wrap true :size size :text ""}
        frame-props {:id :frame :anchor anchor :offset-x ox :offset-y oy :hidden true}]
    (if o.color (set text-props.color o.color) (set text-props.style :game-text))
    (when o.font (set text-props.font o.font))
    (when o.panel
      (set frame-props.layout :stack)
      (set frame-props.padding padding)
      (if (= o.panel true) (set frame-props.style :game-panel) (set frame-props.color o.panel)))
    (let [(root ids) (ui.build [:anchor {:layer (or o.layer 2) :rect [0 0 (engine.ui-width) (engine.ui-height)]}
                                 [(if o.panel :box :stack) frame-props [:text text-props]]])
          it {:root root :frame ids.frame :label ids.text :back (when o.panel ids.frame)
              :anchor anchor :x x :y y :wrap width :size size :font o.font :padding (when o.panel padding)
              :text "" :lines 0 :visible false}]
      (table.insert shared.all it)
      it)))

(fn count-lines [it text]
  "Zahl der Zeilen, die das Layout aus text bildet (dieselbe Rechnung, ohne Zeilenliste)."
  (if (= text "") 0
      (let [(_ breaks) (string.gsub (engine.wrap-text (or it.font (game-theme.font) 0) text (* it.size (engine.ui-text-scale)) it.wrap) "\n" "")]
        (+ breaks 1))))

(fn set-text [it text]
  "Setzt den Text; gleicher Text tut nichts."
  (when (and it (not= it.text text))
    (set it.text text)
    (set it.lines (count-lines it text))
    (when (engine.element? it.label) (engine.set-element-text it.label text))))

(fn show [it visible]
  "Blendet den Untertitel samt Fläche ein oder aus (false)."
  (when it
    (set it.visible (not= visible false))
    (when (engine.element? it.frame) (engine.set-element-hidden it.frame (not it.visible)))))

(fn follow []
  "Je Schritt: Hat sich die Fläche geändert (Fenster, Seitenverhältnis), füllen alle Untertitel sie neu. Zwei Abfragen
  und ein Vergleich; legt nichts an."
  (let [width (engine.ui-width)
        height (engine.ui-height)
        scale (engine.ui-text-scale)]
    ;; Neuer Faktor der Textgröße: die Zeilenzahl jedes Untertitels neu zählen (das Layout bricht selbst um).
    (when (not= scale shared.text-scale)
      (set shared.text-scale scale)
      (each [_ it (ipairs shared.all)]
        (set it.lines (count-lines it it.text))))
    (when (or (not= width shared.width) (not= height shared.height))
      (set shared.width width)
      (set shared.height height)
      (each [_ it (ipairs shared.all)]
        (when (engine.element? it.root) (engine.set-element-rect it.root 0 0 width height))))))

{: caption : set-text : show : follow}
