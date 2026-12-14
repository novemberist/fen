;; Teilung eines Ansichtsbereichs in vier Rechtecke: Rechtecke, schmale Trennlinien, je eine Beschriftung oben links
;; und der Umschaltknopf oben rechts. Die Szenenansicht (editor_scene) gibt Bereich, Kennungen, Beschriftungen und den
;; Rückruf des Knopfs. Die Plätze der Engine
;; (Rechtecke, Kameras) setzt der Aufrufer: Platz 1 links oben, 2 rechts oben, 3 links unten, 4 rechts unten.
(local engine (require :engine))
(local ui (require :ui))
(local basic (require :ui_widgets_basic))
(local metrics (require :ui_metrics))

(local GAP 2)
(local BUTTON-W 150)


(fn quad-rects [area]
  "Vier Rechtecke (dp) im Bereich: links oben, rechts oben, links unten, rechts unten, getrennt um GAP."
  (let [(x y w h) (table.unpack area)
        wl (math.floor (/ (- w GAP) 2))
        ht (math.floor (/ (- h GAP) 2))
        wr (math.max 1 (- w wl GAP))
        hb (math.max 1 (- h ht GAP))]
    [[x y wl ht]
     [(+ x wl GAP) y wr ht]
     [x (+ y ht GAP) wl hb]
     [(+ x wl GAP) (+ y ht GAP) wr hb]]))

(fn button-rect [area]
  (let [(x y w _h) (table.unpack area)]
    ;; Knopfhöhe des Themas.
    [(- (+ x w) BUTTON-W 8) (+ y 8) BUTTON-W (metrics.get :button-height)]))

(fn label-root [options place rect text]
  "Beschriftung einer Ansicht oben links: dunkler Kasten mit Text, für Klicks durchlässig."
  (let [(x y _w _h) (table.unpack rect)
        width (math.max 40 (+ 12 (* 7 (length text))))]
    (ui.build-under
     [:box {:id (.. options.prefix "." place)
            :rect [(+ x 6) (+ y 5) width 17]
            :color [0.03 0.04 0.06 0.72] :radius 3 :pointer {:hit false}}
      [:text {:id (.. options.prefix "." place ".text")
              :rect [(+ x 12) (+ y 7) (math.max 30 (+ 6 (* 7 (length text)))) 13]
              :text text :size (metrics.get :font-body) :pointer {:hit false}}]]
     {:parent options.parent :ids options.ids})))

(fn build [options]
  "Baut Trennlinien und Beschriftungen (nur bei options.quad) und den Knopf (ohne options.button-text keiner).
  options: :parent :ids :prefix :area :quad :labels (vier Texte) :button-text :on-click :mode. Liefert die Teile
  {:roots :lines :labels :button :mode}."
  (let [roots [] labels [] lines []
        parent options.parent
        area options.area]
    (when options.quad
      (let [rects (quad-rects area)
            (x y w h) (table.unpack area)
            wl (+ (. (. rects 1) 1) (. (. rects 1) 3))
            ht (+ (. (. rects 1) 2) (. (. rects 1) 4))]
        ;; Schmale Trennlinien in der Fläche des Bereichs.
        (let [line (ui.build-under
                    [:box {:rect [wl y GAP h] :color [0.09 0.10 0.12 1] :pointer {:hit false}}]
                    {:parent parent})]
          (table.insert lines line)
          (table.insert roots line))
        (let [line (ui.build-under
                    [:box {:rect [x ht w GAP] :color [0.09 0.10 0.12 1] :pointer {:hit false}}]
                    {:parent parent})]
          (table.insert lines line)
          (table.insert roots line))
        (each [place rect (ipairs rects)]
          (let [text (. options.labels place)
                root (label-root options place rect text)]
            (table.insert roots root)
            (table.insert labels {:place place :root root :text text
                                  :text-element (. options.ids (.. options.prefix "." place ".text"))})))))
    (let [widget (when options.button-text
                   (let [(x y w h) (table.unpack (button-rect area))]
                     (basic.button {:parent parent :rect [x y w h] :text options.button-text
                                    :on-click options.on-click})))]
      (when widget (table.insert roots (. widget :root)))
      {:roots roots :lines lines :labels labels :button widget :mode options.mode})))

(fn place [parts area quad]
  "Legt Trennlinien, Beschriftungen und Knopf auf den Bereich um, ohne neu zu bauen. Liefert die
  Rechtecke je Platz (im Einzelbild nur der Bereich)."
  (let [(x y w h) (table.unpack area)
        rects (if quad (quad-rects area) [area])]
    (when parts
      (when quad
        (let [wl (+ (. (. rects 1) 1) (. (. rects 1) 3))
              ht (+ (. (. rects 1) 2) (. (. rects 1) 4))]
          (when (. parts.lines 1) (engine.set-element-rect (. parts.lines 1) wl y GAP h))
          (when (. parts.lines 2) (engine.set-element-rect (. parts.lines 2) x ht w GAP))))
      (each [_ entry (ipairs parts.labels)]
        (let [(lx ly _w _h) (table.unpack (. rects entry.place))
              box-w (math.max 40 (+ 12 (* 7 (length entry.text))))
              text-w (math.max 30 (+ 6 (* 7 (length entry.text))))]
          (engine.set-element-rect entry.root (+ lx 6) (+ ly 5) box-w 17)
          (when (and entry.text-element (engine.element? entry.text-element))
            (engine.set-element-rect entry.text-element (+ lx 12) (+ ly 7) text-w 13))))
      (when parts.button
        (let [(bx by bw bh) (table.unpack (button-rect area))]
          (basic.set-rect parts.button bx by bw bh))))
    rects))

(fn destroy [parts ids prefix extra-ids]
  "Nimmt die Teile weg und vergisst ihre Kennungen (prefix.1 … prefix.4.text und extra-ids)."
  (each [_ root (ipairs (or (and parts parts.roots) []))]
    (when (and root (engine.element? root)) (engine.remove-element root)))
  (when ids
    (each [_ id (ipairs (or extra-ids []))] (tset ids id nil))
    (for [place 1 4]
      (tset ids (.. prefix "." place) nil)
      (tset ids (.. prefix "." place ".text") nil)))
  nil)

(fn switch-off-extra []
  "Schaltet die Plätze 2 bis 4 ab (Einzelbild, Verlassen der Ansicht)."
  (for [slot 2 4] (engine.set-viewport 0 0 0 0 slot)))

{: quad-rects : button-rect : build : place : destroy : switch-off-extra : GAP}
