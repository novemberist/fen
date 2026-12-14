;; Teil des Moduls engine: eigene Fensterleiste (window-decoration = own in project.game; Engine-Seite
;; api_window_frame.f90 und src/core/window_frame.f90). Das Skript zeichnet die Leiste, setzt die Ziehflächen in dp
;; und bedient Minimieren, Maximieren und Schließen; Verschieben, Größe, Andocken erledigt der Fenstermanager.
;; Ziehflächen sind Ereignisarbeit (beim Bauen und bei jeder Größenänderung setzen), nicht je Schritt;
;; window-double-clicked? und window-maximized? legen nichts an und dürfen je Schritt laufen.
(local c (require :engine_c))

(fn set-window-drag-areas [rects]
  "Ersetzt die Ziehflächen der eigenen Fensterleiste: rects ist eine Liste von [x y breite höhe] in dp (Ursprung
  links oben im Fenster), etwa die Titelleiste ohne ihre Knöpfe. Ein Druck der linken Taste dort verschiebt das
  Fenster, ein Doppelklick meldet window-double-clicked?. Höchstens 16; liefert die Zahl der angenommenen."
  (c.engine_window_clear_drag_areas)
  (var taken 0)
  (each [_ [x y w h] (ipairs (or rects []))]
    (when (c.engine_window_add_drag_area x y w h)
      (set taken (+ taken 1))))
  taken)

(fn toggle-maximize-window []
  "Maximiert das Fenster oder holt es aus dem maximierten Zustand zurück (wie ein Doppelklick auf eine Titelleiste)."
  (if (c.engine_window_maximized)
      (c.engine_window_restore)
      (c.engine_window_maximize)))

(fn window-double-clicked? []
  "Ob seit der letzten Abfrage ein Doppelklick auf eine Ziehfläche kam."
  (c.engine_window_double_clicked))

(fn window-maximized? []
  "Ob das Fenster gerade maximiert ist."
  (c.engine_window_maximized))

(fn window-minimized? []
  "Ob das Fenster gerade minimiert ist."
  (c.engine_window_minimized))

(fn minimize-window []
  "Minimiert das Fenster."
  (c.engine_window_minimize))

(fn maximize-window []
  "Maximiert das Fenster."
  (c.engine_window_maximize))

(fn restore-window []
  "Holt das Fenster aus dem maximierten Zustand zurück."
  (c.engine_window_restore))

{:own-window-frame? c.engine_window_own_frame
 :set-window-drag-areas set-window-drag-areas
 :set-window-resize-border (fn [width] (c.engine_window_set_resize_border width))
 :window-double-clicked? window-double-clicked?
 :minimize-window minimize-window
 :maximize-window maximize-window
 :restore-window restore-window
 :toggle-maximize-window toggle-maximize-window
 :window-maximized? window-maximized?
 :window-minimized? window-minimized?
 :close-window c.engine_quit
 :set-window-close-asks (fn [on] (c.engine_set_window_close_asks (and on true)))
 :window-close-requested? c.engine_window_close_requested}
