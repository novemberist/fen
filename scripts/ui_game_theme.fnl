;; Spielthema. Ein Spiel nennt eine Tabelle Farben und eine Schrift, nicht Paletten, Häute, Rollen und Maße wie das
;; Werkzeugthema (ui_theme, Grauleiter und Adwaita). Die Schlüssel:
;;
;;   (local game-ui (require :ui_game))
;;   (game-ui.theme {:highlight [0.4 0.1 0.05 0.95] :font (engine.font "assets/fonts/LiberationSans-Regular.ttf" 32)})
;;
;;   :text       Text der Anzeigen und Menüs              :dim-text  Text gesperrter Menüeinträge
;;   :panel      Fläche eines Menüs                       :shade     Schleier über dem Spiel, solange ein Menü offen ist
;;   :highlight  gewählte Zeile eines Menüs                :track     Schiene eines Reglers
;;   :fill       Füllung eines Reglers                    :bar-back  Grund eines Balkens (`bar` in der .ui-Datei)
;;   :bar        Füllung eines Balkens                    :font      Schriftkennung (engine.font; nil: die eingebaute)
;;
;; Farben sind linear mit Deckkraft, wie set-box-color. Was fehlt, gilt aus den Vorgaben; ein erneuter Aufruf färbt
;; offene Menüs und Anzeigen sofort um (Stilvorrat, kein Neubau). Schrift und Größen der Menüzeilen gelten beim Bauen.
;; Das Modul legt nur die Rollen unten an; das Werkzeugthema, die Entwickler-Overlays und die Symbolfassung bleiben, wie
;; sie sind. Ohne Spielmenü und Anzeigen aus ui_game trägt kein Element diese Rollen, jedes Bild bleibt gleich.
(local engine (require :engine))

(local STYLE-FILL 0)
(local STYLE-TEXT 4)
(local STYLE-FONT 6)
(local NORMAL 0)
(local SELECTED 5)

(local DEFAULTS {:text [1 1 1 1]
                 :dim-text [0.75 0.78 0.82 1]
                 :panel [0.02 0.03 0.05 0.86]
                 :shade [0 0 0 0.45]
                 :highlight [0.05 0.15 0.4 0.95]
                 :track [1 1 1 0.16]
                 :fill [0.85 0.9 1 0.95]
                 :bar-back [0 0 0 0.5]
                 :bar [0.75 0.12 0.1 0.95]})

;; Rollen und was sie tragen: Name, Farbschlüssel der Füllung (Kasten) oder des Texts.
(local ROLES {:game-text [:text :text]
              :game-dim [:text :dim-text]
              :game-panel [:fill :panel]
              :game-shade [:fill :shade]
              :game-track [:fill :track]
              :game-fill [:fill :fill]
              :bar [:fill :bar-back]
              :bar-fill [:fill :bar]})
(local ROLE-ORDER [:game-text :game-dim :game-panel :game-shade :game-row :game-track :game-fill :bar :bar-fill
                   :game-button])
(local TEXT-ROLES {:game-text true :game-dim true})

(fn state []
  (when (not engine.state.ui-game-theme)
    (set engine.state.ui-game-theme {:loaded false :colors {} :font nil}))
  engine.state.ui-game-theme)

(fn color-of [colors key]
  (let [value (or (. colors key) (. DEFAULTS key))]
    (assert (and (= (type value) :table) (= (length value) 4))
            (.. "ui_game_theme: " (tostring key) " braucht vier Zahlen [r g b a]"))
    value))

(fn put [role state-number property color]
  (engine.set-style-value role state-number property (. color 1) (. color 2) (. color 3) (. color 4)))

(fn role [name]
  (assert (engine.style-role name) "ui_game_theme: keine Stilrolle mehr frei"))

(fn use [options]
  "Lädt das Spielthema (Schlüssel siehe Kopf). Liefert die gültigen Farben."
  (let [opts (or options {})
        store (state)
        colors {}]
    (each [key value (pairs opts)]
      (assert (or (= key :font) (. DEFAULTS key)) (.. "ui_game_theme: unbekannter Schlüssel " (tostring key))))
    (each [key _ (pairs DEFAULTS)] (tset colors key (color-of opts key)))
    (each [_ name (ipairs ROLE-ORDER)]
      (let [id (role name)
            entry (. ROLES name)]
        (if (= name :game-row)
            (do
              ;; Eine Menüzeile ist durchsichtig; gewählt (selected) trägt sie die Marke.
              (put id NORMAL STYLE-FILL [0 0 0 0])
              (put id SELECTED STYLE-FILL colors.highlight))
            (= name :game-button)
            (do
              ;; Ein Knopf außerhalb eines Menüs (Erststartseite): Schiene als Grund, gewählt die Marke.
              (put id NORMAL STYLE-FILL colors.track)
              (put id SELECTED STYLE-FILL colors.highlight))
            (put id NORMAL (if (= (. entry 1) :text) STYLE-TEXT STYLE-FILL) (. colors (. entry 2))))
        (when (and (. TEXT-ROLES name) opts.font)
          (engine.set-style-value id NORMAL STYLE-FONT opts.font 0 0 0))))
    (set store.colors colors)
    (set store.font opts.font)
    (set store.loaded true)
    colors))

(fn ensure []
  "Lädt das Spielthema mit den Vorgaben, falls noch keines geladen ist (Anzeigen und Menüs rufen es beim Bauen)."
  (when (not (. (state) :loaded)) (use {})))

(fn font []
  "Schriftkennung des Spielthemas oder nil (die eingebaute Schrift)."
  (. (state) :font))

{: use : ensure : font : DEFAULTS}
