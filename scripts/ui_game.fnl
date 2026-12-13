;; Oberflächen eines Spiels über ui: Anzeigen (HUD) aus einer .ui-Datei und Spielmenüs als Liste von Einträgen.
;; Ein Modul, ein Aufruf je Schritt; alles Lebende steht in engine.state (F5), das Spiel merkt sich nur Namen.
;;
;;   (local game-ui (require :ui_game))
;;   ;; in init:
;;   (game-ui.hud "ui/hud.ui")                         ; Wurzel über die ganze Fläche, folgt jeder Fenstergröße
;;   (game-ui.menu :pause {:title "Pause"
;;                         :items [{:text "Weiter" :action :resume :back true}
;;                                 {:text "Lautstärke" :value 0.8 :action :volume}
;;                                 {:text "Beenden" :action :quit}]})
;;   ;; jederzeit, nach #name der .ui-Datei:
;;   (game-ui.set-text :status "Briefe: 2 von 5")
;;   (game-ui.set-value :lives 0.66)                   ; ein Balken (bar) 0 bis 1
;;   (game-ui.show :result false)
;;   ;; in update, zuerst: bedient alle Oberflächen; wahr, solange ein Menü offen ist (das Spiel ruht dann)
;;   (if (game-ui.step-ui callbacks) nil
;;       (pressed? :pause) (game-ui.open :pause)
;;       (play dt))
;;
;; callbacks ist die Tabelle der Rückrufe (Namen aus :action, dazu on-event der .ui-Datei). open legt ein Menü über ein
;; schon offenes, back schließt das oberste, close ein bestimmtes samt allem darüber; open? fragt. Das Aussehen setzt
;; theme (ui_game_theme.fnl); ohne Aufruf gelten dessen Vorgaben.
(local engine (require :engine))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local source (require :ui_source))
(local game-theme (require :ui_game_theme))
(local game-menu (require :ui_widgets_game_menu))

(fn store []
  (when (not engine.state.ui-game)
    (set engine.state.ui-game {:huds [] :ids {} :bars {} :texts {}}))
  engine.state.ui-game)

(fn gather-names [state]
  "Namen aller geladenen Anzeigen (in Ladefolge; ein späterer Name verdeckt einen früheren nicht, er ist ein Fehler)."
  (set state.ids {})
  (each [_ entry (ipairs state.huds)]
    (each [name id (pairs entry.ids)]
      (tset state.ids name id))))

(fn remove-hud [path]
  (let [state (store)]
    (for [i (length state.huds) 1 -1]
      (let [entry (. state.huds i)]
        (when (= entry.path path)
          (widgets.remove-root entry.root-name)
          (when (engine.element? entry.root) (engine.remove-element entry.root))
          (table.remove state.huds i))))
    (set state.texts {})
    (set state.bars {})
    (gather-names state)))

(fn style-texts [document]
  "Texte ohne eigene Rolle tragen die Rolle des Spielthemas (Farbe und Schrift wie die Menüs)."
  (let [role (engine.style-role :game-text)]
    (each [_ element (ipairs document.elements)]
      (when (and (= element.kind :text) (= element.props.style nil) element.handle)
        (engine.set-element-style element.handle role)))))

(fn hud [path]
  "Lädt eine Anzeige aus der .ui-Datei path (relativ zum Spiel) als Wurzel über die ganze Fläche. Ihre #namen gelten
  für set-text, set-value und show. Ein zweiter Aufruf mit demselben Pfad ersetzt die Anzeige. Liefert die
  Wurzelkennung; ein Fehler in der Datei bricht mit Datei und Zeile ab."
  (game-theme.ensure)
  (remove-hud path)
  (let [state (store)
        (root ids routes document) (source.build-file path)]
    (assert root (.. "ui_game.hud: " (tostring ids)))
    (each [name _ (pairs ids)]
      (assert (= nil (. state.ids name)) (.. "ui_game.hud: #" name " steht in zwei Anzeigen")))
    (style-texts document)
    (let [entry {:path path :root root :ids ids :root-name (.. "game-hud:" path)}]
      (table.insert state.huds entry)
      (gather-names state)
      (widgets.add-root entry.root-name root routes {:fill true})
      root)))

(fn element-of [name]
  (let [id (. (store) :ids (tostring name))]
    (assert id (.. "ui_game: keine Anzeige #" (tostring name)))
    id))

(fn set-text [name text]
  "Setzt den Text der Anzeige #name (ein text-Element oder der Text eines Etiketts). Gleicher Text tut nichts."
  (let [state (store)
        key (tostring name)
        id (or (. state.ids (.. key ".text")) (element-of name))]
    (when (not= (. state.texts key) text)
      (tset state.texts key text)
      (engine.set-element-text id text))))

(fn set-value [name value]
  "Setzt einen Balken (bar) #name auf value, 0 bis 1 (geklemmt). Das native Layout teilt ihn; legt nichts an."
  (let [state (store)
        key (tostring name)
        fill (. state.ids (.. key ".fill"))
        rest (. state.ids (.. key ".rest"))
        v (math.max 0 (math.min 1 value))]
    (assert (and fill rest) (.. "ui_game.set-value: #" key " ist kein Balken (bar)"))
    (when (not= (. state.bars key) v)
      (tset state.bars key v)
      (engine.set-element-grow fill v)
      (engine.set-element-grow rest (- 1 v)))))

(fn show [name visible]
  "Blendet die Anzeige #name samt ihrem Teilbaum aus (false) oder ein."
  (engine.set-element-hidden (element-of name) (= visible false)))

(fn step-ui [callbacks]
  "Einmal je Schritt, zuerst in update: bedient Menüs, Anzeigen und alle übrigen ui-Wurzeln (ui.step) und folgt der
  Fenstergröße. Liefert, ob ein Menü offen ist."
  (ui.step callbacks)
  (game-menu.open?))

{: hud : set-text : set-value : show : step-ui
 :menu game-menu.define :open game-menu.open :back game-menu.back :close game-menu.close :open? game-menu.open?
 :theme game-theme.use}
