;; Einzeltasten der Szenenansicht (Q W E R T Y I V, F, Pos1, Ziffernblock) und das Anmelden ihrer Belegung samt den
;; Kürzeln der Szene im Register (bind-keys). Aus editor_scene.fnl ausgegliedert (Grenze von 200 lokalen Namen je
;; Lua-Datei). editor_scene ruft
;; install (beim Laden) und plain-keys je Schritt; Aufrufer außerhalb (Befehle der Anwendung, Einstellungen „Kürzel“,
;; Modellreiter) nehmen das Modul selbst:
;;
;;   (local scene-keys (require :editor_scene_keys))
;;   (scene-keys.bind-keys)   (scene-keys.shortcut-label id)   (scene-keys.plain-key s)   (scene-keys.plain-key-list)
(local engine (require :engine))
(local commands (require :editor_commands))
(local keys (require :editor_keys))
(local actions (require :actions))

;; Von install gesetzt (editor_scene): Rückrufe der Anwendung, Kontext der Befehle und ob die Szene gezeigt ist. F5
;; lädt beide Module neu und ruft install wieder.
(var callbacks {})
(local deps {})
(fn context [f] (deps.context f))
(fn scene-shown? [f] (deps.scene-shown? f))

;; Einzeltasten der Leiste. Sie liegen nicht im Register der Kürzel (editor_keys): Eine Taste ohne Umschalterangabe passt
;; dort auf jede Umschalterlage und nähme Strg+W oder Strg+Num 1 mit. Der Schritt liest sie mit der Aktion (respect-ui:
;; getippter Text in einem Feld löst nichts aus) und verlangt genau die Umschalter. orbit: nur im Kreisen, denn
;; Fliegen und Gehen lesen W, A, S, D, Q und E roh. Den Anzeigetext für Menü und Palette bildet `shortcut-label` aus der Belegung.
(local PLAIN-KEYS [[:editor-key-f :f 0 "scene.focus" false]
                   [:editor-key-q :q 0 "tool.select" true]
                   [:editor-key-w :w 0 "tool.move" true]
                   [:editor-key-e :e 0 "tool.rotate" true]
                   [:editor-key-r :r 0 "tool.scale" true]
                   [:editor-key-t :t 0 "tool.local" false]
                   [:editor-key-y :y 0 "tool.snap" false]
                   [:editor-key-i :i 0 "scene.isolate" false]
                   [:editor-scene-key-v :v 0 "view.quad" false]
                   [:editor-key-home :home 0 "view.fit-all" false]
                   [:editor-key-kp1 :kp-1 0 "view.front" false]
                   [:editor-key-kp1s :kp-1 1 "view.back" false]
                   [:editor-key-kp3 :kp-3 0 "view.right" false]
                   [:editor-key-kp3s :kp-3 1 "view.left" false]
                   [:editor-key-kp7 :kp-7 0 "view.top" false]
                   [:editor-key-kp7s :kp-7 1 "view.bottom" false]])

(fn plain-key [s]
  "Befehl der Einzeltaste, die in diesem Schritt gedrückt wurde, unter denselben Bedingungen wie plain-keys (ohne
  gehaltene Kamerataste, genau die Umschalter); nil ohne. Für Ansichten außerhalb der Szene (Modellreiter), die die
  Befehle selbst ausführen."
  (when (and (not s.camera-drag) (not (engine.mouse-down? :right)) (not (engine.mouse-down? :middle))
             (not ((. (require :editor_settings_shortcuts) :resting?))))
    (let [mods (actions.modifiers)]
      (var found nil)
      (each [_ entry (ipairs PLAIN-KEYS) &until found]
        (when (and (= (. entry 3) mods) (or (not (. entry 5)) (= s.nav :orbit)) (actions.pressed? (. entry 1)))
          (set found (. entry 4))))
      found)))

(fn shortcut-label [id]
  "Anzeigetext einer Einzeltaste für Menü und Palette; nil für Befehle mit Kürzel im Register."
  (var found nil)
  (each [_ entry (ipairs PLAIN-KEYS) &until found]
    (when (= (. entry 4) id) (set found entry)))
  ;; Der Text kommt wie jedes Kürzel aus editor_keys (eine Stelle für Tastennamen); Strg gilt bei Umschalterlage 1.
  (if (keys.bound? id) nil (and found (keys.action-text (. found 1) (if (= (. found 3) 1) [:ctrl] [])))))

(fn plain-key-list []
  "Die Einzeltasten als Liste {:action :command :mods} für die Seite „Kürzel“ der Einstellungen
  (fest, nur Anzeige und Konflikte; neue Tabellen)."
  (icollect [_ entry (ipairs PLAIN-KEYS)] {:action (. entry 1) :command (. entry 4) :mods (. entry 3)}))

(fn plain-keys [f record s]
  "Einzeltasten der Leiste (Q W E R T Y, Pos1, Ziffernblock): nur bei gezeigter Szene und ohne gehaltene Kamerataste.
  Während die Einstellungen eine Taste aufnehmen, ruhen sie."
  (when (and (scene-shown? f) (not s.camera-drag) (= (actions.modifiers) 0)
             (not ((. (require :editor_settings_shortcuts) :resting?)))
             (not (engine.mouse-down? :right)) (not (engine.mouse-down? :middle)))
    (each [_ entry (ipairs PLAIN-KEYS)]
      (when (and (= (. entry 3) 0) (or (not (. entry 5)) (= s.nav :orbit)) (actions.pressed? (. entry 1)))
        (commands.run (. entry 4) (context f) callbacks))))
  (when (and (scene-shown? f) (not s.camera-drag) (= (actions.modifiers) 1)
             (not ((. (require :editor_settings_shortcuts) :resting?))))
    (each [_ entry (ipairs PLAIN-KEYS)]
      (when (and (= (. entry 3) 1) (actions.pressed? (. entry 1)))
        (commands.run (. entry 4) (context f) callbacks)))))

;; Buchstaben-Einzeltasten der Leiste hängen am Zeichen der Belegung; die
;; Ziffernblock- und Pos1-Tasten bleiben Plätze, weil dort kein Zeichen gilt.
(local PLAIN-LETTERS {:editor-key-f "f" :editor-key-q "q" :editor-key-w "w" :editor-key-e "e"
                      :editor-key-r "r" :editor-key-t "t" :editor-key-y "y" :editor-key-i "i"
                      :editor-scene-key-v "v"})

(fn bind-keys []
  (each [_ entry (ipairs PLAIN-KEYS)]
    (let [letter (. PLAIN-LETTERS (. entry 1))]
      (actions.bind (. entry 1) (if letter [:char letter] [:key (. entry 2)]))))
  ((. (require :editor_scene_clipboard) :bind-keys))
  ;; Strg+Umschalt+N wie Unitys „Create Empty“; Strg+N gehört „Neue Szene“.
  (keys.bind-as "scene.new" :editor-scene-new [:char "n" :ctrl :shift])
  (keys.bind-as "scene.duplicate" :editor-scene-duplicate [:char "d" :ctrl])
  (keys.bind-as "scene.delete" :editor-scene-delete [:key :delete])
  (keys.bind-as "view.raster" :editor-raster [:char "r" :ctrl :shift])
  ;; Umschalt+F wie Godots Freilauf; Strg+Umschalt+F gehört „In Dateien suchen“.
  (keys.bind-as "view.fly" :editor-fly [:char "f" :shift])
  (keys.bind-as "view.walk" :editor-walk [:char "g" :ctrl :shift]))

(fn install [callback-table given]
  (set callbacks callback-table)
  (each [key value (pairs given)] (tset deps key value)))

{: install : plain-key : shortcut-label : plain-key-list : plain-keys : bind-keys}
