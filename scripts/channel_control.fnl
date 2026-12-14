;; Befehlskanal, Teil Eingaben und Elemente (nur Entwicklungsmodus; Kurzformen über --listen). dev_bootstrap.lua lädt
;; dieses Modul erst, wenn eine dieser Kurzformen kommt.
;;
;; Eingaben gehen denselben Weg wie echte: Der Kanal setzt Zeigerort, gehaltene Maustasten, Tasten, Rad und Text über
;; die Engine-Funktionen control-* und type-text; die Eingabeschicht legt sie zu Beginn des nächsten Schritts über die
;; Eingabe des Fensters (api_input.f90, input_step_begin), und Hover, Fokus, Zeigerform, Ziehen und Doppelklick
;; entstehen im Zeigerkern wie bei der Maus. Jede Eingabe braucht einen Schritt der Spiellogik; eine Kurzform mit
;; mehreren Eingaben (click: Zeiger, Druck, Loslassen) gibt ihre Antwort erst, wenn sie alle gegangen sind und die
;; Oberfläche noch SETTLE Schritte Zeit hatte zu antworten. In der Pause geht dafür jeweils ein Einzelschritt.
(local engine (require :engine))
(local json (require :json_text))

;; Schritte nach der letzten Eingabe, bis die Antwort kommt (Rückruf, Neuaufbau der Oberfläche).
(local SETTLE 2)
(local MOVE-STEPS 4)
(local DRAG-STEPS 8)
;; So viele Bilder ohne Fortschritt der Schritte, dann gibt ein Auftrag auf.
(local STALL-LIMIT 240)
(local FIND-LIMIT 25)

(local kind-names ["free" "box" "text" "drawing" "viewport" "cells"])
(local shape-names ["default" "text" "pointer" "ew-resize" "ns-resize" "nwse-resize" "nesw-resize" "move"])
(local button-numbers {:left 1 :middle 2 :right 3})

(fn control-state []
  "Zustand des Kanals für die Eingaben (übersteht F5): Ort des Zeigers in der Einheit der Oberfläche und die
  gehaltenen Tasten und Maustasten."
  (or (. engine.state :control)
      (let [fresh {:buttons {} :keys {}}]
        (tset engine.state :control fresh)
        fresh)))

(fn fail [message]
  (error message 0))

(fn num [x]
  "Zahl für Text und JSON: zwei Stellen, kein -0."
  (let [r (/ (math.floor (+ (* x 100) 0.5)) 100)]
    (if (= r 0) 0 r)))

(fn num-text [x]
  (let [text (string.format "%.2f" x)]
    (-> text (: :gsub "0+$" "") (: :gsub "%.$" ""))))

(fn unit-scale []
  "Bildpunkte je Einheit der Oberfläche (dp: Skalierung; Bildpunkte: 1; 720er-Zeichenfläche: Fensterhöhe durch 720)."
  (let [units (engine.ui-units)]
    (if (= units :dp) (engine.ui-scale)
        (= units :pixels) 1
        (/ (engine.window-height) 720))))

(fn pointer-position []
  "Ort des Zeigers in der Einheit der Oberfläche: der gesetzte, sonst der der Maus des Fensters."
  (let [s (control-state)]
    (if s.x
        (values s.x s.y)
        (let [(px py) (engine.mouse-position)
              scale (unit-scale)]
          (values (/ px scale) (/ py scale))))))

(fn set-pointer [x y]
  "Setzt den Zeiger des Kanals (Einheit der Oberfläche)."
  (let [s (control-state)
        scale (unit-scale)]
    (set s.x x)
    (set s.y y)
    (engine.control-pointer (* x scale) (* y scale))))

;;; Auftragslauf

(fn step-now []
  (engine.step-number))

(fn make-job [actions finish settle]
  "Ein Auftrag: Liste von Eingaben (je eine Funktion, je ein Schritt), danach settle Schritte Ruhe, dann liefert
  (finish) ok, Text und Daten. tick läuft einmal je Bild und liefert true, ok, Text, Daten, wenn er fertig ist."
  (let [job {:index 0 :target nil :requested false :quiet 0 :settle (or settle SETTLE) :failure nil}]
    (fn job.tick []
      (let [now (step-now)]
        (if (and job.target (< now job.target))
            (do
              ;; In der Pause geht der Schritt nicht von selbst: ein Einzelschritt je Eingabe.
              (when (and (engine.time-paused?) (not job.requested))
                (engine.step-once 1)
                (set job.requested true))
              (set job.quiet (+ job.quiet 1))
              (when (> job.quiet STALL-LIMIT)
                (set job.failure "keine Schritte der Spiellogik (läuft das Spiel?)"))
              (if job.failure
                  (values true false (.. "Fehler: " job.failure) nil)
                  nil))
            (do
              (set job.requested false)
              (set job.quiet 0)
              (if (< job.index (length actions))
                  (do
                    (set job.index (+ job.index 1))
                    (let [(ok problem) (pcall (. actions job.index))]
                      (if ok
                          (do (set job.target (+ now 1)) nil)
                          (values true false (.. "Fehler: " (tostring problem)) nil))))
                  (if (> job.settle 0)
                      (do
                        (set job.settle (- job.settle 1))
                        (set job.target (+ now 1))
                        nil)
                      (let [(ok text data) (finish)]
                        (values true ok text data))))))))
    job))

;;; Suchanfragen

(fn tokenize [text]
  "Zerlegt in Wörter; \"…\" bleibt ein Wort (quoted)."
  (let [tokens []
        n (length text)]
    (var i 1)
    (while (<= i n)
      (let [ch (text:sub i i)]
        (if (ch:match "%s")
            (set i (+ i 1))
            (= ch "\"")
            (let [close (text:find "\"" (+ i 1) true)]
              (if close
                  (do (table.insert tokens {:text (text:sub (+ i 1) (- close 1)) :quoted true})
                      (set i (+ close 1)))
                  (do (table.insert tokens {:text (text:sub (+ i 1)) :quoted true})
                      (set i (+ n 1)))))
            (let [stop (or (text:find "%s" i) (+ n 1))]
              (table.insert tokens {:text (text:sub i (- stop 1))})
              (set i stop)))))
    tokens))

(fn parse-query [tokens]
  "Wörter → Suchanfrage {:name :role :kind :handle :text :exact :index :point}. #name, role:x, kind:x, @kennung,
  \"Text\" (genau) oder bloße Wörter (Teiltext); zwei Zahlen allein sind ein Ort, eine Zahl hinter anderem die Nummer
  des Treffers."
  (let [q {:words []}
        numbers []]
    (each [_ token (ipairs tokens)]
      (let [t token.text]
        (if token.quoted
            (do (set q.text t) (set q.exact true))
            (t:match "^#.+") (set q.name (t:sub 2))
            (t:match "^role:.+") (set q.role (t:sub 6))
            (t:match "^kind:.+") (set q.kind (t:sub 6))
            (t:match "^@%d+$") (set q.handle (tonumber (t:sub 2)))
            (t:match "^%-?%d+%.?%d*$") (table.insert numbers (tonumber t))
            (table.insert q.words t))))
    (when (and (not q.text) (> (length q.words) 0))
      (set q.text (table.concat q.words " ")))
    (let [others? (or q.text q.name q.role q.kind q.handle)]
      (if (and (not others?) (= (length numbers) 2))
          (set q.point numbers)
          (and others? (= (length numbers) 1))
          (set q.index (. numbers 1))
          (> (length numbers) 0)
          (fail "Zahlen: entweder ein Ort (x y) oder hinter einer Suche die Nummer des Treffers")))
    (set q.any? (and (or q.text q.name q.role q.kind q.handle) true))
    q))

(fn names []
  (or (. engine.state :ui-names) {}))

(fn ancestors-include? [id ancestor]
  "Ob ancestor id selbst ist oder ein Vorfahr von id."
  (var current id)
  (var found false)
  (var guard 0)
  (while (and current (not found) (< guard 64))
    (if (= current ancestor) (set found true)
        (set current (engine.element-parent current)))
    (set guard (+ guard 1)))
  found)

(fn label-of [id]
  "Der erste Text im Teilbaum (für Elemente ohne eigenen Text, etwa einen Knopf)."
  (var found nil)
  (var i 1)
  (let [n (engine.element-count)]
    ;; id in der Vorordnung suchen, dann die Nachfolger, solange sie im Teilbaum liegen.
    (var at nil)
    (for [k 1 n &until at]
      (when (= (engine.element-at k) id) (set at k)))
    (when at
      (set i (+ at 1))
      (while (and (not found) (<= i n))
        (let [child (engine.element-at i)]
          (if (and child (ancestors-include? child id))
              (do
                (when (= (engine.element-kind child) 2)
                  (let [t (engine.element-text child)]
                    (when (> (length t) 0) (set found t))))
                (set i (+ i 1)))
              (set i (+ n 1)))))))
  found)

(fn path-of [id]
  "Pfad von der Wurzel: je Element #name, sonst die Stilrolle, sonst die Art."
  (let [parts []]
    (var current (engine.element-parent id))
    (var guard 0)
    (while (and current (< guard 12))
      (let [name (. (names) current)
            role (engine.element-role current)
            kind (. kind-names (+ 1 (or (engine.element-kind current) 0)))]
        (table.insert parts 1 (if name (.. "#" name) (or role kind))))
      (set current (engine.element-parent current))
      (set guard (+ guard 1)))
    (table.concat parts "/")))

(fn describe [id]
  "Alles Wissenswerte zu einem Element als Tabelle."
  (let [(x y w h) (engine.element-rect id)
        (vx vy vw vh) (engine.element-visible-rect id)
        state (engine.element-state id)
        kind (. kind-names (+ 1 (or (engine.element-kind id) 0)))
        text (engine.element-text id)
        available (engine.element-available? id)
        parent (engine.element-parent id)
        ;; Gezeigt: nicht ausgeblendet, und der Vorfahr ist erreichbar. Ein Element, das selbst die Maus ignoriert (eine
        ;; Beschriftung in einer Zeile), ist gezeigt, aber nicht erreichbar: der Klick trifft den Vorfahren.
        shown (and (not (engine.element-hidden? id)) (or (not parent) (engine.element-available? parent)))
        visible (and shown (> vw 0) (> vh 0))
        flag (fn [mask] (not= 0 (_G.bit.band state mask)))
        info {:id id :name (. (names) id) :kind kind :role (engine.element-role id)
              :text (when (> (length text) 0) text)
              :rect [(num x) (num y) (num w) (num h)]
              :visible visible :enabled (and available true) :passive (and shown (not available))
              :hover (flag 1) :pressed (flag 2) :focus (flag 8) :focus-within (flag 16) :selected (flag 32)
              :path (path-of id)}]
    (when visible
      (set info.visible-rect [(num vx) (num vy) (num vw) (num vh)])
      (let [cx (+ vx (/ vw 2))
            cy (+ vy (/ vh 2))
            hit (engine.ui-hit nil cx cy)]
        (set info.center [(num cx) (num cy)])
        (set info.hit hit)
        ;; Erreichbar: Der Klick in die Mitte trifft das Element, einen Vorfahren (Knopf um eine Beschriftung) oder
        ;; einen Nachfahren; sonst deckt etwas anderes es ab.
        (set info.reachable (or (not hit) (ancestors-include? id hit) (ancestors-include? hit id)))
        (when (and hit (not info.reachable))
          (set info.covered-by (or (. (names) hit) (engine.element-role hit) (.. "@" hit))))))
    (when (and (not info.text) (not= kind "text"))
      (set info.label (label-of id)))
    info))

(fn rank-text [q text]
  "0 kein Treffer, sonst 1 genau, 2 enthält, 3 enthält ohne Beachtung der Schreibweise."
  (if (or (not text) (= text "")) 0
      (= text q) 1
      (and (not= (text:find q 1 true) nil) 2) 2
      (and (not= (: (text:lower) :find (q:lower) 1 true) nil)) 3
      0))

(fn name-match? [name wanted]
  "Ob der Name gleich wanted ist; endet wanted auf *, genügt der Anfang."
  (and name
       (if (= (wanted:sub -1) "*")
           (= (name:sub 1 (- (length wanted) 1)) (wanted:sub 1 -2))
           (= name wanted))))

(fn search [q]
  "Alle Elemente, auf die die Anfrage passt: sichtbare zuerst, dann nach Güte des Textes und Vorordnung."
  (let [found []
        registry (names)]
    (for [i 1 (engine.element-count)]
      (let [id (engine.element-at i)]
        (when id
          (let [kind (. kind-names (+ 1 (or (engine.element-kind id) 0)))
                text (engine.element-text id)
                rank (if q.text (rank-text q.text text) 1)
                keep (and (> rank 0)
                          (or (not q.handle) (= id q.handle))
                          (or (not q.name) (name-match? (. registry id) q.name))
                          (or (not q.role) (= (engine.element-role id) q.role))
                          (or (not q.kind) (= kind q.kind))
                          (or (not (and q.exact q.text)) (= rank 1)))]
            (when keep (table.insert found {:id id :rank rank :order i}))))))
    (let [infos []]
      (each [_ hit (ipairs found)]
        (let [info (describe hit.id)]
          (set info.rank hit.rank)
          (set info.order hit.order)
          (table.insert infos info)))
      (table.sort infos
                  (fn [a b]
                    (if (not= (and a.reachable true) (and b.reachable true)) (and a.reachable true)
                        (not= a.visible b.visible) a.visible
                        (not= a.rank b.rank) (< a.rank b.rank)
                        (< a.order b.order))))
      infos)))

(fn info-line [info]
  (let [parts [(.. "@" info.id)]]
    (when info.name (table.insert parts (.. "#" info.name)))
    (table.insert parts info.kind)
    (when info.role (table.insert parts (.. "role:" info.role)))
    (when info.text (table.insert parts (string.format "%q" info.text)))
    (when (and info.label (not info.text)) (table.insert parts (string.format "label=%q" info.label)))
    (table.insert parts (string.format "rect %s %s %s %s" (num-text (. info.rect 1)) (num-text (. info.rect 2))
                                       (num-text (. info.rect 3)) (num-text (. info.rect 4))))
    (table.insert parts (if info.visible (if info.reachable "sichtbar" (.. "verdeckt von " (or info.covered-by "?")))
                            "unsichtbar"))
    (when (and info.visible-rect info.visible)
      (table.insert parts (string.format "mitte %s %s" (num-text (. info.center 1)) (num-text (. info.center 2)))))
    (when (and info.passive info.visible) (table.insert parts "passiv"))
    (when info.selected (table.insert parts "gewählt"))
    (when info.hover (table.insert parts "hover"))
    (when info.pressed (table.insert parts "gedrückt"))
    (when info.focus (table.insert parts "fokus"))
    (when (and info.focus-within (not info.focus)) (table.insert parts "fokus-innen"))
    (table.insert parts (.. "pfad " (if (= info.path "") "-" info.path)))
    (table.concat parts "  ")))

(fn cut [list limit]
  (let [result []]
    (for [i 1 (math.min limit (length list))] (table.insert result (. list i)))
    result))

(fn find-form [rest]
  (let [tokens (tokenize rest)]
    (when (= (length tokens) 0)
      (fail "find braucht eine Suche: #name, \"Text\", role:rolle, kind:art oder @kennung"))
    (let [q (parse-query tokens)]
      (when (or q.point (not q.any?)) (fail "find braucht eine Suche: #name, \"Text\", role:rolle, kind:art oder @kennung"))
      (let [infos (search q)
            shown (cut infos FIND-LIMIT)
            lines [(string.format "%d Treffer%s" (length infos)
                                  (if (> (length infos) FIND-LIMIT) (.. " (die ersten " FIND-LIMIT ")") ""))]]
        (each [_ info (ipairs shown)] (table.insert lines (info-line info)))
        (values (table.concat lines "\n") nil {:count (length infos) :elements (json.array shown)})))))

;;; Ziele

(fn resolve-target [rest]
  "Ziel einer Eingabe: Ort oder gefundenes Element. Liefert x, y, Element (oder nil), Beschreibung des Ziels."
  (let [tokens (tokenize rest)
        q (parse-query tokens)]
    (if q.point
        (values (. q.point 1) (. q.point 2) nil (string.format "(%s, %s)" (num-text (. q.point 1)) (num-text (. q.point 2))))
        q.any?
        (let [infos (search q)
              index (or q.index 1)
              candidates []]
          (each [_ info (ipairs infos)]
            (when (and info.visible info.reachable) (table.insert candidates info)))
          (let [chosen (. candidates index)]
            (if chosen
                (values (. chosen.center 1) (. chosen.center 2) chosen
                        (.. (info-line chosen) (if (> (length candidates) 1)
                                                   (string.format "  (%d weitere Treffer)" (- (length candidates) 1)) "")))
                (if (> (length infos) 0)
                    (let [first (. infos 1)]
                      (fail (.. "gefunden, aber nicht anklickbar: " (info-line first))))
                    (fail (.. "nichts gefunden für: " rest))))))
        (let [(x y) (pointer-position)]
          (values x y nil (string.format "(%s, %s)" (num-text x) (num-text y)))))))

(fn aim-at [query fx fy anyway ox oy]
  "Wie aim, aber auf den Bruchteil (fx, fy) des Rechtecks des Treffers (0 links/oben, 1 rechts/unten, 0.5 die Mitte),
  dazu der Versatz ox, oy in Einheiten der Oberfläche (Vorgabe 0; für einen Ort, der sich aus Maßen des Elements
  ergibt, etwa Zeile und Zeichen eines Textes). Liefert x, y und die Beschreibung des Treffers."
  (let [(first line) (if anyway
                         (let [first (. (search (parse-query (tokenize query))) 1)]
                           (when (not first) (fail (.. "nichts gefunden für: " query)))
                           (values first (info-line first)))
                         (let [(_ _ chosen line) (resolve-target query)]
                           (values chosen line)))
        x (+ (. first.rect 1) (* (. first.rect 3) (or fx 0.5)) (or ox 0))
        y (+ (. first.rect 2) (* (. first.rect 4) (or fy 0.5)) (or oy 0))]
    (set-pointer x y)
    (values x y line)))

(fn aim [query anyway]
  "Setzt den Zeiger auf die Mitte des ersten sichtbaren, erreichbaren Treffers der Suche (gleiche Anfrage wie bei
  find und click: #name, \"Text\" genau, Text enthält, role:, kind:, @kennung). Für Drehbücher des Prüflaufs, die
  statt fester Bildpunkte ein Element nennen. Mit anyway (Wahrheitswert) genügt auch ein Element, das niemand
  trifft (gesperrt, unsichtbar): dann die Mitte seines Rechtecks. Liefert x, y; ohne Treffer ein Fehler."
  (aim-at query 0.5 0.5 anyway 0 0))

;;; Ziehen im Drehbuch

(local grip-state {:active nil})

(fn grip [query dx dy opts]
  "Beginnt einen Zug im Drehbuch. query ist eine Suche wie bei aim oder eine Tabelle {:x :y} mit einem errechneten
  Bildpunkt (etwa dem Bild eines Weltpunkts). Der Zeiger geht auf den Bruchteil opts.fx, opts.fy (Vorgabe Mitte) des
  Treffers, dazu der Versatz opts.ox, opts.oy (wie aim-at; opts.anyway wie bei aim), und die Taste opts.button (Nummer,
  Vorgabe 1) wird gedrückt; mit opts.hold false bleibt sie los und nur der Zeiger zieht weiter. Danach rückt grip-step
  (je Schritt aus (every ...)) den Zeiger um dx, dy (Einheiten der Oberfläche) weiter; grip-release lässt los. Die
  Strecke bleibt eine Zahl des Drehbuchs, nur der Start kommt aus dem Element. Druck und Zeiger kommen zusammen im
  nächsten Schritt an (aus init: im Schritt 1); der erste grip-step nach dem Aufruf rückt zum Schritt danach weiter."
  (let [o (or opts {})
        button (or o.button 1)
        (x y line) (if (= (type query) :table)
                       (do (set-pointer query.x query.y)
                           (values query.x query.y "Bildpunkt"))
                       (aim-at query o.fx o.fy o.anyway o.ox o.oy))]
    (when (not= o.hold false)
      (tset (control-state) :buttons button true)
      (engine.control-button button true))
    (set grip-state.active {: dx : dy :button (if (= o.hold false) nil button)})
    (values x y line)))

(fn grip-step []
  "Je Schritt aus (every ...) des Drehbuchs: rückt einen begonnenen Zug um dx, dy weiter."
  (let [g grip-state.active]
    (when g
      (let [(x y) (pointer-position)]
        (set-pointer (+ x g.dx) (+ y g.dy))))))

(fn grip-release []
  "Lässt die Taste des Zuges los und beendet ihn."
  (let [g grip-state.active]
    (when g
      (when g.button
        (tset (control-state) :buttons g.button nil)
        (engine.control-button g.button false))
      (set grip-state.active nil))))

;;; Zustand des Zeigers

(fn pointer-info []
  (let [(x y) (pointer-position)
        hover (engine.hovered-element)
        shape (engine.pointer-shape)
        s (control-state)
        held []]
    (each [name number (pairs button-numbers)]
      (when (. s.buttons number) (table.insert held name)))
    (table.sort held)
    {:x (num x) :y (num y) :hover hover :hover-info (when hover (let [i (describe hover)] {:name i.name :role i.role :text i.text :kind i.kind :path i.path}))
     :shape (. shape-names (+ shape 1)) :buttons (json.array held)}))

(fn pointer-text [info]
  (let [lines [(string.format "Zeiger %s %s, Form %s%s" (num-text info.x) (num-text info.y) (or info.shape "?")
                              (if (> (length info.buttons) 0) (.. ", gehalten: " (table.concat info.buttons ",")) ""))]]
    (if info.hover-info
        (table.insert lines (string.format "  darunter @%d %s%s%s  pfad %s" info.hover
                                           (if info.hover-info.name (.. "#" info.hover-info.name " ") "")
                                           info.hover-info.kind
                                           (if info.hover-info.text (.. " " (string.format "%q" info.hover-info.text)) "")
                                           (if (= info.hover-info.path "") "-" info.hover-info.path)))
        (table.insert lines "  darunter nichts"))
    (table.concat lines "\n")))

(fn pointer-result [prefix]
  "Antwort eines Auftrags: ok, Satz und Zustand des Zeigers."
  (let [info (pointer-info)]
    (values true (.. prefix "\n" (pointer-text info)) {:pointer info})))

;;; Eingaben

(fn button-of [word]
  (let [number (. button-numbers word)]
    (when (not number) (fail (.. "unbekannte Maustaste: " word " (left, middle, right)")))
    number))

(fn split-button [rest]
  "Löst eine Maustaste am Anfang ab, wenn danach noch etwas folgt oder sie allein steht. Liefert Taste und den Rest."
  (let [(word after) (rest:match "^(%a+)%s*(.-)$")]
    (if (and word (. button-numbers (word:lower)))
        (values (. button-numbers (word:lower)) after)
        (values 1 rest))))

(fn press-action [number]
  (fn []
    (tset (. (control-state) :buttons) number true)
    (engine.control-button number true)))

(fn release-action [number]
  (fn []
    (tset (. (control-state) :buttons) number nil)
    (engine.control-button number false)))

(fn glide-actions [x y steps]
  "Aktionen, die den Zeiger in steps Schritten vom jetzigen Ort nach (x, y) führen."
  (let [actions []
        (x0 y0) (pointer-position)]
    (for [k 1 steps]
      (let [f (/ k steps)
            tx (+ x0 (* (- x x0) f))
            ty (+ y0 (* (- y y0) f))]
        (table.insert actions (fn [] (set-pointer tx ty)))))
    actions))

(fn after-job [actions sentence settle]
  "Auftrag, der am Ende einen Satz (Text oder Funktion) und den Zustand des Zeigers meldet."
  (make-job actions
            (fn []
              (let [info (pointer-info)
                    line (if (= (type sentence) :function) (sentence) sentence)]
                (values true (.. line "\n" (pointer-text info)) {:pointer info})))
            settle))

(fn parse-numbers [rest count label]
  (let [found []]
    (each [word (rest:gmatch "%S+")]
      (let [n (tonumber word)]
        (when (not n) (fail (.. label ": Zahl erwartet, nicht " word)))
        (table.insert found n)))
    (when (< (length found) count) (fail (.. label " braucht " count " Zahlen")))
    found))

(fn drag-actions [x1 y1 x2 y2 steps button]
  (let [actions []]
    (table.insert actions (fn [] (set-pointer x1 y1)))
    (table.insert actions (press-action button))
    (for [k 1 steps]
      (let [f (/ k steps)
            tx (+ x1 (* (- x2 x1) f))
            ty (+ y1 (* (- y2 y1) f))]
        (table.insert actions (fn [] (set-pointer tx ty)))))
    (table.insert actions (release-action button))
    actions))

(local key-aliases {:enter :return :esc :escape :ctrl :lctrl :control :lctrl :shift :lshift :alt :lalt
                    :meta :lgui :super :lgui :gui :lgui :del :delete :pgup :page-up :pgdn :page-down
                    :pageup :page-up :pagedown :page-down :ins :insert :bksp :backspace})
(local modifier-codes {224 true 225 true 226 true 227 true 228 true 229 true 230 true 231 true})

(fn key-code [name]
  (let [lower (name:lower)
        key (or (. key-aliases lower) lower)
        code (. engine.keys key)]
    (when (not code) (fail (.. "unbekannte Taste: " name)))
    code))

(fn parse-combo [text]
  "ctrl+shift+s → Liste von Scancodes (Umschalter zuerst, die Taste zuletzt)."
  (let [codes []
        parts []]
    (each [part (text:gmatch "[^+]+")] (table.insert parts part))
    (when (= (length parts) 0) (fail (.. "Taste erwartet: " text)))
    (each [i part (ipairs parts)]
      (let [code (key-code part)]
        (when (and (< i (length parts)) (not (. modifier-codes code)))
          (fail (.. "vor der Taste nur Umschalter (ctrl, shift, alt, gui): " text)))
        (table.insert codes code)))
    codes))

(fn keys-down-action [codes]
  (fn []
    (let [s (control-state)]
      (each [_ code (ipairs codes)]
        (tset s.keys code true)
        (engine.control-key code true)))))

(fn keys-up-action [codes]
  (fn []
    (let [s (control-state)]
      (for [i (length codes) 1 -1]
        (let [code (. codes i)]
          (tset s.keys code nil)
          (engine.control-key code false))))))

(fn combos-of [rest]
  (let [combos []]
    (each [word (rest:gmatch "%S+")] (table.insert combos (parse-combo word)))
    (when (= (length combos) 0) (fail "Taste erwartet, etwa key ctrl+s, key enter, key escape"))
    combos))

(fn all-codes [rest]
  (let [codes []]
    (each [_ combo (ipairs (combos-of rest))]
      (each [_ code (ipairs combo)] (table.insert codes code)))
    codes))

(fn strip-quotes [text]
  "\"…\" um den ganzen Text entfernen (für Leerzeichen am Rand); \\n, \\t und \\\\ darin zählen als Zeichen."
  (let [inner (text:match "^\"(.*)\"$")]
    (if inner
        (let [(result) (inner:gsub "\\(.)" (fn [c] (if (= c "n") "\n" (= c "t") "\t" c)))]
          result)
        text)))

(fn click-form [rest button count]
  (let [(x y _ description) (resolve-target rest)
        actions (glide-actions x y 1)]
    (for [_ 1 count]
      (table.insert actions (press-action button))
      (table.insert actions (release-action button)))
    (values ""
            (after-job actions (fn [] (string.format "%s %s auf %s" (if (= count 2) "Doppelklick" "Klick")
                                                     (. {1 "links" 2 "Mitte" 3 "rechts"} button) description))))))

;;; Befehle des Registers

(fn commands-host []
  (let [commands (require :editor_commands)
        host (commands.host)]
    (when (not host)
      (fail "Dieses Programm hat kein Befehlsregister gemeldet (editor_commands.set-host)."))
    (values commands host)))

(fn commands-form [rest]
  (let [(commands host) (commands-host)
        context (host.context)
        entries (commands.items {:context context :palette true :shortcut host.shortcut})
        needle (rest:lower)
        lines []
        shown []]
    (each [_ entry (ipairs entries)]
      (let [haystack (: (.. entry.id " " entry.label " " entry.group) :lower)]
        (when (or (= needle "") (haystack:find needle 1 true))
          (table.insert shown {:id entry.id :label entry.label :group entry.group :shortcut entry.shortcut
                               :enabled entry.enabled :checked entry.checked})
          (table.insert lines (string.format "%s  %q  [%s]%s  %s%s" entry.id entry.label entry.group
                                             (if entry.shortcut (.. "  " entry.shortcut) "")
                                             (if entry.enabled "aktiv" "gesperrt")
                                             (if entry.checked "  angehakt" ""))))))
    (table.insert lines 1 (string.format "%d Befehle" (length shown)))
    (values (table.concat lines "\n") nil {:count (length shown) :commands (json.array shown)})))

(fn run-form [rest]
  (when (= rest "") (fail "run braucht eine Befehlskennung (siehe commands)"))
  (let [(commands host) (commands-host)
        context (host.context)
        record (commands.find rest)]
    (when (not record) (fail (.. "unbekannter Befehl: " rest)))
    (when (not (commands.enabled? rest context)) (fail (.. "gesperrt: " record.label)))
    (var outcome nil)
    (values ""
            (make-job [(fn [] (set outcome (host.invoke rest)))]
                      (fn []
                        (values (not= outcome false)
                                (string.format "Befehl %s (%s) %s" rest record.label
                                               (if (= outcome false) "abgelehnt" "ausgeführt"))
                                {:command rest :ok (not= outcome false)}))))))

;;; Die Kurzformen: je Wort eine Funktion (Rest) → Text, Auftrag, Daten

(fn pointer-form [rest]
  (if (= rest "")
      (let [info (pointer-info)]
        (values (pointer-text info) nil {:pointer info}))
      (let [n (parse-numbers rest 2 "pointer")
            x (. n 1)
            y (. n 2)]
        (values ""
                (after-job [(fn [] (set-pointer x y))] (fn [] (string.format "Zeiger auf (%s, %s)" (num-text x) (num-text y))) 1)))))

(fn move-form [rest]
  (let [(xs ys ns) (rest:match "^(%-?[%d%.]+)%s+(%-?[%d%.]+)%s*(%d*)$")]
    (if xs
        (let [x (tonumber xs)
              y (tonumber ys)
              steps (math.max 1 (or (tonumber ns) MOVE-STEPS))]
          (values "" (after-job (glide-actions x y steps) (fn [] (string.format "Zeiger nach (%s, %s)" (num-text x) (num-text y))))))
        (let [(x y _ description) (resolve-target rest)]
          (values "" (after-job (glide-actions x y MOVE-STEPS) (fn [] (.. "Zeiger auf " description))))))))

(fn button-form [word rest]
  (let [number (if (= rest "") 1 (button-of (rest:lower)))
        down? (= word :down)]
    (values "" (after-job [(if down? (press-action number) (release-action number))]
                          (fn [] (.. "Maustaste " (if down? "gedrückt" "losgelassen")))))))

(fn drag-form [rest]
  (let [n (parse-numbers rest 4 "drag")
        steps (math.max 1 (math.floor (or (. n 5) DRAG-STEPS)))]
    (values "" (after-job (drag-actions (. n 1) (. n 2) (. n 3) (. n 4) steps 1)
                          (fn [] (string.format "Gezogen von (%s, %s) nach (%s, %s) in %d Schritten"
                                                (num-text (. n 1)) (num-text (. n 2)) (num-text (. n 3)) (num-text (. n 4)) steps))))))

(fn dragby-form [rest]
  ;; dragby <Ziel> dx dy [n]: vom Mittelpunkt des Ziels um dx, dy.
  (let [(front dx dy steps) (rest:match "^(.-)%s+(%-?[%d%.]+)%s+(%-?[%d%.]+)%s*(%d*)$")]
    (when (not front) (fail "dragby <Ziel> dx dy [Schritte]"))
    (let [(x y _ description) (resolve-target front)
          ddx (tonumber dx)
          ddy (tonumber dy)
          n (math.max 1 (or (tonumber steps) DRAG-STEPS))]
      (values "" (after-job (drag-actions x y (+ x ddx) (+ y ddy) n 1)
                            (fn [] (string.format "Gezogen von %s um (%s, %s) in %d Schritten" description
                                                  (num-text ddx) (num-text ddy) n)))))))

(fn wheel-form [rest]
  (let [n (parse-numbers rest 1 "wheel")
        dy (. n 1)
        dx (or (. n 2) 0)]
    (values "" (after-job [(fn [] (engine.control-wheel dx dy))]
                          (fn [] (string.format "Rad %s senkrecht, %s waagerecht" (num-text dy) (num-text dx)))))))

(fn split-combo [codes]
  "Umschalter und Taste einer Kombination getrennt: die Umschalter (alle außer dem letzten Code) und die Taste."
  (values (icollect [i code (ipairs codes)] (when (< i (length codes)) code)) [(. codes (length codes))]))

(fn key-form [rest]
  ;; Wie an einer Tastatur: Umschalter einen Schritt vor der Taste drücken und einen Schritt nach ihr loslassen. In
  ;; einem Schritt gedrückt kämen die Ereignisse in der Folge der Scancodes an (K vor Strg), und die Taste sähe den
  ;; Umschalter nicht.
  (let [actions []]
    (each [_ codes (ipairs (combos-of rest))]
      (let [(mods key) (split-combo codes)]
        (when (> (length mods) 0) (table.insert actions (keys-down-action mods)))
        (table.insert actions (keys-down-action key))
        (table.insert actions (keys-up-action key))
        (when (> (length mods) 0) (table.insert actions (keys-up-action mods)))))
    (values "" (after-job actions (fn [] (.. "Taste " rest))))))

(fn hold-form [rest]
  (let [(combo steps) (rest:match "^(%S+)%s+(%d+)$")]
    (when (not combo) (fail "hold <Taste> <Schritte>, etwa hold shift+a 30"))
    (let [codes (parse-combo combo)
          count (math.max 1 (tonumber steps))
          actions [(keys-down-action codes)]]
      (for [_ 2 count] (table.insert actions (fn [])))
      (table.insert actions (keys-up-action codes))
      (values "" (after-job actions (fn [] (string.format "Taste %s %d Schritte gehalten" combo count)))))))

(fn repeat-form [rest]
  ;; repeat <Taste> [n] täuscht n Wiederholungen der gehaltenen Taste vor (SDL `repeat`), je eine in einem Schritt.
  (let [(combo count) (rest:match "^(%S+)%s*(%d*)$")]
    (when (not combo) (fail "repeat <Taste> [n], nach keydown, etwa repeat right 5"))
    (let [codes (parse-combo combo)
          code (. codes (length codes))
          n (math.max 1 (or (tonumber count) 1))
          actions []]
      (when (not (. (control-state) :keys code))
        (fail (.. "repeat: die Taste " combo " wird nicht gehalten (erst keydown)")))
      (for [_ 1 n] (table.insert actions (fn [] (engine.control-repeat code))))
      (values "" (after-job actions (fn [] (string.format "Taste %s %d Mal wiederholt" combo n)))))))

(fn type-form [rest]
  (when (= rest "") (fail "type braucht einen Text"))
  (let [text (strip-quotes rest)]
    (values "" (after-job [(fn [] (engine.type-text text))] (fn [] (string.format "Getippt: %q" text))))))

(fn release-form [rest]
  (values "" (after-job [(fn []
                           (let [s (control-state)]
                             (set s.x nil)
                             (set s.y nil)
                             (set s.buttons {})
                             (set s.keys {})
                             (engine.control-release)))]
                        "Alle Eingaben des Kanals zurückgegeben; die Maus des Fensters gilt wieder" 1)))

;; Wort → {Funktion braucht-Kanal}
(local forms
  {:find [find-form false]
   :commands [commands-form false]
   :run [run-form true]
   :pointer [pointer-form false]
   :move [move-form true]
   :hover [(fn [rest] (let [(x y _ description) (resolve-target rest)]
                        (values "" (after-job (glide-actions x y MOVE-STEPS) (fn [] (.. "Zeiger auf " description))))))
           true]
   :down [(fn [rest] (button-form :down rest)) true]
   :up [(fn [rest] (button-form :up rest)) true]
   :click [(fn [rest] (let [(number after) (split-button rest)] (click-form after number 1))) true]
   :rclick [(fn [rest] (click-form rest 3 1)) true]
   :dclick [(fn [rest] (let [(number after) (split-button rest)] (click-form after number 2))) true]
   :drag [drag-form true]
   :dragby [dragby-form true]
   :wheel [wheel-form true]
   :key [key-form true]
   :keydown [(fn [rest] (values "" (after-job [(keys-down-action (all-codes rest))] (fn [] (.. "Taste gehalten: " rest))))) true]
   :keyup [(fn [rest] (values "" (after-job [(keys-up-action (all-codes rest))] (fn [] (.. "Taste losgelassen: " rest))))) true]
   :hold [hold-form true]
   :repeat [repeat-form true]
   :type [type-form true]
   :release [release-form true]})

(fn verb? [word]
  (not= (. forms word) nil))

(fn short [word rest context]
  "Kurzform des Kanals (context.channel: ob ein Kanal wartet). Liefert: ob es eine war, ok, Text, Auftrag (oder nil),
  Daten (oder nil)."
  (let [entry (. forms word)]
    (if (not entry)
        (values false)
        (let [(form needs-channel) (table.unpack entry)]
          (if (and needs-channel (not context.channel))
              (values true false (.. "Fehler: " word " gibt es nur über den Kanal (--listen): Eingaben brauchen Schritte, auf die er wartet."))
              (let [(ok text job data) (pcall form rest)]
                (if ok
                    (values true true text job data)
                    (values true false (.. "Fehler: " (tostring text))))))))))

;;; Antworten als JSON

(fn plain [value depth]
  "Ein Wert aus einem Ausdruck als JSON-tauglicher Wert: Zahlen, Texte, Wahrheitswerte und Tabellen daraus; alles
  andere (Funktionen, Structs, tiefe Tabellen) als Text, wie Fennel es zeigt."
  (let [kind (type value)
        level (or depth 0)]
    (if (= value nil) json.null
        (= kind :number) (if (or (not= value value) (= value math.huge) (= value (- math.huge))) (tostring value) value)
        (or (= kind :string) (= kind :boolean)) value
        (and (= kind :table) (json.array? value))
        (let [list []]
          (each [i item (ipairs value)] (tset list i (plain item (+ level 1))))
          (json.array list))
        (and (= kind :table) (< level 6) (= (getmetatable value) nil))
        (do
          (var count 0)
          (each [_ _ (pairs value)] (set count (+ count 1)))
          (if (= count 0) (json.array [])
              (and (> (length value) 0) (= (length value) count))
              (let [list []]
                (each [i item (ipairs value)] (tset list i (plain item (+ level 1))))
                (json.array list))
              (let [result {}]
                (each [key item (pairs value)] (tset result (tostring key) (plain item (+ level 1))))
                result)))
        (let [fennel (require :fennel)]
          (fennel.view value {:depth 3 :one-line? true})))))

(fn reply-json [step paused scale ok text data]
  "Der JSON-Text einer Antwort: {ok, step, paused, scale, text, result}."
  (let [body {:ok (and ok true) :step step :paused (and paused true) :scale scale :text (tostring text)}]
    (when data (set body.result (plain data 0)))
    (json.encode body)))

{: short : verb? : reply-json : plain : set-pointer : aim : aim-at : grip : grip-step : grip-release}
