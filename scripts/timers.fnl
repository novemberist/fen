;; Zeitgeber für die Spiellogik: „in n Sekunden“, „sobald X gilt, spätestens nach n Sekunden“, „alle n Sekunden“.
;; Sie laufen in den festen Schritten der Spiellogik und sind wiederholbar: Gleiche Läufe rufen dasselbe im selben
;; Schritt in derselben Folge.
;;
;;   (local {: after : every : once-when : cancel : step-timers : define-task} (require :timers))
;;   (step-timers dt)                                    ; in update, jeden Schritt
;;   (after 5 (fn [] (unlock state.gate)))               ; in fünf Sekunden
;;   (set state.alarm (every 0.5 (fn [] (flash))))       ; alle halbe Sekunde, bis (cancel state.alarm)
;;   (once-when (fn [] (passable? door)) 4 swing)        ; sobald die Tür offen ist, spätestens nach 4 s
;;   (once-when near? 6 swing :drop)                     ; … läuft die Frist ab, verfällt er
;;   (once-when near? 6 swing give-up)                   ; … oder es läuft stattdessen give-up
;;   (once-when ready? nil go)                           ; ohne Frist: wartet, bis die Bedingung gilt
;;   (cancel state.alarm)                                ; wahr, wenn er noch wartete
;;
;; Benannte Aufgaben, für den Spielstand: Eine Funktion lässt sich nicht speichern, ein Name schon.
;;   (define-task :open-lock (fn [data] (unlock (door-named data.door))))    ; einmal beim Laden des Skripts
;;   (after 5 :open-lock {:door "Tor"})                  ; die Daten bekommt die Aufgabe als einzigen Wert
;;   (once-when :door-open? 4 :swing-in :drop {:door "Tor"})   ; Bedingung, Aufgabe und Ersatz beim Namen
;;   (local stand (capture-timers))                      ; schlichte Tabelle für saves.fnl; zweiter Wert: wie viele
;;                                                       ; Zeitgeber fehlen (Funktionen oder ungültige Daten)
;;   (restore-timers stand)                              ; ersetzt alle Zeitgeber durch die des Stands
;; Die Daten sind schlicht: Zahlen, Texte, Wahrheitswerte und Tabellen daraus; Schlüssel nur Zahl, Text oder
;; Wahrheitswert, wie bei saves.fnl. Auf Dinge verweist man mit einem
;; Schlüssel des Spiels (dem Namen der Tür), nicht mit dem Ding. Funktionen und benannte Aufgaben lassen sich mischen;
;; im Spielstand stehen nur Zeitgeber, bei denen Aufgabe, Bedingung und Ersatz Namen sind. Die Namen run und drop
;; sind vergeben (was bei Ablauf der Frist geschieht).
;;
;; Regeln:
;; - Die Uhr der Zeitgeber zählt die dt aus step-timers. Fällig ist ein Zeitgeber in dem Schritt, in dem sie seine
;;   Zeit erreicht (auf ein Millionstel genau: 2,5 s sind bei 60 Schritten je Sekunde genau 150 Schritte).
;; - Je Schritt gehen die Zeitgeber einmal in der Reihenfolge des Anlegens durch: Sind zwei im selben Schritt fällig,
;;   läuft der früher angelegte zuerst. Eine Bedingung wird in jedem Schritt einmal gefragt, an ihrer Stelle in
;;   dieser Folge.
;; - Was ein Rückruf anlegt, läuft frühestens im nächsten Schritt, auch (after 0 …). Was er abbricht, läuft nicht
;;   mehr, auch wenn es in diesem Schritt noch an der Reihe gewesen wäre. Ein wiederkehrender darf sich in seinem
;;   Rückruf selbst abbrechen.
;; - Ein wiederkehrender läuft höchstens einmal je Schritt und holt nichts nach; seine Zeiten liegen im Raster
;;   seines Abstands (kein Wegdriften), solange der Abstand nicht kürzer ist als ein Schritt.
;; - Nach Abbruch oder Leeren in einer Bedingung laufen weder Aufgabe noch Ersatz. Ein Fehler in Bedingung,
;;   Aufgabe oder Ersatz wird einmal gemeldet und beendet den Zeitgeber; die übrigen laufen im selben Schritt weiter.
;; - engine.clear-world verwirft alle Zeitgeber und stellt die Uhr auf null; die benannten Aufgaben bleiben.
;; - (report :timers) aus reports.fnl zeigt, was wartet.
;; step-timers legt nichts an, solange nur gewartet wird (das Anlegen eines Zeitgebers legt ihn an).
;; Setzt nur engine.on-clear voraus und läuft unter LuaJIT allein.
(import-macros {: mutable-struct} :types-macros)
(local engine (require :engine))

;; id: Nummer in der Reihenfolge des Anlegens (bleibt über einen Spielstand); kind: :after, :every oder :when;
;; at: die Zeit der Uhr, zu der er fällig ist (bei :when die Frist oder nil); period: Abstand eines wiederkehrenden;
;; run: was läuft (Funktion oder Name einer Aufgabe); check: die Bedingung (bei :when); late: was bei Ablauf der
;; Frist geschieht (nil oder :run: run läuft trotzdem, :drop: nichts, sonst Funktion oder Name); data: was run,
;; check und late als Wert bekommen; state: :waiting, :done oder :cancelled.
(mutable-struct Timer [id kind at period run check late data state])

;; list: die Zeitgeber in der Reihenfolge des Anlegens; clock: die Uhr; next: die nächste Nummer; tasks: die
;; benannten Aufgaben; epoch zählt, wie oft alles verworfen wurde (ein Durchgang, in dem das geschieht, endet).
;; Überlebt F5; die Aufgaben meldet das Skript beim Neuladen neu an.
(local shared (or (rawget _G :__engine-timers)
                  (let [fresh {:list [] :clock 0 :next 1 :tasks {} :epoch 0}]
                    (rawset _G :__engine-timers fresh)
                    fresh)))

;; Fällig ist, was die Uhr bis auf diese Spanne erreicht hat: Die Summe vieler Schritte von 1/60 s liegt um
;; Rundungsreste neben dem glatten Wert.
(local slack 1e-6)
;; Was bei Ablauf der Frist geschieht, wenn es kein Name einer Aufgabe ist.
(local reserved {:run true :drop true})
(local kinds {:after true :every true :when true})

(fn finite? [x]
  (and (= (type x) :number) (= x x) (< (math.abs x) math.huge)))

(fn forget-restore []
  (set shared.restored nil)
  (set shared.restore-live nil)
  (set shared.restore-notes nil))

(fn same-data? [a b depth]
  "Gleiche schlichte Stände, auch nach decode als zwei verschiedene Tabellen; nur beim Laden gerufen."
  (if (not= (type a) (type b)) false
      (not= (type a) :table) (= a b)
      (>= depth 12) false
      (do
        (var same true)
        (each [key value (pairs a) &until (not same)]
          (set same (same-data? value (. b key) (+ depth 1))))
        (each [key (pairs b) &until (not same)]
          (when (= (. a key) nil) (set same false)))
        same)))

(fn drop-all []
  "Verwirft alle Zeitgeber und stellt Uhr und Nummern zurück; die benannten Aufgaben bleiben."
  (forget-restore)
  (let [list shared.list]
    (for [index (length list) 1 -1]
      (tset (. list index) :state :cancelled)
      (tset list index nil)))
  (set shared.clock 0)
  (set shared.next 1)
  (set shared.epoch (+ shared.epoch 1)))

(engine.on-clear :timers drop-all)

(fn define-task [name action]
  "Meldet eine Aufgabe unter einem Namen an: eine Funktion, die die Daten ihres Zeitgebers bekommt. Derselbe Name
  ersetzt die frühere (beim Neuladen des Skripts). Liefert den Namen."
  (when (or (not= (type name) :string) (= name "") (. reserved name))
    (error (.. "define-task: Der Name einer Aufgabe ist ein Text, nicht leer und weder run noch drop (bekommen: "
               (tostring name) ")") 2))
  (when (not= (type action) :function)
    (error (.. "define-task " name ": Die Aufgabe ist eine Funktion") 2))
  (forget-restore)
  (tset shared.tasks name action)
  name)

(fn known [what role]
  "Bricht ab, wenn what weder eine Funktion noch der Name einer angemeldeten Aufgabe ist."
  (let [kind (type what)]
    (when (and (not= kind :function) (not (and (= kind :string) (. shared.tasks what))))
      (error (.. "timers: " role " ist eine Funktion oder der Name einer mit define-task angemeldeten Aufgabe (bekommen: "
                 (tostring what) ")") 3))))

(fn call [what data]
  "Ruft eine Funktion oder die Aufgabe dieses Namens mit den Daten."
  (if (= (type what) :string)
      (let [task (. shared.tasks what)]
        (when (not task)
          (error (.. "timers: Die Aufgabe " what " ist nicht angemeldet (define-task)") 0))
        (task data))
      (what data)))

(local errors (or shared.errors []))
(set shared.errors errors)

(fn report-errors []
  "Gibt Wiederholungen gleicher Fehler gesammelt aus; die erste Meldung steht sofort am Fehlerort."
  (each [_ entry (ipairs errors)]
    (when (> entry.count entry.reported)
      (io.write "Skriptfehler in Zeitgeber: " entry.key " (" (tostring entry.count)
                " Meldungen insgesamt)\n")
      (set entry.reported entry.count)))
  (io.flush))

;; Die VM fragt den Hook auch im Paket beim Beenden ab; F5 erhält dieselben Zähler.
(rawset _G :engine_timer_errors_report report-errors)

(fn report-error [timer message]
  (let [text (tostring message)
        key (or (string.match text "^[^\n]+") text)]
    (var found nil)
    (each [_ entry (ipairs errors) &until found]
      (when (= entry.key key) (set found entry)))
    (if found
        (set found.count (+ found.count 1))
        (do
          (table.insert errors {: key :count 1 :reported 1})
          (io.write "Skriptfehler in Zeitgeber " (tostring timer.id))
          (when engine.step-number (io.write ", Schritt " (tostring (engine.step-number))))
          (io.write ": " text "\n")
          (io.flush)))))

(fn attempt [timer what]
  ;; Fester Aufruf samt Argumenten statt einer Closure je Zeitgeber. Im Entwicklungsmodus braucht die
  ;; Meldungsfunktion wie bei init/update den noch vorhandenen Fehlerstapel (xpcall); im Paket genügt pcall.
  (var (ok result) (values nil nil))
  (let [handler (rawget _G :engine_error_handler)]
    (if handler
        (set (ok result) (xpcall call handler what timer.data))
        (set (ok result) (pcall call what timer.data))))
  (when (not ok)
    (when (= timer.state :waiting) (set timer.state :done))
    (report-error timer result))
  (values ok result))

(fn add [kind at period run check late data]
  (forget-restore)
  (let [timer (Timer shared.next kind at period run check late data :waiting)]
    (set shared.next (+ shared.next 1))
    (table.insert shared.list timer)
    timer))

(fn after [seconds what data]
  "Ruft what (Funktion oder Name einer Aufgabe) einmal, sobald seconds Sekunden um sind; data bekommt es als Wert.
  Liefert den Zeitgeber (für cancel)."
  (when (not (finite? seconds)) (error "after: Die Zeit ist eine Zahl in Sekunden" 2))
  (known what "Was nach der Zeit läuft")
  (add :after (+ shared.clock (math.max 0 seconds)) nil what nil nil data))

(fn every [seconds what data]
  "Ruft what alle seconds Sekunden, zum ersten Mal nach seconds, bis cancel ihn abbricht. Liefert den Zeitgeber."
  (when (or (not (finite? seconds)) (<= seconds 0)) (error "every: Der Abstand ist eine Zahl über null in Sekunden" 2))
  (known what "Was wiederkehrt")
  (add :every (+ shared.clock seconds) seconds what nil nil data))

(fn once-when [check deadline what late data]
  "Ruft what einmal, sobald check (Funktion oder Name einer Aufgabe, mit data gerufen) etwas Wahres liefert,
  spätestens nach deadline Sekunden (nil: ohne Frist). late sagt, was bei Ablauf der Frist geschieht: nil oder :run
  ruft what trotzdem, :drop lässt den Zeitgeber verfallen, eine Funktion oder der Name einer Aufgabe läuft
  stattdessen. Liefert den Zeitgeber."
  (when (and (not= deadline nil) (not (finite? deadline)))
    (error "once-when: Die Frist ist eine Zahl in Sekunden oder nil" 2))
  (known check "Die Bedingung")
  (known what "Was läuft, sobald die Bedingung gilt")
  (when (and (not= late nil) (not (. reserved late))) (known late "Was bei Ablauf der Frist läuft"))
  (add :when (and deadline (+ shared.clock (math.max 0 deadline))) nil what check late data))

(fn find [id]
  (var found nil)
  (let [list shared.list]
    (for [index 1 (length list) &until found]
      (when (= (. list index :id) id) (set found (. list index)))))
  found)

(fn cancel [timer]
  "Bricht einen Zeitgeber ab (der Zeitgeber selbst oder seine Nummer). Wahr, wenn er noch wartete."
  (let [it (if (= (type timer) :number) (find timer) timer)]
    (if (and it (= it.state :waiting))
        (do
          (forget-restore)
          (set it.state :cancelled)
          true)
        false)))

(fn waiting? [timer]
  "Ob der Zeitgeber noch wartet (weder gelaufen noch abgebrochen); auch mit seiner Nummer."
  (let [it (if (= (type timer) :number) (find timer) timer)]
    (if (and it (= it.state :waiting)) true false)))

(fn sweep []
  "Nimmt aus der Liste, was nicht mehr wartet; die Reihenfolge der übrigen bleibt."
  (let [list shared.list
        total (length list)]
    (var kept 0)
    (for [index 1 total]
      (let [timer (. list index)]
        (when (= timer.state :waiting)
          (set kept (+ kept 1))
          (when (not= kept index) (tset list kept timer)))))
    (for [index total (+ kept 1) -1]
      (tset list index nil))))

(fn step-timers [dt]
  "Ein Schritt der Zeitgeber: stellt die Uhr um dt vor und ruft, was fällig ist, in der Reihenfolge des Anlegens."
  (forget-restore)
  (set shared.clock (+ shared.clock dt))
  (let [list shared.list
        ;; Nur was zu Beginn des Schritts wartete: Was ein Rückruf anlegt, kommt im nächsten.
        count (length list)
        epoch shared.epoch]
    (when (> count 0)
      (var index 1)
      (while (and (<= index count) (= epoch shared.epoch))
        (let [timer (. list index)
              now (+ shared.clock slack)]
          (set index (+ index 1))
          (when (= timer.state :waiting)
            (if (= timer.kind :when)
                (let [(ok ready) (attempt timer timer.check)]
                  ;; Eine Bedingung darf abbrechen, die Welt leeren oder einen Stand laden. Erst danach
                  ;; entscheiden: Ihr Ergebnis darf keinen alten Zeitgeber wiederbeleben.
                  (when (and ok (= epoch shared.epoch) (= timer.state :waiting))
                    (if ready
                        (do
                          (set timer.state :done)
                          (attempt timer timer.run))
                        (and timer.at (>= now timer.at))
                        (let [late timer.late]
                          (set timer.state :done)
                          (if (= late :drop) nil
                              (or (= late nil) (= late :run)) (attempt timer timer.run)
                              (attempt timer late))))))
                (>= now timer.at)
                (if (= timer.kind :every)
                    (let [following (+ timer.at timer.period)]
                      ;; Im Raster des Abstands; wer hinterherhinkt, holt nicht nach.
                      (set timer.at (if (< following shared.clock) shared.clock following))
                      (attempt timer timer.run))
                    (do
                      (set timer.state :done)
                      (attempt timer timer.run)))))))
      (when (= epoch shared.epoch) (sweep)))))

;; --- Spielstand ---

(fn plain? [value depth limit]
  "Ob sich ein Wert speichern lässt: Zahl, Text, Wahrheitswert, nil oder eine Tabelle daraus (bis acht Ebenen)."
  (let [kind (type value)]
    (if (or (= kind :number) (= kind :string) (= kind :boolean) (= kind :nil)) true
        (and (= kind :table) (< depth (or limit 8)))
        (do
          (var sound true)
          (each [key inner (pairs value) &until (not sound)]
            (let [key-kind (type key)]
              (set sound (and (or (= key-kind :number) (= key-kind :string) (= key-kind :boolean))
                              (plain? inner (+ depth 1) limit)))))
          sound)
        false)))

(fn copy [value]
  (if (= (type value) :table)
      (let [fresh {}]
        (each [key inner (pairs value)]
          (tset fresh key (copy inner)))
        (setmetatable fresh (getmetatable value)))
      value))

(fn storable? [timer]
  "Ob der Zeitgeber in einen Spielstand passt: Aufgabe, Bedingung und Ersatz sind Namen, die Daten schlicht."
  (and (= (type timer.run) :string)
       (or (= timer.check nil) (= (type timer.check) :string))
       (or (= timer.late nil) (= (type timer.late) :string))
       (plain? timer.data 0)))

(fn capture-timers []
  "Der Stand der Zeitgeber als schlichte Tabelle für einen Spielstand (saves.fnl): die Uhr, die nächste Nummer und
  jeder wartende Zeitgeber, dessen Aufgabe, Bedingung und Ersatz Namen sind, mit einer Kopie seiner Daten. Zweiter
  Wert und Feld lost: wie viele wartende fehlen, weil sie eine Funktion tragen oder Daten, die sich nicht speichern
  lassen. Legt Tabellen an: nicht je Schritt rufen."
  (let [kept []]
    (var lost 0)
    (each [_ timer (ipairs shared.list)]
      (when (= timer.state :waiting)
        (if (storable? timer)
            (table.insert kept {:id timer.id :kind timer.kind :at timer.at :period timer.period :run timer.run
                                :check timer.check :late timer.late :data (copy timer.data)})
            (set lost (+ lost 1)))))
    (values {:version 1 :clock shared.clock :next shared.next :timers kept : lost} lost)))

(fn task-name? [name]
  (and (= (type name) :string) (not= (. shared.tasks name) nil)))

(fn sound-entry [entry last-id]
  "nil, wenn der Eintrag eines Stands ein Zeitgeber ist, den es geben kann; sonst die Ursache als Text."
  (if (not= (type entry) :table) "kein Eintrag"
      (not (. kinds entry.kind)) (.. "unbekannte Art " (tostring entry.kind))
      (or (not (finite? entry.id)) (<= entry.id last-id) (not= entry.id (math.floor entry.id)))
      (.. "Nummer " (tostring entry.id) " passt nicht in die Folge")
      (not (task-name? entry.run)) (.. "Aufgabe " (tostring entry.run) " ist nicht angemeldet")
      (and (= entry.kind :when) (not (task-name? entry.check)))
      (.. "Bedingung " (tostring entry.check) " ist nicht angemeldet")
      (and (not= entry.kind :when) (not (finite? entry.at))) "ohne Zeit"
      (and (= entry.kind :when) (not= entry.at nil) (not (finite? entry.at))) "Frist ist keine Zahl"
      (and (= entry.kind :every) (not (and (finite? entry.period) (> entry.period 0)))) "ohne Abstand"
      (and (not= entry.late nil) (not (. reserved entry.late)) (not (task-name? entry.late)))
      (.. "Ersatz " (tostring entry.late) " ist nicht angemeldet")
      (not (plain? entry.data 0)) "Daten sind nicht schlicht"
      nil))

(fn restore-timers [data]
  "Ersetzt alle Zeitgeber durch die eines Stands aus capture-timers: Uhr, Nummern und Reihenfolge wie beim Speichern,
  sodass der Lauf weitergeht wie ohne Laden. Die Aufgaben müssen angemeldet sein (define-task läuft beim Laden des
  Skripts). Liefert wahr und die Liste der Einträge, die nicht übernommen wurden (je ein Text mit Stelle, Nummer
  und Ursache; leer, wenn alles passt), oder nil und die Ursache, wenn data kein Stand ist; dann bleibt alles, wie es
  war."
  (if (or (not= (type data) :table) (not= data.version 1) (not (finite? data.clock)) (not= (type data.timers) :table))
      (values nil "restore-timers: kein Stand der Zeitgeber (Fassung 1)")
      (and shared.restored (same-data? data shared.restored 0)
           (same-data? (capture-timers) shared.restore-live 0))
      ;; Derselbe Stand aus Szene und Spiel wird vor dem nächsten Schritt nur einmal geladen.
      (values true (copy shared.restore-notes))
      (let [skipped []]
        (drop-all)
        (set shared.clock data.clock)
        (var last-id 0)
        (for [index 1 (length data.timers)]
          (let [entry (. data.timers index)
                problem (sound-entry entry last-id)]
            (if problem
                (table.insert skipped (.. "Eintrag " index
                                           (if (= (type entry) :table) (.. " (Nummer " (tostring entry.id) ")") "")
                                           ": " problem))
                (do
                  (set last-id entry.id)
                  (table.insert shared.list
                                (Timer entry.id entry.kind entry.at (when (= entry.kind :every) entry.period) entry.run
                                       (when (= entry.kind :when) entry.check) entry.late (copy entry.data)
                                       :waiting))))))
        (set shared.next (math.max (+ last-id 1) (if (finite? data.next) (math.floor data.next) 1)))
        (set shared.restored (when (plain? data 0 12) (copy data)))
        (set shared.restore-live (capture-timers))
        (set shared.restore-notes (copy skipped))
        (values true skipped))))

{: Timer : define-task : after : every : once-when : cancel : waiting? : step-timers : capture-timers : restore-timers}
