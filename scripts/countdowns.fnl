;; Countdown-Listen: Einträge mit einer Restzeit, die jeder Schritt um einen übergebenen Betrag vermindert, in
;; Float32 gerechnet. Für Portierungen, die eine bestimmte Ablaufregel nachbilden müssen; gewöhnliche Zeitgeber
;; nehmen timers.fnl (after, every).
;;
;;   (local cd (require :countdowns))
;;   (local delays (cd.countdown-list (fn [key data list] (resume key data))))   ; ein Rückruf für alle Einträge
;;   (cd.countdown delays door 1.5 {:cursor 3})            ; Eintrag für door: 1,5 s; Daten bleiben beim Aktualisieren
;;   (cd.countdown delays door 0.5)                        ; aktualisiert: neue Restzeit, gleiche Stelle, gleiche Daten
;;   (cd.countdown delays lamp 2 nil 1)                    ; Zusatzbetrag gewählt: zählt dt + extra
;;   (cd.step-countdowns delays dt extra)                  ; in update, jeden Schritt (extra fehlt: 0)
;;   (cd.cancel-countdown delays door)                     ; wahr, wenn er wartete
;;   (cd.reserve-countdowns delays 40)                     ; im Aufbau: Platz für 40 gleichzeitige Einträge
;;
;; Regeln:
;; - Ein Eintrag gehört zu einem Schlüssel (beliebiger Wert außer nil, verglichen wie Tabellenschlüssel). countdown
;;   für einen wartenden Schlüssel ersetzt nur Restzeit und Zusatzwahl; Stelle in der Liste und Daten bleiben.
;; - Restzeiten, dt, extra und dt + extra werden auf Float32 gerundet, jede Subtraktion ebenso. Ein Schritt zieht von
;;   jedem Eintrag dt ab, von Einträgen mit Zusatzwahl (extra weder nil noch false noch 0) stattdessen dt + extra.
;; - Abgelaufen ist ein Eintrag erst, wenn seine Restzeit unter null liegt; genau null wartet weiter. Kein Ausgleich
;;   von Rundungsresten (anders als timers.fnl).
;; - Ein Schritt besucht nur die Einträge, die zu seinem Beginn warteten, in der Folge des Anlegens. Ein
;;   abgelaufener Eintrag wird entfernt, bevor der Rückruf läuft. Was der Rückruf neu anlegt (auch für denselben
;;   Schlüssel), zählt erst im nächsten Schritt; aktualisiert er einen noch nicht besuchten Eintrag, wird dessen
;;   neue Restzeit noch in diesem Schritt vermindert, ein schon besuchter wird kein zweites Mal besucht; was er
;;   entfernt, wird nicht mehr besucht.
;; - Ein Fehler im Rückruf beendet den Schritt und geht an den Aufrufer weiter: Der abgelaufene Eintrag ist schon
;;   entfernt, die noch nicht besuchten bleiben unvermindert. step-countdowns im eigenen Rückruf ist ein Fehler.
;; - Kein globaler Zustand: Die Liste gehört dem Aufrufer. Weltleeren lässt sie unberührt; capture-countdowns und
;;   restore-countdowns tragen sie durch einen Spielstand.
;; - reserve-countdowns bereitet Platz für eine Zahl gleichzeitig wartender Einträge vor (Datensätze, Liste, Index),
;;   ohne Einträge anzulegen: Bis die Liste so viele Einträge zugleich hält, legt das erste Anlegen keine Tabellen an
;;   (Daten des Aufrufers ausgenommen). Wartende Einträge, ihre Restzeiten, Daten und Folge bleiben unverändert.
;; Ein Schritt legt keine Tabellen an. Läuft unter LuaJIT allein.
(local ffi (require :ffi))

(local scratch (ffi.new "float[1]"))
;; Tabellen mit vorbelegter Größe (LuaJIT); ohne table.new bleibt nur das Vorhalten der Datensätze.
(local new-table (let [(ok made) (pcall require :table.new)] (if ok made (fn [] {}))))

(fn float32 [x]
  (tset scratch 0 x)
  (tonumber (. scratch 0)))

(fn finite? [x]
  (and (= (type x) :number) (= x x) (< (math.abs x) math.huge)))

(fn fail [text] (error (.. "countdowns: " text) 3))

(fn time32 [x what]
  "x als Float32; bricht ab, wenn x keine endliche Zahl ist oder in Float32 überläuft."
  (when (not (finite? x)) (fail (.. what " ist eine endliche Zahl (bekommen: " (tostring x) ")")))
  (let [rounded (float32 x)]
    (when (not (finite? rounded)) (fail (.. what " liegt außerhalb von Float32 (" (tostring x) ")")))
    rounded))

(fn check-list [list]
  (when (not (and (= (type list) :table) list.rows list.index)) (fail "keine Liste aus countdown-list")))

(fn check-key [key]
  (when (or (= key nil) (not= key key)) (fail "Der Schlüssel fehlt")))

(fn check-handler [on-expire]
  (when (not= (type on-expire) :function) (fail "Der Rückruf bei Ablauf ist eine Funktion")))

(fn countdown-list [on-expire]
  "Eine neue, leere Countdown-Liste. on-expire bekommt bei Ablauf eines Eintrags (key data list)."
  (check-handler on-expire)
  {:rows [] :index {} :free [] : on-expire :stepping false :at 0 :limit 0})

(fn set-countdown-handler [list on-expire]
  "Ersetzt den Rückruf bei Ablauf (etwa nach F5 die neue Fassung). Liefert die Liste."
  (check-list list)
  (check-handler on-expire)
  (set list.on-expire on-expire)
  list)

(fn extra? [extra]
  (and extra (not= extra 0)))

(fn countdown [list key seconds data extra]
  "Legt für key einen Eintrag mit seconds Restzeit an (Float32), mit data für den Rückruf und Zusatzwahl extra
  (weder nil noch false noch 0: der Schritt zieht dt + extra ab). Wartet key schon, ersetzt es nur Restzeit und
  extra; Stelle und Daten bleiben. Liefert :added oder :refreshed."
  (check-list list)
  (check-key key)
  (let [remaining (time32 seconds "Die Restzeit")
        row (. list.index key)]
    (if row
        (do
          (set row.remaining remaining)
          (set row.extra extra)
          :refreshed)
        (let [free list.free
              spare (. free (length free))
              fresh (or spare {})]
          (when spare (tset free (length free) nil))
          (set fresh.key key)
          (set fresh.data data)
          (set fresh.remaining remaining)
          (set fresh.extra extra)
          (table.insert list.rows fresh)
          (tset list.index key fresh)
          :added))))

(fn remove-at [list position]
  "Nimmt den Eintrag an position heraus; während eines Schritts bleiben Besuchsstelle und -grenze stimmig."
  (let [row (. list.rows position)]
    (table.remove list.rows position)
    (tset list.index row.key nil)
    (when list.stepping
      (if (< position list.at)
          (do (set list.at (- list.at 1)) (set list.limit (- list.limit 1)))
          (<= position list.limit)
          (set list.limit (- list.limit 1))))
    (set row.key nil)
    (set row.data nil)
    (set row.extra nil)
    (table.insert list.free row)))

(fn position-of [list key]
  (let [row (. list.index key)]
    (var found nil)
    (when row
      (for [index 1 (length list.rows) &until found]
        (when (rawequal (. list.rows index) row) (set found index))))
    found))

(fn cancel-countdown [list key]
  "Entfernt den Eintrag für key, ohne Rückruf; auch während eines Schritts. Wahr, wenn er wartete."
  (check-list list)
  (let [position (and (not= key nil) (= key key) (position-of list key))]
    (if position
        (do (remove-at list position) true)
        false)))

(fn spare-row []
  "Ein freier Datensatz mit Platz für seine vier Felder (wie ein abgeräumter aus remove-at)."
  (let [row {:key true :data true :remaining 0 :extra true}]
    (set row.key nil)
    (set row.data nil)
    (set row.extra nil)
    row))

(fn reserve-countdowns [list count]
  "Bereitet list für count gleichzeitig wartende Einträge vor, ohne Einträge anzulegen: freie Datensätze, Liste und
  Index mit Platz dafür. Bis die Liste count Einträge zugleich hält, legt das erste Anlegen danach keine Tabellen an.
  Wartende Einträge, Restzeiten, Daten und Folge bleiben; auch während eines Schritts erlaubt. Liefert die Liste."
  (check-list list)
  (when (not (and (= (type count) :number) (>= count 0) (= count (math.floor count)) (< count math.huge)))
    (fail (.. "Die Zahl ist eine ganze Zahl ab 0 (bekommen: " (tostring count) ")")))
  (let [live (length list.rows)
        wanted (math.max count live)
        spares (length list.free)
        held (math.max wanted (+ live spares))
        rows (new-table wanted 0)
        index (new-table 0 wanted)
        free (new-table held 0)]
    (for [position 1 live]
      (let [row (. list.rows position)]
        (tset rows position row)
        (tset index row.key row)))
    (for [position 1 spares] (tset free position (. list.free position)))
    (for [_ (+ live spares 1) wanted] (table.insert free (spare-row)))
    (set list.rows rows)
    (set list.index index)
    (set list.free free)
    list))

(fn countdown-state [list key]
  "Vier Werte: ob key wartet, seine Restzeit, seine Daten und seine Zusatzwahl; wartet er nicht: false und dreimal
  nil."
  (check-list list)
  (let [row (and (not= key nil) (= key key) (. list.index key))]
    (if row
        (values true row.remaining row.data row.extra)
        (values false nil nil nil))))

(fn countdown-count [list]
  "Wie viele Einträge warten."
  (check-list list)
  (length list.rows))

(fn clear-countdowns [list]
  "Entfernt alle Einträge ohne Rückruf; während eines Schritts endet dieser danach. Liefert die Liste."
  (check-list list)
  (for [position (length list.rows) 1 -1]
    (remove-at list position))
  list)

(fn step-body [list ordinary alternate]
  (while (<= list.at list.limit)
    (let [row (. list.rows list.at)
          step (if (extra? row.extra) alternate ordinary)
          remaining (float32 (- row.remaining step))]
      (set row.remaining remaining)
      (if (< remaining 0)
          (let [key row.key
                data row.data]
            (remove-at list list.at)
            (list.on-expire key data list))
          (set list.at (+ list.at 1))))))

(fn step-countdowns [list dt extra]
  "Ein Schritt: zieht von jedem Eintrag, der zu Beginn wartete, Float32(dt) ab, bei Zusatzwahl Float32(dt + extra)
  (extra fehlt: 0), und ruft für jeden, dessen Restzeit unter null fällt, nach dem Entfernen (key data list)."
  (check-list list)
  (when list.stepping (fail "step-countdowns im Rückruf derselben Liste"))
  (let [ordinary (time32 dt "dt")
        alternate (time32 (+ ordinary (time32 (or extra 0) "extra")) "dt + extra")]
    (when (> (length list.rows) 0)
      (set list.stepping true)
      (set list.at 1)
      (set list.limit (length list.rows))
      (let [(ok cause) (pcall step-body list ordinary alternate)]
        (set list.stepping false)
        (set list.at 0)
        (set list.limit 0)
        (when (not ok) (error cause 0))))))

;; --- Spielstand ---

(fn scalar? [x]
  (let [kind (type x)]
    (or (= kind :boolean) (= kind :string) (finite? x))))

(fn plain? [value depth]
  (if (or (= value nil) (scalar? value)) true
      (and (= (type value) :table) (< depth 8) (= (getmetatable value) nil))
      (do
        (var sound true)
        (each [key inner (pairs value) &until (not sound)]
          (set sound (and (scalar? key) (plain? inner (+ depth 1)))))
        sound)
      false))

(fn copy [value]
  (if (= (type value) :table)
      (let [fresh {}]
        (each [key inner (pairs value)] (tset fresh key (copy inner)))
        fresh)
      value))

(fn capture-countdowns [list]
  "Der Stand der Liste als schlichte Tabelle für saves.fnl: je wartendem Eintrag Schlüssel, Restzeit, Kopie der
  Daten und Zusatzwahl, in der Folge der Liste. Nur Einträge mit Schlüssel und Zusatzwahl aus Zahl, Text oder
  Wahrheitswert und schlichten Daten; zweiter Wert und Feld lost: wie viele fehlen. Nicht während eines Schritts."
  (check-list list)
  (when list.stepping (fail "capture-countdowns während eines Schritts"))
  (let [kept []]
    (var lost 0)
    (each [_ row (ipairs list.rows)]
      (if (and (scalar? row.key) (or (= row.extra nil) (scalar? row.extra)) (plain? row.data 0))
          (table.insert kept {:key row.key :remaining row.remaining :data (copy row.data) :extra row.extra})
          (set lost (+ lost 1))))
    (values {:version 1 :entries kept : lost} lost)))

(fn restore-countdowns [list saved]
  "Ersetzt alle Einträge durch die eines Stands aus capture-countdowns, in derselben Folge. Liefert wahr und die
  Liste der ausgelassenen Einträge (Text mit Stelle und Ursache) oder nil und die Ursache, wenn stand kein Stand
  ist; dann bleibt die Liste, wie sie war."
  (check-list list)
  (when list.stepping (fail "restore-countdowns während eines Schritts"))
  (if (or (not= (type saved) :table) (not= saved.version 1) (not= (type saved.entries) :table))
      (values nil "restore-countdowns: kein Stand einer Countdown-Liste (Fassung 1)")
      (let [skipped []]
        (clear-countdowns list)
        (each [position entry (ipairs saved.entries)]
          (if (not= (type entry) :table) (table.insert skipped (.. "Eintrag " position ": kein Eintrag"))
              (not (scalar? entry.key)) (table.insert skipped (.. "Eintrag " position ": ohne Schlüssel"))
              (. list.index entry.key) (table.insert skipped (.. "Eintrag " position ": Schlüssel doppelt"))
              (not (and (finite? entry.remaining) (= (float32 entry.remaining) entry.remaining)))
              (table.insert skipped (.. "Eintrag " position ": Restzeit ist keine Float32-Zahl"))
              (not (plain? entry.data 0)) (table.insert skipped (.. "Eintrag " position ": Daten nicht schlicht"))
              (countdown list entry.key entry.remaining (copy entry.data) entry.extra)))
        (values true skipped))))

{: countdown-list : set-countdown-handler : countdown : reserve-countdowns : cancel-countdown : countdown-state : countdown-count
 : clear-countdowns : step-countdowns : capture-countdowns : restore-countdowns}
