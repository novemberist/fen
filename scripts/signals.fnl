;; Gefilterte Signale: Ein Dienst stellt Signale auf Kanälen an angemeldete Empfänger zu, mit Filtern nach Empfänger
;; und Wert, Platzhaltern, Duplikatunterdrückung und festgelegtem Verhalten bei Änderungen während der Zustellung.
;; Kanalnummern, Zielauflösung und Bedingungen bleiben im Spiel; hier steht nur die Zustellung.
;;
;;   (local signals (require :signals))
;;   (local hub (signals.signal-hub))                    ; ein unabhängiger Dienst (beliebig viele)
;;   (local hub (signals.signal-hub {:deferral :frames})) ; Rückstellregel je Anfrage (siehe unten)
;;   (signals.listen hub on-door :door door)             ; Kanal :door, Empfänger door, jeder Wert
;;   (signals.listen hub on-door :door signals.any 3)    ; jeder Empfänger, nur Wert 3
;;   (signals.emit hub :door door 3 flags)               ; ruft (on-door :door door 3 flags); liefert die Zahl der Aufrufe
;;   (signals.unlisten hub on-door :door door)           ; abmelden (Filter fehlt: jeder)
;;   (signals.unlisten-all hub on-door)                  ; auf allen Kanälen
;;   (signals.drop-callback hub on-door)                 ; sofort alle Anmeldungen dieses Rückrufs
;;
;; Regeln:
;; - Eine Anmeldung ist Rückruf, Kanal, Empfänger und Filter. Empfänger und Filter dürfen der Platzhalter any sein;
;;   ein fehlender Filter ist any. Gleicher Rückruf, gleicher Empfänger und gleicher Filter (beide any oder beide
;;   derselbe Wert) ist ein Duplikat und wird nicht noch einmal angelegt; any und ein Wert sind verschieden.
;; - Ein Signal hat Kanal, Empfänger (kein Platzhalter), Wert (Zahl, Text oder Wahrheitswert) und Flags (beliebig,
;;   unverändert weitergereicht). Es trifft jede Anmeldung desselben Kanals, deren Empfänger any oder derselbe ist und
;;   deren Filter any oder gleich dem Wert ist. Die neueste Anmeldung wird zuerst gerufen.
;; - Rückrufe dürfen selbst senden (verschachtelte Zustellung). Jede laufende Zustellung ist ein Rahmen.
;; - Anmelden während einer Zustellung: Passt die neue Anmeldung zu einem laufenden Rahmen, wird sie zurückgestellt
;;   und erst angelegt, wenn kein passender Rahmen mehr läuft; sonst gleich. Eine Zustellung, die schon läuft, ruft
;;   eine neue Anmeldung nie.
;; - Abmelden während einer Zustellung: Treffer, die zu keinem laufenden Rahmen passen, gehen sofort; passen welche,
;;   bleiben sie (sie werden in diesem Rahmen noch gerufen), und die Anfrage wird einmal zurückgestellt. Sie läuft
;;   ganz, sobald keiner ihrer Treffer mehr zu einem laufenden Rahmen passt.
;; - Zurückgestellte Aufträge liegen in der Folge ihres Entstehens. Nach jedem Rahmen läuft jeder, der frei ist;
;;   blockierte bleiben liegen und spätere freie dürfen sie überholen, außer sie betreffen denselben Rückruf auf
;;   demselben Kanal: Diese laufen in der Folge der Aufrufe (auch ein neuer Aufruf dazu wird zurückgestellt).
;; - Rückstellregel :frames (ausdrücklich gewählt): Laufende Rahmen entscheiden über jede einzelne Anfrage.
;;   Ohne Folge je Rückruf und Kanal: Eine freie An- oder Abmeldung läuft gleich, auch wenn ein älterer Auftrag
;;   desselben Rückrufs auf demselben Kanal wartet, und ein freier Auftrag überholt ihn. Ein zurückgestellter
;;   Auftrag gilt als frei, sobald die Anfrage selbst (Kanal, Empfänger, Filter, any wie bei einer Anmeldung) zu
;;   keinem laufenden Rahmen mehr passt, nicht erst ihre Treffer. Müsste eine so freigegebene Abmeldung erneut
;;   zurückstellen (ein Treffer mit Empfänger any passt noch zu einem äußeren Rahmen), wird sie ohne Änderung
;;   verworfen, die übrigen Aufträge laufen, und emit wirft danach den Fehler „signals: freigegebene Abmeldung
;;   müsste erneut zurückstellen“ (gezählt im vierten Wert von signal-counts). unlisten-all bleibt wie sonst
;;   (frei, wenn kein Treffer mehr zu einem Rahmen passt). Ohne die Wahl (oder mit :calls) gilt die Regel davor.
;; - drop-callback nimmt jede Anmeldung des Rückrufs auf allen Kanälen sofort aus den Listen, auch eine, die
;;   zu laufenden Rahmen passt (unlisten-all hielte sie bis zum Rahmenabbau). Ein bereits laufender Aufruf endet
;;   normal; neue verschachtelte Sendungen und noch nicht begonnene Aufrufe erreichen die Anmeldung nicht mehr. Die
;;   Anmeldung gilt als tot, emit überspringt sie, und ein Cursor eines laufenden Rahmens läuft über den
;;   Nachfolgerzeiger weiter. Zurückgestellte Aufträge (:listen, :unlisten, :forget) bleiben liegen und laufen nach
;;   ihren Regeln; ein später freigegebenes :listen legt wieder an, der Rückruf bleibt gültig. Unter beiden
;;   Rückstellregeln gleich.
;; - Ein Fehler im Rückruf beendet die Zustellung: Der Rahmen wird abgebaut, freie Aufträge laufen, dann geht der
;;   Fehler an den Aufrufer von emit (verschachtelt bis nach außen). Der Dienst bleibt benutzbar.
;; - Kein globaler Zustand außer dem Platzhalter (überlebt F5); Weltleeren und Spielstände lassen Dienste unberührt.
;; emit legt keine Tabellen an. Läuft unter LuaJIT allein.

;; Der Platzhalter für Empfänger und Filter. Über F5 derselbe, damit alte Anmeldungen ihn weiter erkennen.
(local placeholder {:__tostring (fn [] "signals.any")
                    :__newindex (fn [] (error "signals.any ist unveränderlich" 2))})
(local any (or (rawget _G :__engine-signals-any)
               (let [fresh (setmetatable {} placeholder)]
                 (rawset _G :__engine-signals-any fresh)
                 fresh)))

(fn value? [x]
  (let [kind (type x)]
    (or (and (= kind :number) (= x x)) (= kind :string) (= kind :boolean))))

(fn fail [text] (error (.. "signals: " text) 3))

(fn check-hub [hub]
  (when (not (and (= (type hub) :table) hub.buckets)) (fail "kein Dienst aus signal-hub")))

(fn check-callback [callback]
  (when (not= (type callback) :function) (fail "Der Rückruf ist eine Funktion")))

(fn check-channel [channel]
  (when (or (= channel nil) (not= channel channel) (rawequal channel any))
    (fail (.. "Der Kanal ist ein Wert ohne Platzhalter (bekommen: " (tostring channel) ")"))))

(fn check-receiver [receiver]
  (when (or (= receiver nil) (not= receiver receiver)) (fail "Der Empfänger fehlt")))

(fn check-filter [filter]
  (when (not (or (rawequal filter any) (value? filter)))
    (fail (.. "Der Filter ist any, eine Zahl, ein Text oder ein Wahrheitswert (bekommen: " (tostring filter) ")"))))

(fn signal-hub [options]
  "Ein neuer, unabhängiger Signaldienst. options (darf fehlen): {:deferral :frames} wählt die Rückstellregel je
  Anfrage; :calls (Vorgabe) die Folge der Aufrufe je Rückruf und Kanal."
  (let [deferral (or (and options options.deferral) :calls)]
    (when (not (or (= deferral :calls) (= deferral :frames)))
      (error (.. "signals: deferral ist :calls oder :frames (bekommen: " (tostring deferral) ")") 2))
    {:buckets {} :channels [] :listeners 0 :depth 0 :per-request (= deferral :frames) :aborted 0
     :frame-channel [] :frame-receiver [] :frame-value [] :queue []}))

;; --- Rahmen: laufende Zustellungen, ohne Tabellen je Signal ---

(fn blocked? [hub channel receiver filter]
  "Ob eine Anmeldung mit diesen Angaben zu einem laufenden Rahmen passt."
  (var found false)
  (for [index 1 hub.depth &until found]
    (when (and (rawequal (. hub.frame-channel index) channel)
               (or (rawequal receiver any) (rawequal receiver (. hub.frame-receiver index)))
               (or (rawequal filter any) (= filter (. hub.frame-value index))))
      (set found true)))
  found)

;; --- Listen je Kanal: doppelt verkettet, neueste vorn ---

(fn bucket-for [hub channel]
  (or (. hub.buckets channel)
      (let [bucket {:head nil}]
        (tset hub.buckets channel bucket)
        (table.insert hub.channels channel)
        bucket)))

(fn unlink [hub bucket record]
  (if record.previous (set record.previous.next record.next) (set bucket.head record.next))
  (when record.next (set record.next.previous record.previous))
  (set record.previous nil)
  (set record.next nil)
  (set record.gone true)
  (set hub.listeners (- hub.listeners 1)))

(fn drop-now [hub bucket record]
  "Wie unlink, lässt aber den Nachfolgerzeiger stehen: Ein Cursor eines laufenden Rahmens kann auf dieser
  Anmeldung sitzen und läuft danach weiter; emit überspringt tote Anmeldungen."
  (if record.previous (set record.previous.next record.next) (set bucket.head record.next))
  (when record.next (set record.next.previous record.previous))
  (set record.previous nil)
  (set record.dead true)
  (set hub.listeners (- hub.listeners 1)))

(fn same-filter? [a b]
  (if (rawequal a any) (rawequal b any)
      (rawequal b any) false
      (= a b)))

(fn add-now [hub callback channel receiver filter]
  (let [bucket (bucket-for hub channel)]
    (var duplicate false)
    (var cursor bucket.head)
    (while (and cursor (not duplicate))
      (when (and (rawequal cursor.callback callback) (rawequal cursor.receiver receiver)
                 (same-filter? cursor.filter filter))
        (set duplicate true))
      (set cursor cursor.next))
    (if duplicate
        :duplicate
        (let [record {: callback : channel : receiver : filter :next bucket.head}]
          (when bucket.head (set bucket.head.previous record))
          (set bucket.head record)
          (set hub.listeners (+ hub.listeners 1))
          :added))))

(fn removes? [record callback receiver filter]
  "Ob eine Abmeldung (callback receiver filter) diese Anmeldung trifft. Ein Empfänger any der Anmeldung passt zu
  jeder Anfrage, ein Empfänger any der Anfrage nur zu einer Anmeldung mit any; beim Filter genügt any auf einer
  Seite."
  (and (rawequal record.callback callback)
       (or (rawequal record.receiver any) (rawequal record.receiver receiver))
       (or (rawequal record.filter any) (rawequal filter any) (= record.filter filter))))

(fn record-blocked? [hub record]
  (blocked? hub record.channel record.receiver record.filter))

(fn scan-removal [hub bucket callback receiver filter remove]
  "Geht die Treffer einer Abmeldung durch. Mit remove nimmt sie die freien heraus; liefert die Zahl der entfernten
  und ob ein Treffer zu einem laufenden Rahmen passt."
  (var removed 0)
  (var held false)
  (var cursor (and bucket bucket.head))
  (while cursor
    (let [following cursor.next]
      (when (removes? cursor callback receiver filter)
        (if (record-blocked? hub cursor)
            (set held true)
            remove
            (do (unlink hub bucket cursor) (set removed (+ removed 1)))))
      (set cursor following)))
  (values removed held))

(fn scan-all [hub callback remove]
  "Wie scan-removal für alle Anmeldungen eines Rückrufs auf allen Kanälen, gleich mit welchem Empfänger und Filter."
  (var removed 0)
  (var held false)
  (each [_ channel (ipairs hub.channels)]
    (let [bucket (. hub.buckets channel)]
      (var cursor bucket.head)
      (while cursor
        (let [following cursor.next]
          (when (rawequal cursor.callback callback)
            (if (record-blocked? hub cursor)
                (set held true)
                remove
                (do (unlink hub bucket cursor) (set removed (+ removed 1)))))
          (set cursor following)))))
  (values removed held))

;; --- Zurückgestellte Aufträge ---

(fn conflicts? [job callback channel]
  "Ob ein wartender Auftrag denselben Rückruf auf demselben Kanal betrifft (channel nil: auf irgendeinem)."
  (and (rawequal job.callback callback)
       (or (= job.kind :forget) (= channel nil) (rawequal job.channel channel))))

(fn pending? [hub callback channel]
  "Ob ein wartender Auftrag denselben Rückruf (auf demselben Kanal) betrifft; mit :frames nie (keine Folge je Rückruf)."
  (var found false)
  (when (not hub.per-request)
    (each [_ job (ipairs hub.queue) &until found]
      (when (conflicts? job callback channel) (set found true))))
  found)

(fn job-blocked? [hub job]
  (if (= job.kind :listen) (blocked? hub job.channel job.receiver job.filter)
      ;; :frames: die Anfrage selbst gegen die Rahmen, nicht ihre Treffer.
      (and hub.per-request (= job.kind :unlisten)) (blocked? hub job.channel job.receiver job.filter)
      (= job.kind :unlisten)
      (let [(_ held) (scan-removal hub (. hub.buckets job.channel) job.callback job.receiver job.filter false)] held)
      (let [(_ held) (scan-all hub job.callback false)] held)))

(fn overtakes? [hub job position]
  "Ob ein früherer wartender Auftrag denselben Rückruf auf demselben Kanal betrifft; mit :frames nie."
  (var found false)
  (for [index 1 (if hub.per-request 0 (- position 1)) &until found]
    (let [earlier (. hub.queue index)]
      (when (and (rawequal earlier.callback job.callback)
                 (or (= earlier.kind :forget) (= job.kind :forget) (rawequal earlier.channel job.channel)))
        (set found true))))
  found)

(fn perform [hub job]
  (if (= job.kind :listen) (add-now hub job.callback job.channel job.receiver job.filter)
      (= job.kind :unlisten)
      (scan-removal hub (. hub.buckets job.channel) job.callback job.receiver job.filter true)
      (scan-all hub job.callback true)))

(fn repeats? [hub job]
  "Mit :frames: ob eine freigegebene Abmeldung erneut zurückstellen müsste (ein Treffer passt noch zu einem Rahmen)."
  (and hub.per-request (= job.kind :unlisten)
       (let [(_ held) (scan-removal hub (. hub.buckets job.channel) job.callback job.receiver job.filter false)] held)))

(fn drain [hub]
  "Führt jeden freien zurückgestellten Auftrag aus, in der Folge ihres Entstehens. Liefert die Zahl der verworfenen
  (nur mit :frames: freigegebene Abmeldungen, die erneut zurückstellen müssten)."
  (var index 1)
  (var dropped 0)
  (while (<= index (length hub.queue))
    (let [job (. hub.queue index)]
      (if (or (overtakes? hub job index) (job-blocked? hub job))
          (set index (+ index 1))
          (do
            (table.remove hub.queue index)
            (if (repeats? hub job)
                (set dropped (+ dropped 1))
                (perform hub job))))))
  (when (> dropped 0) (set hub.aborted (+ hub.aborted dropped)))
  dropped)

;; --- Öffentlich ---

(fn listen [hub callback channel receiver filter]
  "Meldet (callback channel receiver value flags) für Signale auf channel an. receiver und filter dürfen any sein,
  filter fehlt: any. Liefert :added, :duplicate (gibt es schon) oder :deferred (während einer passenden Zustellung;
  wird danach angelegt)."
  (check-hub hub)
  (check-callback callback)
  (check-channel channel)
  (check-receiver receiver)
  (let [filter (if (= filter nil) any filter)]
    (check-filter filter)
    (if (or (pending? hub callback channel) (blocked? hub channel receiver filter))
        (do
          (table.insert hub.queue {:kind :listen : callback : channel : receiver : filter})
          :deferred)
        (add-now hub callback channel receiver filter))))

(fn unlisten [hub callback channel receiver filter]
  "Meldet ab, was zu callback, channel, receiver und filter passt (filter fehlt: any; any auf einer Seite passt;
  receiver any trifft nur Anmeldungen mit any, eine Anmeldung mit any jeden). Liefert die Zahl der sofort entfernten
  und ob die Anfrage zurückgestellt wurde (Treffer in einer laufenden Zustellung)."
  (check-hub hub)
  (check-callback callback)
  (check-channel channel)
  (check-receiver receiver)
  (let [filter (if (= filter nil) any filter)]
    (check-filter filter)
    (if (pending? hub callback channel)
        (do
          (table.insert hub.queue {:kind :unlisten : callback : channel : receiver : filter})
          (values 0 true))
        (let [(removed held) (scan-removal hub (. hub.buckets channel) callback receiver filter true)]
          (when held
            (table.insert hub.queue {:kind :unlisten : callback : channel : receiver : filter}))
          (values removed held)))))

(fn drop-all [hub callback]
  "Nimmt jede Anmeldung von callback auf allen Kanälen; liefert die Zahl der entfernten."
  (var removed 0)
  (each [_ channel (ipairs hub.channels)]
    (let [bucket (. hub.buckets channel)]
      (var cursor bucket.head)
      (while cursor
        (let [following cursor.next]
          (when (rawequal cursor.callback callback)
            (drop-now hub bucket cursor)
            (set removed (+ removed 1)))
          (set cursor following)))))
  removed)

(fn drop-callback [hub callback]
  "Entfernt jede Anmeldung von callback auf allen Kanälen sofort, gleich mit welchem Empfänger und Filter und auch
  über laufende Rahmen hinweg. Liefert die Zahl der entfernten. Der Rückruf bleibt gültig und lässt sich
  wieder anmelden; zurückgestellte Aufträge bleiben liegen und laufen nach ihren Regeln."
  (check-hub hub)
  (check-callback callback)
  (drop-all hub callback))

(fn unlisten-all [hub callback]
  "Meldet callback auf allen Kanälen ab, gleich mit welchem Empfänger und Filter. Liefert die Zahl der sofort
  entfernten und ob ein Rest zurückgestellt wurde (wie bei unlisten)."
  (check-hub hub)
  (check-callback callback)
  (if (pending? hub callback nil)
      (do
        (table.insert hub.queue {:kind :forget : callback})
        (values 0 true))
      (let [(removed held) (scan-all hub callback true)]
        (when held (table.insert hub.queue {:kind :forget : callback}))
        (values removed held))))

(fn pass-on [message]
  ;; Den Stapel einmal anhängen; ein Fehler, der durch verschachtelte Zustellungen geht, hat ihn schon.
  (if (and (= (type message) :string) (string.find message "stack traceback" 1 true))
      message
      (debug.traceback message 2)))

(fn emit [hub channel receiver value flags]
  "Stellt ein Signal zu: ruft (callback channel receiver value flags) für jede passende Anmeldung des Kanals, die
  neueste zuerst. receiver ist kein Platzhalter, value eine Zahl, ein Text oder ein Wahrheitswert, flags geht
  unverändert durch. Liefert die Zahl der Aufrufe. Ein Fehler im Rückruf beendet die Zustellung und geht weiter
  an den Aufrufer, nachdem der Rahmen abgebaut ist."
  (check-hub hub)
  (check-channel channel)
  (when (or (= receiver nil) (rawequal receiver any)) (fail "Ein Signal hat einen Empfänger ohne Platzhalter"))
  (when (not (value? value)) (fail (.. "Der Wert ist eine Zahl, ein Text oder ein Wahrheitswert (bekommen: "
                                       (tostring value) ")")))
  (let [depth (+ hub.depth 1)
        bucket (. hub.buckets channel)]
    (set hub.depth depth)
    (tset hub.frame-channel depth channel)
    (tset hub.frame-receiver depth receiver)
    (tset hub.frame-value depth value)
    (var cursor (and bucket bucket.head))
    (var delivered 0)
    (var ok true)
    (var cause nil)
    (while (and cursor ok)
      (when (and (not cursor.dead)
                 (or (rawequal cursor.receiver any) (rawequal cursor.receiver receiver))
                 (or (rawequal cursor.filter any) (= cursor.filter value)))
        (set delivered (+ delivered 1))
        (set (ok cause) (xpcall cursor.callback pass-on channel receiver value flags)))
      (set cursor cursor.next))
    (tset hub.frame-channel depth nil)
    (tset hub.frame-receiver depth nil)
    (tset hub.frame-value depth nil)
    (set hub.depth (- depth 1))
    (let [dropped (if (> (length hub.queue) 0) (drain hub) 0)]
      (when (not ok) (error cause 0))
      (when (> dropped 0)
        (error (.. "signals: freigegebene Abmeldung müsste erneut zurückstellen (verworfen: " dropped ")") 0)))
    delivered))

(fn signal-counts [hub]
  "Vier Zahlen: Anmeldungen, laufende Zustellungen (Tiefe der Verschachtelung), zurückgestellte Aufträge und
  (nur :frames) bisher verworfene Abmeldungen, die erneut hätten zurückstellen müssen."
  (check-hub hub)
  (values hub.listeners hub.depth (length hub.queue) (or hub.aborted 0)))

(fn clear-signals [hub]
  "Entfernt alle Anmeldungen und Aufträge eines ruhenden Dienstes (nicht während einer Zustellung)."
  (check-hub hub)
  (when (> hub.depth 0) (fail "clear-signals während einer Zustellung"))
  (each [_ channel (ipairs hub.channels)]
    (let [bucket (. hub.buckets channel)]
      (while bucket.head (unlink hub bucket bucket.head))
      (tset hub.buckets channel nil)))
  (for [index (length hub.channels) 1 -1] (tset hub.channels index nil))
  (for [index (length hub.queue) 1 -1] (tset hub.queue index nil))
  hub)

{: any : signal-hub : listen : unlisten : unlisten-all : drop-callback : emit : signal-counts : clear-signals}
