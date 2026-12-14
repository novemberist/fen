;; Prüffälle für signals.fnl und countdowns.fnl, ohne Engine: (run-cases check) mit einer Funktion
;; (check text bedingung). Gerufen von test_signals_alone.fnl (LuaJIT allein, mit und ohne JIT). Alle Kanäle, Empfänger und Werte sind erfunden.
(local ffi (require :ffi))
(local signals (require :signals))
(local cd (require :countdowns))
(local saves (require :saves))
(local {: any : signal-hub : listen : unlisten : unlisten-all : drop-callback : emit : signal-counts
        : clear-signals} signals)

;; Float32 auf einem anderen Weg als im Modul (Umwandlung statt Speichern in ein Feld).
(fn f32 [x] (tonumber (ffi.cast "float" x)))

(fn counts-are? [hub listeners depth queued]
  (let [(l d q) (signal-counts hub)]
    (and (= l listeners) (= d depth) (= q queued))))

(fn signal-cases [check make calls?]
  ;; make legt einen Dienst an; calls?: Fälle, die nur für die Vorgaberegel (:calls) gelten.
  ;; Reihenfolge, Duplikate, unveränderte Argumente
  (let [hub (make) door {} flags {} seen []
        first (fn [channel receiver value options]
                (table.insert seen :first)
                (check "Rückruf bekommt Kanal, Empfänger, Wert und dieselben Flags"
                       (and (= channel 31) (rawequal receiver door) (= value 17) (rawequal options flags))))
        second (fn [] (table.insert seen :second))]
    (check "erste Anmeldung" (= (listen hub first 31 door 17) :added))
    (check "gleicher Rückruf, Empfänger und Wert ist ein Duplikat" (= (listen hub first 31 door 17) :duplicate))
    (check "zweiter Rückruf" (= (listen hub second 31 door 17) :added))
    (check "zwei Aufrufe" (= (emit hub 31 door 17 flags) 2))
    (check "die neueste Anmeldung zuerst" (and (= (. seen 1) :second) (= (. seen 2) :first)))
    (check "Zahl der Anmeldungen" (counts-are? hub 2 0 0)))
  ;; Platzhalter
  (let [hub (make) door {} gate {} callback (fn [])]
    (listen hub callback 31 door 17)
    (listen hub callback 31 gate 17)
    (listen hub callback 31 any 17)
    (check "any und ein Wert sind verschiedene Filter" (= (listen hub callback 31 door any) :added))
    (check "fehlender Filter ist any (Duplikat)" (= (listen hub callback 31 door) :duplicate))
    (check "nur der Filter any trifft einen anderen Wert" (= (emit hub 31 door 23) 1))
    (check "Empfänger any trifft einen anderen Empfänger" (= (emit hub 31 gate 17) 2))
    (check "beide Platzhalter zusammen" (= (emit hub 31 door 17) 3))
    (check "Empfänger und Wert verfehlt" (= (emit hub 31 gate 23) 0))
    (check "Kanal ohne Anmeldung" (= (emit hub 97 door 17) 0))
    (check "Texte als Kanal und Wert" (and (= (listen hub callback :door door :open) :added)
                                           (= (emit hub :door door :open) 1) (= (emit hub :door door :shut) 0))))
  ;; Abmelden: Regeln der Platzhalter
  (let [hub (make) door {} gate {} callback (fn []) foreign (fn [])]
    (listen hub callback 31 any 17)
    (listen hub callback 31 door 17)
    (listen hub callback 31 gate 23)
    (listen hub foreign 31 door any)
    (check "angefragter Empfänger any entfernt nur eine Anmeldung mit any" (= (unlisten hub callback 31 any any) 1))
    (check "angefragter Filter any entfernt einen Wert" (= (unlisten hub callback 31 door any) 1))
    (check "anderer Wert entfernt nichts" (= (unlisten hub callback 31 gate 17) 0))
    (check "gleicher Wert entfernt" (= (unlisten hub callback 31 gate 23) 1))
    (check "fremder Rückruf bleibt" (= (emit hub 31 door 23) 1))
    (check "unlisten-all zählt" (= (unlisten-all hub foreign) 1))
    (check "unlisten-all ohne Treffer" (= (unlisten-all hub foreign) 0))
    (check "leer" (counts-are? hub 0 0 0)))
  (let [hub (make) door {} callback (fn []) foreign (fn [])]
    (listen hub callback 97 door) (listen hub callback 31 any 17) (listen hub foreign 79 door)
    (check "unlisten-all über mehrere Kanäle" (= (unlisten-all hub callback) 2))
    (check "erster Kanal leer" (= (emit hub 31 door 17) 0))
    (check "zweiter Kanal leer" (= (emit hub 97 door 17) 0))
    (check "anderer Rückruf in anderem Kanal bleibt" (= (emit hub 79 door 17) 1)))
  ;; Verschachtelt: Anmelden während einer passenden Zustellung
  (let [hub (make) door {} late (fn [])]
    (var calls 0)
    (var callback nil)
    (set callback (fn [_ _ _ phase]
                    (set calls (+ calls 1))
                    (when (= phase :outer)
                      (check "passende Anmeldung während der Zustellung zurückgestellt"
                             (= (listen hub late 31 door 17) :deferred))
                      (check "innere Zustellung ruft die neue Anmeldung nicht" (= (emit hub 31 door 17 :inner) 1))
                      (check "nach innerem Rahmen: äußerer und Auftrag stehen" (counts-are? hub 1 1 1)))))
    (listen hub callback 31 door 17)
    (check "äußere Zustellung zählt nur den eigenen" (= (emit hub 31 door 17 :outer) 1))
    (check "innen und außen gerufen" (= calls 2))
    (check "Auftrag nach dem äußeren Rahmen ausgeführt" (counts-are? hub 2 0 0))
    (check "spätere Zustellung erreicht die neue" (= (emit hub 31 door 17 :later) 2)))
  ;; Nicht passende Anmeldung während der Zustellung: gleich angelegt, aber nicht mehr gerufen
  (let [hub (make) door {} gate {} late (fn [] (error "darf nicht laufen"))]
    (var added nil)
    (listen hub (fn [] (set added (listen hub late 31 gate 17))) 31 door 17)
    (check "nicht passende neue Anmeldung" (and (= (emit hub 31 door 17) 1) (= added :added)))
    (check "angelegt" (counts-are? hub 2 0 0)))
  ;; Freie Aufträge überholen blockierte
  (let [hub (make) door {} lamp {} late-outer (fn []) late-inner (fn [])
        inner (fn [] (listen hub late-inner 79 lamp 23))
        outer (fn []
                (listen hub late-outer 31 door 17)
                (emit hub 79 lamp 23)
                (check "späterer freier Auftrag überholt den blockierten" (counts-are? hub 3 1 1)))]
    (listen hub inner 79 lamp 23)
    (listen hub outer 31 door 17)
    (emit hub 31 door 17)
    (check "beide Aufträge ausgeführt" (counts-are? hub 4 0 0)))
  ;; Abmelden während der Zustellung: Treffer bleiben, ein Auftrag
  (let [hub (make) door {}]
    (var callback nil)
    (var asked false)
    (var calls 0)
    (set callback (fn []
                    (set calls (+ calls 1))
                    (when (not asked)
                      (set asked true)
                      (let [(removed held) (unlisten hub callback 31 door any)]
                        (check "laufende Treffer bleiben" (and (= removed 0) held (counts-are? hub 3 1 1)))))))
    (listen hub callback 31 any any) (listen hub callback 31 door any) (listen hub callback 31 door 17)
    (check "alle drei noch gerufen" (and (= (emit hub 31 door 17) 3) (= calls 3)))
    (check "danach alle entfernt" (counts-are? hub 0 0 0)))
  (let [hub (make) door {}]
    (var callback nil)
    (set callback (fn []
                    (let [(removed held) (unlisten hub callback 31 door any)]
                      (check "freier Treffer sofort, laufender zurückgestellt" (and (= removed 1) held)))))
    (listen hub callback 31 door 23)
    (listen hub callback 31 door 17)
    (check "sofort entfernter Nachfolger nicht mehr besucht" (= (emit hub 31 door 17) 1))
    (check "Rest danach entfernt" (counts-are? hub 0 0 0)))
  ;; Auftrag, dessen Treffer auch zu einem äußeren Rahmen passt: wartet bis dahin (kein Wiederholen ohne Ende)
  (when calls?
    (let [hub (make) door {} gate {}]
      (var callback nil)
      (set callback (fn [_ _ _ phase]
                      (if (= phase :outer)
                          (do
                            (emit hub 31 gate 17 :inner)
                            (check "Auftrag wartet auf den äußeren Rahmen" (counts-are? hub 1 1 1)))
                          (unlisten hub callback 31 gate any))))
      (listen hub callback 31 any any)
      (check "äußere Zustellung endet" (= (emit hub 31 door 17 :outer) 1))
      (check "dann entfernt" (counts-are? hub 0 0 0)))
    ;; Gleicher Rückruf und Kanal: Aufträge in der Folge der Aufrufe
    (let [hub (make) door {}]
      (var callback nil)
      (var results nil)
      (set callback (fn [_ _ _ phase]
                      (when (= phase :first)
                        (let [(removed held) (unlisten hub callback 31 door)
                              again (listen hub callback 31 door)]
                          (set results [removed held again])))))
      (listen hub callback 31 door)
      (emit hub 31 door 1 :first)
      (check "Abmelden und neu Anmelden: beides zurückgestellt"
             (and (= (. results 1) 0) (= (. results 2) true) (= (. results 3) :deferred)))
      (check "danach angemeldet" (and (counts-are? hub 1 0 0) (= (emit hub 31 door 1) 1))))
    (let [hub (make) door {} late (fn [])]
      (var results nil)
      (listen hub (fn [_ _ _ phase]
                    (when (= phase :first)
                      (let [first (listen hub late 31 door)
                            (removed held) (unlisten hub late 31 door)]
                        (set results [first removed held]))))
              31 door)
      (emit hub 31 door 1 :first)
      (check "Anmelden und gleich wieder abmelden: beides zurückgestellt"
             (and (= (. results 1) :deferred) (= (. results 2) 0) (= (. results 3) true)))
      (check "danach nicht angemeldet" (counts-are? hub 1 0 0)))
    (let [hub (make) door {} gate {} lamp {}]
      (var callback nil)
      (set callback (fn [_ _ _ phase]
                      (if (= phase :outer)
                          (do
                            (emit hub 31 gate 1 :inner)
                            (check "freier Auftrag zum selben Rückruf und Kanal überholt den blockierten nicht"
                                   (counts-are? hub 1 1 2)))
                          (= phase :inner)
                          (do
                            (unlisten hub callback 31 gate)
                            (check "Anmelden hinter wartendem Abmelden zurückgestellt"
                                   (= (listen hub callback 31 lamp 5) :deferred))))))
      (listen hub callback 31 any)
      (emit hub 31 door 1 :outer)
      (check "danach in der Folge der Aufrufe: alte weg, neue da"
             (and (counts-are? hub 1 0 0) (= (emit hub 31 door 1) 0) (= (emit hub 31 lamp 5) 1)))))
  ;; unlisten-all während der Zustellung
  (let [hub (make) door {}]
    (var callback nil)
    (set callback (fn [_ _ _ phase]
                    (when (= phase :go)
                      (let [(removed held) (unlisten-all hub callback)]
                        (check "unlisten-all: freier Kanal sofort, laufender zurückgestellt" (and (= removed 1) held))))))
    (listen hub callback 31 door) (listen hub callback 79 door)
    (emit hub 31 door 1 :go)
    (check "unlisten-all danach vollständig" (counts-are? hub 0 0 0)))
  ;; Fehler im Rückruf
  (let [hub (make) door {} late (fn [])]
    (var calls 0)
    (listen hub (fn [] (set calls (+ calls 1))) 31 door)
    (listen hub (fn [_ _ value]
                  (when (= value 1)
                    (listen hub late 31 door)
                    (error "erfundener Fehler")))
            31 door)
    (let [(ok cause) (pcall emit hub 31 door 1)]
      (check "Fehler geht an den Aufrufer" (and (not ok) (string.find (tostring cause) "erfundener Fehler" 1 true))))
    (check "Rahmen abgebaut, Auftrag ausgeführt" (counts-are? hub 3 0 0))
    (check "der ältere Rückruf lief nach dem Fehler nicht" (= calls 0))
    (check "Dienst bleibt benutzbar" (= (emit hub 31 door 2 :again) 3)))
  (let [hub (make) door {}]
    (listen hub (fn [_ _ value] (when (= value 1) (emit hub 31 door 2))) 31 door 1)
    (listen hub (fn [] (error "tief")) 31 door 2)
    (check "Fehler durch zwei Rahmen" (not (pcall emit hub 31 door 1)))
    (check "beide Rahmen abgebaut" (counts-are? hub 2 0 0)))
  ;; Eingaben
  (let [hub (make) door {} callback (fn [])]
    (check "Kanal nil abgewiesen" (not (pcall listen hub callback nil door)))
    (check "Kanal any abgewiesen" (not (pcall listen hub callback any door)))
    (check "Empfänger fehlt" (not (pcall listen hub callback 31 nil)))
    (check "Rückruf keine Funktion" (not (pcall listen hub 4 31 door)))
    (check "Filter als Tabelle abgewiesen" (not (pcall listen hub callback 31 door {})))
    (check "Wert NaN abgewiesen" (not (pcall emit hub 31 door (/ 0 0))))
    (check "Signal an any abgewiesen" (not (pcall emit hub 31 any 1)))
    (check "Wert als Tabelle abgewiesen" (not (pcall emit hub 31 door {})))
    (check "kein Dienst" (not (pcall emit {} 31 door 1)))
    (check "Platzhalter unveränderlich" (not (pcall (fn [] (tset any :x 1)))))
    (check "Fehleingaben ändern nichts" (counts-are? hub 0 0 0)))
  (let [hub (make) door {}]
    (var refused nil)
    (listen hub (fn [] (set refused (not (pcall clear-signals hub)))) 31 door)
    (emit hub 31 door 1)
    (check "clear-signals während der Zustellung abgewiesen" refused)
    (clear-signals hub)
    (check "clear-signals in Ruhe" (and (counts-are? hub 0 0 0) (= (emit hub 31 door 1) 0)))))

(fn drop-cases [check make]
  ;; Sofortige Sammelabmeldung eines Rückrufs; gilt unter beiden Rückstellregeln gleich.
  ;; Fremder Rahmen: die Sammelabmeldung trifft sofort.
  (let [hub (make) witness {} target (fn [])]
    (listen hub target 41 witness 9)
    (listen hub (fn [_ _ _ phase]
                  (when (= phase :go)
                    (check "drop-callback: fremder Rahmen, sofort entfernt" (= (drop-callback hub target) 1))))
              31 witness 9)
    (emit hub 31 witness 9 :go)
    (check "drop-callback: fremder Rahmen, kein wartender Auftrag" (counts-are? hub 1 0 0)))
  ;; Passender äußerer Rahmen: auch dort sofort, der laufende Aufruf endet normal.
  (let [hub (make) witness {}]
    (var nested false)
    (var hits 0)
    (var completed false)
    (var removed nil)
    (var inside nil)
    (var target nil)
    (set target (fn [] (set hits (+ hits 1))))
    (listen hub target 41 witness 9)
    (listen hub (fn [_ _ _ phase]
                  (when (not nested)
                    (set removed (drop-callback hub target))
                    (let [(_ depth pending) (signal-counts hub)]
                      (set inside [depth pending]))
                    (set nested true)
                    (emit hub 41 witness 9 :inner)
                    (set nested false)
                    (set completed true)))
              41 witness 9)
    (emit hub 41 witness 9 :outer)
    (check "drop-callback: passender äußerer Rahmen, sofort entfernt" (= removed 1))
    (check "drop-callback: passender äußerer Rahmen, kein wartender Auftrag"
           (and (= (. inside 1) 1) (= (. inside 2) 0)))
    (check "drop-callback: neue verschachtelte Sendung erreicht die Anmeldung nicht" (= hits 0))
    (check "drop-callback: der bereits laufende Aufruf endet normal" completed)
    (check "drop-callback: danach ist nur der Auslöser übrig" (counts-are? hub 1 0 0)))
  ;; Mehrere Kanäle, Rückruf bleibt gültig, gewöhnliche Abmeldungen behalten ihre Regeln.
  (let [hub (make) witness {} call [] callback (fn [] (table.insert call :hit))]
    (listen hub callback 31 witness 1)
    (listen hub callback 79 witness 2)
    (check "drop-callback: entfernt auf allen Kanälen" (= (drop-callback hub callback) 2))
    (check "drop-callback: nochmals gefragt, nichts mehr zu entfernen" (= (drop-callback hub callback) 0))
    (check "drop-callback: unlisten-all findet danach nichts mehr"
           (let [(removed held) (unlisten-all hub callback)] (and (= removed 0) (= held false))))
    (check "drop-callback: der Rückruf bleibt gültig und lässt sich wieder anmelden"
           (and (= (listen hub callback 31 witness 1) :added) (= (emit hub 31 witness 1) 1) (= (length call) 1)))
    (check "drop-callback: kein Rückruf abgewiesen" (not (pcall drop-callback hub 4))))
  ;; Der Cursor eines laufenden Rahmens läuft über eine tote Anmeldung hinweg, ohne sie noch zu rufen.
  (let [hub (make) witness {}]
    (var victim nil)
    (var actor nil)
    (var victim-hits 0)
    (set victim (fn [] (set victim-hits (+ victim-hits 1))))
    (set actor (fn [] (drop-callback hub actor) (drop-callback hub victim)))
    (listen hub victim 31 witness 1)
    (listen hub actor 31 witness 1)
    (check "drop-callback: auch der Nachfolger einer toten Anmeldung wird nicht mehr gerufen"
           (and (= (emit hub 31 witness 1 :go) 1) (= victim-hits 0)))
    (check "drop-callback: beide Anmeldungen sind fort" (counts-are? hub 0 0 0))))

(fn frame-cases [check]
  ;; Rückstellregel :frames: die Fälle, die sich mit der Vorgaberegel unterscheiden, und dieselben Fälle mit der
  ;; Vorgaberegel als Gegenstück.
  (let [frames {:deferral :frames}]
    (check "Wahl :calls ist die Vorgabe" (= (. (signal-hub {:deferral :calls}) :per-request) false))
    (check "unbekannte Rückstellregel abgewiesen" (not (pcall signal-hub {:deferral :requests})))
    ;; Freie zweite Anmeldung desselben Rückrufs auf demselben Kanal (zwei Abweichungen der Probe)
    (each [_ mode (ipairs [:frames :calls])]
      (let [hub (signal-hub {:deferral mode}) owner {} other {} late (fn [])]
        (var results nil)
        (listen hub (fn []
                      (let [first (listen hub late 31 owner 17)
                            second (listen hub late 31 other 23)
                            (l d q) (signal-counts hub)]
                        (set results [first second l d q])))
                31 owner 17)
        (emit hub 31 owner 17)
        (let [[first second l d q] results]
          (check (.. mode ": passende Anmeldung desselben Rückrufs zurückgestellt") (= first :deferred))
          (if (= mode :frames)
              (do
                (check ":frames: freie Anmeldung desselben Rückrufs auf gleichem Kanal sofort" (= second :added))
                (check ":frames: nur die passende Anfrage wartet, die freie ist schon da" (and (= l 2) (= d 1) (= q 1))))
              (check ":calls: freie Anmeldung hinter dem wartenden Auftrag zurückgestellt"
                     (and (= second :deferred) (= l 1) (= q 2)))))
        (check (.. mode ": beide Anmeldungen nach Rückkehr vorhanden") (counts-are? hub 3 0 0))))
    ;; Erneut zurückgestellte freigegebene Abmeldung (zwei Abweichungen der Probe): gezielter Abbruch
    (let [hub (signal-hub frames) owner {} other {}]
      (var callback nil)
      (set callback (fn [_ _ _ phase]
                      (if (= phase :outer) (emit hub 31 other 17 :inner)
                          (unlisten hub callback 31 other any))))
      (listen hub callback 31 any any)
      (let [(ok cause) (pcall emit hub 31 owner 17 :outer)]
        (check ":frames: erneut zurückgestellte freigegebene Abmeldung läuft nicht endlos, emit wirft"
               (and (not ok) (string.find (tostring cause) "müsste erneut zurückstellen" 1 true))))
      (let [(l d q aborted) (signal-counts hub)]
        (check ":frames: Auftrag ohne Änderung verworfen und gezählt, Rahmen abgebaut"
               (and (= l 1) (= d 0) (= q 0) (= aborted 1))))
      (check ":frames: Dienst bleibt benutzbar" (= (emit hub 31 owner 17 :later) 1)))
    ;; Anfrage statt Treffer: Abmeldung mit Filter any wartet, solange die Anfrage zu einem Rahmen passt
    (each [_ mode (ipairs [:frames :calls])]
      (let [hub (signal-hub {:deferral mode}) door {} target (fn [])]
        (var inside nil)
        (var trigger nil)
        (set trigger (fn [_ _ value phase]
                       (when (= phase :outer)
                         (emit hub 31 door 17 :inner)
                         (set inside [(signal-counts hub)]))
                       (when (= phase :inner)
                         (unlisten hub target 31 door any))))
        (listen hub target 31 door 17)
        (listen hub trigger 31 door any)
        (emit hub 31 door 23 :outer)
        (if (= mode :frames)
            (check ":frames: Anfrage passt zum äußeren Rahmen (Wert 23): Auftrag wartet"
                   (and (= (. inside 1) 2) (counts-are? hub 1 0 0)))
            (check ":calls: Treffer (Wert 17) passt nicht mehr: gleich entfernt"
                   (and (= (. inside 1) 1) (counts-are? hub 1 0 0))))))
    ;; Freier jüngerer Auftrag desselben Rückrufs und Kanals überholt den blockierten älteren
    (each [_ mode (ipairs [:frames :calls])]
      (let [hub (signal-hub {:deferral mode}) door {} gate {} target (fn [])]
        (var inside nil)
        (var trigger nil)
        (set trigger (fn [_ _ _ phase]
                       (when (= phase :outer)
                         (listen hub target 31 door)
                         (emit hub 31 gate 1 :inner)
                         (set inside [(signal-counts hub)]))
                       (when (= phase :inner)
                         (listen hub target 31 gate))))
        (listen hub trigger 31 any)
        (emit hub 31 door 1 :outer)
        (let [[l _ q] inside]
          (if (= mode :frames)
              (check ":frames: jüngerer freier Auftrag lief, älterer wartet" (and (= l 2) (= q 1)))
              (check ":calls: jüngerer wartet hinter dem älteren" (and (= l 1) (= q 2)))))
        (check (.. mode ": danach beide angemeldet") (counts-are? hub 3 0 0))))
    ;; Anmelden und gleich Abmelden: die Abmeldung trifft nichts (die Anmeldung wartet noch)
    (let [hub (signal-hub frames) door {} late (fn [])]
      (var results nil)
      (listen hub (fn [_ _ _ phase]
                    (when (= phase :first)
                      (let [first (listen hub late 31 door)
                            (removed held) (unlisten hub late 31 door)]
                        (set results [first removed held]))))
              31 door)
      (emit hub 31 door 1 :first)
      (check ":frames: Abmelden vor dem Anlegen trifft nichts und wartet nicht"
             (and (= (. results 1) :deferred) (= (. results 2) 0) (= (. results 3) false)))
      (check ":frames: danach angemeldet" (counts-are? hub 2 0 0)))
    ;; Abmelden und neu Anmelden desselben: in der Folge der Aufträge
    (let [hub (signal-hub frames) door {}]
      (var callback nil)
      (var results nil)
      (set callback (fn [_ _ _ phase]
                      (when (= phase :first)
                        (let [(removed held) (unlisten hub callback 31 door)
                              again (listen hub callback 31 door)]
                          (set results [removed held again])))))
      (listen hub callback 31 door)
      (emit hub 31 door 1 :first)
      (check ":frames: Abmelden und neu Anmelden: beides zurückgestellt"
             (and (= (. results 1) 0) (= (. results 2) true) (= (. results 3) :deferred)))
      (check ":frames: danach angemeldet" (and (counts-are? hub 1 0 0) (= (emit hub 31 door 1) 1))))
    ;; Abbruch neben einem Fehler im Rückruf: der Fehler des Rückrufs geht vor
    (let [hub (signal-hub frames) owner {} other {}]
      (var callback nil)
      (set callback (fn [_ _ _ phase]
                      (if (= phase :outer) (emit hub 31 other 17 :inner)
                          (do (unlisten hub callback 31 other any) (error "erfundener Fehler")))))
      (listen hub callback 31 any any)
      (let [(ok cause) (pcall emit hub 31 owner 17 :outer)]
        (check ":frames: Fehler des Rückrufs vor dem Abbruch"
               (and (not ok) (string.find (tostring cause) "erfundener Fehler" 1 true))))
      (let [(_ _ _ aborted) (signal-counts hub)]
        (check ":frames: der verworfene Auftrag zählt trotzdem" (= aborted 1))))))

(fn countdown-cases [check]
  (local log [])
  (fn note [key] (table.insert log key))
  (fn logged [] (table.concat log " "))
  (fn reset [] (for [i (length log) 1 -1] (tset log i nil)))
  (fn steps [list n dt extra]
    (for [_ 1 n] (cd.step-countdowns list dt extra)))
  ;; Grenze genau bei null
  (let [list (cd.countdown-list (fn [key] (note key)))]
    (reset)
    (check "neuer Eintrag" (= (cd.countdown list :a 1) :added))
    (steps list 4 0.25)
    (let [(waiting remaining) (cd.countdown-state list :a)]
      (check "nach vier Vierteln: Restzeit genau 0, wartet noch" (and waiting (= remaining 0) (= (logged) ""))))
    (steps list 1 0.25)
    (check "unter null: abgelaufen" (and (= (logged) "a") (= (cd.countdown-count list) 0)))
    (reset)
    (cd.countdown list :zero 0)
    (steps list 3 0)
    (check "Restzeit 0 mit dt 0 wartet" (and (= (logged) "") (cd.countdown-state list :zero)))
    (steps list 1 (/ 1 60))
    (check "0 und ein Schritt: abgelaufen" (= (logged) "zero")))
  ;; Float32
  (let [list (cd.countdown-list (fn []))
        dt (/ 1 60)]
    (cd.countdown list :a 0.1)
    (let [(_ remaining) (cd.countdown-state list :a)]
      (check "Restzeit auf Float32 gerundet" (and (= remaining (f32 0.1)) (not= remaining 0.1))))
    (steps list 1 dt)
    (let [(_ remaining) (cd.countdown-state list :a)]
      (check "Subtraktion in Float32" (and (= remaining (f32 (- (f32 0.1) (f32 dt))))
                                           (not= remaining (- 0.1 dt))))))
  (let [dt (/ 1 60)]
    ;; Unabhängiges Modell: In welchem Schritt fällt eine Restzeit von 1 s unter null?
    (var model (f32 1))
    (var expected 0)
    (while (>= model 0)
      (set model (f32 (- model (f32 dt))))
      (set expected (+ expected 1)))
    (var at nil)
    (var tick 0)
    (let [list (cd.countdown-list (fn [] (set at tick)))]
      (cd.countdown list :a 1)
      (for [_ 1 70]
        (set tick (+ tick 1))
        (cd.step-countdowns list dt)))
    (check (.. "1 s in Schritten von 1/60 s läuft im Schritt des Float32-Modells ab (" expected ")")
           (= at expected)))
  ;; Zusatzbetrag je Eintrag
  (let [list (cd.countdown-list (fn []))]
    (cd.countdown list :plain 10)
    (cd.countdown list :more 10 nil 1)
    (cd.countdown list :zero-word 10 nil 0)
    (cd.step-countdowns list 0.1 0.3)
    (let [(_ plain) (cd.countdown-state list :plain)
          (_ more _ word) (cd.countdown-state list :more)
          (_ zero) (cd.countdown-state list :zero-word)]
      (check "ohne Zusatzwahl: dt" (= plain (f32 (- (f32 10) (f32 0.1)))))
      (check "mit Zusatzwahl: Float32(dt + extra)" (= more (f32 (- (f32 10) (f32 (+ (f32 0.1) (f32 0.3)))))))
      (check "Zusatzwahl 0 heißt dt" (= zero plain))
      (check "Zusatzwahl bleibt lesbar" (= word 1)))
    (let [(_ plain-before) (cd.countdown-state list :plain)
          (_ more-before) (cd.countdown-state list :more)]
      (cd.step-countdowns list 0.1)
      (let [(_ plain) (cd.countdown-state list :plain)
            (_ more) (cd.countdown-state list :more)]
        (check "extra fehlt: auch mit Zusatzwahl nur dt" (and (= plain (f32 (- plain-before (f32 0.1))))
                                                              (= more (f32 (- more-before (f32 0.1)))))))))
  ;; Aktualisieren ohne neue Kennung
  (let [list (cd.countdown-list (fn [key data] (note (.. key "=" data.cursor))))]
    (reset)
    (cd.countdown list :a 0.5 {:cursor 1})
    (cd.countdown list :b 0.5 {:cursor 2})
    (check "Aktualisieren" (= (cd.countdown list :a 0.5 {:cursor 9}) :refreshed))
    (let [(_ _ data) (cd.countdown-state list :a)]
      (check "Daten vom ersten Anlegen bleiben" (= data.cursor 1)))
    (steps list 1 1)
    (check "Stelle bleibt: a vor b" (= (logged) "a=1 b=2")))
  ;; Entfernen vor dem Rückruf
  (do
    (var state-in nil)
    (var count-in nil)
    (var box nil)
    (set box (cd.countdown-list (fn [key]
                                  (set state-in (cd.countdown-state box key))
                                  (set count-in (cd.countdown-count box)))))
    (cd.countdown box :a -1)
    (cd.countdown box :b 5)
    (cd.step-countdowns box 0.1)
    (check "im Rückruf ist der Eintrag schon entfernt" (and (= state-in false) (= count-in 1))))
  ;; Änderungen während des Schritts
  (do
    (var box nil)
    (set box (cd.countdown-list
               (fn [key]
                 (note key)
                 (if (= key :a) (do (cd.countdown box :new -5) (cd.countdown box :a -5))
                     (= key :c) (do (cd.countdown box :d -1) (cd.countdown box :b -1))))))
    (reset)
    (cd.countdown box :a 0)
    (cd.countdown box :b 10)
    (cd.countdown box :c 0)
    (cd.countdown box :d 10)
    (cd.step-countdowns box 0.5)
    (check "neu angelegt (auch derselbe Schlüssel) erst im nächsten Schritt; nicht besuchter aktualisiert noch, besuchter nicht"
           (= (logged) "a c d"))
    (check "übrig: b, new, a" (and (= (cd.countdown-count box) 3) (cd.countdown-state box :b)
                                   (cd.countdown-state box :new) (cd.countdown-state box :a)))
    (reset)
    (cd.step-countdowns box 0.5)
    (check "nächster Schritt in der Folge der Liste" (= (logged) "b new a")))
  (let [list (cd.countdown-list (fn [key] (note key)))]
    (reset)
    (cd.countdown list :a -1) (cd.countdown list :b -1) (cd.countdown list :c 10) (cd.countdown list :d -1)
    (cd.step-countdowns list 0.1)
    (check "mehrere ablaufende: nachgerückte werden besucht" (and (= (logged) "a b d") (= (cd.countdown-count list) 1))))
  (do
    (var box nil)
    (set box (cd.countdown-list (fn [key]
                                  (note key)
                                  (when (= key :b) (check "Entfernen eines besuchten" (cd.cancel-countdown box :a)))
                                  (when (= key :b) (check "Entfernen eines nicht besuchten" (cd.cancel-countdown box :c))))))
    (reset)
    (cd.countdown box :a 10) (cd.countdown box :b -1) (cd.countdown box :c -1) (cd.countdown box :d -1)
    (cd.step-countdowns box 0.1)
    (check "Entferntes wird nicht mehr besucht" (and (= (logged) "b d") (= (cd.countdown-count box) 0))))
  (do
    (var box nil)
    (set box (cd.countdown-list (fn [key] (note key) (cd.clear-countdowns box))))
    (reset)
    (cd.countdown box :a -1) (cd.countdown box :b -1)
    (cd.step-countdowns box 0.1)
    (check "Leeren im Rückruf beendet den Schritt" (and (= (logged) "a") (= (cd.countdown-count box) 0))))
  ;; Fehler
  (do
    (var box nil)
    (set box (cd.countdown-list (fn [key] (when (= key :a) (error "erfundener Fehler")))))
    (cd.countdown box :a -1) (cd.countdown box :b 1)
    (check "Fehler geht an den Aufrufer" (not (pcall cd.step-countdowns box 0.25)))
    (let [(waiting remaining) (cd.countdown-state box :b)]
      (check "nicht besuchter bleibt unvermindert" (and waiting (= remaining 1))))
    (check "Liste bleibt benutzbar" (pcall cd.step-countdowns box 0.25))
    (cd.set-countdown-handler box (fn [] (cd.step-countdowns box 0.1)))
    (cd.countdown box :c -1)
    (check "step-countdowns im eigenen Rückruf abgewiesen" (not (pcall cd.step-countdowns box 0.1))))
  (let [list (cd.countdown-list (fn []))]
    (check "NaN abgewiesen" (not (pcall cd.countdown list :a (/ 0 0))))
    (check "unendlich abgewiesen" (not (pcall cd.countdown list :a math.huge)))
    (check "Float32-Überlauf abgewiesen" (not (pcall cd.countdown list :a 1e39)))
    (check "dt NaN abgewiesen" (not (pcall cd.step-countdowns list (/ 0 0))))
    (check "Schlüssel nil abgewiesen" (not (pcall cd.countdown list nil 1)))
    (check "Rückruf fehlt" (not (pcall cd.countdown-list nil)))
    (check "Fehleingaben ändern nichts" (= (cd.countdown-count list) 0)))
  ;; Vorbereiten: Platz für spätere gleichzeitige Einträge, ohne Einträge anzulegen
  (let [{: grown-over} (require :test_heap)
        handler (fn [key data] (note (.. (tostring (if (= (type key) :table) key.name key)) ":"
                                          (tostring (and data data.n)))))
        build (fn []
                (let [list (cd.countdown-list handler)]
                  (cd.countdown list :a 0.3 {:n 1})
                  (cd.countdown list :b 0.1 {:n 2} 1)
                  (cd.countdown list :c 0.2)
                  list))
        keys []]
    (for [i 1 37] (table.insert keys (if (= (% i 3) 0) {:name (.. "k" i)} (= (% i 3) 1) (.. "k" i) (+ 1000 i))))
    (let [plain (build)
          reserved (build)
          (_ _ data-a) (cd.countdown-state reserved :a)]
      (check "reserve-countdowns liefert die Liste" (rawequal (cd.reserve-countdowns reserved 40) reserved))
      (let [(waiting remaining data extra) (cd.countdown-state reserved :a)
            (_ remaining-b _ extra-b) (cd.countdown-state reserved :b)]
        (check "Vorbereiten ändert weder Zahl noch Restzeit, Daten oder Zusatzwahl"
               (and (= (cd.countdown-count reserved) 3) waiting (= remaining (f32 0.3)) (rawequal data data-a)
                    (= extra nil) (= remaining-b (f32 0.1)) (= extra-b 1))))
      (fn plan [list]
        (fn [n] (for [i 1 n] (cd.countdown list (. keys i) (* i 0.01) nil (and (= (% i 5) 0) 1)))))
      (let [(grown _) (grown-over (plan reserved) 37)]
        (check "erste Planung bis zur vorbereiteten Zahl ohne Heap-Zuwachs" (= grown 0)))
      (let [(grown _) (grown-over (plan plain) 37)]
        (check "Gegenprobe: ohne Vorbereiten legt dieselbe Planung Tabellen an" (> grown 0)))
      (check "40 Einträge" (= (cd.countdown-count reserved) 40))
      (reset)
      (for [_ 1 40] (cd.step-countdowns plain (/ 1 60) 0.25))
      (let [straight (logged)]
        (reset)
        (for [_ 1 40] (cd.step-countdowns reserved (/ 1 60) 0.25))
        (check "dieselben Abläufe in derselben Folge wie ohne Vorbereiten"
               (and (> (length log) 30) (= (logged) straight))))))
  (let [run (fn [reserve?]
              (var box nil)
              (set box (cd.countdown-list (fn [key]
                                            (note key)
                                            (when (and reserve? (= key :b)) (cd.reserve-countdowns box 16))
                                            (when (= key :b) (cd.countdown box :new -1)))))
              (reset)
              (each [i key (ipairs [:a :b :c :d :e])] (cd.countdown box key (if (= (% i 2) 0) -1 (- 0.05 (* i 0.01)))))
              (for [_ 1 4] (cd.step-countdowns box 0.02))
              (logged))
        straight (run false)]
    (check "Vorbereiten im Rückruf ändert die Besuchsfolge nicht" (and (= (run true) straight) (> (length straight) 6))))
  (let [list (cd.countdown-list (fn []))]
    (cd.countdown list :a 1)
    (cd.countdown list :b 2)
    (cd.reserve-countdowns list 1)
    (check "Vorbereiten unter der Zahl wartender behält alle"
           (and (= (cd.countdown-count list) 2) (cd.countdown-state list :a) (cd.countdown-state list :b)))
    (check "Zahl negativ abgewiesen" (not (pcall cd.reserve-countdowns list -1)))
    (check "Zahl als Bruch abgewiesen" (not (pcall cd.reserve-countdowns list 1.5)))
    (check "Zahl fehlt" (not (pcall cd.reserve-countdowns list)))
    (check "keine Liste" (not (pcall cd.reserve-countdowns {} 4))))
  ;; Spielstand
  (let [ticks []
        run (fn [list n]
              (for [i 1 n]
                (set list.tick i)
                (cd.step-countdowns list (/ 1 60) 0.5)))
        build (fn []
                (let [list (cd.countdown-list (fn [key data list] (table.insert ticks (.. key "@" list.tick ":" data.n))))]
                  (cd.countdown list "gate" 0.7 {:n 1})
                  (cd.countdown list 4 0.2 {:n 2} 1)
                  (cd.countdown list :lamp 0.3 {:n 3})
                  (cd.countdown list :fn 5 (fn []))
                  list))]
    (let [straight (build)]
      (run straight 50)
      (local reference (table.concat ticks " "))
      (for [i (length ticks) 1 -1] (tset ticks i nil))
      (let [first (build)]
        (run first 10)
        (let [(snapshot lost) (cd.capture-countdowns first)
              text (saves.encode snapshot 1)
              second (cd.countdown-list first.on-expire)]
          (check "Eintrag mit Funktion in den Daten fehlt im Stand" (= lost 1))
          (let [(ok skipped) (cd.restore-countdowns second (saves.decode text))]
            (check "Stand geladen" (and ok (= (length skipped) 0))))
          (for [i 11 50]
            (set second.tick i)
            (cd.step-countdowns second (/ 1 60) 0.5))
          (check "nach dem Laden dieselben Abläufe im selben Schritt"
                 (and (> (length ticks) 2) (= (table.concat ticks " ") reference)))))
      (check "fremder Stand abgewiesen" (not (cd.restore-countdowns (cd.countdown-list (fn [])) {:version 7}))))))

(fn run-cases [check]
  (signal-cases check signal-hub true)
  ;; Dieselben allgemeinen Fälle mit der Rückstellregel :frames
  (signal-cases (fn [label good] (check (.. ":frames: " label) good)) #(signal-hub {:deferral :frames}) false)
  (drop-cases check signal-hub)
  (drop-cases (fn [label good] (check (.. ":frames: " label) good)) #(signal-hub {:deferral :frames}))
  (frame-cases check)
  (countdown-cases check))

{: run-cases}
