;; Buchführung über die Regeln je Modell. Je Modell ein Buch, Schlüssel ist der Pfad der Engine (asset-file): zwei
;; Schreibweisen fallen nur zusammen, wo die Engine ein Modell führt.
;;   native   was in der Engine als Regel gilt (Schlüssel → Aufruf), gleich von wem
;;   script   was Skripte (samt .model) zuletzt gesetzt haben
;;   initial  script beim Laden: darauf stellt F6 zurück (nil, solange nichts geladen ist)
;;   refused  was die Engine beim Laden abwies (Schlüssel → Stand): unverändert hält es später keinen Wert auf
;; Programme in script und initial hält das Buch (retain-uv-program): Ein Skript darf seine Kennung freigeben.
(local {: signature} (require :material_graph))
(local rules (require :model_rules))

(local state {:engine nil :books nil :key-of nil :quiet 0})

;; Die Regelsetzer in der Folge, in der Unterschiede gesetzt werden; slots: Namen der Plätze nach nativer Nummer.
(local KINDS [{:name :derived-maps :rules true}
              {:name :set-model-height} {:name :set-model-parallax} {:name :set-model-maps} {:name :set-model-two-sided}
              {:name :set-model-map-sampler :slots {}}
              {:name :set-model-uv-program :slots {:color 0 :normal 1 :surface 2 :specular 3 :specular-color 4 :emission 5}}
              {:name :set-model-dependent-map}
              {:name :set-model-program-map :slots {:cube 3 :cube2 4}}
              {:name :set-model-material-program} {:name :set-model-blend-rule}])
(local by-name (collect [rank kind (ipairs KINDS)] kind.name (doto kind (tset :rank rank))))

(fn copy [value]
  "Eine tiefe Kopie eines Werts; alles außer Tabellen kommt unverändert zurück."
  (if (= (type value) :table) (collect [k v (pairs value)] k (copy v)) value))

(fn book-of [path]
  "Das Buch des Modellplatzes von path (Schlüssel model-key), angelegt beim ersten Aufruf: native (wirksam), script
  (Regeln des Skripts), refused (beim Laden abgewiesen), initial (Stand vor dem Laden)."
  (let [key (state.key-of path)]
    (or (. state.books key)
        (let [fresh {:native {} :script {} :refused {}}]
          (tset state.books key fresh)
          fresh))))

(fn four [quad]
  (fcollect [k 1 4] (or (?. quad k) 0)))

(fn call-of [name material slot value]
  "Ein Aufruf in der Form, in der er verglichen und wiederholt wird: Material leer statt nil, Platz nach nativer Nummer, Werte tief
  kopiert, vier Vierer."
  (let [kind (. by-name name)
        kept (copy value)
        number (if kind.slots (or (. kind.slots slot) slot) "")]
    {: name :material (or material "") :slot number :value kept
     :key (string.format "%02d|%s|%s" kind.rank (or material "") (tostring number))
     :quads (when (and (= name :set-model-material-program) (= (type kept) :table))
              (fcollect [k 1 4] (four (?. kept.params k))))}))

(fn print-of [call]
  "Der Stand eines Aufrufs ohne seine Vierer (die ändern sich am geladenen Modell ohne Neubau)."
  (if (not call) "-"
      (let [value (if call.quads (collect [k v (pairs call.value)] (if (not= k :params) (values k v))) call.value)]
        (signature value))))

(fn quads-print [call] (if (and call call.quads) (signature call.quads) ""))

(fn programs-in [call]
  (let [value (and (= (type call.value) :table) call.value)
        list []]
    (when (and value (or (= call.name :set-model-material-program) (= call.name :set-model-uv-program)))
      (each [_ id (ipairs [(or value.color 0) (or value.light 0) (or value.fragment 0)])] (table.insert list id))
      (each [_ id (ipairs (or value.vertex []))] (table.insert list id)))
    (icollect [_ id (ipairs list)] (when (and (= (type id) :number) (> id 0)) id))))

(fn hold [call]
  (let [retain state.engine.retain-uv-program]
    (when (and call retain) (each [_ id (ipairs (programs-in call))] (retain id)))))

(fn unhold [call]
  "Gibt die Programme eines gebuchten Aufrufs frei, die hold gehalten hat."
  (let [drop state.engine.drop-uv-program]
    (when (and call drop) (each [_ id (ipairs (programs-in call))] (drop id)))))

(fn put-held [list key call]
  (hold call)
  (unhold (. list key))
  (tset list key call))

(fn drop-initial [book]
  "Verwirft den Stand vor dem Laden samt seinen gehaltenen Programmen."
  (each [_ call (pairs (or book.initial {}))] (unhold call))
  (set book.initial nil))

(fn take-initial [book]
  "Der Stand von vor dem Laden, einmal je Laden."
  (when (not book.initial)
    (set book.initial {})
    (each [key call (pairs book.script)] (put-held book.initial key (copy call)))))

(fn back-to-initial [book]
  "Nach gelungenem Neuladen gilt als Wunsch der Skripte wieder, was sie vor dem Laden setzten."
  (each [_ key (ipairs (icollect [key (pairs book.script)] key))]
    (when (not (. book.initial key)) (put-held book.script key nil)))
  (each [key call (pairs book.initial)] (put-held book.script key (copy call))))

(fn silently [action ...]
  "Ruft action, ohne dass die Setzer darin als Regeln eines Skripts gebucht werden; ein Fehler geht weiter."
  (set state.quiet (+ state.quiet 1))
  (let [(ok result) (pcall action ...)]
    (set state.quiet (- state.quiet 1))
    (if ok result (error result 0))))

(fn perform [path call]
  "Ruft den Setzer eines Aufrufs (Wert nil: Rücknahme), ohne dass er als Regel eines Skripts gebucht wird. Liefert ob er annahm
  und, wenn er warf, den Grund."
  (let [kind (. by-name call.name)
        setter (if kind.rules (. rules call.name) (. state.engine call.name))
        material (if (not= call.material "") call.material)]
    (set state.quiet (+ state.quiet 1))
    (let [(ok result) (if kind.slots (pcall setter path material call.slot (copy call.value))
                          (pcall setter path material (copy call.value)))]
      (set state.quiet (- state.quiet 1))
      (values (and ok (not= result false)) (when (not ok) result)))))

(fn set-rule [book path key call]
  "Setzt die Regel key auf call (nil: nimmt sie zurück) und bucht sie nach der Annahme."
  (let [old (. book.native key)
        (ok cause) (if call (perform path call)
                       (perform path {:name old.name :material old.material :slot old.slot}))]
    (when ok (tset book.native key (when call (copy call))))
    (values ok cause)))

(fn overlay [book base calls]
  "Der verlangte Stand: base, darüber die Aufrufe der Dateien; was beim Laden abgewiesen wurde und unverändert dasteht, zählt nicht."
  (let [result (collect [key call (pairs base)] key call)]
    (each [_ call (ipairs calls)]
      (when (not= (. book.refused call.key) (print-of call)) (tset result call.key call)))
    result))

(fn differences [book required calls]
  "Was sich gegen native unterscheidet: Schlüssel der Regeln (in der Folge von calls, dann nach Art) und der bloßen Vierer."
  (let [structural []
        quads []
        seen {}
        look (fn [key]
               (when (not (. seen key))
                 (tset seen key true)
                 (let [old (. book.native key)
                       new (. required key)]
                   (if (not= (print-of old) (print-of new)) (table.insert structural key)
                       (not= (quads-print old) (quads-print new)) (table.insert quads key)))))
        rest (icollect [key (pairs book.native)] key)]
    (each [_ call (ipairs (or calls []))] (look call.key))
    (each [key (pairs required)] (table.insert rest key))
    (table.sort rest)
    (each [_ key (ipairs rest)] (look key))
    (values structural quads)))

;;; Aufzeichnen der Skripte

(fn note [path call]
  (let [book (book-of path)]
    (when (and (not book.initial) state.engine.model-valid? (state.engine.model-valid? path)) (take-initial book))
    (let [kept (when (not= call.value nil) call)]
      (when kept (set call.from :script))
      (tset book.native call.key kept)
      (put-held book.script call.key (copy kept)))))

(fn note-quad [path material index quad]
  (let [book (book-of path)
        key (. (call-of :set-model-material-program material nil nil) :key)
        known (. book.native key)
        set-in (fn [call]
                 (tset call.quads (+ index 1) (four quad))
                 (set call.value.params (copy call.quads)))]
    (when (and known known.quads)
      (when (and (not book.initial) state.engine.model-valid? (state.engine.model-valid? path)) (take-initial book))
      (set-in known)
      (let [own (. book.script key)]
        (when (and (= known.from :script) own own.quads) (set-in own))))))

(fn recordable? [path result]
  (and (= state.quiet 0) (= (type path) :string) (not= path "") (not= result false)))

(fn record-in [holder kind]
  (let [original (. holder kind.name)]
    (when original
      (tset holder kind.name
            (fn [path material a b]
              (let [result (if kind.slots (original path material a b) (original path material a))]
                (when (recordable? path result)
                  (note path (if kind.slots (call-of kind.name material a b) (call-of kind.name material nil a))))
                result))))))

(fn install [engine books key-of]
  "Hängt die Aufzeichnung in die Setzer der Engine und von model_rules (einmal je Modultafel, F5 bringt neue)."
  (set state.engine engine)
  (set state.books books)
  (set state.key-of key-of)
  (each [_ kind (ipairs KINDS)]
    (if kind.rules (when (not rules.recorded) (record-in rules kind))
        (not (rawget engine :material-recorded)) (record-in engine kind)))
  (set rules.recorded true)
  (let [original engine.set-model-material-params]
    (when (and original (not (rawget engine :material-recorded)))
      (set engine.set-model-material-params
           (fn [path material index x y z w]
             (let [result (original path material index x y z w)]
               (when (recordable? path result) (note-quad path material index [x y z w]))
               result)))))
  (set engine.material-recorded true))

{: install : book-of : call-of : print-of : overlay : differences : set-rule : take-initial
 : drop-initial : back-to-initial : unhold : copy : silently}
