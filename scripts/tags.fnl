;; Tags: freie Etiketten an Entities, mehrere je Entity und ohne Daten (Komponente tags, Feld list). Sie gruppieren
;; Entities im Spiel und im Filter des Editor-Szenenbaums; anders als die Komponenten der Spiele (component_types.fnl)
;; tragen sie kein Verhalten und brauchen kein Schema im Skript. Ohne Engine lauffähig.
;;
;;   (local tags (require :tags))
;;   (each [_ e (ipairs (tags.tagged :gegner))] ...)       ; Liste in Anlegefolge (Feld count)
;;   (tags.each-tagged :gegner (fn [e] ...))               ; ohne Tabellen je Durchlauf
;;   (tags.has-tag? e :gegner) (tags.tags-of e)
;;   (tags.add-tag e :wache) (tags.remove-tag e :gegner)
;;
;; Ein Tag: Kleinbuchstaben, Ziffern, - und _, höchstens 48 Zeichen (component_values.tag-problem). Die Szenendatei
;; schreibt die Liste durch Komma getrennt (tags list=gegner,wache); scenes.fnl setzt sie beim Aufstellen, follow
;; gleicht sie ab, wenn die Datei sie ändert. add-tag und remove-tag merken die Entity als zur Laufzeit geändert;
;; snapshots.fnl sichert nur deren Tags (die aus der Datei entstehen beim Laden neu).
;;
;; Das Verzeichnis je Tag gleicht dem der Komponenten (members): dieselbe Tabelle für immer, Lücken während eines
;; Durchlaufs werden am Ende geschlossen, Entfernen rückt sonst nach. Es lebt in _G.__engine-tags und übersteht F5;
;; despawn ruft forget, Weltleeren clear. Dasselbe Muster wie things.fnl: Die Kennungen der Entities sind Zahlen.
(local cv (require :component_values))

(local registry (or (rawget _G :__engine-tags)
                    (let [fresh {:by-entity {} :lists {} :changed {}}]
                      (rawset _G :__engine-tags fresh)
                      fresh)))

;; Ob eine Entity noch lebt; things.fnl setzt engine.alive? ein (ohne Engine gilt jede als lebendig).
(var alive? (fn [_] true))

(fn set-alive-check [check]
  "Setzt die Prüfung, ob eine Entity noch lebt (things.fnl: engine.alive?)."
  (set alive? check))

(fn tag-problem [text]
  "Warum text kein Tag ist, oder nil (dieselbe Regel wie das Schema: component_values.tag-problem)."
  (cv.tag-problem text))

(local no-tags [])

(fn list-of [tag]
  (or (. registry.lists tag)
      (let [fresh {:count 0 :tag tag :index {} :walking 0 :holes 0}]
        (tset registry.lists tag fresh)
        fresh)))

(fn compact [list]
  "Schließt die Lücken einer Liste; die Anlegefolge bleibt, es entsteht nichts Neues."
  (var kept 0)
  (for [index 1 list.count]
    (let [entity (. list index)]
      (when entity
        (set kept (+ kept 1))
        (tset list kept entity)
        (tset list.index entity kept))))
  (for [index (+ kept 1) list.count] (tset list index nil))
  (set list.count kept)
  (set list.holes 0))

(fn drop-entity [entity tag]
  "Nimmt eine Entity aus der Liste eines Tags; während eines Durchlaufs bleibt eine Lücke (false)."
  (let [list (. registry.lists tag)]
    (when list
      (let [at (. list.index entity)]
        (when at
          (tset list.index entity nil)
          (if (> list.walking 0)
              (do (tset list at false) (set list.holes (+ list.holes 1)))
              (do
                (for [index at (- list.count 1)]
                  (let [other (. list (+ index 1))]
                    (tset list index other)
                    (when other (tset list.index other index))))
                (tset list list.count nil)
                (set list.count (- list.count 1)))))))))

(fn insert-entity [entity tag]
  "Nimmt die Entity in die Liste des Tags auf, wenn sie dort nicht schon steht. Die Liste entsteht erst hier."
  (let [list (list-of tag)]
    (when (= nil (. list.index entity))
      (let [own (or (. registry.by-entity entity)
                    (let [fresh []] (tset registry.by-entity entity fresh) fresh))]
        (table.insert own tag)
        (set list.count (+ list.count 1))
        (tset list list.count entity)
        (tset list.index entity list.count)
        (when (and (= list.walking 0) (> list.holes 0)) (compact list))
        true))))

(fn drop-tag [entity tag]
  "Nimmt das Tag von der Entity (ohne die Änderung zu vermerken); wahr, wenn es das Tag gab."
  (let [own (. registry.by-entity entity)]
    (when own
      (var found nil)
      (for [index (length own) 1 -1]
        (when (= (. own index) tag)
          (set found true)
          (table.remove own index)))
      (when found
        (drop-entity entity tag)
        (when (= (length own) 0) (tset registry.by-entity entity nil))
        true))))

(fn tags-of [entity]
  "Die Tags einer Entity in Anlegefolge (dieselbe Liste; nicht ändern), leer ohne."
  (if (alive? entity) (or (. registry.by-entity entity) no-tags) no-tags))

(fn has-tag? [entity tag]
  "Ob die Entity das Tag trägt."
  (let [list (. registry.lists tag)]
    (and (not= list nil) (not= nil (. list.index entity)) (alive? entity) true)))

(fn add-tag [entity tag]
  "Gibt der Entity ein Tag (Anlegefolge); ein ungültiges Tag ist ein Skriptfehler. Wahr, wenn es neu war."
  (let [problem (tag-problem tag)]
    (when problem (error (.. "add-tag: " problem) 2))
    (let [added (insert-entity entity tag)]
      (when added (tset registry.changed entity true))
      (= added true))))

(fn remove-tag [entity tag]
  "Nimmt der Entity ein Tag; wahr, wenn es es trug."
  (let [removed (drop-tag entity tag)]
    (when removed (tset registry.changed entity true))
    (= removed true)))

(fn set-tags [entity tags]
  "Setzt die Tags einer Entity auf die Liste der Datei (ohne sie als Laufzeitänderung zu merken). Ungültige werden
  ausgelassen; die Szenendatei meldet sie beim Lesen. Liefert die Zahl der gesetzten Tags."
  (let [own (. registry.by-entity entity)]
    (when own
      (for [index (length own) 1 -1] (drop-tag entity (. own index)))))
  (var count 0)
  (each [_ tag (ipairs (or tags []))]
    (when (and (= nil (tag-problem tag)) (insert-entity entity tag)) (set count (+ count 1))))
  (tset registry.changed entity nil)
  count)

(fn changed? [entity]
  "Ob die Tags dieser Entity zur Laufzeit geändert wurden (dann gehören sie in den Spielstand)."
  (= (. registry.changed entity) true))

(fn copy-tags [tags]
  (let [result []]
    (each [_ tag (ipairs tags)] (table.insert result tag))
    result))

(fn capture [entity]
  "Die Tags einer zur Laufzeit geänderten Entity als neue Liste, sonst nil."
  (when (changed? entity) (copy-tags (tags-of entity))))

(fn restore [entity tags]
  "Setzt Tags aus einem Spielstand und merkt sie als Laufzeitänderung (ein weiterer Stand sichert sie wieder). Ein Tag,
  das die Entity aus der Datei schon trägt, behält seinen Platz in der Liste: Sonst rückte sie beim Laden nach hinten."
  (let [wanted {}
        order []]
    (each [_ tag (ipairs tags)]
      (when (and (= nil (tag-problem tag)) (not (. wanted tag)))
        (tset wanted tag true)
        (table.insert order tag)))
    (let [own (. registry.by-entity entity)]
      (when own
        (for [index (length own) 1 -1]
          (when (not (. wanted (. own index))) (drop-tag entity (. own index))))))
    (each [_ tag (ipairs order)] (insert-entity entity tag))
    (when (> (length order) 0) (tset registry.by-entity entity order)))
  (tset registry.changed entity true))

(fn forget [entity]
  "Vergisst alle Tags einer Entity (beim Entfernen der Entity)."
  (let [own (. registry.by-entity entity)]
    (when own
      (for [index (length own) 1 -1] (drop-tag entity (. own index)))))
  (tset registry.by-entity entity nil)
  (tset registry.changed entity nil))

(fn tagged [tag]
  "Entities mit diesem Tag in Anlegefolge (count), dieselbe Tabelle über F5 und Weltleeren.
  Tote werden beim Lesen entfernt; während each-tagged bleiben Lücken bis zum Ende."
  (let [list (list-of tag)]
    (set list.walking (+ list.walking 1))
    (for [index 1 list.count]
      (let [entity (. list index)]
        (when (and entity (not (alive? entity))) (forget entity))))
    (set list.walking (- list.walking 1))
    (when (and (= list.walking 0) (> list.holes 0)) (compact list))
    list))

(fn walk-one [list callback count]
  (for [index 1 count]
    (let [entity (. list index)]
      (when entity
        (if (alive? entity) (callback entity) (forget entity))))))

(fn finish-walk [list]
  ;; Weltleeren mitten im Durchlauf hat den Zähler schon auf 0 gesetzt.
  (when (> list.walking 0) (set list.walking (- list.walking 1)))
  (when (and (= list.walking 0) (> list.holes 0)) (compact list)))

(fn each-tagged [tag callback]
  "Ruft callback mit jeder Entity des Tags in Anlegefolge auf. Was dabei entfernt wird, kommt nicht mehr dran, was
  dazukommt erst beim nächsten Mal; Entities ohne Leben fallen heraus. callback vorab anlegen: Ein Durchlauf legt
  dann nichts an."
  (let [list (list-of tag)]
    (set list.walking (+ list.walking 1))
    (let [(ok problem) (pcall walk-one list callback list.count)]
      (finish-walk list)
      (when (not ok) (error problem 0)))))

(fn clear []
  "Leert alle Listen und Tags je Entity (Weltleeren); die Listen bleiben dieselben Tabellen."
  (each [_ list (pairs registry.lists)]
    (for [index 1 list.count] (tset list index nil))
    (each [entity _ (pairs list.index)] (tset list.index entity nil))
    (set list.count 0)
    (set list.holes 0)
    (set list.walking 0))
  (each [entity _ (pairs registry.by-entity)] (tset registry.by-entity entity nil))
  (each [entity _ (pairs registry.changed)] (tset registry.changed entity nil)))

{:tag-problem tag-problem :set-alive-check set-alive-check :tags-of tags-of :has-tag? has-tag?
 :tagged tagged :each-tagged each-tagged :add-tag add-tag :remove-tag remove-tag
 :set set-tags :changed? changed? :capture capture :restore restore :forget forget :clear clear}
