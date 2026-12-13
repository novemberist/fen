;; Änderungen an Lua-Tabellen, die sich genau zurücknehmen lassen (Dokumentmodell).
;;
;;   (local journal (require :journal))
;;   (let [(changes ok reason) (journal.record (fn [] (journal.put entity :name "Neu") true))]
;;     (journal.revert changes))                        ; entity.name ist wieder, was es war
;;
;; Wer ein Dokument ändert (scene_text.fnl, Abschnitt „Ändern“), schreibt nicht mit tset und table.insert, sondern mit
;; put, insert und remove von hier. Ohne laufendes record tun sie genau dasselbe wie tset, table.insert und
;; table.remove; während record merkt sich jede den Wert davor, und revert stellt in umgekehrter Folge alles wieder
;; her, Byte für Byte und Tabelle für Tabelle (dieselben Tabellen, keine Kopien). So kostet Rückgängig nur, was die
;; Änderung angefasst hat, nicht das ganze Dokument. Tabellen, die eine Änderung selbst neu anlegt, bevor sie sie
;; einhängt, darf sie ohne diese Wege füllen: Zurücknehmen hängt sie wieder aus.
;;
;; Ein Journal ist eine flache Liste mit vier Plätzen je Eintrag (Art, Tabelle, Schlüssel oder Stelle, alter Wert) und
;; dem Zähler n; nil steht dort als none. Ohne Engine lauffähig.

;; Steht im Journal für nil (eine Liste darf keine Lücken haben). Der Platzhalter liegt in _G: F5 lädt dieses Modul
;; neu, die Journale der offenen Dokumente (in _G.__engine-documents) bleiben aber die alten. Ein neuer Platzhalter
;; wäre von einem Wert nicht zu unterscheiden, und revert schriebe ihn ins Modell.
(local none (or (rawget _G :__engine-journal-none)
                (let [fresh {}]
                  (rawset _G :__engine-journal-none fresh)
                  fresh)))

;; Das Journal, in das gerade geschrieben wird, oder nil.
(var active nil)

(fn note [kind t key old]
  (let [n active.n]
    (tset active (+ n 1) kind)
    (tset active (+ n 2) t)
    (tset active (+ n 3) key)
    (tset active (+ n 4) (if (= old nil) none old))
    (set active.n (+ n 4))))

(fn put [t key value]
  "Wie (tset t key value)."
  (when active (note :put t key (. t key)))
  (tset t key value))

(fn insert [t at value]
  "Wie (table.insert t at value); mit zwei Argumenten (insert t value) ans Ende."
  (let [(at value) (if (= value nil) (values (+ (length t) 1) at) (values at value))]
    (when active (note :insert t at nil))
    (table.insert t at value)))

(fn remove [t at]
  "Wie (table.remove t at); liefert, was dort stand."
  (let [at (or at (length t))
        old (. t at)]
    (when active (note :remove t at old))
    (table.remove t at)))

(fn revert [changes]
  "Nimmt alles zurück, was changes aufgezeichnet hat, in umgekehrter Folge."
  (var index changes.n)
  (while (> index 0)
    (let [kind (. changes (- index 3))
          t (. changes (- index 2))
          key (. changes (- index 1))
          stored (. changes index)
          old (when (not= stored none) stored)]
      (if (= kind :put) (tset t key old)
          (= kind :insert) (table.remove t key)
          (table.insert t key old)))
    (set index (- index 4))))

(fn record [f ...]
  "Ruft f mit den übrigen Argumenten und zeichnet dabei jede Änderung über put, insert und remove auf. Liefert das
  Journal und die ersten drei Werte von f. Bricht f ab, ist alles zurückgenommen und der Fehler geht weiter. Läuft
  schon ein record, gehört alles zu dessen Journal (geschachtelte Befehle einer Gruppe), und das Ergebnis ist ein
  leeres Journal."
  (if active
      (let [(a b c) (f ...)] (values {:n 0} a b c))
      (let [changes {:n 0}]
        (set active changes)
        (let [(ok a b c) (pcall f ...)]
          (set active nil)
          (when (not ok)
            (revert changes)
            (error a 0))
          (values changes a b c)))))

(fn recording? []
  "Ob gerade ein record läuft."
  (not= active nil))

(fn size [changes]
  "Wie viele Änderungen ein Journal hält."
  (/ changes.n 4))

(fn same? [a b depth]
  "Ob zwei Werte gleich sind; Tabellen bis zur Tiefe depth nach Inhalt (ein Farbwert ist eine neue Tabelle)."
  (if (= a b) true
      (and (= (type a) :table) (= (type b) :table) (> depth 0)
           (accumulate [ok true k v (pairs a) &until (not ok)] (same? v (. b k) (- depth 1)))
           (accumulate [ok true k _ (pairs b) &until (not ok)] (not= nil (. a k))))))

(fn net-change? [journals]
  "Ob die Journale (in Folge, etwa die Befehle einer Gruppe) zusammen etwas geändert haben: jede Stelle, die put
  angefasst hat, trägt jetzt etwas anderes als vor dem ersten Eintrag. insert und remove gelten immer als Änderung
  (vorsichtig: ein Zug, der eine Zeile anlegt und wieder fortnimmt, bleibt ein Schritt). Ohne Text des Dokuments,
  kostet nur, was die Journale angefasst haben (nicht je Zug zweimal die ganze Szene als Text)."
  (let [origin {}]
    (var changed false)
    (each [_ changes (ipairs journals) &until changed]
      (var index 1)
      (while (and (not changed) (<= index changes.n))
        (let [kind (. changes index)
              t (. changes (+ index 1))
              key (. changes (+ index 2))
              stored (. changes (+ index 3))]
          (if (not= kind :put) (set changed true)
              (let [seen (or (. origin t) (let [fresh {}] (tset origin t fresh) fresh))]
                (when (= (. seen key) nil) (tset seen key stored)))))
        (set index (+ index 4))))
    (when (not changed)
      (each [t seen (pairs origin) &until changed]
        (each [key stored (pairs seen) &until changed]
          (when (not (same? (. t key) (when (not= stored none) stored) 3))
            (set changed true)))))
    changed))

{: none : put : insert : remove : record : revert : recording? : size : net-change?}
