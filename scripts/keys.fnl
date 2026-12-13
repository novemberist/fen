;; Schlüssel einer Tabelle in fester Folge.
;;
;;   (local {: sorted-keys} (require :keys))
;;   (each [_ key (ipairs (sorted-keys cells))] (drop-cell world key))
;;
;; Warum: pairs durchläuft Textschlüssel in einer Folge, die LuaJIT in jedem Lauf neu würfelt (Startwert seiner
;; Streufunktion); Schlüssel, die Tabellen, Structs oder Funktionen sind, liegen nach ihrer Adresse und können
;; damit auch wechseln. Wer in dieser Folge etwas mit Nummer anlegt oder entfernt (Entities, Körper, Lichter, Flächen,
;; Klänge), würfelt, eine Datei schreibt oder Zeilen ausgibt, macht Läufe unwiederholbar: Frei gewordene Plätze
;; vergibt die Engine in der Folge neu, in der sie frei wurden, und das Bild hängt in Einzelheiten an den Plätzen.
;; Harmlos bleibt pairs, wo die Folge nichts bestimmt: kopieren, zählen, suchen ohne Gleichstand,
;; ein Feld je Eintrag setzen.
;;
;; sorted-keys legt eine Liste an und sortiert: nichts für Code, der jeden Schritt läuft. Dort führt man neben der
;; Tabelle eine Liste in der Folge des Anlegens (wie shared.all in npcs.fnl) oder sucht ohne Liste den kleinsten
;; Schlüssel (wie find für Welten in worlds.fnl).
;;
;; Setzt nichts voraus und läuft unter LuaJIT allein.

;; Reihenfolge der Schlüssel: Wahrheitswerte, dann Zahlen, dann Zeichenketten, jeweils nach Wert (so schreibt auch
;; saves.fnl seine Tabellen). Andere Schlüssel lassen sich nicht ordnen (und nicht speichern).
(local key-rank {:boolean 1 :number 2 :string 3})

(fn key-before? [a b]
  "Ob der Schlüssel a vor b kommt: falsch vor wahr, dann Zahlen nach Größe, dann Zeichenketten nach ihren Bytes."
  (let [ra (. key-rank (type a))
        rb (. key-rank (type b))]
    (if (not= ra rb) (< ra rb)
        (= (type a) :boolean) (and (not a) b)
        (< a b))))

(fn sorted-keys [entries]
  "Die Schlüssel der Tabelle entries als neue Liste in fester Folge (key-before?). Schlüssel, die sich nicht ordnen
  lassen (Tabellen, Structs, Funktionen), sind ein Fehler: Für sie führt man eine Liste."
  (let [keys []]
    (each [key (pairs entries)]
      (when (not (. key-rank (type key)))
        (error (.. "sorted-keys: ein Schlüssel vom Typ " (type key) " lässt sich nicht ordnen; dafür eine Liste führen")
               2))
      (table.insert keys key))
    (table.sort keys key-before?)
    keys))

{: sorted-keys : key-before? : key-rank}
