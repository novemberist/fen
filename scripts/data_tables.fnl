;; Datentabellen laden: eine Lua-Datei, die eine Tabelle liefert (wie sie der Umwandler eines Spiels erzeugt:
;; „return { … }“), ausführen, ohne dass sie auf irgendetwas zugreifen kann.
;;
;;   (local arms (engine.load-data "assets/tables/arms.lua"))      ; Pfad wie bei Assets: erst im Spiel, dann in der Engine
;;   (let [(rules cause) (engine.load-data "assets/tables/rules.lua")]
;;     (when (not rules) (print cause)))                           ; nil und die Ursache, mit Pfad
;; Ohne Engine (ein Werkzeug unter LuaJIT): (local {: read-table} (require :data_tables)), dann (read-table datei).
;;
;; Was die Datei kann: rechnen, Tabellen und lokale Funktionen anlegen und aufrufen, Texte als Literale. Was sie nicht
;; kann:
;; - auf Globales zugreifen. Ihre Umgebung ist leer: kein os, io, require, _G, print, pairs, setmetatable, load;
;;   auch die Methoden der Zeichenketten gibt es währenddessen nicht.
;; - Texte verketten: Der Operator .. außerhalb von Literalen und Kommentaren ist ein Fehler, bevor etwas läuft.
;;   Das ist eine Einschränkung des Formats und der Preis der Speichergrenze: Verdoppeln (s = s .. s) legte in
;;   dreißig Schritten ein GB an, in einem einzigen Schritt des Interpreters bis zum 250-Fachen des Vorhandenen,
;;   und dazwischen sieht kein Zähler hin. Ohne Verketten und ohne Methoden ist kein Text länger als ein Literal
;;   der Datei.
;; - Bytecode sein: Gelesen wird nur Text.
;; - endlos laufen: Nach 200 Millionen Schritten des Interpreters bricht sie ab (eine Tabelle mit einer Million
;;   Einträgen braucht wenige Millionen).
;; - den Speicher füllen: Alle 1000 Schritte des Interpreters wird der Lua-Heap mit dem Stand vor dem Lauf
;;   verglichen; über 512 MB Zuwachs bricht sie ab, und was sie angelegt hat, wird sofort freigegeben. Zwischen
;;   zwei Blicken legt eine Datei höchstens einige hundert KB an; eine einzelne Zuweisung kann aber den Feldteil
;;   einer Tabelle verdoppeln: Im ungünstigsten Fall steht der Heap einen Augenblick beim Doppelten der Grenze.
;;   Die Grenze gilt dem Zuwachs des ganzen Lua-Heaps, nicht dem Prozess; die Prüfung des Ergebnisses danach
;;   braucht je Tabelle darin einen Eintrag mehr.
;; - größer sein als 64 MB.
;; - etwas anderes liefern als Daten: Das Ergebnis ist eine Tabelle aus Zahlen, Texten, Wahrheitswerten und
;;   Tabellen (auch mehrfach oder im Kreis verwiesen); eine Funktion darin ist ein Fehler.
;; Jeder Fehler ist nil und ein Text, der mit dem genannten Pfad beginnt; nichts bricht ab.
;; Setzt nichts voraus.

;; Größte Datei in Bytes; Schritte des Interpreters zwischen zwei Blicken auf die Grenzen, wie viele Blicke
;; (zusammen 200 Millionen Schritte), und der größte Zuwachs des Lua-Heaps in KB.
(local max-bytes (* 64 1024 1024))
(local stride 1000)
(local max-strides 200000)
(local max-growth (* 512 1024))
;; Was die Zeichenketten währenddessen statt ihrer Methoden haben.
(local nothing {})
(local (has-jit jit) (pcall require :jit))

(fn only-data [value seen]
  "nil, wenn value nur aus Zahlen, Texten, Wahrheitswerten und Tabellen daraus besteht; sonst die Art des ersten
  Fremden. seen merkt, welche Tabellen schon angesehen sind (Verweise im Kreis)."
  (let [kind (type value)]
    (if (or (= kind :number) (= kind :string) (= kind :boolean)) nil
        (= kind :table)
        (if (. seen value)
            nil
            (do
              (tset seen value true)
              (var strange nil)
              (each [key inner (pairs value) &until strange]
                (set strange (or (only-data key seen) (only-data inner seen))))
              strange))
        kind)))

(fn long-open [text at]
  "Beginnt bei at (einer öffnenden eckigen Klammer) eine lange Klammer ([[ oder [=[ …), liefert es das Ende ihres
  Inhalts (die Stelle hinter der schließenden) oder die Länge des Texts plus eins, wenn sie offen bleibt; sonst nil."
  (let [(_ stop) (string.find text "^%[=*%[" at)]
    (when stop
      (let [close (.. "]" (string.rep "=" (- stop at 1)) "]")
            (_ finish) (string.find text close (+ stop 1) true)]
        (if finish (+ finish 1) (+ (length text) 1))))))

(fn joins? [text]
  "Ob im Lua-Text der Operator .. vorkommt, außerhalb von Zeichenketten und Kommentaren (... zählt nicht)."
  (var at 1)
  (var found false)
  (var dots (string.find text ".." 1 true))
  (while (and dots (not found))
    (let [mark (string.find text "[-\"'%[]" at)]
      (if (or (not mark) (> mark dots))
          ;; Zwei Punkte im Code: drei sind die durchgereichten Argumente, zwei das Verketten.
          (if (= (string.sub text dots (+ dots 2)) "...")
              (set at (+ dots 3))
              (set found true))
          (let [char (string.sub text mark mark)]
            (if (= char "-")
                (if (= (string.sub text mark (+ mark 1)) "--")
                    ;; Kommentar: lang oder bis zum Zeilenende.
                    (set at (or (long-open text (+ mark 2))
                                (let [line (string.find text "\n" mark true)] (if line (+ line 1) (+ (length text) 1)))))
                    (set at (+ mark 1)))
                (= char "[")
                (set at (or (long-open text mark) (+ mark 1)))
                ;; Zeichenkette in Anführungszeichen: bis zum gleichen Zeichen ohne Rückstrich davor.
                (do
                  (var inside (+ mark 1))
                  (var open true)
                  (while open
                    (let [stop (string.find text (if (= char "\"") "[\\\"\n]" "[\\'\n]") inside)]
                      (if (not stop) (do (set inside (+ (length text) 1)) (set open false))
                          (= (string.sub text stop stop) "\\") (set inside (+ stop 2))
                          (do (set inside (+ stop 1)) (set open false)))))
                  (set at inside))))))
    (when (and (not found) dots (< dots at))
      (set dots (string.find text ".." at true))))
  found)

(fn run [chunk]
  "Führt chunk unter den Grenzen für Zeit und Speicher und ohne die Methoden der Zeichenketten aus; liefert wie
  pcall."
  (let [meta (getmetatable "")
        methods meta.__index
        (old-hook old-mask old-count) (debug.gethook)
        count collectgarbage
        before (collectgarbage :count)]
    (var strides 0)
    ;; Übersetzter Code ruft keinen Zähler: Die Datei läuft im Interpreter.
    (when has-jit (jit.off chunk true))
    (set meta.__index nothing)
    (debug.sethook (fn []
                     (set strides (+ strides 1))
                     (when (> (- (count :count) before) max-growth)
                       (error "Speichergrenze überschritten (über 512 MB angelegt)" 0))
                     (when (> strides max-strides) (error "Zeitgrenze überschritten (läuft die Datei endlos?)" 0)))
                   "" stride)
    (let [(ok result) (pcall chunk)]
      (if old-hook (debug.sethook old-hook old-mask old-count) (debug.sethook))
      (set meta.__index methods)
      (values ok result))))

(fn read-text [text name]
  "Prüft bereits sicher gelesenen Text mit denselben Daten-, Zeit- und Speichergrenzen wie read-table."
  (if (or (not= (type text) :string) (> (# text) max-bytes))
      (values nil (.. name ": Text fehlt oder ist zu groß"))
      (let [(chunk problem) (if (joins? text)
                                (values nil "Verketten mit .. ist in Datentabellen nicht erlaubt")
                                (load text (.. "=" name) :t {}))]
        (if (not chunk)
            (values nil (.. name ": kein gültiges Lua (" (tostring problem) ")"))
            (let [(ok result) (run chunk)]
              (if (not ok)
                  (do (collectgarbage :collect)
                      (values nil (.. name ": Fehler beim Ausführen (" (tostring result) ")")))
                  (not= (type result) :table)
                  (values nil (.. name ": liefert keine Tabelle, sondern " (type result)))
                  (let [(sound strange) (pcall only-data result {})]
                    (if (not sound)
                        (values nil (.. name ": Die Tabelle ist zu tief geschachtelt"))
                        strange
                        (values nil (.. name ": Die Tabelle enthält etwas anderes als Daten (" strange ")"))
                        result))))))))

(fn read-table [file label]
  "Liest die Datei file als Datentabelle; liefert die Tabelle oder nil und die Ursache."
  (let [name (or label file) (handle cause) (io.open file :rb)]
    (if (not handle)
        (values nil (.. name ": Datei nicht zu öffnen (" (tostring cause) ")"))
        (let [size (handle:seek :end)]
          (handle:seek :set 0)
          (if (and size (> size max-bytes))
              (do (handle:close)
                  (values nil (.. name ": Datei zu groß (" size " Bytes, erlaubt sind " max-bytes ")")))
              (let [text (handle:read :*a)]
                (handle:close)
                (if text (read-text text name) (values nil (.. name ": Datei nicht zu lesen")))))))))

{: read-table : read-text}
