;; Prüfskript für saves.fnl. Läuft ohne Engine: (cd build/scripts && luajit test_saves.lua). Geprüft werden Hin- und
;; Rückweg für schlichte Werte, Tabellen und Structs, gleiche Texte für gleiche Stände, die Versionen, was sich nicht
;; speichern lässt, und kaputte Dateien: von Hand verdorbene und viele zufällig veränderte, die nie zu einem Abbruch
;; führen dürfen. Am Ende steht eine Zeile mit dem Ergebnis.
(import-macros {: struct : mutable-struct} :types-macros)
(local saves (require :saves))
(local dice (require :dice))

(var failures 0)
(var checks 0)

(fn check [label condition]
  (set checks (+ checks 1))
  (when (not condition)
    (set failures (+ failures 1))
    (print (.. "FEHLER: " label))))

(fn fails-with [text action]
  "Ob action einen Fehler wirft, dessen Meldung text enthält."
  (let [(ok message) (pcall action)]
    (and (not ok) (not= nil (string.find (tostring message) text 1 true)))))

(fn same? [a b]
  "Ob zwei Werte gleich sind, Tabellen nach Inhalt, NaN gleich NaN."
  (if (and (= (type a) :table) (= (type b) :table))
      (do
        (var equal (= (getmetatable a) (getmetatable b)))
        (each [k v (pairs a)]
          (when (not (same? v (rawget b k))) (set equal false)))
        (each [k (pairs b)]
          (when (= (rawget a k) nil) (set equal false)))
        equal)
      (and (= (type a) :number) (not= a a))
      (and (= (type b) :number) (not= b b))
      (= a b)))

(fn round-trip [value]
  (let [(back version) (saves.decode (saves.encode value 7))]
    (values back version)))

(struct SaveCoin [entity value])
(mutable-struct SavePlayer [name lives items])

;; Schlichte Werte.
(each [_ value (ipairs [0 1 -1 42 0.1 -3.25 1e300 -1e-300 123456789012345 2.5e15 (/ 1 3) math.huge (- math.huge)])]
  (check (.. "Zahl " (tostring value)) (= (round-trip value) value)))
(check "NaN" (let [back (round-trip (/ 0 0))] (not= back back)))
(check "wahr, falsch, nil" (and (= (round-trip true) true) (= (round-trip false) false) (= (round-trip nil) nil)))
(let [text "Anführungszeichen \" und \\ und\nZeilen\r\tmit Umlauten äöü€ und Bytes \000\001\127\255"]
  (check "Text mit allen Bytes" (= (round-trip text) text)))
(check "leerer Text" (= (round-trip "") ""))

;; Tabellen.
(let [value {:level 3 :name "Bote" :done false :seen ["Tor" "Brunnen" "Markt"]
             :grid [[1 2] [3 4]] :map {1 "eins" 3 "drei" :x "iks" true "ja"} :empty {} :nested {:a {:b {:c "tief"}}}}]
  (check "Tabelle mit Listen, Lücken, gemischten Schlüsseln" (same? (round-trip value) value)))
(check "Liste mit nil in der Mitte behält beide Teile" (let [back (round-trip {1 "a" 3 "c"})]
                                                        (and (= (. back 1) "a") (= (. back 2) nil) (= (. back 3) "c"))))

;; Structs.
(let [player (SavePlayer "Ada" 3 [(SaveCoin 7 10) (SaveCoin 8 20)])
      back (round-trip {: player})]
  (check "Structs kommen als Structs zurück" (and (= (getmetatable back.player) (getmetatable player))
                                                  (= back.player.name "Ada") (= back.player.lives 3)))
  (check "mit Structs darin" (and (= (. back.player.items 2 :value) 20) (= (getmetatable (. back.player.items 1))
                                                                         (getmetatable (SaveCoin 1 1)))))
  (check "und bleiben, was sie sind: änderbar oder nicht" (and (fails-with "unveränderlich" #(tset (. back.player.items 1) :value 5))
                                                              (do (set back.player.lives 2) (= back.player.lives 2)))))
(check "ein Struct mit Feld nil" (let [back (round-trip (SavePlayer "Bo" nil []))]
                                   (and (= back.name "Bo") (= back.lives nil))))

;; Gleicher Stand, gleicher Text; die Versionen.
(let [a {:z 1 :a 2 :m [3 4] 10 "zehn" 2 "zwei"}
      b {}]
  (each [_ key (ipairs [2 :m 10 :a :z])] (tset b key (. a key)))
  (check "gleicher Stand ergibt gleichen Text, gleich in welcher Reihenfolge er entstand"
         (= (saves.encode a 1) (saves.encode b 1))))
(let [(_ version) (round-trip 5)]
  (check "die Version des Spiels kommt mit zurück" (= version 7)))
(check "die Kopfzeile nennt Format und Version" (= (: (saves.encode 1 12) :sub 1 16) "spielstand 1 12\n"))

;; Was sich nicht speichern lässt.
(check "Funktionen nicht" (fails-with "function" #(saves.encode {:f print})))
(check "Tabellen als Schlüssel nicht" (fails-with "Schlüssel" #(saves.encode {[{}] 1})))
(check "Zyklen nicht" (fails-with "sich selbst" #(let [t {}] (set t.self t) (saves.encode t))))
(check "eine Tabelle zweimal geht, sie kommt zweimal zurück"
       (let [shared [1 2]
             back (round-trip {:a shared :b shared})]
         (and (same? back.a shared) (same? back.b shared) (not= back.a back.b))))
(check "die Version ist eine ganze Zahl" (fails-with "ganze Zahl" #(saves.encode 1 1.5)))
;; Dieselbe Tiefengrenze wie beim Lesen: Was decode nicht mehr annähme, schreibt encode nicht.
(check "zu tiefe Schachtelung schreibt encode nicht"
       (let [deep (do (var nested ["tief"])
                      (for [_ 1 250] (set nested [nested]))
                      nested)]
         (fails-with "zu tief" #(saves.encode deep))))

;; Kaputte Dateien: nil und eine Ursache, nie ein Abbruch, nie ausgeführter Code.
(fn broken [label text wanted]
  (let [(ok value message) (pcall saves.decode text)]
    (check (.. "kaputt: " label) (and ok (= value nil) (= (type message) :string)
                                      (or (not wanted) (not= nil (message:find wanted 1 true)))))))
(broken "kein Text" nil "kein Text")
(broken "leer" "" "Kopfzeile")
(broken "fremde Datei" "return os.exit(1)" "Kopfzeile")
(broken "Lua-Code statt eines Werts" "spielstand 1 1\nos.exit(1)" "unerwartetes Zeichen")
(broken "neueres Format" "spielstand 9 1\nn" "neuer")
(broken "abgeschnitten in einer Liste" "spielstand 1 1\n[ #1 #2" "Ende der Datei")
(broken "abgeschnitten in einem Text" "spielstand 1 1\n\"abc" "Text ohne Ende")
(broken "falsche Zeichenfolge im Text" "spielstand 1 1\n\"a\\qb\"" "Zeichenfolge")
(broken "Zeichen über 255" "spielstand 1 1\n\"\\999\"" "Zeichenfolge")
(broken "Zahl in fremder Schreibweise" "spielstand 1 1\n#0x10" nil)
(broken "Zahl ohne Ziffern" "spielstand 1 1\n#e" "keine Zahl")
(broken "Tabelle als Schlüssel" "spielstand 1 1\n{ { } #1 }" "Schlüssel")
(broken "Schlüssel doppelt" "spielstand 1 1\n{ \"a\" #1 \"a\" #2 }" "doppelt")
(broken "Schlüssel nach nil doppelt" "spielstand 1 1\n{ \"a\" n \"a\" #2 }" "doppelt")
(broken "Struct-Feld nach nil doppelt" "spielstand 1 1\n@SaveCoin{ \"value\" n \"value\" #2 }" "doppelt")
(check "einzelnes nil lässt den Schlüssel frei"
       (let [(back version) (saves.decode "spielstand 1 1\n{ f n t #2 }")]
         (and (= version 1) (= (. back false) nil) (= (. back true) 2))))
(check "Entschlüsselung über mehrere Puffer"
       (let [text (: "ä\n\t\\\"\000" :rep 5000)]
         (= (round-trip text) text)))
(broken "zu viele Werte in einer flachen Liste"
        (.. "spielstand 1 1\n[" (string.rep " n" (* 8 1024 1024)) "]") "zu viele Werte (höchstens 8388608")
(broken "unbekannter Typ" "spielstand 1 1\n@GibtEsNicht{ }" "unbekannter Typ")
(broken "abstrakter Typ" "spielstand 1 1\n@Any{ }" "unbekannter Typ")
(broken "eingebauter Typ" "spielstand 1 1\n@Number{ }" "unbekannter Typ")
(broken "etwas hinter dem Wert" "spielstand 1 1\n#1 #2" "folgt noch")
(broken "zu tief" (.. "spielstand 1 1\n" (string.rep "[" 5000) (string.rep "]" 5000)) "zu tief")
(check "ein Struct mit unbekanntem Feld: es entfällt"
       (let [back (saves.decode "spielstand 1 1\n@SaveCoin{ \"entity\" #3 \"weight\" #9 }")]
         (and back (= back.entity 3) (= back.value nil))))

;; Zufällig veränderte Spielstände: ein Wert oder nil mit Ursache, nie ein Abbruch. Feste Zufallsfolge.
(local die {:seed 20261010})
(fn below [n]
  (dice.roll die n))
(let [text (saves.encode {:player (SavePlayer "Ada" 3 [(SaveCoin 7 10)]) :seen ["Tor" "Brunnen"] :x 0.25 :ok true} 2)
      alphabet "{}[]@#\"\\ntf0123456789.-e \n"]
  (var survived true)
  (var read 0)
  (for [round 1 2000]
    (var mutated text)
    (for [_ 1 (+ 1 (below 3))]
      (let [at (+ 1 (below (length mutated)))
            kind (below 4)]
        (set mutated
             (if (= kind 0) (.. (mutated:sub 1 (- at 1)) (string.char (below 256)) (mutated:sub (+ at 1)))
                 (= kind 1) (let [c (+ 1 (below (length alphabet)))]
                              (.. (mutated:sub 1 (- at 1)) (alphabet:sub c c) (mutated:sub (+ at 1))))
                 (= kind 2) (.. (mutated:sub 1 (- at 1)) (mutated:sub (+ at 1 (below 8))))
                 (mutated:sub 1 at)))))
    (let [(ok value message) (pcall saves.decode mutated)]
      (when (not ok)
        (set survived false)
        (print (.. "Abbruch in Runde " round ": " (tostring value))))
      (when (and ok (= value nil) (not= (type message) :string))
        (set survived false))
      (when (and ok (not= value nil)) (set read (+ read 1)))))
  (check "2000 veränderte Spielstände: kein Abbruch, immer Wert oder Ursache" survived)
  (check "manche lassen sich trotz Veränderung noch lesen, die meisten nicht" (and (> read 20) (< read 1600))))

;; −0 bleibt −0: geschrieben als #-0, gelesen mit Vorzeichen.
(let [text (saves.encode {:x (- 0.0)} 1)
      back (saves.decode text)]
  (check "−0 steht als #-0 im Text" (not= nil (text:find "#-0" 1 true)))
  (check "−0 kommt mit Vorzeichen zurück" (and back (= back.x 0) (< (/ 1 back.x) 0)))
  (check "0 bleibt #0" (not= nil (: (saves.encode {:x 0} 1) :find "#0" 1 true))))

;; Datei: schreiben und lesen.
(let [path "test_saves_spielstand.txt"
      value {:level 2 :player (SavePlayer "Ada" 1 [])}]
  (check "in eine Datei schreiben" (= (saves.save path value 3) true))
  (let [(back version) (saves.restore path)]
    (check "und aus ihr lesen" (and (same? back value) (= version 3))))
  (os.remove path)
  (let [(back message) (saves.restore path)]
    (check "eine fehlende Datei: nil und Ursache" (and (= back nil) (not= nil (message:find "nicht lesbar" 1 true))))))

(let [path "test_saves_grosse_datei.txt"
      file (assert (io.open path :wb))]
  ;; Die Datei bleibt auf einer Platte mit Aussparungen klein, hat aber genau ein Byte über der Grenze.
  (assert (file:seek :set (* 64 1024 1024)))
  (assert (file:write "n"))
  (assert (file:close))
  (let [(value reason) (saves.restore path)]
    (check "Lesegrenze greift vor der Kopfzeilenprüfung"
           (and (= value nil) reason (reason:find "64 MiB" 1 true))))
  (os.remove path))

(if (= failures 0)
    (print (.. "saves_check: alle " checks " Prüfungen bestanden"))
    (print (.. "saves_check: " failures " von " checks " Prüfungen fehlgeschlagen")))
