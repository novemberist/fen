;; Farben der Platzhalter einer Welt in der Ferne (.far neben der Szenendatei): je Zeile rot, grün, blau und der Name
;; des Objekts, getrennt durch je ein Leerzeichen.
;;
;;   (local far-colors (require :far_colors))
;;   (far-colors.file-of "assets/scenes/city.glb")         ; => "assets/scenes/stadt.far"
;;   (far-colors.read "assets/scenes/stadt.far")           ; => {Name [rot grün blau] …}
;;
;; Ohne Engine und ohne Welt: Den Pfad im Dateisystem löst der Aufrufer auf (worlds.fnl: engine.asset-file). Eine
;; fehlende Datei ergibt eine leere Tabelle; eine Zeile ohne vier Angaben wird übergangen; ein Wert, den tonumber
;; nicht als endliche Zahl liest (auch „nan“ und „inf“, die LuaJIT als Zahl annimmt), gilt als 0.5 (die Vorgabe der
;; Platzhalter); ebenso, was erst in 32 Bit unendlich würde (die Eckpunktfarbe ist real(c_float)).
(fn file-of [path]
  "Die Datei mit den Farben der Platzhalter zu einer Szenendatei: derselbe Name mit der Endung .far."
  (.. (or (path:match "^(.*)%.[^./]+$") path) ".far"))

(fn color-number [text]
  "Eine Farbe aus dem Text: eine auch in 32 Bit endliche Zahl oder die Vorgabe 0.5."
  (let [value (tonumber text)]
    (if (and value (< (math.abs value) 1e38)) value 0.5)))

(fn read [path]
  "Liest die Farben der Objekte aus der Datei path; eine leere Tabelle, wenn die Datei fehlt."
  (let [colors {}
        file (io.open path :r)]
    (when file
      (each [line (file:lines)]
        (let [(red green blue name) (line:match "^(%S+) (%S+) (%S+) (.+)$")]
          (when name
            (tset colors name [(color-number red) (color-number green) (color-number blue)]))))
      (file:close))
    colors))

{: file-of : read}
