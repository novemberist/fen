;; Reine Rechnung der Datenansichten (Liste, Baum, Tabelle, Zellraster, Suchbaum,
;; Vorschau-Browser, Bildlaufstreifen, Baum-Popup). Ohne Engine, Zeichnen oder Zeiger:
;; sichtbare Zeilen, Spaltenbreiten, Rollen, Pfade, Dateigrößen, UTF-8-Nummern und die Lage
;; eines waagerechten Streifens.
;;
;;   (model.row-range 26 26 100 10000)          ; → 2, 5 (eine Zeile Bildlauf, 100 hoch)
;;   (model.columns-widths [{:width 80} {:grow 1} {:grow 2}] 300 8)
;;   (model.strip-reveal 0 300 100 200 800)     ; Streifen so rollen, dass das Element sichtbar ist

(fn clamp [value low high]
  "value auf low bis high begrenzen."
  (math.max low (math.min high value)))

(fn maximum-offset [rows row-height height]
  "Größter Bildlauf einer Liste aus rows Zeilen der Höhe row-height in einem Fenster der Höhe height."
  (math.max 0 (- (* (math.max 0 rows) (math.max 0 row-height)) (math.max 0 height))))

(fn clamp-offset [offset content visible]
  "Bildlauf auf 0 bis Inhalt minus sichtbaren Bereich."
  (clamp (or offset 0) 0 (math.max 0 (- content visible))))

(fn reveal-offset [offset top bottom height maximum]
  "Bildlauf so, dass [top, bottom] im Fenster [offset, offset+height] liegt."
  (let [start (or offset 0)
        height (math.max 0 height)]
    (if (< top start)
        (clamp top 0 maximum)
        (if (> bottom (+ start height))
            (clamp (- bottom height) 0 maximum)
            (clamp start 0 maximum)))))

(fn row-range [offset row-height height rows]
  "Erste und letzte sichtbare Zeile (ab 1, einschließlich, teilweise sichtbare zählen). Ist nichts
  sichtbar, ist first 1 und last 0."
  (let [rows (math.max 0 rows)]
    (if (or (<= rows 0) (<= row-height 0) (<= height 0))
        (values 1 0)
        (let [offset (math.max 0 offset)
              first (math.min rows (+ 1 (math.floor (/ offset row-height))))
              last (math.min rows (+ 1 (math.floor (/ (+ offset height -0.000001) row-height))))]
          (values first (math.max first last))))))

(fn row-at-point [y viewport-y offset row-height rows]
  "Zeile unter dem Punkt y (Flächenkoordinaten) oder 0."
  (if (or (<= row-height 0) (<= rows 0))
      0
      (let [local-y (+ (- y viewport-y) (math.max 0 offset))
            row (+ 1 (math.floor (/ local-y row-height)))]
        (if (and (>= local-y 0) (<= row rows)) row 0))))

(fn columns-widths [columns available gap]
  "Breiten der Spalten. columns: Folge aus {:width n} (fest) oder {:grow Anteil}; available ist
  die innere Breite, gap der Abstand zwischen Spalten. Wachsende Spalten teilen den Rest nach
  Anteil; die letzte bekommt den Rest der Rundung."
  (let [count (length (or columns []))
        gap (or gap 0)]
    (if (= count 0)
        []
        (let [result []
              grow-indices []]
          (var fixed 0)
          (var shares 0)
          (each [index column (ipairs columns)]
            (if column.width
                (do (tset result index (math.max 0 column.width))
                    (set fixed (+ fixed (math.max 0 column.width))))
                (do (tset result index 0)
                    (set shares (+ shares (or column.grow 1)))
                    (table.insert grow-indices index))))
          (let [free (math.max 0 (- available fixed (* gap (- count 1))))]
            (if (or (= shares 0) (= (length grow-indices) 0))
                (do (each [_ index (ipairs grow-indices)] (tset result index 0))
                    result)
                (let [last-grow (. grow-indices (length grow-indices))]
                  (var used 0)
                  (each [_ index (ipairs grow-indices)]
                    (if (= index last-grow)
                        (tset result index (math.max 0 (- free used)))
                        (let [width (math.floor (/ (* free (or (. columns index :grow) 1)) shares))]
                          (tset result index width)
                          (set used (+ used width)))))
                  result)))))))

(fn utf8-codes [text]
  "Unicode-Nummern der Zeichen eines Textes als Folge (ohne Prüfung der Fortsetzungsbytes)."
  (let [result []
        text (or text "")
        n (length text)]
    (var i 1)
    (while (<= i n)
      (let [a (string.byte text i)]
        (if (< a 128)
            (do (table.insert result a) (set i (+ i 1)))
            (< a 224)
            (do (table.insert result (+ (* (- a 192) 64) (- (string.byte text (+ i 1)) 128)))
                (set i (+ i 2)))
            (< a 240)
            (do (table.insert result (+ (* (- a 224) 4096)
                                        (* (- (string.byte text (+ i 1)) 128) 64)
                                        (- (string.byte text (+ i 2)) 128)))
                (set i (+ i 3)))
            (do (table.insert result (+ (* (- a 240) 262144)
                                        (* (- (string.byte text (+ i 1)) 128) 4096)
                                        (* (- (string.byte text (+ i 2)) 128) 64)
                                        (- (string.byte text (+ i 3)) 128)))
                (set i (+ i 4))))))
    result))

(fn char-boundaries [text]
  "Bytepositionen der Zeichenanfänge (1, …, Länge+1); für das Kürzen mit „…“."
  (let [result []
        text (or text "")
        n (length text)]
    (var i 1)
    (while (<= i n)
      (table.insert result i)
      (let [byte (string.byte text i)]
        (set i (+ i (if (>= byte 240) 4 (>= byte 224) 3 (>= byte 192) 2 1)))))
    (table.insert result (+ (length text) 1))
    result))

(fn gap-before [text boundary]
  "Text bis vor die Byteposition boundary."
  (if (<= boundary 1) "" (string.sub text 1 (- boundary 1))))

(fn format-size [bytes]
  "Dateigröße lesbar: „12 B“, „1,2 kB“, „3,4 MB“. Dezimaltrennzeichen ist das Komma."
  (let [bytes (math.max 0 (or bytes 0))]
    (if (< bytes 1000)
        (.. (math.floor bytes) " B")
        (let [(value unit) (if (< bytes 1000000)
                               (values (/ bytes 1000) "kB")
                               (< bytes 1000000000)
                               (values (/ bytes 1000000) "MB")
                               (values (/ bytes 1000000000) "GB"))
              text (string.format "%.1f" value)]
          (.. (string.gsub text "%." (fn [_character] ",")) " " unit)))))

(fn split-path [path]
  "Verzeichnis und Name eines Pfades (ohne abschließenden Schrägstrich)."
  (let [path (or path "")]
    (if (= path "")
        (values "" "")
        (let [trimmed (if (= (string.sub path -1) "/") (string.sub path 1 -2) path)
              slash (string.find trimmed "/[^/]*$")]
          (if slash
              (values (string.sub trimmed 1 (- slash 1)) (string.sub trimmed (+ slash 1)))
              (values "" trimmed))))))

(fn basename [path]
  "Letzter Teil eines Pfades."
  (let [(dir name) (split-path path)]
    (if (= name "") (or dir "") name)))

(fn join-path [directory name]
  "Zwei Pfadteile verbinden, ohne doppelten Schrägstrich."
  (let [directory (or directory "")]
    (if (= directory "")
        (or name "")
        (if (= (string.sub directory -1) "/")
            (.. directory name)
            (.. directory "/" name)))))

(fn directory? [entry]
  (= entry.kind :directory))

(fn sort-entries [entries]
  "Kopie der Einträge, Verzeichnisse zuerst, dann Namen byteweise aufsteigend. Die Folge des
  Dateisystems entscheidet nichts."
  (let [result (fcollect [i 1 (length (or entries []))] (. entries i))]
    (table.sort result (fn [a b]
                         (if (not= (directory? a) (directory? b))
                             (directory? a)
                             (< (or a.name a.label "") (or b.name b.label "")))))
    result))

(fn lower [text]
  (string.lower (or text "")))

(fn filter-entries [entries query keys]
  "Einträge, deren Label oder Pfad den Suchtext enthält (Groß-/Kleinschreibung gleich).
  keys nennt die Felder, die durchsucht werden; ohne Angabe label und path."
  (let [query (lower query)
        keys (or keys [:label :path :name])]
    (if (= query "")
        (fcollect [i 1 (length (or entries []))] (. entries i))
        (let [result []]
          (each [_ entry (ipairs (or entries []))]
            (var found false)
            (each [_ key (ipairs keys) &until found]
              (let [value (. entry key)]
                (when (and value (not= (string.find (lower value) query 1 true) nil))
                  (set found true))))
            (when found (table.insert result entry)))
          result))))

(fn strip-offsets [widths gap]
  "Linke Kante jedes Elements eines waagerechten Streifens."
  (let [result []]
    (var x 0)
    (each [index width (ipairs (or widths []))]
      (when (> index 1) (set x (+ x (or gap 0))))
      (table.insert result x)
      (set x (+ x width)))
    result))

(fn strip-total [widths gap]
  "Gesamtbreite eines Streifens samt Abständen."
  (let [count (length (or widths []))]
    (if (= count 0) 0 (+ (accumulate [sum 0 _ width (ipairs widths)] (+ sum width)) (* (or gap 0) (- count 1))))))

(fn strip-maximum [widths gap viewport]
  (math.max 0 (- (strip-total widths gap) (math.max 0 viewport))))

(fn strip-reveal [offset position width viewport maximum]
  "Bildlauf eines Streifens, damit das Element an position mit width sichtbar ist."
  (let [offset (math.max 0 (or offset 0))
        viewport (math.max 0 viewport)]
    (if (< position offset)
        (clamp position 0 maximum)
        (if (> (+ position width) (+ offset viewport))
            (clamp (- (+ position width) viewport) 0 maximum)
            (clamp offset 0 maximum)))))

(fn strip-visible? [offset position width viewport]
  "Ob ein Streifenelement im Fenster [offset, offset+viewport] liegt (auch teilweise)."
  (and (>= (+ position width) offset)
       (<= position (+ offset viewport))))

{ : clamp : maximum-offset : clamp-offset : reveal-offset : row-range : row-at-point
 : columns-widths : utf8-codes : char-boundaries : gap-before : format-size
 : split-path : basename : join-path : directory? : sort-entries : filter-entries
 : strip-offsets : strip-total : strip-maximum : strip-reveal : strip-visible?}
