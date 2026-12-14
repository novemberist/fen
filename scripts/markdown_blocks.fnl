;; Handbuch im Editor: Markdown in Blöcke und Läufe zerlegen, ohne Engine.
;; Bewusst klein (LEITLINIEN, kein Markdown-Vollausbau): Überschriften 1 bis 3 (tiefere zählen als 3), Absätze,
;; Zitate als Absatz, `**fett**`, `` `Code` `` im Text, Codeblöcke mit ```, Aufzählungen (eine Stufe verschachtelt,
;; auch nummeriert), einfache Tabellen (Kopfzeile, Spalten) und Links `[Text](Ziel)` sowie `<https://…>`. Bilder
;; erscheinen als ihr Alternativtext. Kein HTML, keine Fußnoten, keine Kursivschrift.
;;
;;   (local md (require :markdown_blocks))
;;   (md.parse text)     ; → [{:kind :heading :level 1 :runs [...]} {:kind :paragraph :runs [...]} ...]
;;   (md.inline "a **b** `c` [d](e.md)")
;;                       ; → [{:text "a " :style :normal} {:text "b" :style :bold} {:text " " :style :normal}
;;                       ;    {:text "c" :style :code} ... {:text "d" :style :link :href "e.md"}]
;;   (md.plain runs)     ; Text der Läufe ohne Auszeichnung
;;   (md.slug "Zwei Wörter")   ; Anker wie GitHub: "zwei-wörter"
;;   (md.resolve "seiten/editor.md" "../README.md#start")   ; → "README.md" "start"
;;
;; Blockarten: :heading (:level :runs :slug), :paragraph (:runs, :quote bei „>“), :code (:text), :list (:items je
;; {:level 0|1 :marker "•"|"3." :runs}), :table (:header [Läufe je Zelle] :rows [[Läufe je Zelle] ...]), :rule.

;;; Läufe im Text

(fn push [runs text style href]
  "Hängt Text an; gleicher Stil und gleiches Ziel wie der letzte Lauf verlängern ihn."
  (when (> (length text) 0)
    (let [last (. runs (length runs))]
      (if (and last (= last.style style) (= last.href href))
          (set last.text (.. last.text text))
          (table.insert runs {:text text :style style :href href}))))
  runs)

(fn strip-marks [text]
  "Linktext ohne Auszeichnung (Backticks, Sternchen, Escapes)."
  (-> text
      (string.gsub "\\(.)" "%1")
      (string.gsub "%*%*" "")
      (string.gsub "`" "")))

(fn inline [text]
  "Zerlegt eine Zeile in Läufe {:text :style :href}; style ist :normal, :bold, :code oder :link."
  (let [runs []
        n (length text)]
    (var i 1)
    (var bold false)
    (var plain "")
    (fn flush []
      (push runs plain (if bold :bold :normal) nil)
      (set plain ""))
    (while (<= i n)
      (let [c (string.sub text i i)]
        (if (and (= c "\\") (< i n) (string.find (string.sub text (+ i 1) (+ i 1)) "[%p]"))
            ;; Escape: das nächste Satzzeichen steht wörtlich.
            (do (set plain (.. plain (string.sub text (+ i 1) (+ i 1)))) (set i (+ i 2)))
            (= c "`")
            ;; Code: so viele Backticks wie am Anfang schließen ihn; ohne Ende steht der Backtick wörtlich.
            (let [(_ ticks-end) (string.find text "^`+" i)
                  ticks (string.sub text i ticks-end)
                  (close-start close-end) (string.find text ticks (+ ticks-end 1) true)]
              (if close-start
                  (let [inner (string.sub text (+ ticks-end 1) (- close-start 1))
                        trimmed (if (and (string.match inner "^ ") (string.match inner " $") (> (length inner) 2))
                                    (string.sub inner 2 -2) inner)]
                    (flush)
                    (push runs trimmed :code nil)
                    (set i (+ close-end 1)))
                  (do (set plain (.. plain ticks)) (set i (+ ticks-end 1)))))
            (and (= c "*") (= (string.sub text (+ i 1) (+ i 1)) "*"))
            ;; Fett schaltet um, nur wenn auf der Seite des Texts kein Leerzeichen steht (sonst wörtlich).
            (let [after (string.sub text (+ i 2) (+ i 2))
                  before (string.sub text (- i 1) (- i 1))
                  opens (and (not bold) (not= after "") (not (string.match after "%s"))
                             (string.find text "%*%*" (+ i 2)))
                  closes (and bold (not= before "") (not (string.match before "%s")))]
              (if (or opens closes)
                  (do (flush) (set bold (not bold)) (set i (+ i 2)))
                  (do (set plain (.. plain "**")) (set i (+ i 2)))))
            (and (= c "!") (= (string.sub text (+ i 1) (+ i 1)) "["))
            ;; Bild: nur der Alternativtext (Bilder zeigt das Handbuch nicht).
            (let [(s e label) (string.find text "^!%[([^%]]*)%]%([^%)]*%)" i)]
              (if s
                  (do (set plain (.. plain (strip-marks label))) (set i (+ e 1)))
                  (do (set plain (.. plain c)) (set i (+ i 1)))))
            (= c "[")
            (let [(s e label href) (string.find text "^%[([^%]]*)%]%(([^%)%s]*)[^%)]*%)" i)]
              (if s
                  (do (flush)
                      (push runs (strip-marks label) :link href)
                      (set i (+ e 1)))
                  (do (set plain (.. plain c)) (set i (+ i 1)))))
            (= c "<")
            (let [(s e href) (string.find text "^<(https?://[^>%s]+)>" i)]
              (if s
                  (do (flush) (push runs href :link href) (set i (+ e 1)))
                  (do (set plain (.. plain c)) (set i (+ i 1)))))
            (do (set plain (.. plain c)) (set i (+ i 1))))))
    (flush)
    runs))

(fn plain [runs]
  "Der Text der Läufe ohne Auszeichnung."
  (let [parts []]
    (each [_ run (ipairs runs)] (table.insert parts run.text))
    (table.concat parts)))

(fn slug [text]
  "Anker einer Überschrift wie bei GitHub: klein, Leerzeichen zu „-“, Satzzeichen außer „-“ und „_“ fallen weg
  (Bytes über 127, also Umlaute, bleiben)."
  (let [kept (string.gsub (string.lower text) "."
                          (fn [c] (if (or (string.match c "[%w%-_ ]") (>= (string.byte c) 128)) c "")))]
    (pick-values 1 (string.gsub kept " " "-"))))

;;; Blöcke

(fn table-cells [line]
  "Zellen einer Tabellenzeile: an „|“ geteilt, außer in Code und nach „\\“; Rand-„|“ fallen weg."
  (let [cells []
        body (-> line (string.gsub "^%s*|" "") (string.gsub "|%s*$" ""))]
    (var current "")
    (var in-code false)
    (var i 1)
    (while (<= i (length body))
      (let [c (string.sub body i i)]
        (if (and (= c "\\") (= (string.sub body (+ i 1) (+ i 1)) "|"))
            (do (set current (.. current "|")) (set i (+ i 2)))
            (do
              (when (= c "`") (set in-code (not in-code)))
              (if (and (= c "|") (not in-code))
                  (do (table.insert cells current) (set current ""))
                  (set current (.. current c)))
              (set i (+ i 1))))))
    (table.insert cells current)
    (icollect [_ cell (ipairs cells)] (inline (-> cell (string.gsub "^%s+" "") (string.gsub "%s+$" ""))))))

(fn separator-row? [line]
  (and (string.match line "^%s*|?[%s:|%-]+$") (string.find line "%-%-") true))

(fn list-item [line]
  "Erkennt einen Listeneintrag: liefert Einzug, Marke und Rest oder nil."
  (let [(indent bullet rest) (string.match line "^(%s*)([%-%*%+])%s+(.*)$")]
    (if indent
        (values (length indent) "•" rest)
        (let [(indent2 number rest2) (string.match line "^(%s*)(%d+)[%.%)]%s+(.*)$")]
          (when indent2 (values (length indent2) (.. number ".") rest2))))))

(fn heading-of [line]
  (let [(marks rest) (string.match line "^(#+)%s+(.-)%s*#*%s*$")]
    (when marks (values (math.min 3 (length marks)) rest))))

(fn parse [text]
  "Zerlegt Markdown in Blöcke (siehe Kopf). Zeilenenden \\r\\n und \\n."
  (let [blocks []
        lines []]
    (each [line (string.gmatch (.. (string.gsub (or text "") "\r\n" "\n") "\n") "(.-)\n")]
      (table.insert lines line))
    (var i 1)
    (var paragraph nil)
    (var quote? false)
    (var list nil)
    (fn close-paragraph []
      (when paragraph
        (table.insert blocks {:kind :paragraph :runs (inline (table.concat paragraph " ")) :quote quote?})
        (set paragraph nil)
        (set quote? false)))
    (fn close-list []
      (when list
        (each [_ item (ipairs list.items)]
          (set item.runs (inline (table.concat item.lines " ")))
          (set item.lines nil))
        (table.insert blocks list)
        (set list nil)))
    (fn close-all [] (close-paragraph) (close-list))
    (while (<= i (length lines))
      (let [line (. lines i)
            (level heading) (heading-of line)
            (indent marker rest) (list-item line)]
        (if (string.match line "^%s*```")
            ;; Codeblock bis zum schließenden ``` (oder bis zum Ende).
            (let [code []]
              (close-all)
              (set i (+ i 1))
              (while (and (<= i (length lines)) (not (string.match (. lines i) "^%s*```")))
                (table.insert code (. lines i))
                (set i (+ i 1)))
              (table.insert blocks {:kind :code :text (table.concat code "\n")})
              (set i (+ i 1)))
            (string.match line "^%s*$")
            (do (close-all) (set i (+ i 1)))
            level
            (let [runs (inline heading)]
              (close-all)
              (table.insert blocks {:kind :heading :level level :runs runs :slug (slug (plain runs))})
              (set i (+ i 1)))
            (and (string.match line "^%s*|") (. lines (+ i 1)) (separator-row? (. lines (+ i 1))))
            (let [block {:kind :table :header (table-cells line) :rows []}]
              (close-all)
              (set i (+ i 2))
              (while (and (<= i (length lines)) (string.match (. lines i) "^%s*|"))
                (table.insert block.rows (table-cells (. lines i)))
                (set i (+ i 1)))
              (table.insert blocks block))
            (string.match line "^%s*[%-%*_][%s%-%*_]*$")
            (if (and (>= (select 2 (string.gsub line "[%-%*_]" "")) 3) (not paragraph))
                (do (close-all) (table.insert blocks {:kind :rule}) (set i (+ i 1)))
                (do (close-list)
                    (set paragraph (or paragraph []))
                    (table.insert paragraph (string.match line "^%s*(.-)%s*$"))
                    (set i (+ i 1))))
            marker
            (do
              (close-paragraph)
              (when (not list) (set list {:kind :list :items []}))
              (table.insert list.items {:level (if (>= indent 2) 1 0) :marker marker :lines [rest]})
              (set i (+ i 1)))
            (and list (string.match line "^%s+%S"))
            ;; Fortsetzung des letzten Eintrags (eingerückt, kein neuer Eintrag).
            (let [item (. list.items (length list.items))]
              (table.insert item.lines (string.match line "^%s*(.-)%s*$"))
              (set i (+ i 1)))
            (string.match line "^%s*>")
            (do (close-list)
                (when (and paragraph (not quote?)) (close-paragraph))
                (set quote? true)
                (set paragraph (or paragraph []))
                (table.insert paragraph (string.match line "^%s*>%s?(.-)%s*$"))
                (set i (+ i 1)))
            (do
              (close-list)
              (when (and paragraph quote?) (close-paragraph))
              (set paragraph (or paragraph []))
              (table.insert paragraph (string.match line "^%s*(.-)%s*$"))
              (set i (+ i 1))))))
    (close-all)
    blocks))

;;; Verweise

(fn normalize [path]
  "Löst „.“ und „..“ in einem relativen Pfad auf; ein „..“ über die Wurzel hinaus bleibt stehen."
  (let [parts []]
    (each [part (string.gmatch path "[^/]+")]
      (if (= part ".") nil
          (and (= part "..") (> (length parts) 0) (not= (. parts (length parts)) ".."))
          (table.remove parts)
          (table.insert parts part)))
    (table.concat parts "/")))

(fn external? [href]
  (and (= (type href) :string) (string.match href "^%a[%w+.-]*:") true))

(fn resolve [from href]
  "Ziel eines Links relativ zur Seite from: liefert Pfad (nil bei reinem Anker) und Anker (oder nil). Externe Ziele
  (mit Schema wie https:) liefern nil, nil und das Ziel als dritten Wert."
  (if (or (not= (type href) :string) (= href ""))
      (values nil nil)
      (external? href)
      (values nil nil href)
      (let [(target anchor) (string.match href "^([^#]*)#?(.*)$")
            folder (or (string.match (or from "") "^(.*)/[^/]*$") "")]
        (values (if (= target "") nil
                    (normalize (if (= (string.sub target 1 1) "/") (string.sub target 2)
                                   (= folder "") target
                                   (.. folder "/" target))))
                (if (= anchor "") nil anchor)))))

{: parse : inline : plain : slug : resolve : normalize : external? : table-cells}
