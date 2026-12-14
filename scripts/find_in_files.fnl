;; Suche über die Texte eines Projekts („In Dateien suchen“, Strg+Umschalt+F). Ohne Engine: Der Aufrufer reicht die
;; Liste der Pfade und eine Lesefunktion herein.
;;
;;   (local fif (require :find_in_files))
;;   (local job (fif.create {:query "spinner" :case false :whole true :extensions (fif.parse-extensions "fnl scene")
;;                           :files ["scripts/main.fnl" …] :limit 1000}))
;;   (fif.step job read 262144)   ; read: (fn [path] text-oder-nil); höchstens so viele Bytes je Schritt
;;   job.done job.groups job.match-count job.truncated
;;
;; Die Suche ist literal wie Strg+F im Skripteditor (text_search.fnl): ohne „Aa“ gleich in Groß und klein (ASCII, dazu
;; Ä, Ö, Ü), mit „W“ nur ganze Wörter (Wortzeichen wie text_selection.word-byte?, aber typografische Zeichen wie „ “ … » « und
;; das geschützte Leerzeichen trennen). Jeder Treffer ist ein Eintrag
;; {:line :from :to :text}: Zeile ab 1, Bytes from..to in der Zeile (1-basiert, einschließlich), Zeilentext ohne
;; Zeilenende. Binärdateien (ein Nullbyte in den ersten 8.000 Bytes, wie git und grep) und Dateien über
;; MAX-FILE-BYTES fallen fort und werden gezählt; read-file liest dafür erst die Größe und die ersten 8.000 Bytes. Die Arbeit verteilt sich über Schritte: `step` liest Dateien, bis das
;; Byte-Budget des Schritts verbraucht ist (feste Zahl statt Uhr: dasselbe Ergebnis in jedem Lauf).

(local MAX-FILE-BYTES (* 4 1024 1024))
(local BINARY-PROBE 8000)
(local DEFAULT-LIMIT 1000)

;; Groß- und Kleinschreibung: ASCII wie string.lower, dazu die Umlaute (zwei Bytes in UTF-8, gleich lang wie klein, die
;; Bytestellen bleiben also gleich).
(local UMLAUTS {"Ä" "ä" "Ö" "ö" "Ü" "ü"})

(fn fold [text]
  "Kleinschreibung für den Vergleich, Bytestellen unverändert."
  (let [lower (string.lower text)]
    (if (lower:find "\195[\132\150\156]")
        (pick-values 1 (lower:gsub "\195[\132\150\156]" UMLAUTS))
        lower)))

(fn trim [text] (or (text:match "^%s*(.-)%s*$") ""))

(fn parse-extensions [text]
  "Endungen aus dem Filterfeld: durch Leerraum, Komma oder Semikolon getrennt, mit oder ohne „*.“ und „.“, in Groß und
  klein gleich („fnl, *.scene .Material“), auch mehrteilig („tar.gz“). Liefert eine Menge {endung true} oder nil
  (leer: alle Textdateien). Ein ungültiges Wort (Schrägstrich, Stern im Wort, Punkt am Ende, nur Punkte) macht den
  ganzen Filter ungültig: dann eine leere Menge (keine Datei passt) und als zweiter Wert das Wort."
  (let [result {}]
    (var any false)
    (var invalid nil)
    (each [word (string.gmatch (or text "") "[^%s,;]+")]
      (let [clean (string.lower (or (word:match "^%*?%.?(.-)$") word))]
        (if (or (= clean "") (clean:find "[/\\*]") (clean:find "%.%.") (= (clean:sub -1) ".") (= (clean:sub 1 1) "."))
            (when (not invalid) (set invalid word))
            (do (set any true)
                (tset result clean true)))))
    (if invalid (values {} invalid)
        any result
        nil)))

(fn extension-of [path]
  "Endung einer Datei in Kleinbuchstaben ohne Punkt („“ ohne Endung)."
  (let [name (or (path:match "([^/]+)$") path)]
    (string.lower (or (name:match "%.([^.]+)$") ""))))

(fn wanted? [path extensions]
  "Ob path zum Filter passt (ohne Filter: jede Datei): Der Name endet auf „.endung“ (auch mehrteilig)."
  (if (= extensions nil) true
      (let [name (string.lower (or (path:match "([^/]+)$") path))]
        (var found false)
        (each [extension _ (pairs extensions) &until found]
          (let [tail (.. "." extension)]
            (when (and (> (length name) (length tail)) (= (name:sub (- (length tail))) tail))
              (set found true))))
        found)))

(fn binary? [text]
  "Ob ein Text binär ist: ein Nullbyte in den ersten 8.000 Bytes (wie git und grep)."
  (not= nil (string.find (string.sub text 1 BINARY-PROBE) "\0" 1 true)))

(fn code-at [source index]
  "Zeichen (Codepunkt) ab dem Byte index in UTF-8, oder nil."
  (let [b1 (source:byte index)]
    (when b1
      (if (< b1 128) b1
          (< b1 224) (+ (* (% b1 32) 64) (% (or (source:byte (+ index 1)) 128) 64))
          (< b1 240) (+ (* (% b1 16) 4096) (* (% (or (source:byte (+ index 1)) 128) 64) 64)
                        (% (or (source:byte (+ index 2)) 128) 64))
          (+ (* (% b1 8) 262144) (* (% (or (source:byte (+ index 1)) 128) 64) 4096)
             (* (% (or (source:byte (+ index 2)) 128) 64) 64) (% (or (source:byte (+ index 3)) 128) 64))))))

(fn word-code? [code]
  "Ob ein Zeichen zu einem Wort gehört: Buchstabe, Ziffer, _ und Nicht-ASCII, aber nicht die typografischen Zeichen
  (geschütztes Leerzeichen U+00A0, « U+00AB, » U+00BB, Zeichensetzung U+2000 bis U+206F mit „ “ ‚ ‘ … – —)."
  (if (not code) false
      (< code 128) (let [c (string.char code)] (not= nil (c:match "[%w_]")))
      (or (= code 0xA0) (= code 0xAB) (= code 0xBB) (and (>= code 0x2000) (<= code 0x206F)) (= code 0x3000)) false
      true))

(fn whole-at? [source first last]
  "Ob der Treffer first..last (Bytes, 1-basiert) an keine Wortzeichen grenzt (wie text_selection.word-byte?, dazu die
  typografischen Zeichen als Grenze)."
  (var before (- first 1))
  (while (and (> before 0) (let [b (source:byte before)] (and (>= b 128) (< b 192)))) (set before (- before 1)))
  (and (or (< before 1) (not (word-code? (code-at source before))))
       (not (word-code? (code-at source (+ last 1))))))

(fn read-file [file]
  "Liest eine Datei für die Suche, ohne Großes in den Speicher zu holen: Größe zuerst (über MAX-FILE-BYTES: nil :large
  größe), dann die ersten 8.000 Bytes für die Binärprobe (nil :binary), dann den Rest. Fehler (auch zu wenig Speicher)
  fängt pcall: nil :error grund. Sonst der Text."
  (let [(ok a b c) (pcall (fn []
                            (let [handle (io.open file "rb")]
                              (if (not handle) (values nil :error :unreadable)
                                  (let [size (or (handle:seek "end") 0)]
                                    (if (> size MAX-FILE-BYTES) (do (handle:close) (values nil :large size))
                                        (do
                                          (handle:seek "set" 0)
                                          (let [head (or (handle:read BINARY-PROBE) "")]
                                            (if (head:find "\0" 1 true) (do (handle:close) (values nil :binary (length head)))
                                                (let [rest (or (handle:read "*a") "")]
                                                  (handle:close)
                                                  (.. head rest)))))))))))]
    (if ok (values a b c) (values nil :error (tostring a)))))

(fn text-matches [text query exact whole limit]
  "Alle Treffer von query in text als Liste {:line :from :to :text}, höchstens limit (nil: unbegrenzt). Zweiter Wert:
  ob die Grenze erreicht wurde, bevor der Text zu Ende war. Treffer überlappen nicht."
  (let [found []
        size (length text)
        source (if exact text (fold text))
        needle (if exact query (fold query))
        width (length needle)]
    (var at 1)
    (var line 1)
    (var line-start 1)
    (var scanned 1)
    (var full false)
    (when (> width 0)
      (while (and (<= at size) (not full))
        (let [(first last) (source:find needle at true)]
          (if (not first)
              (set at (+ size 1))
              (if (or (not whole) (whole-at? source first last))
                  (do
                    ;; Zeilen bis zum Treffer zählen (nur vorwärts, jedes Byte einmal).
                    (var newline (text:find "\n" scanned true))
                    (while (and newline (< newline first))
                      (set line (+ line 1))
                      (set line-start (+ newline 1))
                      (set newline (text:find "\n" (+ newline 1) true)))
                    (set scanned line-start)
                    (let [stop (or newline (+ size 1))
                          content (text:sub line-start (- stop 1))
                          content (if (= (content:sub -1) "\r") (content:sub 1 -2) content)]
                      (if (and limit (>= (length found) limit))
                          (set full true)
                          (table.insert found {: line :from (+ (- first line-start) 1)
                                               :to (math.min (length content) (+ (- last line-start) 1))
                                               :text content})))
                    (set at (+ last 1)))
                  (set at (+ first 1)))))))
    (values found full)))

(fn char-start? [text index]
  (let [byte (text:byte index)]
    (or (not byte) (< byte 128) (>= byte 192))))

(fn excerpt [content from to before-max total-max]
  "Zeilentext für die Liste: Einzug fort, Tabs als Leerzeichen, vor dem Treffer höchstens before-max Bytes (vorn „…“),
  insgesamt höchstens total-max Bytes (hinten „…“), nur an Zeichengrenzen geschnitten. Liefert (values text von bis)
  mit der Lage des Treffers im gekürzten Text (1-basiert, einschließlich)."
  (let [before-max (or before-max 40)
        total-max (or total-max 200)
        lead (length (or (content:match "^%s*") ""))
        start (math.min (+ lead 1) from)]
    (var first start)
    (when (> (- from first) before-max)
      (set first (- from before-max))
      (while (and (< first from) (not (char-start? content first))) (set first (+ first 1))))
    (var last (length content))
    (when (> (- last first -1) total-max)
      (set last (math.max to (+ first total-max -1)))
      (while (and (< last (length content)) (not (char-start? content (+ last 1)))) (set last (+ last 1))))
    (let [head (if (> first start) "…" "")
          tail (if (< last (length content)) "…" "")
          body (string.gsub (content:sub first last) "\t" " ")
          shift (- (length head) first -1)]
      (values (.. head body tail) (+ from shift) (+ to shift)))))

(fn create [options]
  "Neue Suche. options: :query (Text, ohne Zeilenwechsel) :case :whole :extensions (aus parse-extensions) :files
  (Pfade in der Folge der Liste) :limit (Vorgabe 1.000 Treffer)."
  (let [opts (or options {})
        query (string.gsub (or opts.query "") "[\r\n].*$" "")]
    {:query query :case (= opts.case true) :whole (= opts.whole true) :extensions opts.extensions
     :files (or opts.files []) :index 1 :limit (or opts.limit DEFAULT-LIMIT)
     :groups [] :match-count 0 :file-count 0 :searched 0 :skipped-binary 0 :skipped-large 0 :skipped-error 0
     :bytes 0 :steps 0 :truncated false :done (= query "")}))

(fn step [job read budget]
  "Durchsucht Dateien, bis budget Bytes gelesen sind (mindestens eine Datei je Aufruf) oder die Liste zu Ende ist.
  read: (fn [pfad] text) oder (values nil :large|:binary|:error größe) wie read-file. Liefert true, wenn neue Treffer dazukamen."
  (var used 0)
  (var added false)
  (when (not job.done)
    (set job.steps (+ job.steps 1))
    (while (and (not job.done) (or (= used 0) (< used budget)))
      (let [path (. job.files job.index)]
        (if (not path)
            (set job.done true)
            (do
              (set job.index (+ job.index 1))
              (when (wanted? path job.extensions)
                (let [(text reason size) (read path)]
                  ;; Große Dateien und Binärdateien meldet read ohne Text (read-file); ein Text, der schon im
                  ;; Speicher liegt (offenes Dokument), wird hier geprüft.
                  (when (= reason :large) (set job.skipped-large (+ job.skipped-large 1)) (set used (+ used 4096)))
                  (when (= reason :binary)
                    (set job.skipped-binary (+ job.skipped-binary 1))
                    (set used (+ used (or size 1)))
                    (set job.bytes (+ job.bytes (or size 0))))
                  (when (= reason :error) (set job.skipped-error (+ job.skipped-error 1)) (set used (+ used 1)))
                  (when text
                    (set used (+ used (math.max 1 (length text))))
                    (set job.bytes (+ job.bytes (length text)))
                    (if (> (length text) MAX-FILE-BYTES) (set job.skipped-large (+ job.skipped-large 1))
                        (binary? text) (set job.skipped-binary (+ job.skipped-binary 1))
                        (do
                          (set job.searched (+ job.searched 1))
                          (let [room (- job.limit job.match-count)
                                (found full) (text-matches text job.query job.case job.whole room)]
                            (when (> (length found) 0)
                              (set added true)
                              (table.insert job.groups {: path :matches found})
                              (set job.match-count (+ job.match-count (length found)))
                              (set job.file-count (+ job.file-count 1)))
                            (when (or full (>= job.match-count job.limit))
                              ;; Grenze erreicht: Ob danach noch Treffer kämen, bleibt offen; der Hinweis sagt „mindestens“.
                              (set job.truncated (or full (< job.index (+ (length job.files) 1))))
                              (set job.done true)))))))))))))
  added)

(fn run [job read]
  "Ganze Suche in einem Aufruf (Prüfungen, Werkzeuge)."
  (while (not job.done) (step job read 1e12))
  job)

{: create : step : run : parse-extensions : wanted? : text-matches : excerpt : fold : binary? : extension-of
 : read-file : whole-at?
 :MAX-FILE-BYTES MAX-FILE-BYTES :DEFAULT-LIMIT DEFAULT-LIMIT}
