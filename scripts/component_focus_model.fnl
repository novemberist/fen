;; Reine Rechnung der Fokusansicht einer Komponente. Aus den Fennel-Quellen (Texte je Datei) und den zur Laufzeit
;; bekannten Methoden findet sie die Bereiche der `component`-Erklärung, der Methoden auf ihren Typ (auch aus anderen
;; Dateien) und der Hilfsfunktionen, die nur diese Komponente benutzt; andere Hilfsfunktionen erscheinen als Verweis mit
;; Datei und Zeile. Dazu die Stelle, hinter die eine neue Methode in der Datei der Erklärung kommt. Ohne Engine, ohne
;; Dateizugriff (Texte und Methoden kommen herein).
;;
;;   (model.analyze {:name "Player" :file "spiel.fnl"
;;                   :texts {"spiel.fnl" text "regeln.fnl" zweiter}
;;                   :methods [{:generic "act" :file "regeln.fnl" :line 42}]})
;;   ;; => {:declaration {:file :start :stop :line …} :methods [...] :helpers [...] :references [...]}
;;
;; Eine Methode wird über generischen Namen und Typ in der Signatur gefunden; die Zeile aus der Laufzeit (im
;; Entwicklungsmodus die Zeile der Fennel-Quelle) wählt unter Methoden, die denselben Typ nennen. Eine Hilfsfunktion
;; ist „nur hier benutzt“, wenn jedes Vorkommen ihres Namens in den Bereichen der Komponente und in ihrer eigenen
;; Definition liegt; sonst steht sie als Verweis. Gerechnet wird über die Teile des Lexers (fennel_forms.fnl), ohne
;; den Code auszuführen.
(local forms (require :fennel_forms))
(local {: sorted-keys} (require :keys))
(local {: t} (require :lang))

(fn part [file form]
  {:file file :kind form.kind :name form.name :start form.start :stop form.stop :line form.line
   :types form.types})

(fn inside? [entry token file]
  (and (= entry.file file) (>= token.start entry.start) (< token.start entry.stop)))

(fn count-in [sources parts name]
  "Zahl der Vorkommen eines Namens als Wort in den Bereichen der Teile (Teile aus mehreren Dateien)."
  (var count 0)
  (each [_ source (ipairs sources)]
    (each [_ token (ipairs source.document.tokens)]
      (when (and (= token.value name) (not= token.role :comment) (not= token.role :string))
        (each [_ entry (ipairs parts)]
          (when (inside? entry token source.file) (set count (+ count 1)))))))
  count)

(fn count-all [sources name]
  "Zahl der Vorkommen eines Namens als Wort in allen Quellen (ohne Kommentare und Texte)."
  (var count 0)
  (each [_ source (ipairs sources)]
    (each [_ token (ipairs source.document.tokens)]
      (when (and (= token.value name) (not= token.role :comment) (not= token.role :string))
        (set count (+ count 1)))))
  count)

(fn count-in-form [source form name]
  (var count 0)
  (each [_ token (ipairs source.document.tokens)]
    (when (and (= token.value name) (not= token.role :comment) (not= token.role :string)
               (>= token.start form.start) (< token.start form.stop))
      (set count (+ count 1))))
  count)

(fn first-outside [sources parts own name]
  "Datei, Stelle und Zeile des ersten Vorkommens außerhalb der Teile und der eigenen Definition."
  (var found nil)
  (each [_ source (ipairs sources) &until found]
    (each [_ token (ipairs source.document.tokens) &until found]
      (when (and (= token.value name) (not= token.role :comment) (not= token.role :string))
        (var inside false)
        (each [_ entry (ipairs parts)]
          (when (inside? entry token source.file) (set inside true)))
        (when (and (not inside) (not (inside? own token source.file)))
          (set found {:file source.file :start token.start :stop (+ token.start (length name))
                      :line token.line})))))
  found)

(fn at-line [candidates document runtime-line]
  (var chosen nil)
  (each [_ form (ipairs candidates) &until chosen]
    (let [end (forms.offset-line document (- form.stop 1))]
      (when (and (<= form.line runtime-line) (<= runtime-line end))
        (set chosen form))))
  chosen)

(fn method-form [document generic runtime-line type-name]
  "Die method-Form dieser Art und dieses Typs; runtime-line wählt unter mehreren mit demselben Typ."
  (let [candidates []]
    (each [_ form (ipairs document.forms)]
      (when (and (= form.kind :method) (= form.name generic) (forms.has-type? form type-name))
        (table.insert candidates form)))
    (if (= (length candidates) 0) nil
        (or (and runtime-line (at-line candidates document runtime-line))
            (. candidates 1)))))

(fn add-unique [parts entry]
  (var known false)
  (each [_ other (ipairs parts) &until known]
    (when (and (= other.file entry.file) (= other.start entry.start)) (set known true)))
  (when (not known) (table.insert parts entry)))

(fn helpers-of [sources parts name]
  "Hilfsfunktionen, die nur diese Komponente (und sich selbst) benutzen, und Verweise auf andere."
  (let [helpers []
        references []]
    (each [_ source (ipairs sources)]
      (each [_ form (ipairs source.document.forms)]
        (when (and (= form.kind :fn) form.name (not= form.name name))
          (let [own (part source.file form)
                total (count-all sources form.name)
                inside (count-in sources parts form.name)
                self (count-in-form source form form.name)]
            (if (and (> inside 0) (= total (+ inside self)))
                (table.insert helpers own)
                (let [outside (first-outside sources parts own form.name)]
                  (when outside
                    (table.insert references {:name form.name :file outside.file :start outside.start
                                              :stop outside.stop :line outside.line}))))))))
    (values helpers references)))

(fn analyze [request]
  "Die Teile einer Komponente: {:name :file :declaration :methods :helpers :references :parts} oder nil und Grund."
  (let [name request.name
        file request.file
        sources []
        parsed {}]
    (each [_ path (ipairs (sorted-keys (or request.texts {})))]
      (let [text (. request.texts path)
            document (forms.read text)]
        (tset parsed path document)
        (table.insert sources {:file path :document document})))
    (let [document (. parsed file)]
      (if (not document)
          (values nil (t :component_focus_model.not_read {:file (tostring file)}))
          (let [declaration (forms.find document :component name)]
            (if (not declaration)
                (values nil (t :component_focus_model.no_declaration {:file file :name (tostring name)}))
                (let [parts []]
                  (add-unique parts (part file declaration))
                  (each [_ form (ipairs document.forms)]
                    (when (and (= form.kind :method) (forms.has-type? form name))
                      (add-unique parts (part file form))))
                  (each [_ entry (ipairs (or request.methods []))]
                    (let [other (. parsed entry.file)]
                      (when other
                        (let [form (method-form other entry.generic entry.line name)]
                          (when form (add-unique parts (part entry.file form)))))))
                  (let [methods []]
                    (each [_ entry (ipairs parts)]
                      (when (= entry.kind :method) (table.insert methods entry)))
                    (let [(helpers references) (helpers-of sources parts name)]
                      {:name name :file file :declaration (part file declaration)
                       :methods methods :helpers helpers :references references :parts parts})))))))))

(fn insertion-offset [document name]
  "Stelle hinter der letzten Methode auf diesen Typ in dieser Datei; ohne Methode hinter die Erklärung."
  (var last nil)
  (each [_ form (ipairs document.forms)]
    (when (and (= form.kind :method) (forms.has-type? form name)) (set last form)))
  (if last last.stop
      (let [declaration (forms.find document :component name)]
        (and declaration declaration.stop))))

(fn method-text [generic type-name body]
  "Der Text einer neuen Methode mit einem Argument dieses Typs."
  (.. "(method " generic " [(p " type-name ")] " (or body "(error \"noch nicht geschrieben\")") ")"))

{: analyze : insertion-offset : method-text : method-form : count-all : count-in}
