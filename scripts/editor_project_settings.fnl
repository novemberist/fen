;; Angaben der Projektdatei project.game als Formular und als Textbefehle. Ohne Engine; die Oberfläche
;; (editor_settings_ui.fnl) liest die Werte und schreibt jede Änderung als einen Befehl des Dokumentmodells.
;;
;; Text bleibt die Quelle: Ein Befehl ersetzt nur die Spanne des Werts (0-basiert, halboffen, wie
;; text_document.fnl); Prefix, Leerraum, Kommentarzeilen und alle übrigen Zeilen bleiben Byte für Byte stehen. Fehlt
;; der Schlüssel, hängt das Formular eine Zeile an; ein leerer Wert nimmt die ganze Zeile heraus. Kommentar ist wie in
;; project.f90 nur eine Zeile, die mit # beginnt; ein # im Wert gehört zum Wert.
;;
;;   (local ps (require :editor_project_settings))
;;   (ps.values-of text)                    ; {"title" "…" "width" "1280" …} (letzter Schlüssel gewinnt)
;;   (ps.replacement text "width" "1920") ; {:from 0 :to 0 :text "…"} für session.run
;;   ps.fields                            ; Formularfelder mit Art, Einheit, Beschreibung
(local {: t} (require :lang))
(local fields
  [{:key "title" :label-key "ed.project_settings.title.label" :kind :text 
    :description-key "ed.project_settings.title.description"}
   {:key "script" :label-key "ed.project_settings.script.label" :kind :text 
    :description-key "ed.project_settings.script.description"}
   {:key "convert" :label-key "ed.project_settings.convert.label" :kind :text 
    :description-key "ed.project_settings.convert.description"}
   {:key "width" :label-key "ed.project_settings.width.label" :kind :number :min 320 :max 7680 :step 1 :unit-key "ed.project_settings.unit.pixels"
    :description-key "ed.project_settings.width.description"}
   {:key "height" :label-key "ed.project_settings.height.label" :kind :number :min 200 :max 4320 :step 1 :unit-key "ed.project_settings.unit.pixels"
    :description-key "ed.project_settings.height.description"}
   {:key "high-density" :label-key "ed.project_settings.high_density.label" :kind :switch 
    :description-key "ed.project_settings.high_density.description"}
   ;; Hinter diesen Zahlen bedeutet die Vorgabe 0 „aus“; der Platzhalter sagt das („Vorgabe: aus“).
   {:key "max-fps" :label-key "ed.project_settings.max_fps.label" :kind :number :min 0 :max 1000 :step 1 :off-zero true :unit-key "ed.project_settings.unit.per_second"
    :description-key "ed.project_settings.max_fps.description"}
   {:key "background-fps" :label-key "ed.project_settings.background_fps.label" :kind :number :min 0 :max 1000 :step 1 :off-zero true :unit-key "ed.project_settings.unit.per_second"
    :description-key "ed.project_settings.background_fps.description"}
   ;; Die Vorgabe der Auswahlfelder meldet die Engine (engine.project-default); hier steht keine Zahl.
   {:key "window-decoration" :label-key "ed.project_settings.window_decoration.label" :kind :choice
    :choices ["native" "own"]
    :description-key "ed.project_settings.window_decoration.description"}
   {:key "diffuse" :label-key "ed.project_settings.diffuse.label" :kind :choice
    :choices ["lambert" "burley" "burley-renormalized" "oren-nayar" "chan" "hammon"]
    :description-key "ed.project_settings.diffuse.description"}
   {:key "edge_filter" :label-key "ed.project_settings.edge_filter.label" :kind :choice
    :choices ["smaa" "fxaa" "off"]
    :description-key "ed.project_settings.edge_filter.description"}
   {:key "multisampling" :label-key "ed.project_settings.multisampling.label" :kind :choice :unit-key "ed.project_settings.unit.times"
    :choices ["1" "2" "4"]
    :description-key "ed.project_settings.multisampling.description"}
   {:key "sharpening" :label-key "ed.project_settings.sharpening.label" :kind :number :min 0 :max 1 :step 0.05 :unit-key "ed.project_settings.unit.factor"
    :description-key "ed.project_settings.sharpening.description"}
   {:key "start-scene" :label-key "ed.project_settings.start_scene.label" :kind :text 
    :description-key "ed.project_settings.start_scene.description"}
   {:key "scenes" :label-key "ed.project_settings.scenes.label" :kind :text
    :description-key "ed.project_settings.scenes.description"}])

;; Beschriftung, Beschreibung und Einheit werden beim Zugriff übersetzt (die Sprache kann wechseln).
(each [_ field (ipairs fields)]
  (setmetatable field
                {:__index (fn [self name]
                            (if (= name :label) (t (rawget self :label-key))
                                (= name :description) (t (rawget self :description-key))
                                (= name :unit) (let [unit-key (rawget self :unit-key)] (if unit-key (t unit-key) ""))))}))

(fn trim [text]
  (or (string.match text "^%s*(.-)%s*$") ""))

(fn entries [text]
  "Zeilen mit Schlüssel, Wert und Spannen. value-start/value-end sind 1-basiert und schließen den getrimmten Wert
  ein; line-start/after begrenzen die ganze Zeile (after ist die 1-basierte Lage des Zeilenumbruchs oder nil)."
  (let [result []
        size (length (or text ""))]
    (var line-start 1)
    (while (<= line-start size)
      ;; Umbruch ist \n, \r\n oder ein einzelnes \r; nl ist sein letztes Byte.
      (let [break (string.find text "[\r\n]" line-start)
            nl (if (and break (= (string.sub text break (+ break 1)) "\r\n")) (+ break 1) break)
            line-end (if nl (- nl 1) size)
            line (string.sub text line-start line-end)
            ;; Wie project.f90: Kommentar ist nur eine Zeile, die (nach Leerraum) mit # beginnt;
            ;; ein # mitten im Wert gehört zum Wert (etwa ein Pfad mit #Knoten).
            comment? (not= nil (string.match line "^%s*#"))
            code (if comment? "" line)
            eq (string.find code "=" 1 true)]
        (when (and eq (> eq 0))
          (let [offset (- line-start 1)
                name (trim (string.sub code 1 (- eq 1)))
                raw-start (+ eq 1)
                raw (string.sub code raw-start)
                leading (or (string.match raw "^%s*") "")
                value-start (+ offset raw-start (length leading))
                value (trim raw)
                value-end (+ value-start (length value) -1)]
            (when (and (> (length name) 0) (string.match name "^[%w%._%-]+$"))
              (table.insert result {:key name :value value :line-start line-start :line-end line-end
                                    :after nl :value-start (if (> (length value) 0) value-start nil)
                                    :value-end (if (> (length value) 0) value-end nil)
                                    ;; 0-basiert, halboffen: was nach dem = steht (nur Leerraum, wenn der Wert leer ist)
                                    :rest-from (+ offset eq) :rest-to (+ offset (length code))}))))
        (set line-start (if nl (+ nl 1) (+ size 1)))))
    result))

(fn values-of [text]
  "Schlüssel → Wert (getrimmt, letzter gleicher Schlüssel gewinnt)."
  (let [result {}]
    (each [_ entry (ipairs (entries text))]
      (tset result entry.key entry.value))
    result))

(fn span [text key]
  "Die letzte Zeile eines Schlüssels oder nil."
  (var found nil)
  (each [_ entry (ipairs (entries text))]
    (when (= entry.key key) (set found entry)))
  found)

(fn replacement [text key value]
  "Befehl {:from :to :text}, der den Wert des Schlüssels setzt (0-basiert, halboffen wie text_document.fnl).
  Ein leerer Wert entfernt die Zeile; fehlt der Schlüssel, kommt eine neue Zeile ans Ende. nil, wenn nichts zu tun
  ist. Die übrigen Bytes bleiben unverändert."
  (let [text (or text "")
        value (tostring (or value ""))
        entry (span text key)]
    (if entry
        (if (= value "")
            {:do :replace :from (- entry.line-start 1) :to (or entry.after entry.line-end) :text ""}
            entry.value-start
            {:do :replace :from (- entry.value-start 1) :to entry.value-end :text value}
            ;; Zeile ohne Wert („name =“): der Leerraum nach dem = wird „ Wert“ (\r am Zeilenende bleibt).
            (let [rest (string.sub text (+ entry.rest-from 1) entry.rest-to)
                  cr (if (= (string.sub rest -1) "\r") 1 0)]
              {:do :replace :from entry.rest-from :to (- entry.rest-to cr) :text (.. " " value)}))
        (when (> (length value) 0)
          (let [size (length text)
                newline? (and (> size 0) (= (string.sub text size) "\n"))]
            (if (<= size 0)
                {:do :replace :from 0 :to 0 :text (.. key " = " value)}
                (if newline?
                    {:do :replace :from size :to size :text (.. key " = " value "\n")}
                    {:do :replace :from size :to size :text (.. "\n" key " = " value)})))))))

(fn number-text [value]
  (if (= value (math.floor value)) (string.format "%d" (math.floor value))
      (string.format "%.6g" value)))

(fn show-value [field text]
  "(values anzeige art) eines Werts für das Formular: Schalter als Wahrheitswert, Zahl als Text."
  (let [value (or (and text (trim text)) "")]
    (if (= field.kind :switch)
        (values (or (= value "true") (= value "yes") (= value "1")) :boolean)
        (values value :text))))

(fn write-value [field value]
  "Der Text, den das Formular für einen Wert schreibt; Schalter als true/false, Zahlen in kürzester Form."
  (if (= field.kind :switch) (if value "true" "false")
      (= field.kind :number) (if (= (type value) :number) (number-text value) (trim (tostring (or value ""))))
      (trim (tostring (or value "")))))

{: fields : entries : values-of : span : replacement : number-text : show-value : write-value}
