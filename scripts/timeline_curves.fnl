;; Spuren einer Zeitleiste (.timeline) im Kurvenfenster, ohne Engine. Macht aus dem geprüften Modell eines
;; Dokuments (timeline_check) die Daten des Kurvenfensters (ui_widgets_curves.fnl: je Spur mit Zahlen eine Kurve, je
;; Anteil eines Vektors eine) und aus seinen Meldungen Befehle des Dokuments (timeline_document): Zug an Schlüsseln
;; (at, value), Tangenten (set-tangent), Interpolation (ease), Löschen, Anlegen. Jede Meldung ist ein Schritt der
;; Geschichte (eine Gruppe), Rückgängig gibt den Text Byte für Byte. Abnehmer: die Zeitleisten-Ansicht im Editor
;; (editor_timeline_curves).
;;
;;   (local tc (require :timeline_curves))
;;   (local view (tc.view doc))                    ; {:data {:curves …} :lookup …}
;;   (tc.apply doc view {:kind :move :moves moves}) ; true oder nil und Grund
(local tt (require :timeline_text))
(local keyframes (require :keyframes))
(local documents (require :documents))
(local td (require :timeline_document))
(local {: t} (require :lang))

(local AXES ["x" "y" "z"])
(local COLORS ["r" "g" "b"])

(fn code [at]
  "Zeit als genaue Kennung der Zeilen (17 signifikante Stellen). Keine Rundung auf Mikrosekunden: Zwei Schlüssel bei 1
  und 1.0000004 s sind verschiedene Zeilen, und ein Löschen oder Verschieben trifft nur seinen."
  (string.format "%.17g" at))

(fn component [value c] (if (= (type value) :number) value (. value c)))

(fn part-name [track c]
  (if (= track.width 1) nil
      (= track.entry.kind :color) (. COLORS c)
      (. AXES c)))

(fn view [doc checked]
  "Daten des Kurvenfensters aus dem Dokument einer Zeitleiste und die Zuordnung Kurve → Spur und Anteil, Zeit → Zeile.
  Nur Spuren, die rechnen (Zahlen, Vektoren, Farben); Wahrheitswerte, Wörter und Streifen fehlen. checked: das schon
  geprüfte Modell des Dokuments zur jetzigen Revision (der Editor prüft je Dokumentschritt ohnehin) — ohne
  Angabe prüft die Brücke neu: nach Rückgängig stünde in data.model sonst der Stand davor."
  (let [data doc.data
        model (or checked (td.check doc))
        rate (or model.rate 30)
        units {}
        curves []
        lookup {:curves {} :doc doc}]
    (each [_ [unit line] (ipairs (tt.units-of data))]
      (when (= line.name "key") (tset units line.number unit)))
    (each [_ track (ipairs model.tracks)]
      (when (and track.width (> track.width 0) (> (length track.keys) 0))
        (for [c 1 track.width]
          (let [id (if (= track.width 1) track.unit (.. track.unit "#" c))
                part (part-name track c)
                rows {}]
            (each [_ k (ipairs track.keys)]
              (tset rows (code k.at) {:unit (. units k.line) :key k}))
            (table.insert curves {: id :name (if part (t :w.curves.part {:track (.. track.id " · " track.target) : part})
                                                 (.. track.id " · " track.target))
                                  :tone (if (= track.width 1) nil c) :group (and (> track.width 1) track.unit)})
            (tset lookup.curves id {: track :component c : rows})))))
    ;; Farbe einer Kurve: Anteile x, y, z rot, grün, blau (Unity, Blender); Zahlen nach ihrer Folge ab Ton 4.
    (var next-tone 4)
    (each [_ curve (ipairs curves)]
      (when (not curve.tone)
        (set curve.tone next-tone)
        (set next-tone (+ next-tone 1))))
    (each [_ curve (ipairs curves)]
      (let [entry (. lookup.curves curve.id)]
        (set curve.keys (icollect [_ k (ipairs entry.track.keys)]
                          (let [c entry.component]
                            {:at k.at :value (component k.value c) :ease k.ease :tangent k.tangent
                             :slope (and k.slope (component k.slope c)) :in (and k.in (component k.in c))
                             :out (and k.out (component k.out c))})))))
    ;; :fps ist das Raster der Datei (`rate`): Das Fenster führt es über set-data nach.
    {:data {: curves :fps rate} : lookup}))

(fn row-of [lookup curve at]
  (let [entry (. lookup.curves curve)]
    (when entry (values (. entry.rows (code at)) entry))))

(fn value-list [track key]
  "Kopie des Werts eines Schlüssels (Zahl oder Liste)."
  (if (= (type key.value) :number) key.value (icollect [_ v (ipairs key.value)] v)))

(fn packed [track list]
  (if (= track.width 1) (. list 1) list))

(fn run-all [doc label commands]
  "Führt die Befehle als einen Schritt aus; lehnt einer ab, wird alles zurückgenommen. Liefert true oder nil und Grund
  (:nothing ohne Befehle, sonst der Text der Prüfung)."
  (if (= (length commands) 0) (values nil :nothing)
      (let [(_ before) (td.check doc)
            known (collect [_ item (ipairs before)] (values item.text true))]
        (documents.begin-group doc label)
        (var failure nil)
        (each [_ command (ipairs commands) &until failure]
          (let [(ok reason) (documents.run doc command)]
            (when (not ok) (set failure reason))))
        ;; Was die Prüfung neu meldet (Wert außerhalb des Bereichs der Spur, etwa Leistung unter
        ;; 0), machte die Zeile wirkungslos und die Raute verschwände: abgelehnt wie ein Befehl, mit dem Grund.
        (when (not failure)
          (let [(_ after) (td.check doc)]
            (each [_ item (ipairs after) &until failure]
              (when (not (. known item.text)) (set failure item.text)))))
        (if failure
            (do (documents.cancel-group doc) (td.check doc) (values nil failure))
            (do (documents.end-group doc) true)))))

(fn move-commands [lookup moves]
  "Züge: je Zeile at (einmal) und value (Anteile gesammelt). Bei Zügen nach rechts die späteren zuerst, nach links die
  früheren, damit kein Schlüssel kurz auf der Zeit eines anderen derselben Spur liegt."
  (let [lines {}
        order []]
    (each [_ move (ipairs moves)]
      (let [(row entry) (row-of lookup move.curve move.from)]
        (when row
          (var line (. lines row.unit))
          (when (not line)
            (set line {:unit row.unit :track entry.track :key row.key :from move.from :to move.to
                       :value (value-list entry.track row.key) :value-changed false})
            (tset lines row.unit line)
            (table.insert order line))
          (when (not= move.value move.value-from)
            (if (= entry.track.width 1) (set line.value move.value) (tset line.value entry.component move.value))
            (set line.value-changed true)))))
    (table.sort order (fn [a b] (if (> (- a.to a.from) 0) (> a.from b.from) (< a.from b.from))))
    (let [commands []]
      (each [_ line (ipairs order)]
        (when (not= line.to line.from)
          (table.insert commands {:do :set-field :line line.unit :field "at" :value line.to}))
        (when line.value-changed
          (table.insert commands {:do :set-field :line line.unit :field "value" :value line.value})))
      commands)))

(fn effective-slopes [track key]
  "Steigungen links und rechts je Anteil, wie die Laufzeit sie rechnet (Listen)."
  (let [ins [] outs []]
    (for [c 1 track.width]
      (tset ins c (keyframes.in-slope key c))
      (tset outs c (keyframes.out-slope key c)))
    (values ins outs)))

(fn same-list? [a b]
  (accumulate [same true c v (ipairs a)] (and same (= v (. b c)))))

(fn line-mode [line requested]
  "Art einer Zeile aus den Steigungen je Anteil (Vektoren): Der Vektor teilt die Art je Zeile, die Steigungen gelten je
  Anteil. auto nur, wenn jeder Anteil seine automatischen hat, flat nur, wenn alle 0 sind, frei, wenn beide Seiten jedes
  Anteils gleich sind, sonst gebrochen. So ändert eine Art an einem Anteil die Geschwister nie."
  (let [zero (icollect [_ _ (ipairs line.ins)] 0)]
    (if (and (= requested :auto) (same-list? line.ins line.auto) (same-list? line.outs line.auto)) :auto
        (and (= requested :flat) (same-list? line.ins zero) (same-list? line.outs zero)) :flat
        (same-list? line.ins line.outs) :free
        :broken)))

(fn tangent-commands [lookup changes]
  "Tangenten: je Zeile ein set-tangent. Je Anteil gelten die Steigungen der Meldung (auto: die automatischen, flat: 0,
  free: slope beidseits, broken: in und out); Anteile ohne Meldung behalten ihre jetzigen. Bei Zahlen gilt die gemeldete
  Art, bei Vektoren die Art, die alle Anteile zusammen ergeben (line-mode)."
  (let [lines {}
        order []]
    (each [_ change (ipairs changes)]
      (let [(row entry) (row-of lookup change.curve change.at)]
        (when row
          (var line (. lines row.unit))
          (when (not line)
            (let [(ins outs) (effective-slopes entry.track row.key)]
              (set line {:unit row.unit :track entry.track : ins : outs
                         :auto (icollect [c _ (ipairs ins)] (. row.key.slopes c))})
              (tset lines row.unit line)
              (table.insert order line)))
          (set line.requested change.tangent)
          (let [c entry.component
                (in out) (case change.tangent
                           :auto (values (. line.auto c) (. line.auto c))
                           :flat (values 0 0)
                           :free (values change.slope change.slope)
                           _ (values change.in change.out))]
            (when (not= in nil) (tset line.ins c in))
            (when (not= out nil) (tset line.outs c out))))))
    (icollect [_ line (ipairs order)]
      (let [mode (if (= line.track.width 1) line.requested (line-mode line line.requested))
            command {:do :set-tangent :line line.unit :tangent mode}]
        (case mode
          :free (set command.slope (packed line.track line.outs))
          :broken (do (set command.in (packed line.track line.ins)) (set command.out (packed line.track line.outs))))
        command))))

(fn ease-commands [lookup changes]
  "Interpolation: smooth nimmt das Feld heraus (Vorgabe), sonst ease=…; je Zeile einmal."
  (let [seen {}
        commands []
        doc lookup.doc]
    (each [_ change (ipairs changes)]
      (let [row (row-of lookup change.curve change.at)]
        (when (and row (not (. seen row.unit)))
          (tset seen row.unit true)
          (let [line (tt.line-of doc.data row.unit)
                present (and line (tt.field-value line :ease))]
            (if (= change.ease :smooth)
                (when present (table.insert commands {:do :reset-field :line row.unit :field "ease"}))
                (when (not= present change.ease)
                  (table.insert commands {:do :set-field :line row.unit :field "ease" :value change.ease})))))))
    commands))

(fn delete-commands [lookup keys]
  "Löschen: die Zeilen der Schlüssel (ein Anteil löscht die ganze Zeile), von hinten nach vorn (Einheiten zählen nach
  der Folge der Datei)."
  (let [seen {}
        rows []]
    (each [_ k (ipairs keys)]
      (let [row (row-of lookup k.curve k.at)]
        (when (and row (not (. seen row.unit)))
          (tset seen row.unit true)
          (table.insert rows row))))
    (table.sort rows (fn [a b] (> a.key.line b.key.line)))
    (icollect [_ row (ipairs rows)] {:do :remove-line :line row.unit})))

(fn add-commands [lookup add]
  "Anlegen an der Kurve (Doppelklick): ein Schlüssel der ganzen Spur mit dem Wert der Spur dort, der Anteil der Kurve
  mit dem angeklickten Wert."
  (let [entry (. lookup.curves add.curve)]
    (if (not entry) []
        (let [track entry.track
              here (keyframes.sample track.curve add.at (when (> track.width 1) []))
              value (if (= track.width 1) add.value
                        (let [list (icollect [_ v (ipairs here)] v)] (tset list entry.component add.value) list))]
          [{:do :add-key :track track.unit :at add.at : value}]))))

(fn apply [doc lookup event]
  "Eine Meldung des Kurvenfensters als ein Schritt des Dokuments. event: {:kind :move :moves}, {:kind :tangent
  :changes}, {:kind :ease :changes}, {:kind :delete :keys}, {:kind :add :curve :at :value}. Liefert true oder nil und
  Grund."
  (let [commands (case event.kind
                   :move (move-commands lookup event.moves)
                   :tangent (tangent-commands lookup event.changes)
                   :ease (ease-commands lookup event.changes)
                   :delete (delete-commands lookup event.keys)
                   :add (add-commands lookup event)
                   _ [])]
    (run-all doc (.. "curves " (tostring event.kind)) commands)))

{: view : apply : move-commands : tangent-commands : ease-commands : delete-commands : add-commands}
