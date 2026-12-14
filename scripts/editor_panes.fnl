;; Ansichtsregister des Editors — die Naht für Knoteneditoren. Ein „Bereich“ (Pane) ist eine Ansicht auf einen
;; Bereich einer Textquelle: das Register führt seine Art, seinen Lebenszyklus (create/update/resize/focus/remove),
;; die gemeinsame Auswahl und die Quellspannen (Byte-Anfang und -Ende im Text). Der Knoteneditor selbst ist nicht
;; Teil dieses Blocks; eine Textvorschau zeigt, dass ein Bereich ohne ihn funktioniert (editor_panes_text.fnl).
;;
;;   (local panes (require :editor_panes))
;;   (panes.register :probe {:create (fn [record options] …) :select (fn [record selection …] …)})
;;   (local record (panes.create :probe {:parent element :rect [x y w h]}))
;;   (panes.publish "scenes/yard.scene" revision (fn [path] …))   ; meldet Quelle, Stand und Auswahl
;;   (panes.set-selection "scripts/x.fnl#form/zwei")
;;   (panes.step schritt) (panes.resize record rect) (panes.focus record) (panes.remove record)
;;
;; Ohne Engine lauffähig; der Bestand liegt in _G und übersteht F5, die
;; Definitionen meldet ihr Modul beim Laden neu an und werden stets über die Art gesucht (nie im Eintrag gehalten).
;; Keine Tabellen und keine Closures je Schritt: publish vergleicht Quelle, Stand und Auswahl und meldet nur bei
;; Änderung; step ruft die update-Funktionen der lebenden Bereiche.
;;
;; Auswahlpfade (Text bleibt die Quelle): "pfad#kennung", "pfad#kennung/komponente", "pfad#kennung/komponente/feld"
;; (Entity im Szenendokument), "datei#form", "datei#form/name" (Form einer Textquelle) und "datei#op<n>" (n-te Form,
;; später eine Operation eines Materialprogramms). Eine Form wird über ihren stabilen Namen wiedergefunden; op<n>
;; zählt die Formen in der Folge der Quelle. Die Auswahl ist Editorzustand, nicht Teil der Datei.
;;
;; Quellspannen sind [Anfang, Ende) in Bytes ab 0 (wie text_document.fnl). Nach einer Textänderung bleibt eine Spanne
;; gültig (verschoben, gekürzt oder um den Ersatz herum) oder wird als ungültig gemeldet, wenn ihr Inhalt ganz
;; entfernt wurde. Nach dem Neulesen einer Quelle stellt resolve die Auswahl über den stabilen Namen wieder her.
(local forms (require :fennel_forms))

;; Sentinel: die noch nie gemeldete Auswahl (nil ist eine gültige Auswahl ohne Bereich).
(local UNSET {})

;;; Bestand

(fn fresh []
  {:definitions {} :kinds [] :records [] :next-id 0
   :selection nil :selection-parsed nil :selection-reason nil :selection-revision 0
   :notified-path UNSET :notified-revision UNSET :notified-selection UNSET :step -1})

(fn store []
  "Bestand des Registers; _G hält ihn über F5."
  (or (rawget _G :__engine-editor-panes)
      (let [state (fresh)]
        (rawset _G :__engine-editor-panes state)
        state)))

(fn fail [message]
  (error message 0))

(fn reset []
  "Leert Register und Bereiche (Prüfungen, neuer Bestand)."
  (rawset _G :__engine-editor-panes (fresh))
  nil)

;;; Auswahlpfade

(fn segments [fragment]
  "Die Glieder des Bereichs; nil, wenn eines leer ist."
  (if (or (= fragment "") (string.find fragment "^/") (string.find fragment "/$")
          (string.find fragment "//" 1 true))
      nil
      (let [result []]
        (each [part (string.gmatch fragment "[^/]+")]
          (table.insert result part))
        result)))

(fn parse-selection [text]
  "Zerlegt einen Auswahlpfad. Liefert die Auswahl oder nil und die Ursache. nil ist die leere Auswahl (keine)."
  (if (= text nil)
      (values nil nil)
      (not= (type text) :string)
      (values nil "Auswahlpfad ist Text")
      (= text "")
      (values nil "leerer Auswahlpfad")
      (let [hash (string.find text "#" 1 true)]
        (if (or (not hash) (= hash 1) (= hash (length text)))
            (values nil "Auswahlpfad braucht datei#bereich")
            (let [source (text:sub 1 (- hash 1))
                  fragment (text:sub (+ hash 1))
                  parts (segments fragment)]
              (if (not parts)
                  (values nil "Bereich hat ein leeres Glied")
                  (let [head (. parts 1)
                        operation (string.match head "^op(%d+)$")]
                    (if operation
                        (if (not= (length parts) 1)
                            (values nil "op-Auswahl hat weitere Glieder")
                            (if (< (tonumber operation) 1)
                                (values nil "op-Auswahl braucht eine Nummer ab 1")
                                (values {:kind :operation :source source :operation (tonumber operation)
                                         :text text} nil)))
                        (= head "form")
                        (if (> (length parts) 2)
                            (values nil "form-Auswahl hat zu viele Glieder")
                            (values {:kind :form :source source :form (. parts 2)
                                     :text text} nil))
                        (if (> (length parts) 3)
                            (values nil "Entity-Auswahl hat mehr als drei Glieder")
                            (values {:kind (if (. parts 3) :field (if (. parts 2) :component :entity))
                                     :source source :id (. parts 1)
                                     :component (. parts 2) :field (. parts 3)
                                     :text text} nil))))))))))


(fn format-selection [selection]
  "Kanonischer Text einer Auswahl; nil ohne Auswahl."
  (if (not selection)
      nil
      (= selection.kind :operation)
      (.. selection.source "#op" (tostring selection.operation))
      (= selection.kind :form)
      (if selection.form
          (.. selection.source "#form/" selection.form)
          (.. selection.source "#form"))
      (.. selection.source "#" selection.id
          (if selection.component (.. "/" selection.component) "")
          (if selection.field (.. "/" selection.field) ""))))

(fn selection-fragment [text]
  "Der Bereich eines Auswahlpfads (hinter #) für die Anzeige; ohne # der ganze Text."
  (if (not= (type text) :string)
      ""
      (let [hash (string.find text "#" 1 true)]
        (if hash (text:sub (+ hash 1)) text))))

(fn set-selection [text]
  "Setzt die gemeinsame Auswahl (Textpfad oder nil). Liefert true bei Änderung; die Bereiche hören beim nächsten
  publish davon. Ein gültiger Pfad wird kanonisch abgelegt."
  (let [s (store)]
    (let [(parsed reason) (parse-selection text)
          canonical (if parsed (format-selection parsed) text)]
      (if (and (= canonical s.selection) (= reason s.selection-reason))
          false
          (do
            (set s.selection canonical)
            (set s.selection-parsed parsed)
            (set s.selection-reason reason)
            (set s.selection-revision (+ s.selection-revision 1))
            true)))))

(fn selection []
  "Der aktuelle Auswahlpfad (kanonisch) oder nil."
  (. (store) :selection))
(fn selection-parsed []
  "Die zerlegte Auswahl oder nil (keine Auswahl)."
  (. (store) :selection-parsed))
(fn selection-reason []
  "Die Ursache eines abgelehnten Auswahlpfads oder nil."
  (. (store) :selection-reason))
(fn selection-revision []
  "Zähler der Auswahländerungen."
  (. (store) :selection-revision))

;;; Quellspannen

(local spans {})

(fn spans.make [start stop]
  "Spanne [start, stop) in Bytes ab 0; oder nil und die Ursache."
  (if (or (not= (type start) :number) (not= (type stop) :number)
          (not= start (math.floor start)) (not= stop (math.floor stop))
          (< start 0) (< stop start))
      (values nil "Spanne braucht zwei ganze Zahlen 0 <= Anfang <= Ende")
      (values {:start start :stop stop :valid true :reason nil} nil)))

(fn spans.invalidate [span reason]
  "Dieselbe Spanne, als ungültig gemeldet (Anfang und Ende bleiben zum Nachsehen)."
  {:start span.start :stop span.stop :valid false :reason (or reason "ungültig")})

(fn spans.valid? [span]
  "Ob eine Spanne gültig ist."
  (and span (= span.valid true)))

(fn spans.reason [span]
  "Die Ursache einer ungültigen Spanne oder nil."
  (and span span.reason))

(fn spans.make-valid [start stop]
  "Eine gültige Spanne (innere Hilfe von edit)."
  {:start start :stop stop :valid true :reason nil})

(fn spans.edit [span change]
  "Eine Spanne nach einer Textänderung {:at :removed :added} (Bytes ab 0). Liegt die Änderung davor, verschiebt sie
  sich; dahinter bleibt sie; überlappt sie, wächst oder schrumpft sie. Wird ihr Inhalt ganz entfernt, kommt sie
  ungültig mit der Ursache „entfernt“ zurück (Start und Ende bleiben). Eine ungültige Spanne bleibt ungültig."
  (if (not span)
      (values nil "keine Spanne")
      (not (spans.valid? span))
      span
      (let [at (and change (. change :at))
            removed (or (and change (. change :removed)) 0)
            added (or (and change (. change :added)) 0)]
        (if (or (not= (type at) :number) (not= (type removed) :number) (not= (type added) :number)
                (not= at (math.floor at)) (not= removed (math.floor removed))
                (not= added (math.floor added))
                (< at 0) (< removed 0) (< added 0))
            (values nil "Änderung braucht at, removed, added als ganze Zahlen ab 0")
            (let [start span.start
                  stop span.stop
                  edit-stop (+ at removed)
                  delta (- added removed)
                  covered (and (= added 0) (<= at start) (>= edit-stop stop))]
              (if covered
                  (spans.invalidate span "entfernt")
                  (if (<= stop at)
                      (spans.make-valid start stop)
                      (>= start edit-stop)
                      (spans.make-valid (+ start delta) (+ stop delta))
                      (let [new-start (if (< start at) start at)
                            new-stop (if (> stop edit-stop) (+ stop delta) (+ at added))
                            new-stop (math.max new-start new-stop)]
                        (spans.make-valid new-start new-stop)))))))))

(fn spans.contains? [span at]
  "Ob die Byteposition at in der Spanne liegt."
  (and (spans.valid? span) (>= at span.start) (< at span.stop)))

(fn spans.overlaps? [a b]
  "Ob sich zwei gültige Spannen überschneiden."
  (and (spans.valid? a) (spans.valid? b) (< a.start b.stop) (< b.start a.stop)))

(fn spans.text-of [text span]
  "Der Text der Spanne oder nil und die Ursache (ungültig, außerhalb)."
  (if (not (spans.valid? span))
      (values nil (or (and span span.reason) "Spanne ist ungültig"))
      (let [source (or text "")
            size (length source)]
        (if (or (> span.start size) (> span.stop size))
            (values nil "Spanne liegt außerhalb des Textes")
            (source:sub (+ span.start 1) span.stop)))))

(fn spans.read [text]
  "Liest eine Textquelle (Formen der obersten Ebene mit Bytebereichen, fennel_forms.read) und nummeriert sie ab 1."
  (let [document (forms.read (or text ""))]
    (each [index form (ipairs document.forms)]
      (set form.index index))
    document))

(fn spans.of-form [form]
  "Spanne einer Form samt ihrer Angaben (Art, Name, Zeile, Nummer)."
  {:start form.start :stop form.stop :valid true :reason nil
   :line form.line :kind form.kind :name form.name :index form.index})

(fn spans.form-spans [document]
  "Alle Formen der Quelle als Spannen (Bauarbeit)."
  (let [result []]
    (each [_ form (ipairs (or (and document document.forms) []))]
      (table.insert result (spans.of-form form)))
    result))

(fn find-named [document name]
  (var found nil)
  (each [_ form (ipairs document.forms) &until found]
    (when (= form.name name) (set found form)))
  found)

(fn spans.resolve [document selection]
  "Spanne einer Auswahl in der gelesenen Quelle: form (die erste), form/name (stabiler Name), op<n> (n-te Form).
  Liefert Spanne, Form und nil; oder nil, nil und die Ursache. Entity-Auswahlen einer Szene haben keine Textspanne."
  (if (not document)
      (values nil nil "keine Quelle")
      (not selection)
      (values nil nil "keine Auswahl")
      (= selection.kind :operation)
      (let [form (. document.forms selection.operation)]
        (if form
            (values (spans.of-form form) form nil)
            (values nil nil (.. "Form " (tostring selection.operation) " gibt es nicht"))))
      (= selection.kind :form)
      (if selection.form
          (let [form (find-named document selection.form)]
            (if form
                (values (spans.of-form form) form nil)
                (values nil nil (.. "Form „" selection.form "“ gibt es nicht"))))
          (let [form (. document.forms 1)]
            (if form
                (values (spans.of-form form) form nil)
                (values nil nil "die Quelle hat keine Form"))))
      (values nil nil (.. "Auswahl " (tostring selection.kind) " hat keine Textspanne"))))

;;; Definitionen und Lebenszyklus

(fn check-definition [kind definition]
  (when (not= (type kind) :string)
    (fail "eine Ansicht braucht eine Art als Text"))
  (when (not= (type definition) :table)
    (fail (.. "Ansicht " kind ": die Definition ist eine Tabelle")))
  (when (not= (type definition.create) :function)
    (fail (.. "Ansicht " kind ": create fehlt")))
  (each [_ field (ipairs [:update :select :resize :focus :remove :owns])]
    (when (and (not= (. definition field) nil) (not= (type (. definition field)) :function))
      (fail (.. "Ansicht " kind ": " (tostring field) " ist eine Funktion"))))
  definition)

(fn register [kind definition]
  "Meldet eine Ansicht an oder ersetzt eine mit derselben Art (F5 legt nichts doppelt an). Liefert die Definition."
  (check-definition kind definition)
  (let [s (store)]
    (when (not (. s.definitions kind))
      (table.insert s.kinds kind))
    (tset s.definitions kind definition)
    definition))

(fn find-definition [kind]
  "Die gemeldete Definition einer Art oder nil."
  (. (store) :definitions kind))

(fn definition-of [kind]
  "Die aktuelle Definition einer Art (nie im Eintrag gehalten: F5 meldet sie neu an)."
  (. (store) :definitions kind))

(fn stale []
  "Zwingt den nächsten publish, allen Bereichen zu melden (etwa nach einem neuen Bereich)."
  (let [s (store)]
    (set s.notified-path UNSET)
    (set s.notified-revision UNSET)
    (set s.notified-selection UNSET))
  nil)

(fn create [kind options]
  "Legt einen Bereich an; liefert den Eintrag oder nil und die Ursache. options gehen an create der Definition
  (:parent, :rect, :font, :size und was die Ansicht braucht). Der nächste publish meldet dem neuen Bereich."
  (let [definition (definition-of kind)]
    (if (not definition)
        (values nil (.. "unbekannte Ansicht: " (tostring kind)))
        (let [s (store)
              record {:id (+ s.next-id 1) :kind kind :options (or options {})
                      :state {} :alive true :rect nil :root nil}]
          (set s.next-id record.id)
          (definition.create record record.options)
          (table.insert s.records record)
          (stale)
          record))))

(fn alive? [record]
  "Ob ein Eintrag im Register lebt."
  (and record (= record.alive true)))

(fn records []
  "Die Einträge des Registers."
  (. (store) :records))
(fn count []
  "Zahl der Einträge."
  (length (. (store) :records)))

(fn find [kind]
  "Der erste lebende Bereich dieser Art oder nil."
  (var found nil)
  (each [_ record (ipairs (. (store) :records)) &until found]
    (when (and record.alive (= record.kind kind)) (set found record)))
  found)

(fn update [record]
  "Ruft update der Ansicht (einmal je Schritt über step)."
  (when (alive? record)
    (let [definition (definition-of record.kind)]
      (when (and definition definition.update) (definition.update record))))
  record)

(fn step [step-number]
  "Einmal je Schritt: ruft update jedes lebenden Bereichs. Tote Einträge fallen aus der Liste."
  (let [s (store)]
    (when (not= s.step step-number)
      (set s.step step-number)
      (for [index (length s.records) 1 -1]
        (let [record (. s.records index)]
          (if (not record.alive)
              (table.remove s.records index)
              (let [definition (definition-of record.kind)]
                (when (and definition definition.update) (definition.update record))))))))
  nil)

(fn resize [record rect]
  "Setzt das Rechteck eines Bereichs (Fenster- oder Teilerwechsel)."
  (when (alive? record)
    (set record.rect rect)
    (let [definition (definition-of record.kind)]
      (when (and definition definition.resize) (definition.resize record rect))))
  record)

(fn focus [record]
  "Gibt dem Bereich den Fokus."
  (when (alive? record)
    (let [definition (definition-of record.kind)]
      (when (and definition definition.focus) (definition.focus record))))
  record)

(fn remove [record]
  "Nimmt einen Bereich aus dem Register und räumt ihn über remove der Ansicht ab."
  (when (and record record.alive)
    (let [definition (definition-of record.kind)]
      (when (and definition definition.remove) (definition.remove record)))
    (set record.alive false)
    (let [list (. (store) :records)]
      (for [index (length list) 1 -1]
        (when (= (. list index) record) (table.remove list index)))))
  record)

(fn remove-all [kind]
  "Entfernt alle Bereiche (einer Art, sonst alle); liefert die Zahl."
  (var removed 0)
  (for [index (length (. (store) :records)) 1 -1]
    (let [record (. (. (store) :records) index)]
      (when (or (= kind nil) (= record.kind kind))
        (remove record)
        (set removed (+ removed 1)))))
  removed)

;;; Quelle und gemeinsame Auswahl

(fn publish [path revision read]
  "Meldet Quelle (Dokumentpfad), Stand (Zahl, etwa Sitzungsrevision) und die gemeinsame Auswahl an alle Bereiche.
  Meldet nur bei Änderung und legt je Schritt keine Tabelle an; read liest eine Quelle (Pfad → Text oder nil).
  Liefert true, wenn gemeldet wurde."
  (let [s (store)]
    (if (and (= path s.notified-path) (= revision s.notified-revision)
             (= s.selection s.notified-selection))
        false
        (do
          (set s.notified-path path)
          (set s.notified-revision revision)
          (set s.notified-selection s.selection)
          ;; Ein Bereich, der die Auswahl während der Meldung setzt, wirkt auf die nächste Meldung; alle hören
          ;; denselben Stand.
          (let [selection s.selection
                parsed s.selection-parsed
                reason s.selection-reason]
            (each [_ record (ipairs s.records)]
              (when record.alive
                (let [definition (definition-of record.kind)]
                  (when (and definition definition.select)
                    (definition.select record selection parsed reason path read))))))
          true))))

{:register register :find-definition find-definition :create create :update update :step step
 :resize resize :focus focus :remove remove :remove-all remove-all
 :alive? alive? :records records :count count :find find :reset reset :stale stale
 :parse-selection parse-selection :format-selection format-selection :set-selection set-selection
 :selection selection :selection-parsed selection-parsed :selection-reason selection-reason
 :selection-fragment selection-fragment :selection-revision selection-revision :publish publish
 :spans spans}
