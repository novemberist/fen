;; Dokumente: Text mit Schema, geändert nur über Befehle, mit Rückgängig und Wiederholen.
;;
;;   (local documents (require :documents))
;;   (require :scene_document)                           ; meldet das Format :scene an
;;   (let [doc (documents.open-file :scene "scenes/yard.scene")]
;;     (documents.run doc {:do :set-field :entity "kiste" :component :transform :field :position :value [1 0 2]})
;;     (documents.undo doc)                              ; der Text ist wieder der der Datei, Byte für Byte
;;     (documents.redo doc)
;;     (documents.save doc))                             ; schreibt den Text zurück, wenn die Datei sich nicht geändert hat
;;
;; Ein Dokument ist ein gelesener Text in der Form seines Formats (für Szenen das Dokument von scene_text.fnl), dazu
;; ein Änderungszähler revision, je Einheit (für Szenen: je Entity, an ihrer Kennung) changed-at, die Geschichte für
;; Rückgängig und Wiederholen und ein Protokoll der Befehle als Text. Text bleibt die Quelle: Das Dokument hält den
;; ganzen Text mit Kommentaren und Formatierung, ein Befehl ändert nur die Zeilen, die er betrifft, und Rückgängig stellt
;; die Daten über das Journal (journal.fnl) genau wieder her. Gelesen wird nur mit revision und changed-at (Zahlen;
;; keine Rückrufe, keine Tabellen je Schritt).
;;
;; Befehle sind schlichte Tabellen, {:do Name …}; die Felder nennt das Format. Ausgeführt sind sie die einzigen Wege,
;; ein Dokument zu ändern: ausführen (run), in einer offenen Gruppe ersetzen (replace, für das Ziehen mit der Maus),
;; zurücknehmen und wiederholen. Mehrere Befehle zwischen begin-group und end-group sind ein Schritt der Geschichte;
;; cancel-group nimmt die offene Gruppe ganz zurück.
;;
;; Ein Format ist eine Tabelle, angemeldet mit register-format unter einem Namen:
;;   :read (fn [text name] daten | nil ursache)   :write (fn [daten] text)
;;   :commands {name (fn [daten befehl] einheiten | nil grund)}   ; einheiten: Liste der geänderten Einheiten (Texte)
;;   :describe (fn [befehl] text)                 ; eine Zeile für das Protokoll
;;   :slot (fn [befehl] text | nil)               ; Befehle mit gleichem slot ersetzen einander in einer Gruppe
;; Ein Befehl darf seine Tabelle ergänzen (etwa um den alten Wert, :old); wiederholt wird er mit derselben Tabelle.
;;
;; Offene Dokumente liegen in _G.__engine-documents und überleben F5 (die Formate meldet ihr Modul beim Laden neu an).
;; Weltleeren lässt sie stehen: Ein Dokument ist Stand des Editors, nicht der Welt. Ohne Engine lauffähig.
;;
;; Drei kleine Wege: save liefert als dritten Wert :conflict, wenn die Datei sich fremd geändert hat;
;; attach nimmt ein abgemeldetes Dokument wieder auf; rehang hängt es an eine andere Datei (Speichern unter) und
;; setzt dabei Name, Datei und gespeicherten Stand. Die Sitzung des Editors benutzt sie.
(local atomic (require :atomic_write))
(local journal (require :journal))
(local {: sorted-keys} (require :keys))

(local registry (or (rawget _G :__engine-documents)
                    (let [fresh {:open {} :formats {}}]
                      (rawset _G :__engine-documents fresh)
                      fresh)))

;; Höchstens so viele Schritte merkt sich die Geschichte (die ältesten fallen weg).
(local history-limit 200)
;; Höchstens so viele Zeilen hält das Protokoll der Befehle (die ältesten fallen weg).
(local log-limit 1000)

;; Nach F5 bleiben die offenen Dokumente erhalten, stammen aber aus dem alten Modul: Ihnen fehlt das neue Feld
;; trimmed, und sie tragen die Grenze der Geschichte, die beim Anlegen galt. Beim Laden auf den
;; jetzigen Stand bringen; überzählige Schritte fallen dabei weg wie in push.
(each [_ doc (pairs registry.open)]
  (set doc.trimmed (or doc.trimmed 0))
  (set doc.limit history-limit)
  (while (> (length doc.history) doc.limit)
    (set doc.trimmed (. (table.remove doc.history 1) :id))))

(fn register-format [name format]
  "Meldet ein Format an (oder neu, nach F5). Liefert format."
  (tset registry.formats name format)
  format)

(fn format-of [doc]
  (or (. registry.formats doc.format) (error (.. "Dokument " doc.name ": Format " (tostring doc.format) " ist nicht angemeldet"))))

(fn note [doc text]
  (table.insert doc.log (.. doc.revision " " text))
  (when (> (length doc.log) log-limit) (table.remove doc.log 1)))

;; --- Ausgangswerte je Feld ---
;;
;; „Verändert“ heißt: Der Wert ist ein anderer als beim Öffnen bzw. letzten Speichern. Dafür merkt sich ein
;; Dokument beim ersten Befehl auf ein Feld dessen Wert *davor*; Felder ohne Eintrag gleichen noch dem Ausgangswert.
;; Ein Format nennt über die freiwillige Funktion :affected-fields die Felder eines Befehls (Daten und Befehl →
;; Liste {:unit :component :field}); ohne sie merkt es sich nichts. Der Speicher wächst nur um Felder, die
;; tatsächlich geändert wurden, und wird beim Speichern geleert.
(local no-value {})

(fn baseline-key [unit component field occurrence]
  "Schlüssel des Ausgangswerts; das Vorkommen trennt mehrfache Exemplare derselben Art, ohne es fehlt der
  vierte Teil."
  (.. (tostring unit) "\0" (tostring component) "\0" (tostring field)
      (if occurrence (.. "\0" (tostring occurrence)) "")))

(fn copy-value [value]
  "Kopie eines Werts, damit ein späterer Befehl den gemerkten Ausgangswert nicht mitändert (Vektoren, Farben)."
  (if (= (type value) :table)
      (let [copy []]
        (each [_ item (ipairs value)] (table.insert copy item))
        copy)
      value))

(fn baseline-store [doc]
  (when (not doc.baseline)
    (set doc.baseline {})
    (set doc.baseline-seen {}))
  doc)

(fn reset-baseline [doc]
  "Neuer Ausgangspunkt: alles gilt wieder als unverändert (Öffnen, Speichern)."
  (set doc.baseline {})
  (set doc.baseline-seen {})
  doc)

(fn capture-baseline [doc format command]
  "Merkt vor einem Befehl die Werte der Felder, die er ändert, sofern sie seit dem letzten Speichern noch nicht
  gemerkt sind."
  (when format.affected-fields
    (baseline-store doc)
    (let [fields (format.affected-fields doc.data command)]
      (each [_ spec (ipairs (or fields []))]
        (let [key (baseline-key spec.unit spec.component spec.field spec.occurrence)]
          (when (not (. doc.baseline-seen key))
            (tset doc.baseline-seen key true)
            (let [value (when format.value
                          (format.value doc.data spec.unit spec.component spec.field spec.occurrence))]
              ;; Den Platzhalter selbst ablegen (nicht kopieren), sonst wäre „gab es nicht“ von einem leeren
              ;; Wert nicht zu unterscheiden.
              (tset doc.baseline key (if (= value nil) no-value (copy-value value))))))))))

(fn baseline-value [doc unit component field occurrence]
  "Der Wert des Felds beim Öffnen bzw. letzten Speichern. Ohne gemerkten Wert ist es der jetzige: Das Feld hat sich
  seither nicht geändert. nil nur, wenn das Format keine Werte liest. occurrence trennt mehrfache Exemplare derselben
  Art."
  (baseline-store doc)
  (let [format (format-of doc)
        key (baseline-key unit component field occurrence)]
    (if (. doc.baseline-seen key)
        (let [value (. doc.baseline key)] (if (= value no-value) nil value))
        (when format.value (format.value doc.data unit component field occurrence)))))

(fn make [format-name data name text]
  {:format format-name : data : name :revision 0 :changed {} :history [] :future [] :group nil :depth 0 :log []
   ;; at: Kennung des zuletzt ausgeführten Schritts (0: Anfang). trimmed: Kennung des zuletzt aus der Geschichte
   ;; gefallenen Schritts; der Stand danach ist der älteste, der sich noch herstellen lässt (siehe undo, dirty?).
   :at 0 :trimmed 0 :saved-at 0 :next 0 :disk text :file nil :limit history-limit
   ;; Ausgangswerte für „verändert“ (Inspektor): der Wert beim Öffnen bzw. letzten Speichern. Gemerkt wird
   ;; nur, was sich seither geändert hat; alles andere gleicht dem jetzigen Wert. Siehe baseline-value.
   :baseline {} :baseline-seen {}})

(fn open [format-name text name]
  "Ein Dokument aus einem Text (nicht angemeldet, nicht mit einer Datei verbunden). nil und die Ursache, wenn das
  Format den Text nicht liest."
  (let [format (. registry.formats format-name)]
    (if (not format) (values nil (.. "Format " (tostring format-name) " ist nicht angemeldet"))
        (let [(data cause) (format.read text name)]
          (if (not data) (values nil cause)
              (make format-name data name text))))))

;; --- Kopie ---

(fn copy-table [value seen]
  "Kopie samt allen Tabellen darin; was im Original dieselbe Tabelle ist, ist es auch in der Kopie."
  (if (not= (type value) :table) value
      (or (. seen value)
          (let [fresh {}]
            (tset seen value fresh)
            (each [key item (values next value)]
              (rawset fresh (copy-table key seen) (copy-table item seen)))
            (let [meta (getmetatable value)]
              (when (not= meta (debug.getmetatable value))
                (error "documents.copy: Eine Tabelle mit geschützter Metatabelle (__metatable) lässt sich nicht kopieren" 0))
              (setmetatable fresh meta))))))

(fn copy-state [doc seen]
  (let [fresh (make doc.format (copy-table doc.data seen) doc.name doc.disk)]
    (each [_ key (ipairs [:revision :saved-revision :at :saved-at :next :limit :generation :read-only-reason])]
      (tset fresh key (. doc key)))
    ;; Ohne Geschichte ist der jetzige Stand der älteste, der sich noch herstellen lässt.
    (set fresh.trimmed doc.at)
    (each [_ key (ipairs [:changed :baseline :baseline-seen])]
      (tset fresh key (copy-table (or (. doc key) {}) {no-value no-value})))
    fresh))

(fn copy [doc]
  "Der jetzige Stand eines Dokuments als eigenes: Daten samt Merkern, Marken, Zähler, Ausgangswerte, Schreibschutz.
  Befehle an der Kopie gehen aus wie am Original und lassen es unberührt; keine Tabelle gehört beiden, außer den
  Metatabellen: Sie bleiben dieselben und gelten als unveränderlich; eine geschützte (__metatable) ist ein Fehler, weil
  die Kopie ohne sie anders ausginge. Nicht angemeldet,
  ohne Datei, Geschichte, offene Gruppe und Protokoll. Aus dem Speicher, nicht aus dem Text: Der Text trägt die Merker
  nicht, und der Leser hat Grenzen, die beim Ändern nicht gelten."
  (copy-state doc {}))

(fn copy-step [doc stack]
  "Kopiert denselben Zustand wie copy, dazu den obersten Schritt von history oder future für die Verlaufsprobe.
  Daten, Befehle und Journale benutzen dieselbe Zuordnung von Tabellen. Wiederholen braucht nur die Befehle."
  (let [seen {journal.none journal.none}
        fresh (copy-state doc seen)
        steps (. doc stack)
        n (length steps)
        step (. steps n)]
    (when step
      (if (= stack :future)
          (table.insert fresh.future {:id step.id :label step.label :commands (copy-table step.commands seen)})
          (do (table.insert fresh.history (copy-table step seen))
              (set fresh.trimmed (or (?. steps (- n 1) :id) doc.trimmed 0)))))
    fresh))

(fn read-file [file]
  (let [handle (io.open file "rb")]
    (when handle
      (let [text (handle:read "*a")]
        (handle:close)
        text))))

(fn open-file [format-name path resolve]
  "Das Dokument zur Datei path: schon offen dasselbe, sonst gelesen und angemeldet (bis close). resolve (freiwillig)
  macht aus path den Pfad im Dateisystem (in der Engine engine.asset-file). nil und die Ursache, wenn die Datei sich
  nicht lesen lässt."
  (let [already (. registry.open path)]
    ;; Schon offen: dasselbe Dokument, aber nur im verlangten Format; ein Szenendokument als Text hätte Daten
    ;; einer anderen Gestalt.
    (if (and already (not= already.format format-name))
        (values nil (.. path ": ist schon als " (tostring already.format) " offen, nicht als " (tostring format-name)))
        already already
        (let [file (or (and resolve (resolve path)) path)
              text (read-file file)]
          (if (not text) (values nil (.. path ": lässt sich nicht öffnen"))
              (let [(doc cause) (open format-name text path)]
                (if (not doc) (values nil cause)
                    (do
                      (set doc.file file)
                      (tset registry.open path doc)
                      doc))))))))

(fn document-at [path]
  "Das offene Dokument zur Datei path, sonst nil."
  (. registry.open path))

(fn open-paths []
  "Die Pfade der offenen Dokumente, sortiert (legt eine Liste an)."
  (sorted-keys registry.open))

(fn close [doc]
  "Meldet das Dokument ab (Ungespeichertes geht verloren)."
  (when (= (. registry.open doc.name) doc) (tset registry.open doc.name nil)))

(fn attach [doc]
  "Nimmt ein abgemeldetes Dokument wieder unter seinem Namen auf (etwa nach dem Neuladen oder Schließen mit
  Stufen in einer Aktionsliste). Liefert doc."
  (tset registry.open doc.name doc)
  doc)

(fn empty-data? [doc]
  "Ob das Format sagt, dass der Stand nichts trägt (:empty?); dann gehört keine Datei auf die Platte."
  (let [format (. registry.formats doc.format)]
    (and format format.empty? (format.empty? doc.data) true)))

(fn rehang [doc path file written]
  "Hängt ein Dokument an eine andere Datei (Speichern unter): Name, Datei und Registry. written ist der eben
  geschriebene Text; damit gilt der Stand als gespeichert. Ist path schon von einem anderen Dokument belegt,
  geschieht nichts und es kommt nil und der Grund."
  (let [other (. registry.open path)]
    (if (and other (not= other doc)) (values nil (.. path ": ist schon offen"))
        (do
          (when (= (. registry.open doc.name) doc) (tset registry.open doc.name nil))
          (set doc.name path)
          (set doc.file file)
          (when written
            ;; Ein Stand ohne Inhalt (:empty?) steht nicht auf der Platte (save legt keine Datei an).
            (set doc.disk (if (empty-data? doc) nil written))
            (set doc.saved-at doc.at)
            (set doc.saved-revision doc.revision)
            (reset-baseline doc))
          (tset registry.open path doc)
          doc))))

(fn touch [doc units]
  "Ein Schritt am Dokument: revision zählt weiter, jede Einheit bekommt sie als changed-at."
  (set doc.revision (+ doc.revision 1))
  (each [_ unit (ipairs units)] (tset doc.changed unit doc.revision)))

(fn execute [doc command]
  "Führt einen Befehl mit Aufzeichnung aus: das Journal und die Einheiten, oder nil und der Grund (dann ist nichts
  geändert, auch wenn der Befehl abbrach)."
  (let [format (format-of doc)
        action (. format.commands (tostring command.do))]
    (if doc.read-only-reason (values nil doc.read-only-reason)
        (not action) (values nil (.. "unbekannter Befehl " (tostring command.do)))
        (do
          ;; Vor dem Befehl den Ausgangswert der betroffenen Felder merken (nur beim ersten Mal seit Speichern).
          (capture-baseline doc format command)
          (let [(ok changes units reason) (pcall journal.record action doc.data command)]
            (if (not ok) (values nil (.. "Befehl " command.do " brach ab: " (tostring changes)))
                (not units) (do (journal.revert changes) (values nil (or reason (.. command.do ": abgelehnt"))))
                (values changes units)))))))

(fn merge-units [into units]
  (each [_ unit (ipairs units)]
    (when (not (. into.seen unit))
      (tset into.seen unit true)
      (table.insert into.units unit))))

(fn new-entry [doc label]
  (set doc.next (+ doc.next 1))
  {:id doc.next : label :commands [] :journals [] :slots [] :units [] :seen {}})

(fn push [doc entry]
  "Legt einen fertigen Schritt in die Geschichte; Wiederholbares verfällt. Fällt der älteste Schritt heraus, merkt
  sich das Dokument seine Kennung (trimmed): Der Stand danach ist der älteste, der sich noch herstellen lässt."
  (table.insert doc.history entry)
  (set doc.future [])
  (when (> (length doc.history) doc.limit)
    (set doc.trimmed (. (table.remove doc.history 1) :id)))
  (set doc.at entry.id))

(fn describe [doc command]
  "Eine Zeile zu einem Befehl nach dem Format des Dokuments (etwa set-field kiste transform.position=1,0,2)."
  (let [format (format-of doc)]
    (if format.describe (format.describe command) (tostring command.do))))

(fn add-to [doc entry command changes units]
  (table.insert entry.commands command)
  (table.insert entry.journals changes)
  (table.insert entry.slots (let [format (format-of doc)] (or (and format.slot (format.slot command)) false)))
  (merge-units entry units))

(fn run [doc command]
  "Führt einen Befehl aus. In einer offenen Gruppe gehört er zu ihr, sonst ist er ein Schritt der Geschichte. Liefert
  die Liste der geänderten Einheiten oder nil und den Grund (dann ist nichts geändert)."
  (let [(changes units) (execute doc command)]
    (if (not changes) (values nil units)
        (do
          (touch doc units)
          (note doc (describe doc command))
          (if doc.group (add-to doc doc.group command changes units)
              (let [entry (new-entry doc nil)]
                (add-to doc entry command changes units)
                (push doc entry)))
          units))))

(fn begin-group [doc label generic]
  "Öffnet eine Gruppe: Alle Befehle bis end-group sind ein Schritt (ein Rückgängig). Geschachtelt zählt nur die
  äußere. generic true: Der Name sagt nichts über die Beschreibung des Befehls hinaus (etwa „Wert ändern“ um das
  Schreiben eines Felds); hat die Gruppe nur einen Befehl, nennt die Geschichte dann allein diesen
  (editor_session.record)."
  (set doc.depth (+ doc.depth 1))
  (when (not doc.group)
    (set doc.group (new-entry doc label))
    (when generic (set doc.group.generic true)))
  true)

(fn end-group [doc]
  "Schließt die Gruppe (die äußere: legt sie in die Geschichte, wenn sie etwas geändert hat)."
  (if (= doc.depth 0) (values nil "keine Gruppe offen")
      (do
        (set doc.depth (- doc.depth 1))
        (when (= doc.depth 0)
          (let [group doc.group]
            (set doc.group nil)
            (when (> (length group.commands) 0)
              (push doc group)
              (note doc (.. "Gruppe " (or group.label "") " geschlossen: " (length group.commands) " Befehle")))))
        true)))

(fn group-changed? [doc]
  "Ob die offene Gruppe das Dokument zusammen geändert hat (journal.net-change?); ohne Gruppe nil."
  (let [group doc.group]
    (and group (> (length group.commands) 0) (journal.net-change? group.journals))))

(fn revert-entry [doc entry from]
  "Nimmt die Journale eines Schritts ab der Stelle from bis zum Ende zurück, in umgekehrter Folge."
  (for [index (length entry.journals) (or from 1) -1]
    (journal.revert (. entry.journals index))))

(fn cancel-group [doc]
  "Nimmt die offene Gruppe ganz zurück (Abbruch eines Zugs): Das Dokument ist wieder wie vor begin-group."
  (if (not doc.group) (values nil "keine Gruppe offen")
      (let [group doc.group]
        (set doc.group nil)
        (set doc.depth 0)
        (revert-entry doc group)
        (when (> (length group.units) 0)
          (touch doc group.units)
          (note doc (.. "Gruppe " (or group.label "") " abgebrochen")))
        true)))

(fn replay [doc entry commands]
  "Führt commands der Reihe nach in den Schritt entry aus; scheitert einer, ist alles davon zurückgenommen."
  (var failed nil)
  (let [start (+ (length entry.journals) 1)]
    (each [_ command (ipairs commands) &until failed]
      (let [(changes units) (execute doc command)]
        (if changes (add-to doc entry command changes units) (set failed units))))
    (when failed
      (revert-entry doc entry start)
      (for [_ (length entry.journals) start -1]
        (table.remove entry.journals)
        (table.remove entry.commands)
        (table.remove entry.slots)))
    failed))

(fn replace [doc command]
  "Wie run; in einer offenen Gruppe ersetzt der Befehl aber den letzten mit demselben slot (Ziehen: je Schritt ein
  neuer Ort, in der Gruppe bleibt einer je Objekt). Die Befehle dahinter laufen danach neu; geht einer davon am neuen
  Stand nicht, ist das Ersetzen abgelehnt (nil und Grund) und alles steht wie zuvor."
  (let [format (format-of doc)
        slot (and doc.group format.slot (format.slot command))
        group doc.group]
    (var found nil)
    (when slot
      (for [index (length group.slots) 1 -1]
        (when (and (not found) (= (. group.slots index) slot)) (set found index))))
    (if (not found) (run doc command)
        (let [later []
              old (. group.commands found)]
          (for [index (+ found 1) (length group.commands)] (table.insert later (. group.commands index)))
          (revert-entry doc group found)
          (for [_ (length group.commands) found -1]
            (table.remove group.commands)
            (table.remove group.journals)
            (table.remove group.slots))
          (let [(changes units) (execute doc command)]
            (if (not changes)
                ;; Der neue Befehl geht nicht: der alte und die dahinter wie zuvor.
                (do (replay doc group [old (unpack later)]) (values nil units))
                (do
                  (add-to doc group command changes units)
                  (let [failed (replay doc group later)]
                    (if failed
                        ;; Die Befehle dahinter gehen am neuen Stand nicht: den neuen Befehl zurücknehmen, den alten
                        ;; und die dahinter wie zuvor ausführen und das Ersetzen ablehnen. Sonst verschwänden sie
                        ;; unbemerkt, während der Aufrufer Erfolg gemeldet bekäme.
                        (do
                          (revert-entry doc group (length group.journals))
                          (table.remove group.commands)
                          (table.remove group.journals)
                          (table.remove group.slots)
                          (replay doc group [old (unpack later)])
                          (values nil (.. "Ersetzen geht nicht: " (tostring failed))))
                        (do
                          (touch doc units)
                          (note doc (describe doc command))
                          units))))))))))

(fn undo [doc]
  "Nimmt den letzten Schritt zurück. Liefert seine Einheiten oder nil und den Grund."
  (if doc.group (values nil "erst die offene Gruppe schließen oder abbrechen")
      (= (length doc.history) 0) (values nil "nichts zurückzunehmen")
      (let [entry (table.remove doc.history)
            format (format-of doc)]
        ;; Vor dem Zurücknehmen den Ausgangswert der betroffenen Felder merken, falls noch nicht
        ;; geschehen (gespeichert nach dem Schritt: dann ist der jetzige Wert der gespeicherte). Sonst zeigte ein
        ;; Feld nach Speichern und Rückgängig „unverändert“, obwohl es vom gespeicherten Stand abweicht.
        (each [_ command (ipairs entry.commands)] (capture-baseline doc format command))
        (revert-entry doc entry)
        (table.insert doc.future entry)
        ;; Ist die Geschichte leer, bleibt der Stand nach dem zuletzt herausgefallenen Schritt (trimmed), nicht der
        ;; Anfang: Sonst gälte ein Dokument nach 200 Schritten und Rückgängig als gespeichert (at = saved-at = 0),
        ;; obwohl die gestrichenen Schritte noch in ihm stehen.
        (let [before (. doc.history (length doc.history))]
          (set doc.at (if before before.id (or doc.trimmed 0))))
        (touch doc entry.units)
        (note doc (.. "Rückgängig: " (if entry.label (.. "Gruppe " entry.label) (describe doc (. entry.commands 1)))))
        entry.units)))

(fn redo [doc]
  "Führt den zuletzt zurückgenommenen Schritt wieder aus. Liefert seine Einheiten oder nil und den Grund."
  (if doc.group (values nil "erst die offene Gruppe schließen oder abbrechen")
      (= (length doc.future) 0) (values nil "nichts zu wiederholen")
      (let [entry (. doc.future (length doc.future))
            commands entry.commands
            fresh {:id entry.id :label entry.label :commands [] :journals [] :slots [] :units [] :seen {}}
            failed (replay doc fresh commands)]
        (if failed (values nil (.. "Wiederholen geht nicht: " failed))
            (do
              (table.remove doc.future)
              (table.insert doc.history fresh)
              (set doc.at fresh.id)
              (touch doc fresh.units)
              (note doc (.. "Wiederholen: " (if fresh.label (.. "Gruppe " fresh.label) (describe doc (. commands 1)))))
              fresh.units)))))

(fn text [doc]
  "Der Text des Dokuments, wie er gespeichert würde."
  ((. (format-of doc) :write) doc.data))

(fn dirty? [doc]
  "Ob das Dokument anders ist als zuletzt gelesen oder gespeichert (nach Geschichte, nicht nach Text)."
  (or (not= doc.at doc.saved-at) (not= doc.group nil)))

;; Für write-file: das Ziel einer Verknüpfung und die Rechte der alten Datei. Das Umbenennen ersetzte sonst die
;; Verknüpfung durch eine Datei und nähme einer ausführbaren Datei ihr Recht; die Nebendatei trägt einen eigenen
;; Namen und entsteht ausschließlich (atomic_write.fnl).
(fn write-file [file text]
  "Ersetzt den Inhalt der Datei: erst in eine eigene Nebendatei, nach geprüftem Schreiben und Schließen umbenannt.
  Scheitert das Schreiben (volle Platte: ENOSPC, Grenze der Dateigröße: EFBIG) oder das Setzen der Rechte, bleibt die
  alte Datei stehen. Eine Verknüpfung bleibt eine (auch eine hängende: geschrieben wird an ihr Ziel), die Rechte der
  alten Datei bleiben, eine nur lesbare Datei wird abgelehnt wie beim Schreiben in die Datei selbst. Liefert true
  oder nil und den Grund."
  (atomic.write-file file text {:follow-links true :keep-mode true}))

(fn save [doc path force]
  "Schreibt den Text nach path (Vorgabe: die Datei, aus der das Dokument kam). Hat sich die Datei seit dem Lesen oder
  letzten Speichern auf der Platte geändert (von Hand, ein anderes Werkzeug), lehnt es ab, außer mit force: Text bleibt
  die Quelle, nichts wird stillschweigend überschrieben. Bei offener Gruppe lehnt es ebenfalls ab: Der Zwischenstand
  eines Zugs gehörte sonst der Datei, und nach dem Abbruch gälte das Dokument als gespeichert. Liefert true oder nil und
  den Grund."
  (let [file (or path doc.file doc.name)
        own (or (= path nil) (= path doc.file))
        current (read-file file)]
    (if doc.group
        (values nil (.. doc.name ": erst die offene Gruppe schließen oder abbrechen"))
        (and own (not force) current (not= current doc.disk))
        (values nil (.. doc.name ": die Datei hat sich seit dem Lesen geändert (nicht gespeichert)") :conflict)
        (let [written (text doc)
              format (format-of doc)
              ;; Ein Format kann sagen, dass ein Stand nichts trägt (:empty?, etwa eine Materialdatei ohne Abweichung):
              ;; Dann steht keine Datei auf der Platte; eine vorhandene wird entfernt, keine angelegt. Das gilt auch
              ;; für Speichern unter (sonst entstünde dort eine leere Datei, die das nächste
              ;; Speichern kommentarlos entfernte).
              gone (empty-data? doc)
              ;; Eine Verknüpfung bleibt: entfernt wird ihr Ziel, wie write-file an ihr Ziel schreibt.
              (target target-reason) (if (and gone current) (atomic.final-target file) (values file nil))
              (ok reason warning) (if gone
                                      (if (not current) true
                                          (not target) (values nil (.. file ": " (tostring target-reason)))
                                          (let [(removed cause) (os.remove target)]
                                            (if removed true (values nil (tostring cause)))))
                                      (write-file file written))]
          (if (not ok)
              (values nil reason)
              (do
                (when own
                  (set doc.disk (if gone nil written))
                  (set doc.saved-at doc.at)
                  (set doc.saved-revision doc.revision)
                  ;; Nach dem Speichern ist der jetzige Stand der Ausgangswert für „verändert“.
                  (reset-baseline doc))
                (note doc (.. (if gone "ohne Inhalt, Datei entfernt: " "gespeichert: ") file))
                ;; Gespeichert, nur der Ordner nicht gesichert (fsync): Erfolg mit Warnung.
                (when warning (note doc (.. "Warnung: " warning)))
                (values true nil warning)))))))

(fn mark-saved [doc written warning]
  "Ein Aufrufer hat den Text des Dokuments selbst veröffentlicht (atomic_write.prepare/publish, nach den
  Bildern): Diskstand, Speicherstand und Ausgangswerte wie nach save. Nur bei geschlossener Gruppe."
  (if doc.group (values nil (.. doc.name ": erst die offene Gruppe schließen"))
      (do (set doc.disk written)
          (set doc.saved-at doc.at)
          (set doc.saved-revision doc.revision)
          (reset-baseline doc)
          (when warning (note doc (.. "Warnung: " warning)))
          true)))

(fn revision [doc]
  "Der Änderungszähler: wächst mit jedem Befehl, Rückgängig, Wiederholen und Abbruch einer Gruppe."
  doc.revision)

(fn changed-at [doc unit]
  "Der Stand (revision), an dem sich die Einheit zuletzt geändert hat; 0, wenn nie."
  (or (. doc.changed unit) 0))

(fn changed-since [doc since]
  "Die Einheiten, die sich nach dem Stand since geändert haben, sortiert (legt eine Liste an: nicht je Schritt)."
  (let [found []]
    (each [unit at (pairs doc.changed)]
      (when (> at since) (table.insert found unit)))
    (table.sort found)
    found))

(fn value-at [doc unit component field occurrence]
  "Der gelesene Wert eines Felds einer Einheit, über die freiwillige Funktion :value des Formats (für Szenen:
  scene_document). occurrence wählt bei mehreren Exemplaren derselben Art das Vorkommen. nil, wenn das Format sie nicht
  hat oder es das Feld nicht gibt. Gedacht für die Bindung an Oberflächen, die damit ohne Rückruf und ohne Tabelle
  je Schritt liest."
  (let [format (format-of doc)]
    (when format.value (format.value doc.data unit component field occurrence))))

(fn log-text [doc]
  "Das Protokoll der Befehle als Text, eine Zeile je Schritt (mit dem Stand davor)."
  (table.concat doc.log "\n"))

{: mark-saved : register-format : open : copy : copy-step : open-file : document-at : open-paths : close : attach : rehang : run : replace
 : begin-group : end-group : cancel-group : undo : redo : text : write-file : save : dirty? : revision : changed-at
 : changed-since : value-at : baseline-value : log-text : group-changed? : describe}
