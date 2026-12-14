;; Sitzung des Editors — die eine Stelle, die Dokumente öffnet, schließt, speichert und umhängt. Darüber führt
;; sie eine editorweite Aktionsliste für Datei-, Szenen- und Einstellungsaktionen; jede Aktion nennt ein
;; Dokument und die Stufe seiner eigenen Geschichte. Textänderungen im Texteditor (`run-text` und die Verwandten)
;; leben dagegen nur in der Geschichte ihres Dokuments. Rückgängig läuft rückwärts über
;; Dokumente, Wiederholen vorwärts; die Geschichten der Dokumente selbst bleiben unverändert (documents.fnl). Dazu
;; bemerkt die Sitzung fremde Änderungen (Größe und Änderungszeit alle N Schritte): ein sauberes Dokument wird neu
;; gelesen, ein schmutziges markiert; beim Speichern gilt der Konfliktdialog.
;;
;;   (local session (require :editor_session))
;;   (local s (session.create {:resolve engine.workspace-file :info engine.file-info
;;                             :formats {".scene" :scene}}))
;;   (session.take-events s)                    ; {:kind :path :title :text} je fremder Änderung
;;   (let [entry (s.open "scenes/yard.scene")]   ; oder nil und die Ursache
;;     (s.run entry {:do :replace :from 0 :to 0 :text "…"})
;;     (s.save entry) (s.undo) (s.redo) (s.poll))
;;
;; Ohne Engine lauffähig. Keine Tabellen und keine Closures je Schritt:
;; poll zählt nur, bis die nächste Prüfung fällig ist; Pfade und Texte entstehen beim Öffnen, Speichern und für die
;; Anzeige (session.summary), nicht im laufenden Betrieb.
;;
;; Dokumentart: je Endung entscheidet die Angabe formats (etwa {".scene" :scene}); ohne Angabe öffnet die Sitzung
;; alles als :text. Eine Datei, die sich in ihrer Dokumentart nicht lesen lässt (etwa eine defekte .scene), öffnet
;; die Sitzung als :text und meldet den Grund (Rückfall).
(local documents (require :documents))
(local {: t} (require :lang))

;; Eine neu gelesene Datei bleibt so viele Schritte als „neu gelesen“ markiert (der Reiter zeigt es kurz).
(local RELOADED-STEPS 30)

(fn read-file [path]
  (let [handle (io.open path "rb")]
    (when handle
      (let [text (handle:read "*a")]
        (handle:close)
        text))))

(fn basename [path]
  (or (string.match path "([^/]+)$") path))

(fn bump [s]
  (set s.revision (+ s.revision 1)))

(fn format-for [s path]
  "Dokumentart nach der Endung; ohne Eintrag :text."
  (let [extension (string.match path "%.([%w]+)$")
        format (and extension (. s.formats (.. "." extension)))]
    (or format :text)))

;; Änderungszeiten sind ganze Sekunden: Solange eine jünger als so viele Sekunden ist (oder 0), sagt sie nichts über eine
;; zweite Fassung gleicher Länge, und poll vergleicht den Inhalt.
(local CONTENT-TRUST-SECONDS 2)

(fn settled? [stamp]
  (let [modified (or (?. stamp :modified) 0)]
    (and (> modified 0) (>= (- (os.time) modified) CONTENT-TRUST-SECONDS))))

(fn stamp-of [s path]
  "Größe und Änderungszeit einer Datei über die Angabe info; nil, wenn es sie nicht gibt."
  (when s.info
    (let [info (s.info path)]
      (when info {:size info.size :modified info.modified}))))

(fn update-stamp [s entry]
  (set entry.stamp (stamp-of s entry.path))
  (when entry.stamp (set entry.stamp.settled (settled? entry.stamp)))
  entry)

(fn content-changed? [entry]
  "Ob der Inhalt einer Datei mit gleichem Stempel ein anderer ist als der gelesene. Gelesen wird nur, wenn der Stempel beim
  letzten Vergleich noch frisch war; was sich nicht lesen lässt, gilt als gleich."
  (when (not entry.stamp.settled)
    (set entry.stamp.settled (settled? entry.stamp))
    (let [text (and entry.doc.disk (read-file (or entry.doc.file entry.path)))]
      (set entry.stamp.differs (and text (not= text entry.doc.disk)))))
  entry.stamp.differs)

(fn resolve-path [s path resolve]
  (let [resolver (or resolve s.resolve)]
    (if resolver (resolver path) path)))

(fn path-key [path]
  "Der Schlüssel eines Pfads in der Sitzung: ein relativer Pfad ohne Glieder `.` und ohne leere Glieder
  (`./materials/a.material` ist `materials/a.material`). Sonst wörtlich (absolut, kein Text). Eine Datei hat damit
  einen Eintrag, gleich unter welcher Schreibweise sie geöffnet oder gesucht wird (sonst
  verfehlte ein unter ./… geöffneter Reiter die normalisierte Suche des Materialinspektors)."
  (if (or (not= (type path) :string) (= path "") (= (path:sub 1 1) "/"))
      path
      (let [parts (icollect [part (path:gmatch "[^/]+")] (when (not= part ".") part))]
        (if (> (length parts) 0) (table.concat parts "/") path))))

(fn find-entry [s path]
  (var found nil)
  (let [key (path-key path)]
    (each [index entry (ipairs s.entries) &until found]
      (when (= (path-key entry.path) key) (set found entry))))
  found)

(fn find-doc-entry [s doc]
  (var found nil)
  (each [_ entry (ipairs s.entries) &until found]
    (when (= entry.doc doc) (set found entry)))
  found)

(fn emit [s kind entry text]
  (table.insert s.events {:kind kind :path entry.path :title entry.title :text text}))

;;; Einträge

(fn make-entry [s doc path]
  {:doc doc :path path :title (basename path) :stamp nil :missing false
   :changed false :reloaded false :reload-until 0 :group-before nil})

(fn mark-loaded [s doc]
  "Gibt dem Dokument eine Ladegeneration: Ein Neuladen ergibt wieder Revision 0, die Generation zählt weiter
  (Befund 5 des Reviews 2026-11-22: der Stand der Kette eines offenen Elternmaterials nahm nur die Revision und sah
  ein Neuladen nicht)."
  (set s.doc-generation (+ (or s.doc-generation 0) 1))
  (set doc.generation s.doc-generation)
  doc)

(fn register [s doc path]
  (let [entry (make-entry s doc path)]
    ;; Wieder offen: wer den Dokumentbestand liest (Pinsel-Nachziehen in scenes.fnl), nimmt es wieder als Quelle.
    (set doc.detached nil)
    (mark-loaded s doc)
    (update-stamp s entry)
    (table.insert s.entries entry)
    entry))

(fn position-of [s entry]
  (var position nil)
  (each [index other (ipairs s.entries) &until position]
    (when (= other entry) (set position index)))
  position)

;; Schließt offene Werkzeuge vor einem Befehl; unten gesetzt, weil es note-change braucht.
(var settle (fn [_s _kind] false))

(fn activate [s which]
  "Macht ein Dokument zum aktiven (Eintrag, Pfad oder Platz). Liefert den Eintrag oder nil. Ein versteckt geöffnetes
  Dokument (Einstellungsfenster) erscheint damit in der Reiterleiste."
  (let [entry (if (= (type which) :table) which
                  (= (type which) :string) (find-entry s which)
                  (= (type which) :number) (. s.entries which))]
    (when entry
      (set entry.hidden nil)
      (when (not= entry s.active)
        ;; Ein Wechsel zu einem anderen Dokument schließt einen offenen Farbwähler wie OK.
        (settle s :activate)
        (set s.active entry)
        (bump s))
      entry)))

(fn has-actions? [s doc]
  (var found false)
  (each [_ action (ipairs s.actions) &until found]
    (when (= action.doc doc) (set found true)))
  found)

(fn drop-actions [s doc]
  "Nimmt alle Aktionen eines Dokuments aus der Liste (etwa nach dem Neuladen von der Platte). Ein Dokument ohne
  offenen Eintrag und ohne Aktionen wird aus dem Bestand abgemeldet."
  (for [index (length s.actions) 1 -1]
    (when (= (. s.actions index :doc) doc)
      (table.remove s.actions index)
      (when (<= index s.position) (set s.position (- s.position 1)))))
  (when (not (find-doc-entry s doc))
    (documents.close doc)))

(fn move [s which target]
  "Verschiebt einen Eintrag vor den Eintrag target (nil: ans Ende); die Reiterleiste folgt der Liste. Liefert den
  Eintrag. Ein Zug am Reiter ordnet damit um, ohne die Sitzung sonst zu ändern."
  (let [entry (if (= (type which) :table) which
                  (= (type which) :string) (find-entry s which)
                  (= (type which) :number) (. s.entries which))
        position (and entry (position-of s entry))]
    (when position
      (when (not= entry target)
        (table.remove s.entries position)
        (let [at (and target (position-of s target))]
          (if at
              (table.insert s.entries at entry)
              (table.insert s.entries entry))
          (bump s))))
    entry))

(fn next-visible [s position]
  "Der Nachfolger des aktiven Eintrags nach dem Schließen: erst der nächste, dann der vorige sichtbare Eintrag.
  Versteckte Einträge (das Einstellungsfenster) werden übersprungen; sonst stünde ein Dokument vorn, das keinen
  Reiter hat, und Speichern/Schließen träfen es unsichtbar."
  (var found nil)
  (for [index position (length s.entries) &until found]
    (let [entry (. s.entries index)]
      (when (and entry (not entry.hidden)) (set found entry))))
  (when (not found)
    (for [index (- position 1) 1 -1 &until found]
      (let [entry (. s.entries index)]
        (when (not entry.hidden) (set found entry)))))
  found)

(fn detach [s entry]
  "Nimmt den Eintrag aus der sichtbaren Liste. Hat das Dokument noch Stufen in der Aktionsliste, bleibt es im
  Dokumentbestand (nicht sichtbar), sonst wird es abgemeldet. Ein so geschlossenes Dokument trägt detached: Wer den
  Bestand liest (Pinsel-Nachziehen in scenes.fnl), folgt ihm nicht mehr, sondern der Datei."
  (let [position (position-of s entry)]
    (when position
      (table.remove s.entries position)
      ;; Ein geschlossener Eintrag zählt als Begleiter eines Reiters nicht mehr (companions, tab-dirty?).
      (set entry.closed true)
      (when (= s.active entry)
        (set s.active (next-visible s position)))
      (if (has-actions? s entry.doc)
          (set entry.doc.detached true)
          (documents.close entry.doc))
      (bump s)
      true)))

;;; Speichern, Speichern unter

(fn save-writable [s entry force]
  ;; Hook je Format vor dem Schreiben (etwa um fehlende Kennungen zu vergeben); er ändert das Dokument
  ;; über einen gewöhnlichen Befehl, geschrieben wird danach der neue Stand.
  (let [hook (and s.save-hooks (. s.save-hooks entry.doc.format))]
    (when (and hook (not force)) (hook entry)))
  (when entry.doc.new
    ;; Erst Speichern legt die Datei eines neuen Dokuments an, und mit ihr den Ordner (open-new).
    (let [folder (and entry.doc.file (entry.doc.file:match "^(.*)/[^/]+$"))]
      (when folder (os.execute (.. "mkdir -p '" (folder:gsub "'" "'\\''") "'")))))
  (let [(ok reason kind) (documents.save entry.doc nil force)]
    (if ok
        (do
          (set entry.changed false)
          (set entry.missing false)
          (set entry.reloaded false)
          (update-stamp s entry)
          (bump s)
          true)
        (if (= kind :conflict)
            (values nil {:conflict true :path entry.path
                         :disk (read-file (or entry.doc.file entry.path))
                         :local (documents.text entry.doc) :reason reason})
            (values nil reason)))))

(fn note-saved [s entry]
  "Ein anderer Weg hat das Dokument geschrieben (documents.mark-saved): Stempel nachführen wie nach save, damit der
  Wächter die eigene Datei nicht neu liest."
  (set entry.changed false)
  (set entry.missing false)
  (set entry.reloaded false)
  (update-stamp s entry)
  (bump s)
  true)

(fn save [s entry force]
  "Schreibt das Dokument. Weicht die Datei auf der Platte ab, kommt nil und eine Konflikttabelle
  {:conflict true :path :disk :local :reason}. Ein nur lesbarer Eintrag (`entry.read-only`, N5: Handbuchseiten) wird
  nie geschrieben."
  (if entry.read-only
      (values nil (t :ed.session.read_only {:path entry.path}))
      (save-writable s entry force)))

(fn save-as [s entry path force prepare]
  "Schreibt den Stand in eine andere Datei und hängt das Dokument dort an; die Geschichte bleibt. Eine vorhandene
  Datei mit anderem Inhalt wird nur mit force überschrieben (sonst {:exists true}). prepare kann nach der
  Vorprüfung den Zielordner anlegen und liefert true oder nil und den Grund."
  (if (or (not= (type path) :string) (= path ""))
      (values nil (t :ed.session.path_missing))
      (let [(file cause) (resolve-path s path)]
        (if (not file) (values nil cause)
            (let [other (documents.document-at path)]
              (if (and other (not= other entry.doc))
                  (values nil (t :ed.session.already_open {:path path}))
                  (let [text (documents.text entry.doc)
                        existing (read-file file)]
                    (if (and existing (not force) (not= existing text))
                        (values nil {:exists true :path path :file file})
                        (let [guard (?. s :guards entry.doc.format)
                              problem (and guard (not entry.doc.group) (not= (path-key entry.path) (path-key path))
                                           (guard :save-as [{: path :from (and existing path) :document entry.doc.data}
                                                            {:path entry.path :from entry.path :disk entry.path}]))
                              (ready cause) (if problem (values nil problem) prepare (prepare) true)
                              (ok reason) (if ready (documents.save entry.doc file) (values nil cause))]
                          (if (not ok) (values nil reason)
                              (let [(moved move-cause) (documents.rehang entry.doc path file text)]
                                (if (not moved) (values nil move-cause)
                                    (do
                                      (set entry.path path)
                                      (set entry.title (basename path))
                                      (set entry.changed false)
                                      (set entry.missing false)
                                      (set entry.reloaded false)
                                      (update-stamp s entry)
                                      (bump s)
                                      true)))))))))))))

;;; Öffnen und Schließen

(fn read-fresh [s doc path]
  "Meldet das alte Dokument ab und liest die Datei neu. Scheitert das Lesen, hängt das alte Dokument wieder im
  Bestand und es kommt nil und die Ursache."
  (let [format (or doc.format (format-for s path))]
    (documents.close doc)
    (let [(fresh cause) (documents.open-file format path s.resolve)]
      (if fresh fresh
          (do (documents.attach doc) (values nil cause))))))

(fn settle-new [s entry opts]
  "Neuer Eintrag nach den Wünschen des Aufrufers: Vorgabe aktiv und sichtbar. options: :activate false lässt den
  aktiven Reiter stehen, :hidden true nimmt den Eintrag aus der Reiterleiste, bis ihn activate zeigt (so öffnet
  das Einstellungsfenster öffnet die Projektdatei ohne Reiterwechsel)."
  (when (. (or opts {}) :hidden) (set entry.hidden true))
  (when (not= (. (or opts {}) :activate) false) (activate s entry))
  entry)

(fn open-fresh [s path format resolve opts]
  "Öffnet die Datei. Lässt sie sich in der Dokumentart ihrer Endung nicht lesen (etwa eine defekte `.scene`), öffnet
  die Sitzung sie als `:text` und liefert den Grund der ersten Deutung als zweiten Wert neben dem Eintrag: Eine
  unlesbare Szenendatei bleibt so bearbeitbar, statt gar nicht aufzugehen."
  (let [(file cause) (resolve-path s path resolve)]
    (if (not file) (values nil cause)
        (let [wanted (or format (format-for s path))
              (doc read-cause) (documents.open-file wanted path (or resolve s.resolve))]
          (if doc
              (settle-new s (register s doc path) opts)
              (if (not= wanted :text)
                  (let [(fallback _fallback-cause) (documents.open-file :text path (or resolve s.resolve))]
                    (if fallback
                        (let [entry (register s fallback path)]
                          (values (settle-new s entry opts) read-cause))
                        (values nil read-cause)))
                  (values nil read-cause)))))))

(fn open [s path format resolve opts]
  "Öffnet eine Datei als Dokument (oder macht ein offenes zum aktiven). Liefert den Eintrag oder nil und die Ursache;
  beim Rückfall auf :text kommt der Grund der ersten Deutung als zweiter Wert neben dem Eintrag.
  resolve (freiwillig) löst den Pfad für diesen Aufruf auf, etwa für eine Quelle außerhalb des Projekts (etwa der
  Sprung aus der Fokusansicht über engine.asset-file); die Pfadprüfung bleibt die der Sitzung.
  opts (freiwillig): :activate false und :hidden true öffnen ohne Reiterwechsel (siehe settle-new); ein schon
  offenes Dokument bleibt dabei, wie es ist."
  (if (or (not= (type path) :string) (= path ""))
      (values nil (t :ed.session.empty_path))
      (let [path (path-key path)
            found (find-entry s path)
            wanted (. (or opts {}) :activate)]
        (if found (if (= wanted false) found (activate s found))
            (let [old (documents.document-at path)]
              (if old
                  (if (and old.discarded (documents.dirty? old))
                      ;; Mit Verwerfen geschlossen und noch schmutzig; der verworfene Text darf nicht
                      ;; zurückkommen. Seine Aktionen fallen mit ihm, dann liest die Sitzung die Datei (oder legt
                      ;; das neue Dokument) neu. Wer nach dem Schließen zurückgenommen hat, ist wieder sauber und
                      ;; wird weiterverwendet.
                      (do (drop-actions s old)
                          (documents.close old)
                          (open-fresh s path format resolve opts))
                      ;; Geschlossen, aber noch im Bestand (Stufen in der Aktionsliste): nur weiterverwenden, wenn
                      ;; die Datei unverändert ist; sonst verfällt seine Geschichte.
                      (let [current (read-file (or old.file path))]
                        (if (and current (= current old.disk))
                            (do (set old.discarded nil) (settle-new s (register s old path) opts))
                            (do (drop-actions s old)
                                (documents.close old)
                                (open-fresh s path format resolve opts)))))
                  (open-fresh s path format resolve opts)))))))

(fn open-new [s path text format opts]
  "Öffnet ein Dokument für eine Datei, die es noch nicht gibt (glb-Material ohne eigene Datei): der Text steht nur im
  Editor, bis Speichern die Datei (samt Ordner) anlegt. Ist die Datei da oder schon offen, gilt open. Liefert den
  Eintrag oder nil und die Ursache. opts (freiwillig) wie bei open: :activate false und :hidden true öffnen ohne
  Reiterwechsel (die .clips einer Quelle im Reiter des Modells)."
  (let [path (path-key path)
        found (find-entry s path)
        (file cause) (resolve-path s path)]
    (if found (if (= (. (or opts {}) :activate) false) found (do (activate s found) found))
        (not file) (values nil cause)
        (read-file file) (open s path format nil opts)
        (let [(doc read-cause) (documents.open (or format (format-for s path)) text path)]
          (if (not doc) (values nil read-cause)
              (do
                (set doc.file file)
                (set doc.disk nil)
                (set doc.new true)
                (documents.attach doc)
                (settle-new s (register s doc path) opts)))))))

(var close-companions nil)

(fn close [s entry choice]
  "Schließt ein Dokument. Ist es schmutzig, braucht es choice :save oder :discard; ohne kommt nil und :dirty.
  Begleiter (versteckt geöffnete Knotengruppen der Ebenen eines Materials) gehören dazu: Ist einer ungespeichert,
  fragt das Schließen ebenso; :save speichert sie mit, :discard verwirft sie, und versteckte Begleiter, die kein anderer
  offener Reiter nennt, schließen mit."
  (if (not= (find-entry s entry.path) entry)
      (values nil (t :ed.session.not_open))
      (and (not (documents.dirty? entry.doc)) (close-companions s entry choice true))
      (values nil :dirty)
      (if (documents.dirty? entry.doc)
          (if (= choice :discard)
              ;; Verwerfen heißt verwerfen. Das Dokument bleibt für das Rückgängig nach
              ;; dem Schließen im Bestand, merkt sich aber den verworfenen Stand; open liest es beim Wiederöffnen
              ;; samt seinen Aktionen neu, statt den verworfenen Text schmutzig zurückzubringen.
              (do (set entry.doc.discarded true) (detach s entry) (close-companions s entry choice) true)
              (= choice :save)
              (let [(ok result) (save s entry)]
                (if ok (let [(done reason) (close-companions s entry choice)]
                         (if (= done false) (values nil reason)
                             (do (detach s entry) true)))
                    (values nil result)))
              (values nil :dirty))
          (let [(done reason) (close-companions s entry choice)]
            (if (= done false) (values nil reason)
                (do (detach s entry) true))))))

(local NO-COMPANIONS [])

(fn companions [s entry]
  "Die noch offenen Begleiter eines Reiters (verborgen geöffnete Knotengruppen der Ebenen eines Materials,
  `open-companion`), in der Folge des Öffnens. Ohne Begleiter eine gemeinsame leere Liste (nur lesen)."
  (if (not entry.companions) NO-COMPANIONS
      (icollect [_ other (ipairs entry.companions)]
        (when (and (not other.closed) (not= other entry) (= (find-entry s other.path) other)) other))))

(fn companion-elsewhere? [s other owner]
  "Ob ein anderer offener Reiter als owner den Begleiter other ebenfalls nennt."
  (accumulate [hit false _ entry (ipairs s.entries) &until hit]
    (and (not= entry owner) (not= entry other)
         (accumulate [found false _ item (ipairs (or entry.companions [])) &until found] (= item other)))))

(set close-companions
     (fn [s owner choice probe]
       "Schließt die Begleiter von owner mit ihm. probe: nur fragen, ob einer ungespeichert ist und choice fehlt (true).
  :save speichert ungespeicherte Begleiter (scheitert einer: false und Grund, owner bleibt offen), :discard verwirft
  sie (Begleiter, die ein anderer Reiter nennt oder die als eigener Reiter sichtbar sind, bleiben offen)."
       (let [list (companions s owner)
             dirty (icollect [_ other (ipairs list)] (when (documents.dirty? other.doc) other))]
         (if probe (and (> (length dirty) 0) (not choice))
             (do
               (var failed nil)
               (when (= choice :save)
                 (each [_ other (ipairs dirty) &until failed]
                   (let [(ok result) (save s other)]
                     (when (not ok) (set failed (or result (t :ed.session.not_open)))))))
               (if failed (values false failed)
                   (do
                     (each [_ other (ipairs list)]
                       (when (and other.hidden (not (companion-elsewhere? s other owner)))
                         (when (and (= choice :discard) (documents.dirty? other.doc))
                           (set other.doc.discarded true))
                         (when (or (not (documents.dirty? other.doc)) (= choice :discard))
                           (detach s other))))
                     (set owner.companions nil)
                     true)))))))

(fn owned-companion? [s entry]
  "Bugjagd F4: Ob entry ein versteckter Begleiter eines anderen offenen Reiters ist. Schließen nach Wahl
  („Andere/Alle schließen“) lässt ihn stehen: Er schließt mit seinem Reiter (close-companions) oder bleibt mit ihm."
  (and entry.hidden (companion-elsewhere? s entry nil)))

(fn release-companions [s owner]
  "Ein Reiter fällt ohne Rückfrage weg (Rückgängig einer Dateianlage): Saubere versteckte Begleiter, die kein anderer
  Reiter nennt, schließen mit; ein ungespeicherter bekommt einen eigenen Reiter, statt unsichtbar offen zu bleiben."
  (each [_ other (ipairs (companions s owner))]
    (when (and other.hidden (not (companion-elsewhere? s other owner)))
      (if (documents.dirty? other.doc)
          (do (set other.hidden nil) (bump s))
          (detach s other))))
  (set owner.companions nil))

(fn open-companion [s owner path format]
  "Öffnet path versteckt (ohne Reiter, ohne Reiterwechsel) als Begleiter von owner: Die Knotengruppe einer
  Ebene im Reiter eines Materials. Ein schon offenes Dokument ist dasselbe (dieselbe Datei in jeder Ebene und jedem
  Reiter). Liefert den Eintrag oder nil und die Ursache."
  (let [(entry cause) (open s path format nil {:activate false :hidden true})]
    (when entry
      (when (not owner.companions) (set owner.companions []))
      (for [index (length owner.companions) 1 -1]
        (when (. owner.companions index :closed) (table.remove owner.companions index)))
      (when (not (accumulate [hit false _ item (ipairs owner.companions) &until hit] (= item entry)))
        (table.insert owner.companions entry)
        (bump s)))
    (values entry cause)))

(fn tab-dirty? [_s entry]
  "Schmutzpunkt eines Reiters: das eigene Dokument oder ein noch offener Begleiter ungespeichert. Läuft je
  Schritt (Reiterleiste): keine neue Tabelle; ein geschlossener Begleiter trägt `closed` (detach)."
  (or (documents.dirty? entry.doc)
      (let [list entry.companions]
        (and list
             (accumulate [hit false _ other (ipairs list) &until hit]
               (and (not other.closed) (not= other entry) (documents.dirty? other.doc)))))))

(fn close-all [s only]
  "Schließt alle sauberen Dokumente, mit only (Menge Eintrag → true) nur diese; liefert die Zahl der schmutzigen, die stehen bleiben. Ein Reiter mit
  ungespeichertem Begleiter bleibt mit ihm stehen."
  (var dirty 0)
  (for [index (length s.entries) 1 -1]
    (let [entry (. s.entries index)]
      (when (and entry (or (not only) (. only entry))
                 (= (find-entry s entry.path) entry) (not (owned-companion? s entry)))
        (if (tab-dirty? s entry)
            (set dirty (+ dirty 1))
            (do (detach s entry) (close-companions s entry :discard))))))
  dirty)

;;; Neuladen und fremde Änderungen

(fn reload [s entry force]
  "Liest die Datei neu. Mit ungespeicherten Änderungen nur mit force (:dirty sonst); die Stufen des alten
  Dokuments fallen dann aus der Aktionsliste."
  (if (and (documents.dirty? entry.doc) (not force))
      (values nil :dirty)
      (let [old entry.doc
            current (read-file (or old.file entry.path))]
        (if (not current)
            (values nil (t :ed.session.cannot_read {:path entry.path}))
            (let [(fresh cause) (read-fresh s old entry.path)]
              (if (not fresh)
                  (values nil cause)
                  (do
                    (drop-actions s old)
                    (mark-loaded s fresh)
                    (set entry.doc fresh)
                    (set entry.changed false)
                    (set entry.missing false)
                    (set entry.reloaded true)
                    (set entry.reload-until (+ s.steps RELOADED-STEPS))
                    (update-stamp s entry)
                    (bump s)
                    true)))))))

(fn poll [s]
  "Zählt einen Schritt und prüft alle interval Schritte Größe und Änderungszeit der offenen Dateien, bei frischer Zeit
  auch den Inhalt. Ein sauberes
  Dokument wird neu gelesen (:reloaded), ein schmutziges markiert (:changed); verschwundene Dateien melden :missing."
  (set s.steps (+ s.steps 1))
  (when (and s.info (> s.interval 0) (= 0 (% s.steps s.interval)))
    (each [_ entry (ipairs s.entries)]
      (when (not entry.doc.group)
        (let [info (stamp-of s entry.path)]
          (if (not info)
              (when (and entry.stamp (not entry.missing))
                (set entry.missing true)
                (set entry.changed true)
                (bump s)
                (emit s :missing entry))
              (when (or entry.missing (not entry.stamp)
                        (not= info.size entry.stamp.size)
                        (not= info.modified entry.stamp.modified)
                        (content-changed? entry))
                (set entry.missing false)
                (if (documents.dirty? entry.doc)
                    (when (not entry.changed)
                      (set entry.changed true)
                      (bump s)
                      (emit s :changed entry))
                    (let [(ok result) (reload s entry true)]
                      (if ok
                          (emit s :reloaded entry)
                          (do
                            (when (not entry.changed)
                              (set entry.changed true)
                              (bump s))
                            (emit s :failed entry result)))))))))))
  s)

;;; Befehle und Gruppen des Dokumentmodells

(fn record [s entry before after]
  "Legt eine Aktion in die editorweite Liste; eine neue Aktion verwirft den Wiederholteil. Nur strukturierte Wege
  (Szene, Einstellungen, Inspektor, Dateien) rufen das; Textänderungen im Texteditor stehen allein in der Geschichte
  ihres Dokuments (`run-text`)."
  (when (and after (not= before after))
    (for [index (length s.actions) (+ s.position 1) -1]
      (table.remove s.actions index))
    (let [doc entry.doc
          last (. doc.history (length doc.history))
          ;; Ein Schritt aus einem Befehl (auch eine Gruppe mit einem Befehl, etwa ein
          ;; Feld des Inspektors) nennt den Befehl (Entity und Eigenschaft), mit dem Namen der Gruppe davor, nicht
          ;; „Gruppe … geschlossen: 1 Befehle“. Eine Gruppe mit allgemeinem Namen (generic, etwa „Wert ändern“ um ein
          ;; Feld) nennt nur den Befehl (Sammlung 13).
          one (and last (= last.id after) (= (length last.commands) 1)
                   (documents.describe doc (. last.commands 1)))
          label (if (and one last.label (not last.generic)) (.. last.label ": " one)
                    one one
                    (. doc.log (length doc.log)))]
      (table.insert s.actions
                    {:doc doc :path entry.path :title entry.title :before before :after after :label label}))
    (set s.position (length s.actions))
    (when (> (length s.actions) s.limit)
      (table.remove s.actions 1)
      (when (> s.position 0) (set s.position (- s.position 1)))))
  (bump s)
  after)

(fn booked? [s entry]
  "Ob die Aktion an s.position schon zu diesem Stand des Dokuments führt. Nach einem Wiederholen setzt documents.redo
  doc.at auf die Kennung des wiederholten Schritts; die Aktion davor trägt denselben Stand als after. Meldet ein
  Aufrufer dieselbe Revision noch einmal, entstünde sonst eine zweite Aktion für denselben Stand: Das zweite
  Rückgängig fände dann eine Aktion, deren after nicht mehr zu doc.at passt („Aktion passt nicht zum Dokument“).
  Auch ein Aufrufer, der dieselbe Revision zweimal meldet (etwa der .ui-Editor), trägt so nichts doppelt ein."
  (let [action (. s.actions s.position)]
    (and action (= action.doc entry.doc) (= action.after entry.doc.at))))

(fn close-text-run [s entry]
  "Steht im Dokument eine offene Tippfolge eines Texteditors (begin-text-group
  mit Besitzer), schließt ein fremder Schritt (Designer, Inspektor, Material) sie vorher. Sonst flösse der Schritt in
  die Textgruppe: Er stünde nur in der Dokumentgeschichte, und das globale Strg+Z erreichte ihn nicht. Der Editor
  beginnt beim nächsten Tippen eine neue Folge (sein `run` wird hier vergessen)."
  (let [owner entry.text-owner]
    (when owner
      (set entry.text-owner nil)
      (set owner.run nil)
      (when (and entry.doc.group (= entry.doc.depth 1))
        (documents.end-group entry.doc)
        (bump s)))))

(fn note-change [s entry before]
  "Trägt eine Änderung, die an der Sitzung vorbei geschah (Werkzeuge, Bindung), nachträglich als Aktion ein:
  before ist der Stand des Dokuments davor (doc.at). Liefert true, wenn eine Aktion entstand; eine Revision, die die
  aktuelle Aktion der Sitzung schon führt, wird nicht noch einmal eingetragen."
  (when (and entry before (> entry.doc.at before) (not entry.doc.group))
    (when (not (booked? s entry))
      (record s entry before entry.doc.at)
      true)))

(fn note-steps [s entry before]
  "Wie note-change, aber je geschlossenem Schritt des Dokuments nach before eine eigene Aktion, auch wenn gerade eine
  neue Gruppe offen ist (ein Zeilenwechsel schließt etwa eine Tippgruppe, das nächste
  Zeichen im selben Schritt öffnet eine neue; sonst würden beide zu einer Aktion, und ein älterer Eintrag ginge beim
  Zurücknehmen verloren). Liefert die Zahl der neuen Aktionen."
  (var count 0)
  (when (and entry before (> entry.doc.at before))
    (var previous before)
    (each [_ step (ipairs entry.doc.history)]
      (when (and (> step.id before) (<= step.id entry.doc.at))
        (let [action (. s.actions s.position)]
          (when (not (and action (= action.doc entry.doc) (= action.after step.id)))
            (record s entry previous step.id)
            (set count (+ count 1))))
        (set previous step.id))))
  count)

(fn run [s entry command]
  (close-text-run s entry)
  (let [doc entry.doc
        before doc.at
        (units reason) (documents.run doc command)]
    (when units
      (when (not doc.group) (record s entry before doc.at))
      (bump s))
    (values units reason)))

(fn replace [s entry command]
  (close-text-run s entry)
  (let [doc entry.doc
        before doc.at
        (units reason) (documents.replace doc command)]
    (when units
      (when (not doc.group) (record s entry before doc.at))
      (bump s))
    (values units reason)))

(fn begin-group [s entry label]
  (close-text-run s entry)
  (let [outer? (= entry.doc.depth 0)
        ok (documents.begin-group entry.doc label)]
    (when (and ok outer?) (set entry.group-before entry.doc.at))
    ok))

(fn end-group [s entry]
  "Schließt die Gruppe. Geschachtelt zählt nur die äußere (documents.depth): Nur sie räumt group-before und legt die
  Aktion an; das Schließen einer inneren ließe sie sonst fallen."
  (let [outer? (<= entry.doc.depth 1)
        before entry.group-before
        ok (documents.end-group entry.doc)]
    (when outer?
      (set entry.group-before nil)
      (when (and ok before (not= entry.doc.at before)) (record s entry before entry.doc.at)))
    ok))

(fn cancel-group [s entry]
  (set entry.group-before nil)
  (let [(ok reason) (documents.cancel-group entry.doc)]
    (when ok (bump s))
    (values ok reason)))

;;; Textänderungen (nur die eigene Geschichte des Dokuments)

;; Textänderungen eines Textdokuments (Skript, .ui-Quelltext, Materialquelle) leben nur in
;; der Geschichte ihres Dokuments; die editorweite Liste führt Datei-, Szenen- und Einstellungsaktionen. Das
;; Rückgängig im Texteditor braucht damit keine Nebenregeln: kein Beiseitelegen, kein Herausnehmen aus der Liste, und
;; der Wiederholteil der Dokumentgeschichte bleibt der einzige Ort für Wiederholbares. Was dasselbe Dokument über
;; Szene, Inspektor oder Einstellungen ändert, läuft weiter über `run`/`replace` und wird gebucht.

(fn run-text [s entry command]
  "Führt einen Befehl als Textänderung aus: nur die eigene Geschichte des Dokuments, nicht die editorweite Liste.
  Liefert die geänderten Einheiten oder nil und den Grund."
  (let [doc entry.doc
        (units reason) (documents.run doc command)]
    (when units (bump s))
    (values units reason)))

(fn replace-text [s entry command]
  "Ersetzt wie `documents.replace`, aber ohne Eintrag in der editorweiten Liste (Textänderung im Texteditor)."
  (let [doc entry.doc
        (units reason) (documents.replace doc command)]
    (when units (bump s))
    (values units reason)))

(fn begin-text-group [s entry label owner]
  "Öffnet eine Gruppe der Dokumentgeschichte (etwa eine Tippfolge) ohne Buchung in der editorweiten Liste. owner
  (freiwillig) ist der Texteditor der Tippfolge; ein fremder Schritt schließt sie dann zuerst (close-text-run)."
  (let [ok (documents.begin-group entry.doc label)]
    (when (and ok owner (= entry.doc.depth 1)) (set entry.text-owner owner))
    ok))

(fn end-text-group [s entry]
  "Schließt die Textgruppe; ein gefüllter Schritt der Dokumentgeschichte entsteht wie bei `documents.end-group`."
  (let [ok (documents.end-group entry.doc)]
    (when (= (or entry.doc.depth 0) 0) (set entry.text-owner nil))
    (when ok (bump s))
    ok))

;;; Editorweite Aktionsliste

(fn focus-doc [s action]
  "Macht das Dokument einer Aktion zum aktiven, wenn es offen ist. Gesucht wird zuerst über das Dokument, nicht über
  den Pfad: Nach „Speichern unter“ trägt die Aktion noch den alten Pfad. Ein versteckt
  geöffnetes Dokument (Einstellungsfenster) bleibt versteckt und nimmt den aktiven Reiter nicht weg."
  (let [entry (or (find-doc-entry s action.doc)
                  (and (= (type action.path) :string) (find-entry s action.path)))]
    (when (and entry (not entry.hidden)) (set s.active entry))
    entry))

(fn note-file-action [s action]
  "Trägt eine Änderung an einer Datei, die kein Dokument ist (eine Materialdatei wird angelegt oder ersetzt),
  als einen Schritt der editorweiten Liste ein. action: {:path :before :after :title :label}; :before nil heißt, die
  Datei entstand, :after nil, sie verschwand. Keine Funktion im Zustand (F5): Rückgängig schreibt den Text.
  Anlegen: :files [{:path :before :after} …] nennt mehrere Dateien eines Schritts (Szene samt Umgebung);
  :doc mit :doc-before/:doc-after hängt einen Schritt eines Dokuments daran (Als Vorlage speichern: Vorlage
  angelegt und Szene geändert); :open (logischer Pfad) öffnet die Datei beim Wiederholen wieder;
  :close-unreadable schließt einen sauberen Reiter, dessen geschriebener Stand sich nicht lesen lässt."
  (when (and action (or action.files (and action.path (not= action.before action.after))))
    (for [index (length s.actions) (+ s.position 1) -1]
      (table.remove s.actions index))
    (set action.kind :file)
    (table.insert s.actions action)
    (set s.position (length s.actions))
    (when (> (length s.actions) s.limit)
      (table.remove s.actions 1)
      (when (> s.position 0) (set s.position (- s.position 1))))
    (bump s))
  action)

(fn read-file-text [path]
  (let [file (io.open path "rb")]
    (when file
      (let [text (file:read "*a")]
        (file:close)
        text))))

(fn write-state [path text]
  "Schreibt den Text (nil: entfernt die Datei). Liefert true oder nil und den Grund."
  (if (= text nil)
      (let [(ok cause) (os.remove path)]
        (if ok true (values nil (tostring cause))))
      (let [atomic (require :atomic_write)]
        (atomic.write-file path text))))

(fn find-file-entry [s path]
  "Der offene Eintrag einer Datei: über den Pfad der Sitzung oder den Pfad ihrer Datei im Dateisystem (Dateiaktionen
  nennen den aufgelösten Pfad)."
  (var found nil)
  (each [_ entry (ipairs s.entries) &until found]
    (when (or (= entry.path path) (= (and entry.doc entry.doc.file) path)) (set found entry)))
  found)

(fn action-files [action]
  "Die Dateien einer Dateiaktion: :files oder die Aktion selbst (eine Datei)."
  (or action.files [action]))

(fn file-action [s action wanted]
  "Rückgängig (wanted :before) oder Wiederholen (:after) einer Dateiaktion: der Stand auf der Platte muss noch der
  andere sein, sonst wäre die Aktion inzwischen überholt. Ist die Datei offen mit ungesicherten Änderungen, geschieht
  nichts (nil, :dirty): Der Editor schreibt nicht über den offenen Stand. Ist sie offen und unverändert, lädt ihr
  Dokument den geschriebenen Text nach; verschwindet sie (Anlegen zurückgenommen), schließt ihr Reiter. Ein
  angehängter Schritt eines Dokuments (:doc) muss ebenso noch passen; er läuft beim Rückgängig vor, beim
  Wiederholen nach den Dateien."
  (let [files (action-files action)
        other (if (= wanted :before) :after :before)
        doc action.doc
        doc-from (if (= wanted :before) action.doc-after action.doc-before)]
    (var reason nil)
    (each [_ file (ipairs files) &until reason]
      (let [entry (find-file-entry s file.path)]
        (if (and entry (documents.dirty? entry.doc))
            (set reason (t :ed.session.file_open_dirty {:path file.path}))
            ;; Ein Anlegen darf keine Datei stillschweigend löschen, die seitdem
            ;; bearbeitet wurde (auch wenn ihr Stand inzwischen gespeichert ist). Unverändert offen bleibt der
            ;; geprüfte Weg (Datei anlegen, direkt zurücknehmen).
            (and (= wanted :before) (= (. file wanted) nil) entry
                 (> (length (or entry.doc.history [])) 0))
            (set reason (t :ed.session.file_created_changed {:path file.path}))
            (not= (read-file-text file.path) (. file other))
            (set reason (t :ed.session.action_mismatch)))))
    (when (and (not reason) doc (or doc.group (not= doc.at doc-from)))
      (set reason (t :ed.session.action_mismatch)))
    (if reason (values nil reason)
        ;; Erst ausführen, bei einem Fehler alles zurückabwickeln (ließe sich die Vorlage nicht
        ;; entfernen, wäre die Szene schon zurück, die Aktion aber nicht; jedes weitere Rückgängig scheiterte).
        (let [units []
              done []]
          (var doc-moved false)
          (when (and doc (= wanted :before))
            (let [(ok why) (documents.undo doc)]
              (if ok (set doc-moved true) (set reason why))))
          (each [_ file (ipairs files) &until reason]
            (let [(ok cause) (write-state file.path (. file wanted))]
              (if ok (table.insert done file) (set reason cause))))
          (when (and (not reason) doc (= wanted :after))
            (let [(ok why) (documents.redo doc)]
              (if ok (set doc-moved true) (set reason why))))
          (if reason
              (do
                (each [_ file (ipairs done)] (write-state file.path (. file other)))
                (when doc-moved (if (= wanted :before) (documents.redo doc) (documents.undo doc)))
                (bump s)
                (values nil reason))
              (do
                (each [_ file (ipairs files)]
                  (let [entry (find-file-entry s file.path)]
                    (table.insert units file.path)
                    (when entry
                      ;; Lässt sich der geschriebene Stand nicht lesen (etwa die
                      ;; alte kaputte Teildatei), bliebe der saubere Reiter mit dem alten Dokument stehen, und die
                      ;; Szene zeigte weiter dessen Vorrang. Nur mit :close-unreadable an der Aktion (Teildatei eines
                      ;; Materials) schließt sich der Reiter dann; sonst bleibt er stehen.
                      (if (= (. file wanted) nil)
                          (do (detach s entry) (release-companions s entry))
                          (let [(ok _result) (reload s entry true)]
                            (when (and (not ok) action.close-unreadable) (detach s entry)))))))
                (when (and (= wanted :after) action.open (not (find-entry s action.open)))
                  (open s action.open))
                (when doc (focus-doc s action))
                (bump s)
                (values units action)))))))

(fn describe-action [action]
  "Anzeigename einer Aktion der editorweiten Liste (Titel und Beschriftung), nil ohne Aktion."
  (and action (if action.label (.. action.title ": " action.label) action.title)))

(fn remove-action [s index]
  "Nimmt die Aktion an index aus der editorweiten Liste; die Position rückt mit, wenn sie davor lag."
  (table.remove s.actions index)
  (when (<= index s.position) (set s.position (- s.position 1))))

(fn step-in? [steps id]
  "Ob ein Schritt der Liste (history oder future eines Dokuments) diese Kennung trägt; Kennungen sind eindeutig."
  (var found false)
  (each [_ step (ipairs (or steps [])) &until found]
    (when (= step.id id) (set found true)))
  found)

(fn history-step [s doc way position revision]
  "Prüft nur angemeldete Formate. Abgewiesen bleibt auch die Stelle vor übersprungenen Aktionen erhalten."
  (let [guard (?. s :guards doc.format)]
    (if (or (not guard) doc.group) ((. documents way) doc)
        (let [preview (require :documents_preview)
              (data cause) ((if (= way :undo) preview.after-undo preview.after-redo) doc)
              problem (if data (guard way [{:path doc.name :from doc.name :document data}]) cause)]
          (if problem
              (do (when position (set s.position position) (set s.revision revision))
                  (values nil problem))
              ((. documents way) doc))))))

(fn undo [s]
  "Nimmt die letzte Aktion zurück (über Dokumente und Dateien hinweg). Liefert die Einheiten und die Aktion oder nil
  und Grund. Steht das Dokument schon auf dem Stand vor der Aktion (lokales Rückgängig im Texteditor, etwa nach
  einer Einstellung an derselben Datei), zieht die Liste nur nach, ohne den Text ein zweites Mal zu ändern, und
  nimmt die nächste Aktion darunter in demselben Schritt. Ist der Stand der Aktion im
  Dokument inzwischen unerreichbar (Text-Bearbeitung ist darüber hinweggegangen), fällt sie mit Meldung aus der
  Liste, damit die Aktionen darunter erreichbar bleiben."
  (local position s.position)
  (local revision s.revision)
  (var units nil)
  (var action-of-undo nil)
  (var reason nil)
  (while (and (not reason) (not units) (> s.position 0))
    (let [action (. s.actions s.position)]
      (if (= action.kind :file)
          (let [(got why) (file-action s action :before)]
            (if got
                (do (set s.position (- s.position 1))
                    (set units got)
                    (set action-of-undo action))
                (set reason why)))
          (let [doc action.doc]
            (if (not doc)
                (do (remove-action s s.position)
                    (bump s)
                    (set reason (t :ed.session.action_dropped {:what (describe-action action)})))
                ;; Schon am Stand davor oder noch früher (lokales Rückgängig im Texteditor, auch über mehrere
                ;; Aktionen desselben Dokuments: der Stand davor liegt dann im Wiederholteil): nur nachziehen. Eine solche,
                ;; noch erreichbare Aktion gilt nicht als überholt.
                (or (= doc.at action.before) (step-in? doc.future action.before))
                (do (set s.position (- s.position 1)) (bump s))
                (if (= doc.at action.after)
                    (let [(got why) (history-step s doc :undo position revision)]
                      (if got
                          (do (set s.position (- s.position 1))
                              (focus-doc s action)
                              (bump s)
                              (set units got)
                              (set action-of-undo action))
                          (set reason why)))
                    ;; Überholt: Das Dokument ist seit der Aktion weitergelaufen; ihr Stand ist unerreichbar.
                    (do (remove-action s s.position)
                        (bump s)
                        (set reason (t :ed.session.action_dropped {:what (describe-action action)})))))))))
  (if reason
      (values nil reason)
      (if units
          (values units action-of-undo)
          (values nil (t :ed.session.nothing_to_undo)))))

(fn redo [s]
  "Führt die zuletzt zurückgenommene Aktion wieder aus (Dokument oder Datei). Liefert die Einheiten und die Aktion
  oder nil und Grund. Steht das Dokument schon auf dem Stand nach der Aktion (lokales Wiederholen im Texteditor),
  zieht die Liste nur nach und nimmt die nächste Aktion darüber in demselben Schritt.
  Führt das Wiederholen einen anderen Schritt des Dokuments aus als den der Aktion, wird es zurückgenommen und die
  Aktion fällt mit Meldung aus der Liste."
  (local position s.position)
  (local revision s.revision)
  (var units nil)
  (var action-of-redo nil)
  (var reason nil)
  (while (and (not reason) (not units) (< s.position (length s.actions)))
    (let [action (. s.actions (+ s.position 1))]
      (if (= action.kind :file)
          (let [(got why) (file-action s action :after)]
            (if got
                (do (set s.position (+ s.position 1))
                    (set units got)
                    (set action-of-redo action))
                (set reason why)))
          (let [doc action.doc]
            (if (not doc)
                (do (remove-action s (+ s.position 1))
                    (bump s)
                    (set reason (t :ed.session.action_dropped {:what (describe-action action)})))
                ;; Schon am Stand danach oder darüber hinaus (lokales Wiederholen im Texteditor; der Stand danach
                ;; liegt dann in der Geschichte des Dokuments): nur nachziehen.
                (or (= doc.at action.after) (step-in? doc.history action.after))
                (do (set s.position (+ s.position 1)) (bump s))
                (if (= doc.at action.before)
                    (let [(got why) (history-step s doc :redo position revision)]
                      (if got
                          (if (= doc.at action.after)
                              (do (set s.position (+ s.position 1))
                                  (focus-doc s action)
                                  (bump s)
                                  (set units got)
                                  (set action-of-redo action))
                              ;; Der Wiederholteil des Dokuments führt einen anderen Schritt aus; zurücknehmen.
                              (do (documents.undo doc)
                                  (remove-action s (+ s.position 1))
                                  (bump s)
                                  (set reason (t :ed.session.action_dropped {:what (describe-action action)}))))
                          (set reason why)))
                    ;; Überholt: Das Dokument ist seit der Aktion weitergelaufen; ihr Stand ist unerreichbar.
                    (do (remove-action s (+ s.position 1))
                        (bump s)
                        (set reason (t :ed.session.action_dropped {:what (describe-action action)})))))))))
  (if reason
      (values nil reason)
      (if units
          (values units action-of-redo)
          (values nil (t :ed.session.nothing_to_redo)))))

;;; Dokumentspezifisches Rückgängig (Strg+Z im fokussierten Texteditor)

;; Strg+Z im Texteditor nimmt nur den Text seines Dokuments zurück,
;; nie eine Dateianlage oder einen Szenenschritt. Textänderungen stehen allein in der Geschichte
;; des Dokuments (`run-text`), deshalb genügen hier `documents.undo`/`documents.redo`: kein Beiseitelegen, kein
;; Herausnehmen aus der editorweiten Liste. Nur der offene Eintrag liefert den Namen für die Meldung.

(fn action-of [s doc]
  "Ein Eintrag dieses Dokuments für die Meldung („Rückgängig: name“), oder nil ohne offenen Eintrag."
  (let [entry (find-doc-entry s doc)]
    (and entry {:doc doc :path entry.path :title entry.title})))

(fn undo-document [s doc]
  "Nimmt die letzte Stufe der eigenen Geschichte dieses Dokuments zurück. Textänderungen leben nur dort; die
  editorweite Liste bleibt unberührt. Liefert die Einheiten und einen Eintrag für die Anzeige (oder nil und den
  Grund)."
  (if (or (not doc) doc.group)
      (values nil (or (and doc doc.group (t :ed.session.group_open))
                      (t :ed.session.nothing_to_undo)))
      (let [(units reason) (history-step s doc :undo)]
        (if (not units)
            (values nil reason)
            (do (bump s) (values units (action-of s doc)))))))

(fn redo-document [s doc]
  "Wiederholt die zuletzt zurückgenommene Stufe der eigenen Geschichte dieses Dokuments. Liefert die Einheiten und
  einen Eintrag für die Anzeige (oder nil und den Grund)."
  (if (or (not doc) doc.group)
      (values nil (or (and doc doc.group (t :ed.session.group_open))
                      (t :ed.session.nothing_to_redo)))
      (let [(units reason) (history-step s doc :redo)]
        (if (not units)
            (values nil reason)
            (do (bump s) (values units (action-of s doc)))))))

;;; Abfragen und Anzeige

(fn dirty? [entry]
  (documents.dirty? entry.doc))

(fn changed? [entry]
  (= entry.changed true))

(fn reloaded? [s entry]
  (and entry.reloaded (< s.steps entry.reload-until)))

(fn text [entry]
  (documents.text entry.doc))

(fn line-count [value]
  (if (or (not= (type value) :string) (= value ""))
      0
      (let [(flat breaks) (string.gsub value "\n" "")]
        (if (= (string.sub value -1) "\n") breaks (+ breaks 1)))))

(fn summary [s entry]
  "Ein bis zwei Zeilen für die Anzeige: Pfad, Art, Zeilen, Bytes und die Merker. Bauarbeit, nicht je Schritt."
  (if (not entry)
      (t :ed.session.no_documents)
      (let [value (documents.text entry.doc)
            marks (.. (if (documents.dirty? entry.doc) (t :ed.session.mark_unsaved) "")
                      (if entry.changed (t :ed.session.mark_changed) "")
                      (if (reloaded? s entry) (t :ed.session.mark_reread) ""))]
        ;; Eine Zeile im Singular (zwei Schlüssel).
        (t (if (= (line-count value) 1) :ed.session.summary_one :ed.session.summary)
           {:path entry.path :format (tostring entry.doc.format) :lines (line-count value)
            :bytes (length value) :marks marks}))))

(fn status [s entry]
  "Kurzer Text für die Statuszeile: Name und Merker."
  (if (not entry) (t :ed.session.no_document)
      (.. entry.title (if (documents.dirty? entry.doc) " *" "")
          (if entry.changed (t :ed.session.on_disk_suffix) ""))))

(fn undo-depth [s] s.position)
(fn redo-depth [s] (- (length s.actions) s.position))

(fn take-events [s]
  "Die Ereignisse seit dem letzten Abruf (Liste aus {:kind :path :title :text}) oder nil; die Liste ist danach leer.
  So bleiben fremde Änderungen ohne Function im Zustand über F5 hinweg sichtbar."
  (when (> (length s.events) 0)
    (let [events s.events]
      (set s.events [])
      events)))

(fn create [options]
  "Neue Sitzung. options: :formats (Endung → Dokumentart), :resolve (Pfad → Datei im Dateisystem),
  :info (Pfad → {:size :modified}), :interval (Schritte zwischen zwei Prüfungen, Vorgabe 30), :limit (Aktionen,
  Vorgabe 200 wie die Dokumentgeschichte), :project, :before-change (Funktion kind → Liste {:doc :before :kept}, siehe
  settle)."
  (let [opts (or options {})]
    {:entries [] :active nil :actions [] :position 0 :limit (or opts.limit 200) :revision 1 :before-change opts.before-change
     :doc-generation 0
     :steps 0 :interval (or opts.interval 30) :formats (or opts.formats {}) :project opts.project
     :resolve opts.resolve :info opts.info :events []}))

(fn set-project [s project]
  "Beginnt die Sitzung mit einem Projekt neu: Einträge, Aktionsliste, Ereignisse und der ganze Dokumentbestand (auch
  geschlossene Dokumente mit Stufen) fallen. Ein gleichnamiger Pfad öffnete sonst das alte Dokument, und Speichern
  schriebe in dessen Datei. Wer fragt, fragt zuerst."
  (each [_ path (ipairs (documents.open-paths))]
    (documents.close (documents.document-at path)))
  (set s.entries [])
  (set s.active nil)
  (set s.actions [])
  (set s.position 0)
  (set s.events [])
  (set s.project project)
  (bump s)
  project)
(fn project [s] s.project)
(fn entries [s] s.entries)
(fn count [s] (length s.entries))
(fn active [s] s.active)
(fn entry-at [s index] (. s.entries index))
(fn path [entry] entry.path)
(fn title [entry] entry.title)
(fn revision [s] s.revision)
(fn actions [s] s.actions)
(fn action-at [s index] (. s.actions index))
(fn set-interval [s interval] (set s.interval interval) s)

;;; Offene Werkzeuge vor einem Befehl schließen

(set settle (fn [s kind]
  "Ruft :before-change der Sitzung (Funktion kind → Liste {:doc :before :kept}); der Editor schließt damit einen offenen
  Farbwähler, bevor ein anderer Befehl am Dokument läuft: wie OK, bei kind :undo wie Abbrechen. Ein dabei
  entstandener Schritt kommt sofort als Aktion in die Liste, vor den Befehl. Liefert, ob etwas geschlossen wurde."
  (let [hook s.before-change
        settled (or (and hook (hook kind)) [])]
    (each [_ item (ipairs settled)]
      (let [entry (and item.kept item.doc (find-doc-entry s item.doc))]
        (when entry (note-change s entry item.before))))
    (> (length settled) 0))))

(fn settle-tools [s kind]
  "Öffentlicher Einstieg zu settle (Schließen eines Reiters mit Rückfrage, editor_app_documents)."
  (settle s kind))

;; Die Einstiege, vor denen settle läuft (dieselben Namen in der Tabelle unten).
(fn close-settled [s ...] (settle s :close) (close s ...))
(fn close-all-settled [s ...] (settle s :close-all) (close-all s ...))
(fn save-settled [s ...] (settle s :save) (save s ...))
(fn save-as-settled [s ...] (settle s :save-as) (save-as s ...))
(fn reload-settled [s ...] (settle s :reload) (reload s ...))
(fn run-settled [s ...] (settle s :run) (run s ...))
(fn replace-settled [s ...] (settle s :replace) (replace s ...))
(fn begin-group-settled [s ...] (settle s :begin-group) (begin-group s ...))
(fn redo-settled [s ...] (settle s :redo) (redo s ...))

(fn undo-settled [s]
  "Strg+Z bei offenem Farbwähler wirkt wie Abbrechen und nimmt sonst nichts zurück."
  (if (settle s :undo)
      (values nil (t :ed.session.picker_cancelled))
      (undo s)))

{: create : open :close close-settled :close-all close-all-settled
 :save save-settled :save-as save-as-settled :reload reload-settled : poll
 : open-new :run run-settled :replace replace-settled :begin-group begin-group-settled
 : end-group : cancel-group :settle settle-tools : note-change : note-saved : note-steps : note-file-action :undo undo-settled :redo redo-settled
 : run-text : replace-text : begin-text-group : end-text-group
 : undo-document : redo-document
 : open-companion : companions : tab-dirty? : owned-companion? : companion-elsewhere?
 : entries : count : active : activate : entry-at : move : dirty? : changed? : reloaded? : text : summary : status
 : path : title : revision : actions : action-at : undo-depth : redo-depth : describe-action
 : set-project : project : set-interval : format-for : find-entry : drop-actions : take-events
 : has-actions?}
