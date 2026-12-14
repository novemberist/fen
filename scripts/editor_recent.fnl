;; „Zuletzt geöffnet ▸“ und „Geschlossenen Reiter wieder
;; öffnen“ im Menü Datei. Vorbild Godot („Zuletzt verwendete Szenen“, „Geschlossene Szene erneut öffnen“,
;; Strg+Umschalt+T), VS Code („Zuletzt geöffnet“, „Geschlossenen Editor wieder öffnen“) und Unreal („Recent Levels“).
;;
;; Beides liest die Sitzung, statt jeden Weg zum Öffnen einzeln zu kennen (Doppelklick im Projektbrowser,
;; Schnellöffnen, Neu ▸, Sprung aus der Fokusansicht, Startszene): `observe` vergleicht nach jeder Änderung der Sitzung
;; die sichtbaren Einträge mit denen davor. Neu sichtbar ist geöffnet (vorn in die Liste der zuletzt geöffneten),
;; verschwunden ist geschlossen (oben auf den Stapel der geschlossenen Reiter). Versteckt geöffnete Dokumente
;; (Einstellungsfenster, `.clips` des Modells) zählen nicht.
;;
;; Ablage: `recent.files` neben editor.settings (build/saves/<Anwendung>/<Name>/), eine Zeile je Datei
;; „<Projektverzeichnis><Tab><Pfad im Projekt>“, neueste zuerst, höchstens LIMIT je Projekt. Nichts steht im Projekt.
;; Der Stapel der geschlossenen Reiter lebt nur in der Sitzung (wie in Godot und VS Code): Neustart und Öffnen des Projekts
;; leeren ihn.
;;
;; Menü: Die Einträge sind Befehle des Registers (`file.recent.<n>`, nur im Menü, nicht in der Palette), bei jeder
;; Änderung der Liste neu angemeldet (Bauarbeit, nicht je Schritt).
(local engine (require :engine))
(local {: t} (require :lang))
(local commands (require :editor_commands))
(local session-lib (require :editor_session))
(local atomic (require :atomic_write))
(local emodel (require :ui_widgets_editor_model))

(local LIMIT 10)
(local CLOSED-LIMIT 20)
(local SLOT-PREFIX "file.recent.")
(local NONE-ID "file.recent-none")
(local CLEAR-ID "file.recent-clear")
(local REOPEN-ID "file.reopen-closed")

(fn file-path [settings-name create]
  (let [directory (engine.save-directory settings-name create)]
    (and directory (.. directory "recent.files"))))

(fn read-lines [path]
  "Alle Zeilen der Ablage als {:project :path}, Folge wie in der Datei; Kommentare und verdorbene Zeilen fallen weg."
  (let [result []
        handle (and path (io.open path "rb"))]
    (when handle
      (let [text (handle:read "*a")]
        (handle:close)
        (each [line (string.gmatch (or text "") "[^\r\n]+")]
          (let [(project file) (string.match line "^([^#\t][^\t]*)\t([^\t]+)$")]
            (when (and project file) (table.insert result {:project project :path file}))))))
    result))

(fn format-lines [lines]
  (let [out ["# Editor: zuletzt geöffnete Dateien je Projekt (Projektverzeichnis, Tab, Pfad), neueste zuerst."]]
    (each [_ line (ipairs lines)] (table.insert out (.. line.project "\t" line.path)))
    (.. (table.concat out "\n") "\n")))

(fn project-key []
  (or (engine.workspace-directory) ""))

(fn state-of [f]
  "Zustand im Rahmen (übersteht F5): Liste des Projekts, alle Zeilen der Ablage, Stapel und Merker der Beobachtung."
  (when (not f.recent-files)
    (set f.recent-files {:lines nil :list [] :project nil :closed [] :open {} :session nil :revision nil
                   :slots 0 :settings-name nil}))
  f.recent-files)

(fn list-of [lines project]
  (icollect [_ line (ipairs lines)] (when (= line.project project) line.path)))

(local LABEL-MAX 48)

(fn short-label [path]
  "Beschriftung eines Eintrags: der Pfad im Projekt (wie Godot), ein sehr langer in der Mitte mit „…“ gekürzt (Anfang
  mit dem Ordner und Ende mit Name und Endung bleiben; Bytes, kein UTF-8 mitten im Zeichen, weil nur ASCII-Ränder
  bleiben oder auf Zeichengrenzen zurückgegangen wird)."
  (if (<= (length path) LABEL-MAX)
      path
      (let [head-n (math.floor (/ (- LABEL-MAX 1) 2))
            tail-n (- LABEL-MAX 1 head-n)]
        (var head (path:sub 1 head-n))
        (var tail (path:sub (- (length path) tail-n -1)))
        (while (and (> (length head) 0) (let [b (head:byte -1)] (>= b 128))) (set head (head:sub 1 -2)))
        (while (and (> (length tail) 0) (let [b (tail:byte 1)] (and (>= b 128) (< b 192)))) (set tail (tail:sub 2)))
        (.. head "…" tail))))

(fn register-slots [f]
  "Meldet die Menüeinträge der Liste neu an (Bauarbeit bei geänderter Liste)."
  (let [r (state-of f)]
    (for [i 1 (math.max r.slots LIMIT)]
      (when (commands.find (.. SLOT-PREFIX i)) (commands.unregister (.. SLOT-PREFIX i))))
    (each [i path (ipairs r.list)]
      (commands.register {:id (.. SLOT-PREFIX i) :label (short-label path) :group (t :app.frame.group_file) :callback "command"
                          :order (+ 30 i) :palette false}))
    (set r.slots (length r.list))
    ;; „Keine Dateien“ gibt es nur bei leerer Liste (sonst stünde ein angemeldeter Befehl ohne Platz im Menü).
    (if (= (length r.list) 0)
        (commands.register {:id NONE-ID :label (t :app.frame.recent_none) :group (t :app.frame.group_file)
                            :callback "command" :order 30 :palette false :enabled false})
        (when (commands.find NONE-ID) (commands.unregister NONE-ID)))
    (set f.revision (+ (or f.revision 0) 1))))

(fn exists? [path]
  "Ob die Datei im Projekt liegt. engine.workspace-file liefert auch für fehlende Dateien einen Pfad (bei relativem
  --open auch relativ), und file-info sucht hinter dem Projekt im Spiel und in der Engine; deshalb ein Öffnen des
  Pfads im Projekt zum Lesen."
  (let [file (and path (engine.workspace-file path))
        handle (and file (io.open file "rb"))]
    (when handle (handle:close))
    (and handle true)))

(fn load [f settings-name]
  "Liest die Ablage einmal (beim ersten Beobachten oder nach dem Öffnen des Projekts) und meldet die Einträge an. Ein
  anderes Projekt leert Stapel und Beobachtung: Strg+Umschalt+T öffnete sonst Pfade des alten Projekts im neuen
  ; die nächste Beobachtung gilt wieder als erste."
  (let [r (state-of f)
        project (project-key)]
    (when (or (not r.lines) (not= r.project project))
      (set r.settings-name settings-name)
      (set r.lines (read-lines (file-path settings-name false)))
      (set r.project project)
      (set r.list (list-of r.lines project))
      (set r.closed [])
      (set r.open {})
      (set r.session nil)
      (register-slots f))
    r))

(fn store [f]
  "Schreibt die Ablage (nur bei geändertem Text, über eine Nebendatei). Die Zeilen anderer Projekte kommen frisch von
  der Platte: Ein zweiter Editor mit einem anderen Projekt schreibt dieselbe Datei."
  (let [r (state-of f)
        others (icollect [_ line (ipairs (read-lines (file-path r.settings-name false)))]
                 (when (not= line.project r.project) line))
        lines (icollect [_ path (ipairs r.list)] {:project r.project :path path})]
    (each [_ line (ipairs others)] (table.insert lines line))
    (set r.lines lines)
    (let [path (file-path r.settings-name true)
          text (format-lines lines)]
      (when (and path (not= text r.written))
        (when (atomic.write-file path text) (set r.written text))))))

(fn remember [f path]
  "Setzt path vorn in die Liste des Projekts (ein vorhandener Eintrag wandert nach vorn)."
  (let [r (state-of f)
        list [path]]
    (each [_ other (ipairs r.list)]
      (when (and (not= other path) (< (length list) LIMIT)) (table.insert list other)))
    (set r.list list)
    (store f)
    (register-slots f)))

(fn forget [f path]
  (let [r (state-of f)]
    (set r.list (icollect [_ other (ipairs r.list)] (when (not= other path) other)))
    (store f)
    (register-slots f)))

(fn clear [f]
  "„Liste leeren“: nur die Liste dieses Projekts."
  (let [r (state-of f)]
    (set r.list [])
    (store f)
    (register-slots f)))

(fn push-closed [r path]
  (let [stack (icollect [_ other (ipairs r.closed)] (when (not= other path) other))]
    (table.insert stack path)
    (while (> (length stack) CLOSED-LIMIT) (table.remove stack 1))
    (set r.closed stack)))

(fn observe [f settings-name]
  "Je Schritt aus sync-documents: tut nur etwas, wenn sich die Sitzung geändert hat. Neu sichtbare Einträge sind
  geöffnet, verschwundene geschlossen. Die erste Beobachtung einer Sitzung oder eines Projekts (Start, Öffnen)
  merkt nur, was offen ist: Sie ändert weder die Folge der Liste noch den Stapel."
  (let [s f.session]
    (when s
      (let [r (load f settings-name)
            revision (session-lib.revision s)]
        (when (or (not= r.session s) (not= r.revision revision))
          (let [fresh (not= r.session s)
                now {}]
            (each [_ entry (ipairs (session-lib.entries s))]
              (when (not entry.hidden)
                (tset now entry entry.path)
                (when (and (not fresh) (not entry.read-only) (not= (. r.open entry) entry.path))
                  (remember f entry.path))))
            (if fresh
                (set r.closed [])
                (each [entry path (pairs r.open)]
                  (when (and (= (. now entry) nil) (not entry.read-only)
                             (not (session-lib.find-entry s path)))
                    (push-closed r path))))
            (set r.open now)
            (set r.session s)
            (set r.revision revision)))))))

(fn reopen [f open-document]
  "Öffnet den zuletzt geschlossenen Reiter wieder (zweimal: auch den davor). Was sich nicht mehr öffnen lässt (Datei
  fort), fällt vom Stapel und der nächste kommt dran. Liefert den Eintrag oder nil."
  (let [r (state-of f)]
    (var opened nil)
    (while (and (not opened) (> (length r.closed) 0))
      (let [path (table.remove r.closed)]
        (when (exists? path)
          (set opened (open-document f path)))))
    opened))

(fn open-slot [f index open-document]
  "Öffnet den Eintrag index der Liste; eine verschwundene Datei fällt mit Meldung aus der Liste (wie VS Code)."
  (let [r (state-of f)
        path (. r.list index)]
    (when path
      (let [entry (and (exists? path) (open-document f path))]
        (when (not entry) (forget f path))
        entry))))

(fn slot-index [id]
  (tonumber (string.match (tostring id) "^file%.recent%.(%d+)$")))

(fn menu-items []
  "Inhalt des Untermenüs „Zuletzt geöffnet ▸“: „Geschlossenen Reiter wieder öffnen“, die Dateien (leer: ein gesperrter
  Eintrag „Keine Dateien“), „Liste leeren“."
  (let [items [REOPEN-ID :separator]]
    (for [i 1 LIMIT]
      (when (commands.find (.. SLOT-PREFIX i)) (table.insert items (.. SLOT-PREFIX i))))
    (when (and (= (length items) 2) (commands.find NONE-ID)) (table.insert items NONE-ID))
    (table.insert items :separator)
    (table.insert items CLEAR-ID)
    items))

(fn symbol-of [f id]
  "Symbol der Dateiart für einen Eintrag der Liste (wie Reiter und Projektbrowser)."
  (let [index (slot-index id)
        path (and index f f.recent-files (. f.recent-files.list index))]
    (and path (emodel.file-symbol path))))

(fn counts [f]
  (let [r (and f f.recent-files)]
    (values (if r (length r.list) 0) (if r (length r.closed) 0))))

(fn register-commands []
  (when (= 0 (let [(n _) (counts (. engine.state :editor))] n))
    (commands.register {:id NONE-ID :label (t :app.frame.recent_none) :group (t :app.frame.group_file)
                        :callback "command" :order 30 :palette false :enabled false}))
  (commands.register {:id CLEAR-ID :label (t :app.frame.cmd_recent_clear) :group (t :app.frame.group_file)
                      :callback "command" :order 41 :enabled (fn [ctx] (> (or ctx.recent-count 0) 0))})
  (commands.register {:id REOPEN-ID :label (t :app.frame.cmd_reopen_closed) :group (t :app.frame.group_file)
                      :callback "command" :order 42 :enabled (fn [ctx] (> (or ctx.closed-count 0) 0))}))

{: LIMIT : CLEAR-ID : REOPEN-ID : NONE-ID : observe : reopen : open-slot : slot-index : clear : menu-items
 : symbol-of : register-commands : counts : read-lines : file-path}
