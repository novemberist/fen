;; Skripteditor für Fennel. Zusammensetzung aus dem Zellraster (Ansicht in ui_widgets_code_cells), Textfeldern (für
;; Suchen und Ersetzen), Knöpfen, der Konsole (für Meldungen) und dem Dokumentmodell mit dem Format :text
;; (text_document.fnl): Rückgängig und Wiederholen über die Geschichte, Tippen als offene Gruppe mit `replace`,
;; Speichern mit Schutz vor fremden Änderungen.
;;
;;   (local code (require :ui_widgets_code))
;;   (code.add-root :main root routes)   ; Wächter :code (mit :basic :window :form :data-cells :editor-console :scrollbar)
;;   (local editor (code.create {:parent root :rect [20 20 1240 680] :path "assets/code/example.fnl"
;;                               :font fonts.mono :size 13 :on-change "geaendert" :on-save "gespeichert"}))
;;   (code.text editor) (code.position editor) (code.set-caret editor 12)
;;   ;; je Schritt einmal am Ende: (ui.step callbacks)
;;
;; Eingabe: Das Quelltextgitter hat den Fokus und nimmt Getipptes selbst an (engine.set-text-input, Betrieb 1);
;; Steuerzeichen und Tasten behandelt dieses Modul. Sein Zustand liegt in engine.state (F5).
;;
;; Im Editor: Mit :session und :entry (aus editor_session.fnl) laufen Befehle, Gruppen, Rückgängig, Speichern und
;; Neuladen über die Sitzung; der gespeicherte Stand wird nachgeführt. Textänderungen bleiben dabei in der Geschichte
;; des Dokuments (`run-text`), nicht in der editorweiten Liste (Datei-, Szenen- und Einstellungsaktionen); Strg+Z
;; nimmt nur diesen Text zurück. Mehrere Instanzen dürfen nebeneinander stehen (eine je
;; Dokument): Nur die fokussierte schaltet die Texteingabe ein, die übrigen sind versteckt
;; (engine.set-element-hidden an ihrer Wurzel).
(local {: t} (require :lang))
(local engine (require :engine))
(local bit (require :bit))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local basic (require :ui_widgets_basic))
(local form (require :ui_widgets_form))
(local console-log (require :ui_widgets_editor_console))
(local window (require :ui_widgets_window))
(local bar (require :ui_widgets_window_bar))
(local cells-view (require :ui_widgets_code_cells))
(local model (require :ui_widgets_code_model))
(local selection (require :text_selection))
(local text-search (require :text_search))
(local fennel-lexer (require :fennel_lexer))
(local documents (require :documents))
(local session-lib (require :editor_session))
(local theme (require :ui_theme))
(local layout (require :ui_widgets_window_layout))
(local hover (require :ui_widgets_code_hover))
(local complete (require :ui_widgets_code_complete))
(local symbols (require :ui_widgets_code_symbols))
(local metrics (require :ui_metrics))
(local view (require :ui_widgets_code_view))
(local panels (require :ui_widgets_code_panels))
(local marks (require :ui_widgets_code_marks))
(require :text_document)


(fn next-prefix []
  (let [state (view.store)]
    (set state.counter (+ state.counter 1))
    (.. "script-" state.counter)))

;; --- Sitzung: Schreiben über editor_session statt am Dokumentmodell vorbei ---

(fn document-of [editor]
  "Das Dokument dieses Editors; mit Sitzung der Eintrag, dessen Dokument nach einem Neuladen ausgetauscht wird."
  (or (and editor.entry editor.entry.doc) editor.doc))

(fn in-session? [editor]
  (and editor.session editor.entry))

(fn doc-run [editor command]
  (if (in-session? editor)
      (session-lib.run-text editor.session editor.entry command)
      (documents.run (document-of editor) command)))

(fn doc-replace [editor command]
  (if (in-session? editor)
      (session-lib.replace-text editor.session editor.entry command)
      (documents.replace (document-of editor) command)))

(fn doc-begin-group [editor label]
  (if (in-session? editor)
      (session-lib.begin-text-group editor.session editor.entry label editor)
      (documents.begin-group (document-of editor) label)))

(fn doc-end-group [editor]
  (if (in-session? editor)
      (session-lib.end-text-group editor.session editor.entry)
      (documents.end-group (document-of editor))))

(fn doc-save [editor force]
  (if (in-session? editor)
      (session-lib.save editor.session editor.entry force)
      (documents.save (document-of editor) nil force)))

(fn doc-undo [editor]
  ;; Im Editor wirkt Rückgängig nur auf den Text dieses Dokuments, nie auf die editorweite Liste (dort stehen
  ;; Dateianlagen und Szenenschritte). Textänderungen leben allein in der Geschichte des Dokuments; die Liste bleibt
  ;; unberührt, es gibt nichts beiseitezulegen.
  (if (in-session? editor)
      (session-lib.undo-document editor.session (document-of editor))
      (documents.undo (document-of editor))))

(fn doc-redo [editor]
  (if (in-session? editor)
      (session-lib.redo-document editor.session (document-of editor))
      (documents.redo (document-of editor))))

;; --- Meldungen und Status ---

(fn call-external [editor name]
  (let [callback (and editor.callbacks name (. editor.callbacks name))]
    (when callback (callback editor))))

(fn line-total [editor]
  "Zahl der Zeilen des Texts wie in der Statuszeile des Editors (editor_session.line-count): Ein abschließender
  Zeilenwechsel beginnt keine neue Zeile; die leere Zeile dahinter, in der die Marke stehen kann, zählt nicht. Sonst
  meldete das Öffnen 251 Zeilen, die Statuszeile 250."
  (let [count (length editor.lines)]
    (if (and (> count 0) (= (. editor.lines count) "")) (- count 1) count)))

(fn clipped-columns [editor]
  "Zahl der Spalten, nach denen das Gitter Zeilen abschneidet, oder nil: Bei vielen Zeilen weichen die Spalten
  (`grid-shape`, Zellgrenze des Rasters); längere Zeilen bleiben bearbeitbar, sind aber dahinter unsichtbar."
  (let [columns (and editor.view editor.view.code-columns)]
    (when (and columns (> (or editor.longest 0) columns)) columns)))

(fn update-status [editor]
  "Schreibt Datei, Zeile, Spalte, Zeilenzahl und Änderungsstand in die Statuszeile. Ändert sich die Lage der Marke,
  ruft sie :on-status (der Editor führt seine Statuszeile nach). Die Herkunft eines Namens steht im Hinweisfenster
  (ui_widgets_code_hover), nicht hier."
  (let [line (model.line-of editor.starts editor.caret)
        line-text (or (. editor.lines line) "")
        column (model.display-column line-text (- editor.caret (. editor.starts line)) editor.tab)
        dirty (let [doc (document-of editor)] (and doc (documents.dirty? doc)))
        fields {:path (or editor.path (t :w.code.no_file)) :line (tostring line)
                :column (tostring (+ column 1)) :lines (tostring (line-total editor))
                :state (if dirty (t :w.code.state_changed) (t :w.code.state_saved))}]
    ;; Abgeschnittene Spalten: Hinweis am Ende der Statuszeile statt still.
    (basic.set-text editor.status
                    (.. (t (if (= (line-total editor) 1) :w.code.status_one :w.code.status) fields)
                        (let [clipped (clipped-columns editor)]
                          (if clipped (t :w.code.clipped {:columns (tostring clipped)}) ""))))
    (let [place (.. line ":" column)]
      (when (not= place editor.status-place)
        (set editor.status-place place)
        (call-external editor editor.on-status)))))

(fn search-status [editor]
  (let [search editor.search]
    (basic.set-text editor.search-status
                    (if (> (length search.query) 0)
                        (if (> search.count 0)
                            (if search.current
                                (t :w.code.hits_current {:count (tostring search.count) :current (tostring search.current)})
                                (t :w.code.hits {:count (tostring search.count)}))
                            (t :w.code.no_hit))
                        (if search.case (t :w.code.case_whole) (t :w.code.case_ignore))))))

(fn log [editor text level notify quiet]
  "Hängt eine Meldung an die Konsole. `level` ist der Meldungsgrad: 0 gewöhnlich, 2 gedämpft, 3 Fehler, 4 Erfolg;
  die Paletteplätze kommen aus den Codefarben des Themas. Ein Fehler klappt den Kasten „Meldungen“ auf, außer mit
  `quiet` (Suche ohne Treffer: das sagt schon die Suchzeile)."
  (let [fore (case (or level 0)
               2 (theme.cell-index :comment)
               3 (theme.cell-index :error)
               4 (theme.cell-index :string)
               _ (theme.cell-index :name))]
    (when (and editor.console (engine.element? editor.console.root))
      (console-log.append editor.console text {:fore fore})
      (when panels.messages-changed (panels.messages-changed editor text (and (= level 3) (not quiet)))))))

(fn changed [editor]
  (update-status editor)
  (call-external editor editor.on-change))

(fn refresh-matches [editor]
  "Sucht alle Vorkommen der Suchanfrage (text_search, literal)."
  (let [result []
        search editor.search
        query search.query]
    (when (> (length query) 0)
      (var at 0)
      (var done false)
      (while (not done)
        (let [(first last) (text-search.find-text editor.text query at search.case search.whole)]
          (if first
              (do (table.insert result [first last]) (set at last))
              (set done true)))))
    (set editor.matches result)
    (set search.count (length result))
    result))

(fn sync-text [editor]
  "Führt Text, Zeilen und Ansicht nach einer Dokumentänderung nach."
  (let [doc (document-of editor)
        old-lines editor.lines old-marks editor.marked old-matches editor.match-lines]
    (set editor.text (documents.text doc))
    (set editor.revision (documents.revision doc))
    (set editor.anchor (model.snap editor.text editor.anchor))
    (set editor.caret (model.snap editor.text editor.caret))
    (view.reindex editor)
    (hover.forget editor)
    (refresh-matches editor)
    (view.ensure-capacity editor)
    (view.render-change editor old-lines old-marks old-matches)
    (view.widen editor)
    (view.fit-bars editor)
    (view.reveal editor)
    (search-status editor)
    (update-status editor)))

;; --- Tippen als Gruppe mit `replace` ---

(fn end-run [editor]
  (when editor.run
    (doc-end-group editor)
    (set editor.run nil)))

(fn start-run [editor]
  (let [(low high) (model.selection-bounds editor.anchor editor.caret)]
    (doc-begin-group editor (t :w.code.typing))
    ;; Eine Auswahl liegt als gewählter Text im Lauf: Tippen ersetzt sie, Rücktaste und Entf löschen genau sie (begänne
    ;; der Lauf mit leerem Text an Stelle 0, nähme die Rücktaste ein Zeichen davor, Entf eines dahinter dazu).
    (let [original (editor.text:sub (+ low 1) high)
          forward (>= editor.caret editor.anchor)]
      (set editor.run {:start low : original :text original
                       :caret (if forward (length original) 0) :anchor (if forward 0 (length original))}))))

(fn ensure-run [editor]
  (let [(low high) (model.selection-bounds editor.anchor editor.caret)
        run editor.run]
    (if (and run (>= low run.start) (<= high (+ run.start (length run.text))))
        run
        (do (end-run editor) (start-run editor) editor.run))))

(fn commit-run [editor]
  (let [run editor.run
        (units reason) (doc-replace editor {:do :replace
                                            :from run.start
                                            :to (+ run.start (length run.original))
                                            :text run.text})]
    (if units
        (do
          (set editor.caret (+ run.start run.caret))
          (set editor.anchor (+ run.start (or run.anchor run.caret)))
          (sync-text editor)
          (changed editor)
          true)
        (do (log editor (or reason (t :w.code.change_rejected)) 3) (end-run editor) false))))

(fn run-bounds [run]
  (values (math.min (or run.anchor 0) run.caret) (math.max (or run.anchor 0) run.caret)))

(fn insert-text [editor piece]
  (let [run (ensure-run editor)]
    (let [(low high) (run-bounds run)]
      (set run.text (.. (run.text:sub 1 low) piece (run.text:sub (+ high 1))))
      (set run.caret (+ low (length piece)))
      (set run.anchor run.caret))
    (commit-run editor)))

(fn delete-back [editor]
  (let [run (ensure-run editor)]
    (let [(low high) (run-bounds run)]
      (if (< low high)
          (do (set run.text (.. (run.text:sub 1 low) (run.text:sub (+ high 1))))
              (set run.caret low) (set run.anchor low))
          (= run.caret 0)
          (when (> run.start 0)
            ;; Ein Zeichen vor dem Lauf: der Lauf beginnt eine Stelle früher, sein Text bleibt.
            (let [before (selection.char-before editor.text run.start)]
              (set run.original (.. (editor.text:sub (+ before 1) run.start) run.original))
              (set run.start before)))
          (let [at (selection.char-before run.text run.caret)]
            (set run.text (.. (run.text:sub 1 at) (run.text:sub (+ run.caret 1))))
            (set run.caret at) (set run.anchor at))))
    (commit-run editor)))

(fn delete-forward [editor]
  (let [run (ensure-run editor)]
    (let [(low high) (run-bounds run)]
      (if (< low high)
          (do (set run.text (.. (run.text:sub 1 low) (run.text:sub (+ high 1))))
              (set run.caret low) (set run.anchor low))
          (>= run.caret (length run.text))
          (let [after (+ run.start (length run.text))]
            (when (< after (length editor.text))
              (let [stop (selection.char-after editor.text after)]
                (set run.original (.. run.original (editor.text:sub (+ after 1) stop))))))
          (let [stop (selection.char-after run.text run.caret)]
            (set run.text (.. (run.text:sub 1 run.caret) (run.text:sub (+ stop 1))))
            (set run.anchor run.caret))))
    (commit-run editor)))

(fn current-indent [editor]
  (model.indent-of (or (. editor.lines (model.line-of editor.starts editor.caret)) "")))

(fn newline [editor]
  (insert-text editor (.. "\n" (current-indent editor))))

(fn copy [editor cut]
  (let [(low high) (model.selection-bounds editor.anchor editor.caret)]
    (when (< low high)
      (engine.set-clipboard-text (editor.text:sub (+ low 1) high))
      (when cut (insert-text editor "")))))

(fn paste [editor]
  (let [raw (or (engine.clipboard-text) "")]
    (when (> (length raw) 0)
      (insert-text editor (string.gsub raw "\r\n" "\n")))))

(fn move-to [editor offset extend]
  "Setzt die Marke (Byteposition, geklemmt); extend lässt den Anker stehen."
  (end-run editor)
  (complete.close editor)
  (set editor.goal nil)
  (let [old editor.marked
        offset (model.snap editor.text offset)]
    (set editor.caret offset)
    (when (not extend) (set editor.anchor offset))
    (view.render-marks-change editor old)
    (view.reveal editor)
    (update-status editor)))

(fn set-caret [editor offset extend]
  "Setzt die Marke; extend lässt den Anker stehen."
  (move-to editor offset extend))

(fn select-word [editor offset]
  "Doppelklick: das Wort an der Stelle markieren."
  (let [(low high) (selection.word-bounds editor.text offset)]
    (move-to editor low false)
    (move-to editor high true)))

(fn select-all [editor]
  (end-run editor)
  (complete.close editor)
  (set editor.goal nil)
  (let [old editor.marked]
    (set editor.anchor 0)
    (set editor.caret (length editor.text))
    (view.render-marks-change editor old)
    (view.reveal editor)
    (update-status editor)))

(fn move-char [editor direction extend]
  (let [(low high) (model.selection-bounds editor.anchor editor.caret)]
    (if (and (< low high) (not extend))
        (move-to editor (if (< direction 0) low high) false)
        (move-to editor (if (< direction 0) (selection.char-before editor.text editor.caret)
                              (selection.char-after editor.text editor.caret))
                 extend))))

(fn move-word [editor direction extend]
  (let [(low high) (model.selection-bounds editor.anchor editor.caret)]
    (if (and (< low high) (not extend))
        (move-to editor (if (< direction 0) low high) false)
        (move-to editor (if (< direction 0) (selection.word-before editor.text editor.caret)
                              (selection.word-after editor.text editor.caret))
                 extend))))

(fn move-vertical [editor delta extend]
  (end-run editor)
  (let [line (model.line-of editor.starts editor.caret)
        line-text (or (. editor.lines line) "")
        column (or editor.goal
                   (model.display-column line-text (- editor.caret (. editor.starts line)) editor.tab))
        wanted (math.max 1 (math.min (+ line delta) (length editor.lines)))
        text (or (. editor.lines wanted) "")
        offset (+ (. editor.starts wanted) (model.offset-at-column text column editor.tab))]
    (move-to editor offset extend)
    (set editor.goal column)
    ))

(fn page-lines [editor]
  (let [(_ _ _ height) (engine.element-rect editor.view.grid)]
    (math.max 1 (- (math.floor (/ height editor.row-height)) 1))))

(fn place-after-change [editor before]
  "Nach Rückgängig und Wiederholen folgen Marke und Auswahlanker dem Text, statt an der alten
  Bytestelle zu bleiben (dort landete das nächste Zeichen woanders). Die geänderte Stelle folgt aus dem gemeinsamen
  Anfang und Ende von altem und neuem Text: Eine Marke davor bleibt, eine dahinter rückt um den Längenunterschied, eine
  darin oder an ihrem Rand (man tippte gerade dort) steht danach am Ende der Stelle (wie Godot und VS Code). So bleibt
  auch die Zeile gewählt, wenn das Rückgängig weiter oben einen Namen ändert."
  (let [after (documents.text (document-of editor))
        old-length (length before)
        new-length (length after)
        limit (math.min old-length new-length)]
    (var head 0)
    (while (and (< head limit) (= (string.byte before (+ head 1)) (string.byte after (+ head 1))))
      (set head (+ head 1)))
    (var tail 0)
    (while (and (< tail (- limit head))
                (= (string.byte before (- old-length tail)) (string.byte after (- new-length tail))))
      (set tail (+ tail 1)))
    ;; Teilen altes und neues Zeichen nur ihr Folgebyte (é gegen ũ), gehört es zur Änderung: tail bis zu einer
    ;; Zeichengrenze zurücknehmen, sonst stünde die Marke vor dem geänderten Zeichen.
    (while (and (> tail 0)
                (let [byte (string.byte after (+ (- new-length tail) 1))] (and byte (>= byte 128) (< byte 192))))
      (set tail (- tail 1)))
    (let [old-end (- old-length tail)
          new-end (- new-length tail)
          moved (fn [at]
                  (if (< at head) at
                      (> at old-end) (+ at (- new-length old-length))
                      new-end))]
      (set editor.caret (model.snap after (moved editor.caret)))
      (set editor.anchor (model.snap after (moved editor.anchor)))
      (set editor.goal nil))))

(fn undo [editor callbacks]
  "Nimmt den letzten Schritt zurück (eine offene Tippgruppe zuerst). Liefert true und die Aktion oder false und den
  Grund (für die Statuszeile der Anwendung)."
  (end-run editor)
  (let [before editor.text
        (units action) (doc-undo editor)]
    (if units
        (do (place-after-change editor before)
            (sync-text editor) (log editor (t :w.code.undone) 2) (changed editor) (values true action))
        (do (log editor (or action (t :w.code.nothing_to_undo)) 3) (values false action)))))

(fn redo [editor callbacks]
  "Wiederholt den zuletzt zurückgenommenen Schritt. Liefert true und die Aktion oder false und den Grund."
  (end-run editor)
  (let [before editor.text
        (units action) (doc-redo editor)]
    (if units
        (do (place-after-change editor before)
            (sync-text editor) (log editor (t :w.code.redone) 2) (changed editor) (values true action))
        (do (log editor (or action (t :w.code.nothing_to_redo)) 3) (values false action)))))

;; --- Dokument binden ---

(fn use-document [editor doc path]
  (set editor.doc doc)
  (set editor.path path)
  (set editor.text (documents.text doc))
  (set editor.revision (documents.revision doc))
  (set editor.caret 0)
  (set editor.anchor 0)
  (set editor.goal nil)
  (set editor.run nil)
  (set editor.marked {})
  (set editor.match-lines {})
  (view.reindex editor)
  (refresh-matches editor)
  ;; Neu angelegt ist das Gitter schon gezeichnet (sonst ein zweiter Durchgang über alle Zeilen).
  (when (not (view.ensure-capacity editor))
    (cells-view.clear-range editor.view 1 editor.view.rows)
    (cells-view.render-range editor.view 1 editor.view.rows))
  (set editor.longest (view.longest-line editor.lines editor.tab))
  ;; Zeilen breiter als das Gitter (beim Anlegen 80 Spalten): neu anlegen wie nach dem Tippen (sync-text); sonst
  ;; klemmte die Engine den waagrechten Bildlauf an Spalte 80.
  (view.widen editor)
  (set editor.marked (view.marks editor))
  (set editor.match-lines (view.match-lines editor))
  (cells-view.scroll editor.view 0 0)
  (view.fit-bars editor)
  (view.cancel-glide editor)
  (search-status editor)
  (update-status editor)
  (view.settle-garbage editor))

(fn bind [editor entry]
  "Hängt den Editor an einen Eintrag der Sitzung (macht das Dokument der Sitzung zum gezeigten). Ohne Sitzung bleibt
  der Editor bei seinem Dokument."
  (set editor.entry entry)
  (set editor.session (and entry editor.session))
  ;; Hat `create` dasselbe Dokument eben schon geöffnet, wird nicht ein zweites Mal gezeichnet.
  (when (and entry (not (and (= entry.doc editor.doc) (= entry.path editor.path))))
    (use-document editor entry.doc entry.path))
  editor)

(fn sync [editor]
  "Führt die Anzeige nach einer Änderung außerhalb dieses Editors nach (Rückgängig der Sitzung, fremde Änderung, Neu
  laden). Tauscht die Sitzung das Dokument aus, wird neu gebunden. Liefert true bei Änderung; kostet je Schritt einen
  Zahlenvergleich."
  (let [doc (document-of editor)]
    (when (and doc (not editor.run))
      (if (not= doc editor.doc)
          (do (use-document editor doc (or (and editor.entry editor.entry.path) editor.path)) true)
          (when (not= editor.revision (documents.revision doc))
            (sync-text editor)
            true)))))

(fn text-field-active? []
  (let [state (. engine.state :ui-text)]
    (and state state.active (engine.element? state.active))))

(fn other-grid-focused? [editor]
  "Ob ein anderes Zellraster dieses Moduls den Fokus hat (mehrere Editoren). Dann darf dieser seine Texteingabe
  nicht ausschalten: die Eingabe gilt für den ganzen Prozess, und der fokussierte Editor schaltet sie ein."
  (let [focused (engine.focused-element)]
    (var found false)
    (each [_ other (ipairs (. (view.store) :records)) &until found]
      (when (and (not= other editor) (= (. other :view :grid) focused)) (set found true)))
    found))

(fn release-input [editor]
  "Das Raster geht, während es Text annahm: `handle` läuft dann nicht mehr, der Textbetrieb bliebe an und die Maske
  „Text“ ließe alle Einzeltasten ruhen."
  (when (and editor.input (not (text-field-active?)) (not (other-grid-focused? editor)))
    (engine.set-text-input false)
    (engine.set-text-input-mode 0)
    (set editor.input false)))

(fn remove [editor]
  "Entfernt die Elemente dieses Editors und meldet ihn aus der Liste ab (ein geschlossenes Dokument)."
  (release-input editor)
  ;; Code-Hilfe: Hinweis und Liste schließen, die gemerkte Übersetzung und den Index mit dem Editor freigeben.
  (hover.close editor)
  (complete.close editor)
  (set editor.assist-state nil)
  (set editor.scroll-marks nil)
  (when (and editor.root (engine.element? editor.root)) (engine.remove-element editor.root))
  (let [records (. (view.store) :records)]
    (for [index (length records) 1 -1]
      (when (= (. records index) editor) (table.remove records index))))
  editor)

(fn open [editor path callbacks]
  "Öffnet eine Datei als Dokument (oder gibt das schon offene zurück) und zeigt sie an."
  (let [(doc cause) (documents.open-file :text path engine.asset-file)]
    (if (not doc)
        (do (log editor (or cause (t :w.code.unreadable {:path path})) 3) nil)
        (do
          (use-document editor doc path)
          (log editor (t (if (= (line-total editor) 1) :w.code.opened_one :w.code.opened)
                         {:path path :lines (tostring (line-total editor))}) 4)
          doc))))

(fn open-text [editor text name]
  "Zeigt einen Text ohne Datei (für Drehbücher und neue Puffer)."
  (let [(doc cause) (documents.open :text text name)]
    (if (not doc)
        (do (log editor (or cause (t :w.code.text_unreadable)) 3) nil)
        (do (use-document editor doc nil) (log editor (t :w.code.new {:name name}) 4) doc))))

(fn file-text [path]
  (let [handle (io.open path "rb")]
    (when handle
      (let [text (handle:read "*a")]
        (handle:close)
        text))))

;; --- Konflikt: fremder Stand und eigener Stand zur Wahl ---

(fn conflict-live? [editor]
  (let [conflict editor.conflict]
    (and conflict conflict.dialog (not conflict.dialog.closed)
         (engine.element? conflict.dialog.root))))

(fn remove-conflict-dialog [editor]
  "Schließt und entfernt den Konfliktdialog (auch wenn der Dialog ihn schon geschlossen hat)."
  (let [conflict editor.conflict]
    (when conflict
      (let [dialog conflict.dialog]
        (when (and dialog (engine.element? dialog.root))
          (when (not dialog.closed) (window.dialog-close dialog nil))
          (window.dialog-remove dialog)))
      (set editor.conflict nil)))
  editor)

(fn open-conflict [editor]
  "Zeigt beide Stände: die Datei auf der Platte und den ungespeicherten Stand. Wahl: neu laden, trotzdem schreiben
  oder abbrechen. Liefert den Konflikteintrag oder false, wenn schon einer offen ist."
  (if (conflict-live? editor)
      (do (log editor (t :w.code.conflict_open) 3) false)
      (let [path editor.path
            document (document-of editor)
            disk (file-text (or (and document document.file) path))]
        (if (not disk)
            (do (log editor (t :w.code.cannot_read {:path path}) 3) false)
            (let [area (or editor.area [1280 720])
                  width (math.min 980 (math.max 400 (- (. area 1) 40)))
                  height (math.min 560 (math.max 260 (- (. area 2) 40)))
                  x (math.floor (/ (- (. area 1) width) 2))
                  y (math.floor (/ (- (. area 2) height) 2))
                  prefix editor.prefix
                  dialog (window.dialog-open {:area area :rect [x y width height]
                                              :title (t :w.code.disk_changed {:path path})
                                              :accept (t :w.code.reload) :cancel (t :w.code.cancel)
                                              :on-accept (.. prefix ".conflict-reload")
                                              :on-cancel (.. prefix ".conflict-abort")})
                  (bx by bw bh) (engine.element-rect dialog.body)
                  gap (metrics.get :padding)
                  label-height (metrics.get :field-height)
                  button-height (metrics.get :dialog-button-height)
                  field-width (math.max 80 (math.floor (/ (- bw gap) 2)))
                  field-height (math.max 60 (- bh label-height button-height gap 4))
                  field-y (+ by label-height)
                  left-x bx
                  right-x (+ bx field-width gap)]
              (basic.label {:parent dialog.body :rect [left-x by field-width label-height]
                            :text (t :w.code.disk_file) :role :dim
                            :font editor.font :size (metrics.get :font-body)})
              (basic.label {:parent dialog.body :rect [right-x by field-width label-height]
                            :text (t :w.code.your_state) :role :dim
                            :font editor.font :size (metrics.get :font-body)})
              (let [disk-field (form.text-area {:parent dialog.body
                                                :rect [left-x field-y field-width field-height]
                                                :text disk :read-only true
                                                :font editor.font :size editor.size})
                    local-field (form.text-area {:parent dialog.body
                                                 :rect [right-x field-y field-width field-height]
                                                 :text (documents.text document) :read-only true
                                                 :font editor.font :size editor.size})]
                (basic.button {:parent dialog.body
                               :rect [left-x (+ by bh (- button-height)) 190 button-height]
                               :text (t :w.code.write_anyway) :symbol "save" :symbol-size (metrics.get :icon-size-small)
                               :on-click (.. prefix ".conflict-overwrite")})
                (set editor.conflict {:dialog dialog :disk disk
                                      :local (documents.text document)
                                      :disk-field disk-field :local-field local-field})
                (log editor (t :w.code.conflict {:path path}) 3)
                editor.conflict))))))

(fn resolve-conflict [editor choice callbacks]
  "Löst einen offenen Konflikt: :reload nimmt den Stand der Platte, :overwrite schreibt den eigenen Stand,
  :abort lässt alles stehen. Liefert true bei Erfolg."
  (let [conflict editor.conflict
        doc (document-of editor)
        path editor.path]
    (if (not conflict)
        (do (log editor (t :w.code.no_conflict) 3) false)
        (case choice
          :overwrite
          (let [(ok reason) (doc-save editor true)]
            (if ok
                (do
                  (remove-conflict-dialog editor)
                  (update-status editor)
                  (log editor (t :w.code.written_anyway {:path path}) 4)
                  (call-external editor editor.on-save)
                  true)
                (do (log editor (or reason (t :w.code.not_saved)) 3) false)))
          :reload
          (if (in-session? editor)
              (let [(ok result) (session-lib.reload editor.session editor.entry true)]
                (remove-conflict-dialog editor)
                (if ok
                    (do
                      (bind editor editor.entry)
                      (log editor (t :w.code.reloaded_disk {:path path}) 4)
                      true)
                    (do (log editor (tostring (or result (t :w.code.reload_failed))) 3) false)))
              (do
                (documents.close doc)
                (let [(new-doc cause) (documents.open-file :text path engine.asset-file)]
                  (remove-conflict-dialog editor)
                  (if new-doc
                      (do
                        (use-document editor new-doc path)
                        (log editor (t :w.code.reloaded_disk {:path path}) 4)
                        true)
                      (do (log editor (or cause (t :w.code.reload_failed)) 3) false)))))
          _ (do
              (remove-conflict-dialog editor)
              (log editor (t :w.code.conflict_stays) 3)
              false)))))

;; --- Speichern und Neuladen ---

(fn save [editor callbacks]
  "Schreibt das Dokument zurück; lehnt ab, wenn die Datei sich fremd geändert hat, und zeigt dann beide Stände."
  (end-run editor)
  (if (not editor.path)
      (do (log editor (t :w.code.no_file_save) 3) false)
      (let [(ok result kind) (doc-save editor)]
        (if ok
            (do (update-status editor)
                (log editor (t :w.code.saved {:path editor.path}) 4)
                (call-external editor editor.on-save)
                true)
            ;; Der Konflikt steht im dritten Wert (documents.save) oder in der Tabelle der Sitzung, nicht im Wortlaut
            ;; der Meldung (sie wechselt mit der Sprache).
            (let [conflict (or (and (= (type result) :table) result.conflict) (= kind :conflict))]
              (if conflict
                  (do
                    (log editor (or (and (= (type result) :table) result.reason) result) 3)
                    ;; Mit Sitzung zeigt der Editor des Editors seinen Konfliktdialog (editor_documents.fnl).
                    (if (and editor.on-conflict editor.callbacks
                             (. editor.callbacks editor.on-conflict))
                        ((. editor.callbacks editor.on-conflict) editor editor.entry result)
                        (open-conflict editor))
                    false)
                  (do (log editor (or result (t :w.code.not_saved)) 3) false)))))))

(fn reload [editor callbacks]
  "Liest die Datei neu, wenn das Dokument gespeichert ist; meldet einen Konflikt statt zu überschreiben."
  (end-run editor)
  (let [path editor.path
        document (document-of editor)]
    (if (not path)
        (do (log editor (t :w.code.no_file_reload) 3) false)
        (let [current (file-text (or document.file path))]
          (if (not current)
              (do (log editor (t :w.code.cannot_read {:path path}) 3) false)
              (if (= current (documents.text document))
                  (do (log editor (t :w.code.reloaded_same) 2) true)
                  (if (and (documents.dirty? document) (not= current (or document.disk current)))
                      (do (log editor (t :w.code.disk_changed_unsaved {:path path}) 3)
                          (open-conflict editor)
                          false)
                      (documents.dirty? document)
                      (do (log editor (t :w.code.unsaved_stay {:path path}) 3) false)
                      (if (in-session? editor)
                          (let [(ok result) (session-lib.reload editor.session editor.entry true)]
                            (if ok
                                (do (bind editor editor.entry)
                                    (log editor (t :w.code.reloaded {:path path}) 4)
                                    true)
                                (do (log editor (tostring (or result (t :w.code.reload_failed))) 3) false)))
                          (let [(doc cause) (do (documents.close document)
                                                (documents.open-file :text path engine.asset-file))]
                            (if doc
                                (do (use-document editor doc path)
                                    (log editor (t :w.code.reloaded {:path path}) 4)
                                    true)
                                (do (log editor (or cause (t :w.code.reload_failed)) 3) false)))))))))))

;; --- Suchen und Ersetzen ---

(fn search-index [editor first]
  (var found nil)
  (each [index entry (ipairs editor.matches) &until found]
    (when (= (. entry 1) first) (set found index)))
  found)

(fn select-match [editor first last]
  (end-run editor)
  (set editor.goal nil)
  (let [old editor.marked]
    (set editor.anchor first)
    (set editor.caret last)
    (view.render-marks-change editor old))
  (view.reveal editor)
  (update-status editor))

(fn search-next [editor backwards]
  "Wählt den nächsten (backwards: vorigen) Treffer mit Umlauf."
  (let [search editor.search
        query search.query
        (low high) (model.selection-bounds editor.anchor editor.caret)]
    (if (= (length query) 0)
        (do (engine.focus-element (. editor.query :field)) false)
        (let [(first last _wrapped) (if backwards
                                        (text-search.find-text-before editor.text query low
                                                                      search.case search.whole)
                                        (text-search.find-text-wrapping editor.text query high
                                                                        search.case search.whole))]
          (if first
              (do (select-match editor first last)
                  (set search.current (search-index editor first))
                  (search-status editor)
                  true)
              (do (log editor (t :w.code.no_hit) 3 nil true) (search-status editor) false))))))

(fn set-query [editor text]
  "Setzt die Suchanfrage, hinterlegt die Treffer und wählt den ersten."
  (let [old-matches editor.match-lines]
    (set editor.search.query (or text ""))
    (when (and editor.query (not= editor.search.query (or (engine.element-text editor.query.field) "")))
      (form.set-text editor.query editor.search.query {}))
    (refresh-matches editor)
    (let [new-matches (view.match-lines editor)
          lines {}]
      (each [line _ (pairs old-matches)] (tset lines line true))
      (each [line _ (pairs new-matches)] (tset lines line true))
      (cells-view.render-set editor.view lines)
      (set editor.match-lines new-matches))
    (when (> editor.search.count 0)
      (let [entry (. editor.matches 1)]
        (select-match editor (. entry 1) (. entry 2))
        (set editor.search.current 1)))
    (search-status editor)))

(fn replace-one [editor]
  "Ersetzt die gewählte Stelle durch den Ersatztext und sucht weiter."
  (end-run editor)
  (let [search editor.search
        (low high) (model.selection-bounds editor.anchor editor.caret)]
    (if (< low high)
        (let [(units reason) (doc-run editor {:do :replace :from low :to high
                                              :text search.replacement})]
          (if units
              (do (set editor.caret low) (set editor.anchor low)
                  (sync-text editor) (changed editor)
                  (search-next editor false) true)
              (do (log editor (or reason (t :w.code.replace_rejected)) 3) false)))
        (search-next editor false))))

(fn replace-all [editor]
  "Ersetzt alle Treffer in einem Schritt der Geschichte."
  (end-run editor)
  (let [search editor.search]
    (if (= (length search.query) 0)
        (do (log editor (t :w.code.no_query) 3) false)
        (let [(text count) (text-search.replace-all-text editor.text search.query search.replacement
                                                          search.case search.whole)]
          (if (= count 0)
              (do (log editor (t :w.code.no_hit) 3 nil true) false)
              (let [(units reason) (doc-run editor {:do :set :text text})]
                (if units
                    (do (sync-text editor) (changed editor)
                        (log editor (t :w.code.replaced {:count (tostring count)}) 2 true)
                        (search-status editor) true)
                    (do (log editor (or reason (t :w.code.replace_rejected)) 3) false))))))))

;; --- Eingabe ---

(fn ctrl-key? [editor wanted]
  "Ob in diesem Schritt Strg mit der Taste `wanted` (Scancode) am Gitter ankam. Nach dem Ereignis, nicht nach
  gehaltenen Tasten: Ein Strg, das gerade gehalten wird, verschluckte sonst Leerzeichen (Gruppe editor_scripts, Fall
  f5). Strg+Leertaste (44): das getippte Leerzeichen ist keines, die Vorschlagsliste öffnet."
  (var found false)
  (for [index 1 (engine.ui-event-count) &until found]
    (let [(kind target _ _ _ _ _ _ _ _ key mods) (engine.ui-event index)]
      (when (and (= kind :key) (= key wanted) (= 1 (bit.band (or mods 0) 1)) (= target editor.view.grid))
        (set found true))))
  found)

(fn line-or-text-edge [editor home extend]
  "Pos1/Ende (Steuerzeichen 5, 6, 21, 23): mit Strg an Anfang bzw. Ende des Texts wie in VS Code und Godot, sonst an Anfang bzw. Ende der Zeile."
  (move-to editor
           ;; Die Engine liefert Pos1/Ende mit und ohne Strg als dasselbe Steuerzeichen; Strg wird gehalten gelesen (wie
           ;; ui_text): Über den Befehlskanal kommt das Steuerzeichen einen Schritt vor der Tastenflanke an, im Fenster
           ;; im selben Schritt, gehalten ist Strg in beiden Fällen.
           (if (or (engine.key-down? :lctrl) (engine.key-down? :rctrl))
               (if home 0 (length editor.text))
               home (model.home-offset editor.starts editor.text editor.caret)
               (model.end-offset editor.starts editor.text editor.caret))
           extend))

(fn apply-typed [editor content]
  ;; Code-Hilfe: jede Taste schließt den Hinweis; Strg+Leertaste kommt auch als Leerzeichen (verworfen).
  (hover.close editor)
  (var index 1)
  (while (<= index (length content))
    (let [byte (string.byte content index)]
      (if (>= byte 192)
          (let [start index]
            (set index (+ index 1))
            (while (and (<= index (length content)) (>= (string.byte content index) 128)
                        (< (string.byte content index) 192))
              (set index (+ index 1)))
            (let [piece (content:sub start (- index 1))]
              (insert-text editor piece)
              (complete.typed editor piece)))
          ;; Entf kommt als 127 (engine.typed-keys.delete); nur unter < 32 fügte Entf das Zeichen 127 in den Text ein.
          (or (< byte 32) (= byte 127))
          (do
            (when (not (or (= byte 8) (= byte 10))) (complete.close editor))
            (if
              (= byte 8) (do (delete-back editor) (complete.typed editor nil))
              (= byte 127) (delete-forward editor)
              (= byte 3) (move-char editor -1 false)
              (= byte 4) (move-char editor 1 false)
              (= byte 5) (line-or-text-edge editor true false)
              (= byte 6) (line-or-text-edge editor false false)
              ;; Enter übernimmt bei offener Vorschlagsliste, sonst neue Zeile.
              (= byte 10) (when (not (complete.enter editor)) (newline editor))
              (= byte 16) (select-all editor)
              (= byte 17) (move-char editor -1 true)
              (= byte 18) (copy editor false)
              (= byte 19) (move-char editor 1 true)
              (= byte 20) (move-word editor -1 false)
              (= byte 21) (line-or-text-edge editor true true)
              (= byte 22) (paste editor)
              (= byte 23) (line-or-text-edge editor false true)
              (= byte 24) (copy editor true)
              (= byte 25) (move-word editor 1 false)
              ;; Mit Sitzung führt die Anwendung Strg+Z über ihr Kürzel aus (nur den Text des fokussierten
              ;; Editors); der getippte Weg täte es sonst ein zweites Mal.
              (= byte 26) (when (not (in-session? editor)) (undo editor nil))
              (= byte 27) (move-word editor -1 true)
              (= byte 28) (move-word editor 1 true))
            (set index (+ index 1)))
          (do (when (not (and editor.assist (= byte 32) (ctrl-key? editor 44)))
                (insert-text editor (string.char byte))
                (complete.typed editor (string.char byte)))
              (set index (+ index 1)))))))

(fn origin-name [editor offset]
  "Name an offset für die Meldung „Keine Definition gefunden“."
  (let [(prefix) (symbols.prefix-at editor.text (+ offset 1))
        (rest) (editor.text:match (.. "^" symbols.NAME-BYTE "*") (+ offset 2))]
    (let [name (.. prefix (or rest ""))] (when (not= name "") name))))

(fn go-definition [editor offset]
  "F12 und Strg+Klick: zur Definition des Namens an offset. In dieser Datei Marke und Auswahl an den Namen der
  Definition; in einer Schicht über den Rückruf :on-definition der Angabe :assist (Ziel in editor.jump); sonst eine
  gedämpfte Meldung."
  (let [target (hover.definition editor offset)
        callback (and target target.path (= (type editor.assist) :table) editor.assist.on-definition
                      editor.callbacks (. editor.callbacks editor.assist.on-definition))]
    (if (and target target.offset)
        (do (move-to editor target.offset false)
            (move-to editor (+ target.offset (length target.name)) true)
            (log editor (t :w.code.jump {:path (or editor.path "") :line (tostring target.line)}) 2)
            target)
        callback
        (do (set editor.jump target) (callback editor) target)
        (do (log editor (t :w.code.no_definition {:name (or (and target target.name)
                                                            (origin-name editor offset) "?")}) 2)
            nil))))

(fn handle-key [editor key mods]
  (let [ctrl (= 1 (bit.band (or mods 0) 1))
        shift (= 2 (bit.band (or mods 0) 2))]
    ;; Code-Hilfe: eine offene Vorschlagsliste nimmt Pfeile, Bild, Tab und Escape; jede andere Taste schließt den
    ;; Hinweis (Strg+K öffnet ihn neu), F12 springt zur Definition, Strg+Leertaste öffnet die Liste.
    (when editor.assist (hover.close editor))
    (if (and editor.assist (complete.key editor key)) nil
        (and editor.assist ctrl (= key 44)) (complete.open editor true)
        (and editor.assist ctrl (= key 14)) (hover.show-at-caret editor)
        (and editor.assist (= key 69)) (go-definition editor (hover.caret-offset editor))
    (case key
      82 (move-vertical editor -1 shift)
      81 (move-vertical editor 1 shift)
      75 (move-vertical editor (- (page-lines editor)) shift)
      78 (move-vertical editor (page-lines editor) shift)
      _ (if ctrl
            (case key
              ;; Nur Strg+S; Strg+Umschalt+S („Speichern unter“) und Strg+Umschalt+Alt+S („Alle speichern“) gehören der
              ;; Anwendung. Mit Sitzung führt die Anwendung Strg+S aus (file.save), wie Strg+F und Strg+Y; sonst
              ;; speicherten beide, und die Konsole nennte es zweimal.
              22 (when (and (not shift) (not (= 4 (bit.band (or mods 0) 4))) (not (in-session? editor))) (save editor nil))
              ;; Mit Sitzung führt die Anwendung Strg+F aus (edit.find: sucht im fokussierten Bereich);
              ;; sonst trügen ihr Befehl und diese Taste dasselbe Kürzel.
              9 (when (not (in-session? editor)) (panels.open-search editor false))
              11 (panels.open-search editor true)
              ;; Wie Strg+Z (getippt) führt die Anwendung Wiederholen im fokussierten Editor aus.
              28 (when (not (in-session? editor)) (redo editor nil))
              ;; Strg+Umschalt+Z wiederholt wie in Godot und VS Code; mit Sitzung führt
              ;; es die Anwendung über ihr Kürzel aus (sonst zweimal).
              29 (when (and shift (not (in-session? editor))) (redo editor nil))
              _ nil)
            nil)))))

(fn drag-by [editor dx dy]
  "Zieht die Marke um das Pixel-Delta weiter (der Anker bleibt stehen). dx/dy sind Bildpunkte je Ereignis — auch
  bei vorgetäuschter Maus —, deshalb wird der Ort über die Schritte summiert (wie ui_text und die Fenster) und
  nicht an den Druckpunkt gehängt. Ein Schritt mit drag-move und hold zählt genau einmal."
  (let [scale (math.max 1e-6 (view.unit-scale))
        x (+ editor.drag.x (/ (or dx 0) scale))
        y (+ editor.drag.y (/ (or dy 0) scale))]
    (set editor.drag.x x)
    (set editor.drag.y y)
    (set editor.drag.step (engine.raw.engine_step_number))
    (let [offset (view.caret-from-point editor x y)]
      (when offset (move-to editor offset true)))))

(fn handle-events [editor]
  (for [index 1 (engine.ui-event-count)]
    (let [(kind target _related button x y dx dy wx wy key mods) (engine.ui-event index)]
      (when (and (= kind :wheel) (view.wheel-target? editor target))
        (when editor.assist (hover.forget editor) (complete.close editor))
        (view.wheel editor wx wy))
      ;; Escape schließt die Suchzeile auf Abruf (der Fokus kehrt ins Gitter zurück).
      ;; Eine offene Vorschlagsliste nimmt Escape allein (Code-Hilfe).
      (when (and editor.search-on-demand editor.search-open (= kind :key) (= key 41)
                 target (view.inside? target editor.root) (not (complete.open? editor)))
        (panels.close-search editor))
      (when (and target (view.inside? target editor.view.grid))
        (case kind
          :press (when (= button 1)
                   (let [offset (view.caret-from-point editor x y)]
                     (when editor.assist (hover.close editor))
                     (when offset
                       (let [shift (or (engine.key-down? :lshift) (engine.key-down? :rshift))]
                         (move-to editor offset shift))
                       (if (and editor.assist (or (engine.key-down? :lctrl) (engine.key-down? :rctrl)))
                           ;; Strg+Klick: zur Definition (wie Godot und VS Code); kein Ziehen
                           (go-definition editor offset)
                           (set editor.drag {:x x :y y :step (engine.raw.engine_step_number)})))))
          ;; Doppelklick markiert das Wort unter dem Zeiger (wie in Godot und den übrigen Editoren).
          :double-click (when (= button 1)
                          (let [offset (view.caret-from-point editor x y)]
                            (when offset (select-word editor offset))))
          ;; hold und drag-move desselben Schritts tragen dasselbe Delta; nur der erste zählt.
          :hold (when (and editor.drag (= button 1)
                           (not= editor.drag.step (engine.raw.engine_step_number)))
                  (drag-by editor dx dy))
          :drag-move (when (and editor.drag (= button 1)
                                (not= editor.drag.step (engine.raw.engine_step_number)))
                       (drag-by editor dx dy))
          :release (set editor.drag nil)
          :cancel (set editor.drag nil)
          :key (handle-key editor key mods)
          _ nil)))))

(fn handle [editor callbacks]
  (let [grid editor.view.grid
        focused (engine.focused-element)]
    (if (= focused grid)
        (do
          ;; Jeden Schritt: ui_text kann den Betrieb beim Verlassen eines Feldes ausgeschaltet haben (auch
          ;; nach F5, wenn der Modulzustand neu ist); der ausführliche Betrieb liefert die Steuerzeichen.
          (engine.set-text-input true)
          (engine.set-text-input-mode 1)
          (when (not editor.input)
            (set editor.input true)
            (set editor.caret-visible true))
          ;; Hat ein Feld (Dialog, Palette) das Getippte dieses Schritts schon
          ;; genommen und der Fokus kam danach erst zurück, liest das Raster es nicht noch einmal.
          (let [content ((. (require :ui_text) :take-typed))]
            (when (> (length content) 0) (apply-typed editor content))))
        (when (and editor.input (not (text-field-active?)) (not (other-grid-focused? editor)))
          ;; Der Fokus ist fort: die Tippfolge ist eine Gruppe und wird hier geschlossen (Rückgängig danach ganz).
          (end-run editor)
          (hover.close editor)
          (complete.close editor)
          (engine.set-text-input false)
          (engine.set-text-input-mode 0)
          (set editor.input false)))
    (when (and (not= focused grid) editor.drag) (set editor.drag nil))
    (handle-events editor)
    (view.glide-step editor)
    ;; Marken im Rollbalken (Treffer, Fehlerzeile): rechnet nur bei Änderung.
    (marks.update editor)))

;; --- Bau ---

(fn install-callbacks [editor callbacks]
  (when (not= editor.installed callbacks)
    (set editor.installed callbacks)
    (each [name handler (pairs editor.handlers)] (tset callbacks name handler))))

(fn create [options]
  "Baut den Editor. options: :parent :rect :path (oder :text/:name) :font :size :tab
  :on-change :on-save; im Editor dazu :session :entry :on-conflict (Rückrufname für den Konflikt der Sitzung).
  :highlight false zeigt Text ohne Fennelsyntaxfarben (project.game, .md, .txt, .json, .ui).
  :search-on-demand true legt die Suchwerkzeuge in die Zeile der Werkzeugleiste und zeigt sie erst mit
  (open-search) beziehungsweise Strg+F; :search-open true startet mit offener Suche.
  :assist true (oder {:functions Pfad der Datentabelle der Skript-Funktionen :on-definition Rückrufname}) schaltet
  die Code-Hilfe für Fennel ein: Hinweisfenster am Zeiger und mit Strg+K, Vorschlagsliste beim Tippen (Tab und Enter
  übernehmen, Strg+Leertaste), F12 und Strg+Klick springen zur Definition (in eine andere Datei über :on-definition mit
  editor; Ziel in (definition-target editor)). :on-status (Rückrufname) meldet eine neue Lage der Marke. Liefert den
  Eintrag."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 640 420]))
        prefix (next-prefix)
        font (or opts.font 0)
        size (or opts.size (metrics.get :font-mono))
        row-height (math.ceil (* size 1.4))
        advance (math.max 1 (engine.text-width "M" size font))
        demand (= opts.search-on-demand true)
        code-y (+ y (panels.toolbar-height demand) (panels.searchbar-height))
        ;; Vorläufig; `place-parts` am Ende von create setzt Gitter, Balken und Meldungen aus dem Rechteck.
        code-h (math.max 40 (- h (panels.toolbar-height demand) (panels.searchbar-height) (panels.messages-head)))
        code-rect [x code-y w code-h]
        ids {}
        spec [:free {:id (.. prefix ".surface") :rect [x y w h]}
              ;; Editoren stehen auf der Inhaltsfläche (`:view`), Leisten auf der Kopfleiste.
              [:box {:id (.. prefix ".background") :rect [x y w h] :style :view}]
              [:box {:id (.. prefix ".bar") :rect [x y w (panels.toolbar-height demand)] :style :toolbar}]
              [:box {:id (.. prefix ".search") :rect [x (+ y (panels.toolbar-height demand)) w (panels.searchbar-height)] :style :panel}]
              [:box {:id (.. prefix ".source") :rect code-rect :style :view}]]
        ;; Die Leiste des Editors trennt eine dezente Linie vom Reiterband darüber und vom Code darunter.
        _ (when demand
            (table.insert spec [:box {:id (.. prefix ".line-top") :rect [x y w 1] :style :separator}])
            (table.insert spec [:box {:id (.. prefix ".line-bottom") :rect [x (+ y (- (panels.toolbar-height demand) 1)) w 1]
                                      :style :separator}]))
        root (ui.build-under spec {:parent opts.parent :ids ids})
        editor {:prefix prefix :root root :rect [x y w h] :code-rect code-rect
                :background (. ids (.. prefix ".background")) :toolbar-band (. ids (.. prefix ".bar"))
                :search-band (. ids (.. prefix ".search")) :source-band (. ids (.. prefix ".source"))
                :line-top (. ids (.. prefix ".line-top")) :line-bottom (. ids (.. prefix ".line-bottom"))
                :area (or opts.area [1280 720]) :conflict nil :session opts.session :entry nil
                :font font :size size :row-height row-height :advance advance
                :tab (or opts.tab 2) :path nil :text "" :lines [""] :starts [0] :revision -1
                :tokens (fennel-lexer.fennel-document) :highlight (not= opts.highlight false)
                :lexer (if (= opts.highlight false) :plain :fennel) :caret 0 :anchor 0 :goal nil
                :caret-visible true :input false :drag nil :run nil :marked {} :match-lines {} :longest 0
                :glide nil :scroll-target nil
                :matches [] :installed nil :callbacks nil :handlers {}
                :on-change opts.on-change :on-save opts.on-save :on-conflict opts.on-conflict
                ;; Code-Hilfe nur mit dem Fennel-Lexer (sonst nähmen F12 und Strg+Leertaste Tasten ohne Wirkung)
                :assist (and (not= opts.highlight false) opts.assist)
                :on-status opts.on-status :assist-state nil :status-place nil
                :jump nil
                :search-on-demand (= opts.search-on-demand true)
                :vbar nil :hbar nil :grid-size nil :view-rect nil :messages-shown nil :messages-rows nil
                :search-open (and (= opts.search-on-demand true) (= opts.search-open true))
                :search {:query "" :replacement "" :case false :whole false :count 0 :current nil}}]
    (set editor.status (basic.label {:parent root :rect [(+ x 540) (+ y 8) (- w 548) 20]
                                     :text "" :role :dim :elide true :font font :size (metrics.get :font-body)}))
    (set editor.status-element (. editor.status :label))
    ;; Meldungen: eigener Grundton (:panel, eine Stufe der Grauleiter neben der Inhaltsfläche :view des
    ;; Codes, wie Godots untere Leiste „Ausgabe“ gegen den Editor) und eine Trennlinie darüber; der Kopf ist ein
    ;; ausklappbarer Abschnitt, die Ausgabe die kompakte Konsole ohne eigene Kopfzeile, mit ihrer Leiste.
    (let [mids {}
          my (+ code-y code-h)]
      (ui.build-under [:box {:id (.. prefix ".messages-back") :rect [x my w (panels.messages-head)] :style :panel}]
                      {:parent root :ids mids})
      (ui.build-under [:box {:id (.. prefix ".messages-line") :rect [x my w 1] :style :separator}]
                      {:parent root :ids mids})
      (set editor.messages-back (. mids (.. prefix ".messages-back")))
      (set editor.messages-line (. mids (.. prefix ".messages-line")))
      (set editor.messages (layout.disclosure {:parent root :rect [x my w (panels.messages-head)]
                                               :header-height (panels.messages-head) :text (t :w.code.messages)
                                               :expanded (panels.messages-open?)
                                               :on-change (.. prefix ".messages")}))
      (set editor.messages-preview (basic.label {:parent root :rect [x my 1 (panels.messages-head)] :text ""
                                                 :role :dim :elide true :font font
                                                 :size (metrics.get :font-body)}))
      (set editor.console (console-log.create {:parent editor.messages.body
                                               :rect [x (+ my (panels.messages-head)) w (* 3 row-height)]
                                               :rows 128 :font font :size size :rewrap true
                                               :compact true :title false})))
    (let [handlers editor.handlers]
      (fn add [name handler] (tset handlers (.. prefix "." name) handler))
      (add "save" (fn [_button _action] (save editor editor.callbacks)))
      (add "undo" (fn [_button _action] (undo editor editor.callbacks)))
      (add "redo" (fn [_button _action] (redo editor editor.callbacks)))
      (add "reload" (fn [_button _action] (reload editor editor.callbacks)))
      (add "find" (fn [_button _action] (panels.open-search editor false)))
      (add "search-close" (fn [_button _action] (panels.close-search editor)))
      (add "next" (fn [_button _action] (search-next editor false)))
      (add "back" (fn [_button _action] (search-next editor true)))
      (add "replace" (fn [_button _action] (replace-one editor)))
      (add "all" (fn [_button _action] (replace-all editor)))
      (add "query" (fn [_field text] (set-query editor text)))
      (add "replacement" (fn [_field text] (set editor.search.replacement (or text ""))))
      (add "case" (fn [toggle _action]
                     (set editor.search.case toggle.state.selected)
                     (set-query editor editor.search.query)))
      (add "word" (fn [toggle _action]
                    (set editor.search.whole toggle.state.selected)
                    (set-query editor editor.search.query)))
      (add "conflict-reload" (fn [_dialog _result]
                            (resolve-conflict editor :reload editor.callbacks)))
      (add "conflict-abort" (fn [_dialog _result]
                                  (resolve-conflict editor :abort editor.callbacks)))
      (add "conflict-overwrite" (fn [_button _action]
                                 (resolve-conflict editor :overwrite editor.callbacks)))
      ;; Kopf des Kastens „Meldungen“: Klick, Leertaste oder Eingabe klappen; der Zustand gilt für alle Editoren der
      ;; Sitzung (engine.state, übersteht F5).
      (add "messages" (fn [_section expanded] (panels.set-messages-open editor expanded))))
    ;; Editor (:search-on-demand): flache Werkzeugknöpfe wie in der Hauptleiste, Symbolgröße :icon-size.
    (let [sym (if demand (metrics.get :icon-size) (metrics.get :icon-size-small))
          bw (if demand (metrics.get :toolbar-button-width) 34)
          top (+ y (panels.editor-button-top demand))
          make (fn [key rect text symbol click]
                 (let [button (basic.button {:parent root :rect rect :text text :symbol symbol
                                             :symbol-size sym :on-click (.. prefix "." click)})]
                   (when demand (bar.flat-style button))
                   button))]
      (set editor.buttons
           (if demand
               ;; Eine Leistenrolle über allen Dokumenten. Im Editor fünf Symbolknöpfe wie über Szene, Material und
               ;; Umgebung (`:toolbar-button-width` × `:button-height`, ab `:padding`, dazwischen `:gap`), Name und
               ;; Kürzel im Hinweis.
               (let [h bw
                     pitch (+ bw (metrics.get :gap))
                     left (+ x (metrics.get :padding))
                     at (fn [i] [(+ left (* i pitch)) top bw h])
                     result {:save (make :save (at 0) "" "save" "save")
                             :undo (make :undo (at 1) "" "undo" "undo")
                             :redo (make :redo (at 2) "" "redo" "redo")
                             :reload (make :reload (at 3) "" "reload" "reload")
                             :search (make :search (at 4) "" "search" "find")}]
                 (each [key text (pairs {:save (t :w.code.save) :undo (t :w.code.undo) :redo (t :w.code.redo)
                                         :reload (t :w.code.reload) :search (t :w.code.search)})]
                   (basic.hint (. result key) text))
                 result)
               {:save (make :save [(+ x 6) top 100 (metrics.get :button-height)] (t :w.code.save) "save" "save")
                :undo (make :undo [(+ x 114) top bw (metrics.get :button-height)] "" "undo" "undo")
                :redo (make :redo [(+ x 152) top bw (metrics.get :button-height)] "" "redo" "redo")
                :reload (make :reload [(+ x 190) top bw (metrics.get :button-height)] "" "reload" "reload")
                :search (make :search [(+ x 228) top bw (metrics.get :button-height)] "" "search" "find")})))
    (set editor.query (form.text-field {:keep-focus true :parent root :rect [(+ x 6) (+ y (panels.toolbar-height demand) (metrics.get :gap)) 250 (metrics.get :field-height)]
                                        :text "" :placeholder (t :w.code.search) :font font :size size
                                        :on-change (.. prefix ".query")}))
    (set editor.replace (form.text-field {:keep-focus true :parent root :rect [(+ x 264) (+ y (panels.toolbar-height demand) (metrics.get :gap)) 250 (metrics.get :field-height)]
                                          :text "" :placeholder (t :w.code.replace) :font font :size size
                                          :on-change (.. prefix ".replacement")}))
    (tset editor.buttons :back
          (basic.button {:parent root :rect [(+ x 522) (+ y (panels.toolbar-height demand) (metrics.get :gap)) 30 (metrics.get :field-height)] :text ""
                         :symbol "arrow-left" :symbol-size (metrics.get :icon-size-small) :on-click (.. prefix ".back")}))
    (tset editor.buttons :forward
          (basic.button {:parent root :rect [(+ x 554) (+ y (panels.toolbar-height demand) (metrics.get :gap)) 30 (metrics.get :field-height)] :text ""
                         :symbol "arrow-right" :symbol-size (metrics.get :icon-size-small) :on-click (.. prefix ".next")}))
    (tset editor.buttons :replace
          (basic.button {:parent root :rect [(+ x 590) (+ y (panels.toolbar-height demand) (metrics.get :gap)) 84 (metrics.get :field-height)] :text (t :w.code.replace_button)
                         :on-click (.. prefix ".replace")}))
    (tset editor.buttons :all
          (basic.button {:parent root :rect [(+ x 678) (+ y (panels.toolbar-height demand) (metrics.get :gap)) 56 (metrics.get :field-height)] :text (t :w.code.all)
                         :on-click (.. prefix ".all")}))
    (set editor.case-toggle (basic.toggle {:parent root :rect [(+ x 742) (+ y (panels.toolbar-height demand) (metrics.get :gap)) 40 (metrics.get :field-height)]
                                           :text "Aa" :on-change (.. prefix ".case")}))
    (set editor.word-toggle (basic.toggle {:parent root :rect [(+ x 786) (+ y (panels.toolbar-height demand) (metrics.get :gap)) 40 (metrics.get :field-height)]
                                           :text "W" :on-change (.. prefix ".word")}))
    (set editor.search-status (basic.label {:parent root :rect [(+ x 832) (+ y (panels.toolbar-height demand) (metrics.get :gap)) (- w 838) (metrics.get :status-height)]
                                            :text "" :role :dim :elide true :font font :size (metrics.get :font-body)}))
    (set editor.search-status-element (. editor.search-status :label))
    ;; Schließen der Suchzeile (nur :search-on-demand sichtbar); Escape tut dasselbe.
    (set editor.close-search (basic.button {:parent root :rect [(+ x 896) (+ y (panels.toolbar-height demand) (metrics.get :gap)) (metrics.get :field-height) (metrics.get :field-height)]
                                            :text "" :symbol "window-close" :symbol-size (metrics.get :icon-size-small)
                                            :on-click (.. prefix ".search-close")}))
    ;; Der Schließen-Knopf gehört zur Suchzeile auf Abruf; ohne sie bleibt er verborgen.
    (engine.set-element-hidden (. editor.close-search :root) true)
    (set editor.view (let [(rows columns) (view.grid-shape (length editor.lines) 78)]
                       (cells-view.create {:parent root :rect code-rect :font font :size size
                                           :rows rows :columns columns :advance advance :row-height row-height})))
    (set editor.view.editor editor)
    ;; Ecke unter der Nummernspalte neben dem waagrechten Balken (fit-bars zeigt sie nur mit ihm).
    (let [pids {}]
      (ui.build-under [:box {:id (.. prefix ".gutter-patch") :rect [x y 1 1] :style :code-gutter
                             :pointer {:ignore true}}]
                      {:parent root :ids pids})
      (set editor.gutter-patch (. pids (.. prefix ".gutter-patch")))
      (engine.set-element-hidden editor.gutter-patch true)
      ;; Rad über der Nummernspalte: eine unsichtbare Fläche über den Nummern, links 4 dp frei. Die Spalte selbst nimmt
      ;; keine Treffer; liegt der Editor an einem Teiler, gehört dessen Griffzone sonst den Nummern.
      (ui.build-under [:box {:id (.. prefix ".gutter-wheel") :rect [x y 1 1] :color [0 0 0 0]
                             :pointer {:hit true :wheel true}}]
                      {:parent root :ids pids})
      (set editor.gutter-wheel (. pids (.. prefix ".gutter-wheel"))))
    (view.attach-bars editor)
    (table.insert (. (view.store) :records) editor)
    (if opts.path
        (open editor opts.path nil)
        (open-text editor (or opts.text "") (or opts.name "new.fnl")))
    (when opts.entry (bind editor opts.entry))
    ;; Teile aus dem Rechteck (Gitter mit Balken, Meldungen); die Suchzeile auf Abruf zeigt in Ruhe die Knöpfe.
    (panels.place-parts editor)
    editor))


(fn set-rect [editor rect]
  "Setzt das Rechteck des Editors neu, ohne Dokument, Marke oder Suchzustand zu verlieren: setzt die Teile, statt
  neu zu bauen."
  (set editor.rect rect)
  (panels.place-parts editor)
  ;; Eine andere Fläche beendet das Nachgleiten und lässt den Versatz scharf stehen (keine halben Bildpunkte).
  (when editor.glide
    (view.cancel-glide editor)
    (cells-view.scroll editor.view (cells-view.scroll-x editor.view)
                       (view.snap-y (cells-view.scroll-y editor.view))))
  editor)

(fn step [entry callbacks]
  (let [state (view.store)
        step-number (engine.raw.engine_step_number)]
    (when (not= state.step step-number)
      (set state.step step-number)
      (let [records state.records]
        (for [index (length records) 1 -1]
          (let [editor (. records index)]
            (if (not (engine.element? editor.root))
                (do
                  (release-input editor)
                  ;; Code-Hilfe: Liste und Hinweis sind eigene Wurzeln und gehen sonst nicht mit.
                  (hover.close editor)
                  (complete.close editor)
                  (set editor.assist-state nil)
                  (table.remove records index))
                (do
                  (set editor.callbacks callbacks)
                  (install-callbacks editor callbacks)
                  ;; Ein anderer Editor hat die Meldungen auf- oder zugeklappt (ein Zustand je Sitzung): nachziehen.
                  (when (not= editor.messages-shown (panels.messages-open?))
                    (panels.place-parts editor))
                  (handle editor callbacks)
                  (when editor.assist
                    (hover.step editor step-number)
                    (complete.step editor step-number)
                    ;; Zeitgrenze der Übersetzung (eigene Makros, Endlosschleife): eine gedämpfte Meldung je Textstand.
                    (when (and editor.assist-state editor.assist-state.limit)
                      (set editor.assist-state.limit nil)
                      (log editor (t :w.code.origin_limit) 2)))
                  (view.blink editor step-number)))))))))

(fn add-root [name root routes]
  "Nimmt die Wurzel in die Wurzelliste (Wächter :code mit :basic, :window (Kopf der Meldungen), :form, :data-cells,
  :editor-console, :scrollbar)."
  (widgets.ensure-root name root routes {:watches [:basic :window :form :data-cells :editor-console :scrollbar :code]})
  root)

(widgets.set-watch :code step)

;; --- Abfragen für Drehbücher und Werkzeuge ---

(fn text [editor]
  "Der Text des Dokuments, wie er gespeichert würde."
  (documents.text (document-of editor)))
(fn position [editor]
  "Zeile (ab 1) und Spalte (ab 1, Anzeigespalten) der Marke."
  (let [line (model.line-of editor.starts editor.caret)
        column (model.display-column (or (. editor.lines line) "")
                                     (- editor.caret (. editor.starts line)) editor.tab)]
    (values line (+ column 1))))
(fn selection-text [editor]
  "Der ausgewählte Text (leer ohne Auswahl)."
  (let [(low high) (model.selection-bounds editor.anchor editor.caret)]
    (editor.text:sub (+ low 1) high)))
(fn dirty? [editor]
  "Ob das Dokument anders ist als zuletzt gelesen oder gespeichert."
  (documents.dirty? (document-of editor)))
(fn set-text [editor content]
  "Setzt den Text an der Marke ein (wie Getipptes; eine eigene Gruppe, sofern keine offen ist)."
  (insert-text editor (or content "")))
(fn replace-range [editor from to content callbacks]
  "Ersetzt die Bytes [from, to) in einem Schritt der Geschichte — der Bereich einer Form der Fokusansicht; der Rest
  des Textes bleibt Byte für Byte stehen. Liefert true oder false."
  (end-run editor)
  (let [(units reason) (doc-run editor {:do :replace :from from :to to :text (or content "")})]
    (if units
        (do (sync-text editor) (changed editor) true)
        (do (log editor (or reason (t :w.code.change_rejected)) 3) false))))

(fn accept-completion [editor from content]
  "Übernahme eines Vorschlags (ui_widgets_code_complete): ersetzt [from, Marke) als eigenen Schritt der Geschichte
  (Strg+Z nach der Übernahme ist ein eigener Schritt und stellt das Getippte wieder her);
  die Marke steht danach hinter dem eingesetzten Namen, der Rest des Worts rechts bleibt."
  (end-run editor)
  (let [(units reason) (doc-run editor {:do :replace :from from :to editor.caret :text content})]
    (if units
        (do (set editor.caret (+ from (length content)))
            (set editor.anchor editor.caret)
            (sync-text editor) (changed editor) true)
        (do (log editor (or reason (t :w.code.change_rejected)) 3) false))))

(complete.set-hooks {:accept accept-completion})

;; --- Gehe zu Zeile, Zeilen kommentieren ---

(fn line-count [editor]
  "Zahl der Zeilen des Texts (mindestens 1), gezählt wie die Statuszeile (line-total): Die leere Zeile nach einem
  abschließenden Zeilenwechsel zählt nicht (sonst nennte „Gehe zu Zeile“ eine Zeile mehr als die Statuszeile)."
  (math.max 1 (line-total editor)))

(fn line-end [editor number]
  "Byteposition hinter dem letzten Zeichen der Zeile number (vor ihrem Zeilenende)."
  (let [following (. editor.starts (+ number 1))]
    (if following (- following 1) (length editor.text))))

(fn go-to-line [editor number]
  "Setzt die Marke an den Anfang der Zeile number (geklemmt auf 1 bis zur letzten) und rollt sie ins Bild, wie Godots
  „Gehe zu Zeile“ (Strg+L) und VS Codes Strg+G. Liefert die Zeile."
  (let [line (math.max 1 (math.min (math.floor (or number 1)) (line-count editor)))]
    (move-to editor (or (. editor.starts line) 0) false)
    line))

(fn toggle-comment [editor prefix]
  "Zeilen kommentieren und entkommentieren (VS Code Strg+/, Godot Strg+K) für die Zeilen der Auswahl oder die Zeile
  der Marke, als ein Schritt der Geschichte. Tragen alle nicht leeren Zeilen schon prefix (ohne folgendes Leerzeichen
  verglichen) vor ihrem Text, fällt es samt einem Leerzeichen danach weg; sonst steht prefix und ein Leerzeichen an der
  kleinsten Einrückung dieser Zeilen. Leere Zeilen (auch nur Leerraum oder ein \r aus CRLF) bleiben. Liefert
  :commented, :uncommented, :rejected (das Dokument lehnte ab, Grund in der Konsole) oder nil (nichts zu tun)."
  (end-run editor)
  (complete.close editor)
  (let [mark (prefix:match "^(.-)%s*$")
        (low high) (model.selection-bounds editor.anchor editor.caret)
        first (model.line-of editor.starts low)
        end-line (model.line-of editor.starts high)
        ;; Endet die Auswahl am Anfang einer Zeile, gehört diese nicht dazu (wie VS Code).
        last (if (and (> high low) (> end-line first) (= high (. editor.starts end-line))) (- end-line 1) end-line)
        from (. editor.starts first)
        to (line-end editor last)
        lines []
        blank? (fn [line] (not= nil (line:match "^[ \t]*\r?$")))]
    (for [index first last]
      (table.insert lines (editor.text:sub (+ (. editor.starts index) 1) (line-end editor index))))
    (var indent nil)
    (var all true)
    (each [_ line (ipairs lines)]
      (let [lead (line:match "^[ \t]*")]
        (when (not (blank? line))
          (when (or (not indent) (< (length lead) indent)) (set indent (length lead)))
          (when (not= (line:sub (+ (length lead) 1) (+ (length lead) (length mark))) mark) (set all false)))))
    (when indent
      (let [result (icollect [_ line (ipairs lines)]
                     (let [lead (line:match "^[ \t]*")]
                       (if (blank? line) line
                           all (let [rest (line:sub (+ (length lead) (length mark) 1))]
                                 (.. lead (if (= (rest:sub 1 1) " ") (rest:sub 2) rest)))
                           (.. (line:sub 1 indent) mark " " (line:sub (+ indent 1))))))
            content (table.concat result "\n")
            caret-line (model.line-of editor.starts editor.caret)
            slot (+ (- caret-line first) 1)
            caret-shift (if (and (>= slot 1) (<= slot (length lines)))
                            (- (length (. result slot)) (length (. lines slot)))
                            0)
            column (- editor.caret (. editor.starts caret-line))
            selected (> high low)
            (units reason) (doc-run editor {:do :replace : from : to :text content})]
        (if units
            (do (if selected
                    ;; Mit Auswahl: die ganzen geänderten Zeilen gewählt.
                    (do (set editor.anchor from) (set editor.caret (+ from (length content))))
                    ;; Ohne Auswahl (eine Zeile, from ist ihr Anfang) bleibt die Marke an ihrem Zeichen (rückt mit der
                    ;; Einfügung); stand sie im entfernten Präfix, steht sie danach am Anfang des Texts, nie in der
                    ;; Einrückung.
                    (let [moved (if (>= column indent) (math.max (+ from indent) (+ editor.caret caret-shift))
                                    editor.caret)]
                      (set editor.caret (math.max from moved))
                      (set editor.anchor editor.caret)))
                (sync-text editor) (changed editor)
                (if all :uncommented :commented))
            (do (log editor (or reason (t :w.code.change_rejected)) 3) :rejected))))))

(fn select [editor low high]
  "Wählt von Byteposition low bis high (ab 0) und rollt zur Marke."
  (end-run editor)
  (let [old editor.marked]
    (set editor.anchor (model.snap editor.text (or low 0)))
    (set editor.caret (model.snap editor.text (or high low 0)))
    (view.render-marks-change editor old)
    (view.reveal editor)
    (update-status editor)))
(fn match-count [editor]
  "Zahl der Treffer der letzten Suchanfrage."
  editor.search.count)

(fn focused? [editor]
  "Ob das Quelltextgitter dieses Editors den Fokus hat (dann gehören ihm Strg+Z und Strg+Y)."
  (and editor editor.view (= (engine.focused-element) editor.view.grid)))

(fn undo-available? [editor]
  "Ob die eigene Geschichte dieses Dokuments einen Schritt zum Zurücknehmen hat. Eine offene Tippfolge zählt als
  Schritt: `undo` schließt sie zuerst (der Menüzustand fragt vor dem Schließen)."
  (and editor (or editor.run (and editor.doc (> (length (or editor.doc.history [])) 0)))))

(fn redo-available? [editor]
  "Ob die eigene Geschichte dieses Dokuments einen Schritt zum Wiederholen hat."
  (and editor editor.doc (> (length (or editor.doc.future [])) 0)))

{:add-root add-root :create create :set-rect set-rect :step step :store view.store :open open :open-text open-text
 :bind bind :sync sync :remove remove :end-run end-run
 :save save :reload reload :undo undo :redo redo :text text :position position :selection-text selection-text
 :dirty? dirty? :set-caret set-caret :select select :set-text set-text :replace-range replace-range
 :go-to-line go-to-line :toggle-comment toggle-comment :line-count line-count
 :set-query set-query :search-next search-next :replace-one replace-one :replace-all replace-all
 :match-count match-count :clipped-columns clipped-columns :scroll-marks marks.rows :reveal view.reveal :log log :update-status update-status
 :open-search panels.open-search :close-search panels.close-search :search-open? panels.search-open?
 :open-conflict open-conflict :resolve-conflict resolve-conflict
 :conflict (fn [editor] editor.conflict)
 :focused? focused? :undo-available? undo-available? :redo-available? redo-available?
 :caret (fn [editor] editor.caret) :view-of (fn [editor] editor.view) :fits? view.fits?
 :definition-target (fn [editor] editor.jump) :go-definition go-definition
 :show-hint hover.show-at-caret :hint-shown hover.shown :complete-open complete.open
 :completion-open? complete.open? :completions complete.items :completion-selected complete.selected
 :completion-description complete.description :completion-rect complete.list-rect}
