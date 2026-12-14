;; Aufnahme im Zeitleistenreiter (editor_timeline_view.fnl). Drei Wege schreiben einen Schlüssel an der Marke:
;;   - die **Raute** am Feld des Inspektors (`key-of`, `press-key`; ein Klick, ein Schritt),
;;   - der **Aufnahme-Schalter** in der Transportleiste: Änderungen am Inspektor schreiben dann den Schlüssel statt
;;     `transform` der Szene (`field-write`, Schreibhaken des Inspektors), und
;;   - der **Transform-Griff**: `gizmo.set-write-hook!` fängt den Zug ab, bevor er `set-field transform` schreibt.
;; Ein Zug (Griff oder Feld) ist **eine** Gruppe des Zeitleistendokuments, also ein Rückgängig-Schritt; ein einzelner
;; Klick oder eine getippte Zahl ebenso. Aufnahme an schreibt nur den Schlüssel, nie die Szene.
;;
;; Aufnahme aus und Vorschau an: Ein Feld mit Spur ist schreibgeschützt (`guided-reason`; der Inspektor lehnt die
;; Änderung mit Grund ab) und zeigt den Wert der Marke, getönt und nicht schreibbar (`live-of`, Option :live-of des
;; Inspektors). Felder ohne Spur schreiben in die Szene. Aufnahme an verlangt die Vorschau (sonst gibt es
;; keine Marke und keine Laufzeit); sie geht aus beim Schließen des Reiters, beim Spielen, beim Szenenwechsel und nach
;; F5.
;;
;; Das Feld → Ziel steht in `timeline_check.field-targets` (eine Stelle neben `targets`); Felder von
;; Spielkomponenten (`<Komponente>.<feld>`) kommen aus ihrem angemeldeten Schema und wirken nur im Spiel. Kinder mit
;; `parent` sind gesperrt: das Register führt Weltlagen, die Datei ihre lokale Lage.
(local engine (require :engine))
(local ui (require :ui))
(local t (. (require :lang) :t))
(local documents (require :documents))
(local session-lib (require :editor_session))
(local scene-edit (require :scene_edit))
(local scene-transforms (require :scene_transforms))
(local check (require :timeline_check))
(local tt (require :timeline_text))
(local keyframes (require :keyframes))
(local gizmo (require :gizmo))
(local cv (require :component_values))
(local ct (require :component_types))
(local widget (require :ui_widgets_timeline))
(local areas (require :editor_areas))
(local {:frame-state frame-state :callbacks callbacks} (require :editor_app_state))

;; Die Feldarten einer Spielkomponente, die eine Spur führt (wie das Zielmenü des Reiters).
(local GAME-KINDS {:number true :integer true :angle true :boolean true :enum true :text true
                   :vector3 true :color true})
;; Griffsart → Spurziel (nur transform.*; die Aufnahme des Griffs schreibt nur diese).
(local MODE-TARGETS {:translate "transform.position" :rotate "transform.rotation" :scale "transform.scale"})
;; Rand der Ansicht bei Aufnahme: drei Bildpunkte breit.
(local BORDER 3)

(fn store []
  "Zustand der Aufnahme in engine.state (F5-fest, wie der Bestand des Reiters): an/aus, laufende Gruppe eines Zugs,
  der Modellvermerk des Vorschauwerts und der gezeichnete Rand."
  (or (. engine.state :editor-timeline-record)
      (let [fresh {:on false :drag nil :index nil :border nil :border-on false :border-shown false}]
        (tset engine.state :editor-timeline-record fresh)
        fresh)))

;; F5: Das Skript wird neu geladen; die Aufnahme ist danach aus, eine offene Gruppe wird
;; zurückgenommen (sonst bliebe sie im Zeitleistendokument offen und ein Rückgängig hinge daran), der
;; gezeichnete Rand fällt fort (die Elemente überstehen F5, der Zustand darin nicht).
(when (. engine.state :editor-timeline-record)
  (let [state (. engine.state :editor-timeline-record)]
    (when (and state.drag state.drag.entry state.drag.entry.doc)
      (pcall documents.cancel-group state.drag.entry.doc))
    (set state.on false)
    (set state.drag nil)
    (set state.index nil)
    ;; Der gezeichnete Rand übersteht F5 als Element; der Zustand vergisst ihn, also vorher verbergen.
    (when (and state.border (engine.element? state.border))
      (engine.set-element-hidden state.border true))
    (set state.border nil)
    (set state.border-on false)
    (set state.border-shown false)))

(fn view-store [] (. engine.state :editor-timeline))
(fn preview-store [] (. engine.state :editor-timeline-preview))

(fn message [f key args]
  "Meldung über den Weg der Anwendung (Konsole und Statuszeile; `document-message`)."
  (let [callback (. callbacks "document-message")]
    (when callback (callback (t key args)))))

(fn tab-open? [f]
  "Ob der Zeitleistenreiter den unteren Bereich füllt: nur dann gibt es Raute und Aufnahme."
  (and f f.settings (areas.visible? f.settings :bottom) (= f.settings.bottom-tab :timeline)))

(fn current-entry [f]
  (let [s (view-store)
        path (and s s.path)]
    (and path f f.session (session-lib.find-entry f.session path))))

(fn model-of [entry]
  (and entry entry.doc.data entry.doc.data.model))

;;; Feld → Ziel

(fn target-of [component field]
  "Das Spurziel zu einem Inspektorfeld: Registerfelder aus `timeline_check.field-target`, Felder von Spielkomponenten
  als `<Komponente>.<feld>` (nur wenn die Art eine Spur führt). Sonst nil, dann gibt es keine Raute."
  (or (check.field-target component field)
      (let [name (tostring component)
            schema (and (not (cv.component name)) (ct.schema-of name))
            field-schema (and schema (ct.field-of name field))]
        (when (and field-schema (. GAME-KINDS (tostring field-schema.type)))
          (.. name "." (tostring field))))))

(fn game-field? [component]
  (and (not (cv.component (tostring component))) (ct.schema-of (tostring component)) true))

;;; Modell: Spur, Wert an der Marke

(fn index-of [entry]
  "Spuren der Datei als Tabelle „Kennung\\0Ziel“ → Spur, einmal je Modellstand (der Reiter prüft das Dokument ohnehin)."
  (let [state (store)
        model (model-of entry)
        revision (and entry entry.doc.data entry.doc.data.model-revision)]
    (if (and state.index (= state.index.revision revision) (= state.index.model model))
        state.index.by
        (let [by {}]
          (each [_ track (ipairs (or (and model model.tracks) []))]
            (tset by (.. (tostring track.id) "\0" (tostring track.target)) track))
          (set state.index {:revision revision :model model :by by})
          by))))

(fn track-of [entry unit target]
  (. (index-of entry) (.. (tostring unit) "\0" (tostring target))))

(fn track-for [entry unit target holder-key]
  "Die Spur zu Einheit und Ziel; für die Entity der Zeitleiste (Komponente timeline) auch eine `self`-Spur."
  (or (and entry (track-of entry unit target))
      (and entry holder-key (= (tostring unit) (tostring holder-key)) (track-of entry "self" target))))

(fn held [track time]
  "Der Wert ohne Rechnung (Wahrheitswert, Wort): der letzte Schlüssel bis zur Zeit, sonst der erste. Ein gültiges
  `false` ist ein Wert: nicht mit `or` überspringen."
  (var value nil)
  (var found false)
  (each [_ key (ipairs (or track.keys []))]
    (when (<= (or key.at 0) time)
      (set value key.value)
      (set found true)))
  (if found value
      (let [first (. (or track.keys []) 1)]
        (and first (. first :value)))))

(fn sampled [track time]
  "Der Wert der Spur zur Zeit (Zahl, Vektor, Farbe) oder der gehaltene Wert; nil, wenn die Spur keinen Schlüssel hat."
  (when (and track (> (length (or track.keys [])) 0))
    (if (= track.width 1) (keyframes.sample track.curve time)
        (= track.width 3) (let [out [0 0 0]] (keyframes.sample track.curve time out))
        (held track time))))

(fn value-at [entry unit target holder-key time]
  (sampled (track-for entry unit target holder-key) time))

;;; Marke und Dokument

(fn mark []
  (let [s (view-store)]
    (or (and s s.time) 0)))

(fn near? [a b] (and (= (type a) :number) (= (type b) :number) (< (math.abs (- a b)) 0.000001)))

(fn key-line-at [document track-name at]
  "Die Schlüsselzeile der Spur an genau dieser Zeit (die Datei erlaubt keinen zweiten), sonst nil."
  (accumulate [found nil _ line (ipairs (tt.track-lines-of document track-name)) &until found]
    (when (and (= line.name "key") (near? (tonumber (tt.field-value line :at)) at)) line)))

(fn key-unit-of [document track-name line]
  "Einheit einer Schlüsselzeile („tor transform.rotation/key 2“: die Nummer zählt die Schlüssel der Spur, dieser mit)."
  (var n 0)
  (var done false)
  (each [_ other (ipairs (tt.track-lines-of document track-name)) &until done]
    (when (= other.name "key")
      (set n (+ n 1))
      (when (= other line) (set done true))))
  (.. track-name "/key " n))

(fn accepts? [target value]
  "Ob die Spur den Wert annimmt (die Regel der Wertprüfung, wie timeline_curves.fnl): Zahl im Bereich des Registers,
  Vektor/Farbe drei Zahlen mit Farbe ≥ 0, Wahrheitswert, Feld einer Spielkomponente nach ihrem Schema (Art, Bereich,
  Auswahl). Liefert true oder nil und den Grund (Schlüssel der Meldung)."
  (let [entry (check.target-of target)
        numbers? (fn [v] (and (= (type v) :table) (= (length v) 3)
                              (accumulate [ok true _ x (ipairs v) &until (not ok)] (= (type x) :number))))]
    (if (not entry) (values nil :kind)
        (case entry.kind
          :number (if (and (= (type value) :number)
                           (or (= nil entry.min) (>= value entry.min))
                           (or (= nil entry.max) (<= value entry.max)))
                      true (values nil :range))
          :vector (if (numbers? value) true (values nil :shape))
          :color (if (and (numbers? value) (not (accumulate [bad false _ x (ipairs value) &until bad]
                                                  (< x 0))))
                     true (values nil :color))
          :boolean (if (= (type value) :boolean) true (values nil :shape))
          ;; Spielkomponente: Das Schema des Felds entscheidet (dieselbe Regel wie der Inspektor und die
          ;; Szenendatei, `component_values.check-value`); ohne Schema nimmt die Spur nichts an.
          :game (let [schema (and entry.component (ct.field-of entry.component entry.field))]
                  (if (not schema) (values nil :kind)
                      (let [(ok _) (cv.check-value schema value)]
                        (if (not= nil ok) true (values nil :shape)))))
          _ (values nil :kind)))))

;;; Schreiben (ein Schritt je Klick, ein Schritt je Zug)

(fn begin-drag [f state entry]
  "Öffnet die Gruppe eines Zugs einmal; alle Schlüssel des Zugs landen als ein Schritt in der Geschichte. Der Stand der
  Abbruchzähler wird gemerkt (Griff und Inspektor), damit das Ende einen Abbruch von einem Loslassen unterscheidet."
  (when (not state.drag)
    (let [inspector (and f.scene f.scene.ui f.scene.ui.inspector)]
      (session-lib.begin-group f.session entry (t :app.timeline.record_group))
      (set state.drag {:entry entry
                       :cancelled (gizmo.cancel-count)
                       :inspector-cancelled (or (and inspector inspector.drag-cancelled-total) 0)})))
  state.drag)

(fn end-drag [f state]
  "Schließt die Gruppe eines Zugs als Schritt (losgelassen)."
  (when state.drag
    (let [entry state.drag.entry]
      (set state.drag nil)
      (session-lib.end-group f.session entry))))

(fn cancel-drag [f state]
  "Nimmt die Gruppe eines abgebrochenen Zugs ganz zurück (Escape, rechte Taste): Der Schlüssel bis zum
  Abbruch entsteht gar nicht."
  (when state.drag
    (let [entry state.drag.entry]
      (set state.drag nil)
      (session-lib.cancel-group f.session entry))))

(fn write-key [f entry unit target value holder-key]
  "Schreibt den Schlüssel an der Marke: ohne Spur legt `add-track` sie an, eine belegte Zeit ersetzt `set-field` value.
  Die Spur entsteht aus der Einheit (Kennung) und dem Ziel; der laufende Zug sammelt alles in einer Gruppe. Ist die
  Einheit der Träger der Datei und führt sie eine `self`-Spur, schreibt die Aufnahme in diese (ursprüngliche Kennung):
  sonst entstünde eine zweite Spur neben `self`."
  (let [doc entry.doc
        unit (if (or (track-of entry unit target)
                     (not (and holder-key (= (tostring unit) (tostring holder-key))
                               (track-of entry "self" target))))
                 (tostring unit)
                 "self")
        track-name (.. unit " " (tostring target))]
    (when (not (track-of entry unit target))
      (session-lib.run f.session entry {:do :add-track :id unit :target (tostring target)}))
    (let [line (key-line-at doc.data track-name (mark))]
      (if line
          (session-lib.replace f.session entry {:do :set-field :line (key-unit-of doc.data track-name line)
                                               :field "value" :value value})
          (session-lib.run f.session entry {:do :add-key :track track-name :at (mark) :value value})))))

(fn record-value [f entry unit target value holder-key]
  "Prüft den Wert und schreibt ihn; liefert true oder nil und den Grund."
  (let [(ok why) (accepts? target value)]
    (if (not ok)
        (do (message f :app.timeline.record_rejected {:target (tostring target)})
            (values nil (tostring why)))
        (let [(units reason) (write-key f entry unit target value holder-key)]
          (if units true (values nil reason))))))

(fn around-group [f entry thunk]
  "Führt Schreibbefehle als einen Schritt aus (Klick auf die Raute, getippte Zahl): eine Gruppe des Zeitleistendokuments."
  (session-lib.begin-group f.session entry (t :app.timeline.record_group))
  (let [(ok reason) (thunk)]
    (if ok (session-lib.end-group f.session entry) (session-lib.cancel-group f.session entry))
    (values ok reason)))

;;; Raute am Feld (Inspektor)

(fn key-of [f data unit component field occurrence]
  "Was die Raute dieser Zeile zeigt: {:hint :enabled} an einem Feld mit Spurziel, nil sonst. Kinder mit `parent` sind
  gesperrt (das Register führt Weltlagen, die Datei ihre lokale Lage)."
  (let [entry (and (tab-open? f) (current-entry f))
        target (and entry (target-of component field))]
    (when target
      (if (and (= (tostring component) "transform") (scene-transforms.has-parent? data unit))
          {:hint (t :app.timeline.key_parent) :enabled false}
          {:hint (t :app.timeline.key_hint) :enabled true}))))

(fn value-for [f entry unit row displayed]
  "Der Wert, den die Raute nimmt: bei laufender Vorschau der Vorschauwert der Spur an der Marke (was der Inspektor
  zeigt), sonst der **angezeigte** Wert der Zeile (Datei, Erbe oder Vorgabe). `displayed` reicht der
  Inspektor (`last-value`); fehlt es, liest die Funktion die Datei."
  (let [p (preview-store)
        target (target-of row.component row.name)
        preview? (and target p (= true p.on))
        live (and preview? (value-at entry unit target (and p p.self-key) (mark)))]
    (if (and preview? (not= nil live))
        live
        (if (not= nil displayed) displayed
            (let [record (scene-edit.current)]
              (and record (scene-edit.field-value record unit row.component row.name)))))))

(fn parent-locked? [data unit]
  "Ob die Einheit ein Kind mit `parent` ist: dann führt die Zeitleiste Weltlagen, der Inspektor aber die lokale Lage
  (auch Aufnahme und Schreibhaken lehnen das Ziel ab)."
  (and data unit (scene-transforms.has-parent? data (tostring unit))))

(fn press-key [f ins row displayed]
  "Klick auf die Raute: schreibt den Wert des Felds als Schlüssel an der Marke (ein Schritt, samt neuer Spur)."
  (let [entry (and (tab-open? f) (current-entry f))
        record (scene-edit.current)]
    (if (not entry)
        (message f :app.timeline.not_opened {:cause (t :app.frame.no_active_document)})
        (let [target (target-of row.component row.name)
              data (and record record.doc record.doc.data)]
          (if (not target)
              (message f :app.timeline.key_no_target {:name (.. (tostring row.component) "." (tostring row.name))})
              (if (and (= (tostring row.component) "transform") (parent-locked? data row.unit))
                  (message f :app.timeline.key_parent)
                  (let [unit (tostring row.unit)
                        p (preview-store)
                        value (value-for f entry unit row displayed)]
                    (if (= value nil)
                        (message f :app.timeline.key_no_value {:name (.. unit " " target)})
                        (let [(ok reason) (around-group f entry
                                                        (fn [] (record-value f entry unit target value
                                                                             (and p p.self-key))))]
                          (if ok
                              (message f :app.timeline.key_set {:name (.. unit " " target) :at (mark)})
                              (message f :app.timeline.rejected {:reason (tostring reason)})))))))))))

;;; Vorschauwert im Feld

(fn live-of [f data unit component field occurrence]
  "Der Wert der Marke für ein Feld, das eine Spur führt, solange die Vorschau an ist (getönt im Inspektor); sonst nil."
  (let [p (preview-store)
        entry (and p p.on (current-entry f))
        target (and entry (target-of component field))]
    (when (and entry target)
      (let [value (value-at entry unit target (and p p.self-key) (mark))]
        (when (not= nil value)
          {:value value :hint (t :app.timeline.live_hint)})))))

(fn live-stamp []
  "Wechselt, wenn sich der Vorschauwert ändern kann: Marke, Dokumentstand der Vorschau, an/aus und Träger."
  (let [s (view-store)
        p (preview-store)]
    (.. (tostring (and s s.revision)) ":" (tostring (and s s.time))
        ":" (tostring (and p p.on)) ":" (tostring (and p p.holder)))))

(fn guided-reason [f record component field occurrence]
  "Grund, aus dem ein geführtes Feld bei Aufnahme aus nicht schreibbar ist (Option :read-only des Inspektors): die
  Vorschau ist an, die Aufnahme aus, und die Zeitleiste hat eine Spur für das Feld. Sonst nil (Feld ohne Spur schreibt
  wie bisher)."
  (let [state (store)
        p (preview-store)
        entry (and p p.on (current-entry f))]
    (when (and entry (not state.on) record (= record.path p.scene-path))
      (let [target (target-of component field)]
        (when (and target (track-for entry record.selected target p.self-key))
          (t :app.timeline.guided))))))

;;; Aufnahme: Inspektor und Griff schreiben Schlüssel

(fn inspector-drag? [row]
  (and row row.record (not= nil row.record.drag-row)))

(fn field-claim [f row]
  "Eintrag und Spurziel, wenn die Aufnahme den Schreibvorgang dieser Zeile übernimmt (Aufnahme an, Reiter und Datei
  offen, Feld mit Spurziel); sonst nil. Der Inspektor fragt damit **vor** einer Gruppe des Szenendokuments, ob der
  Haken schreibt."
  (let [state (store)
        entry (and state.on (current-entry f))
        target (and entry row.doc row.unit (target-of row.component row.name))]
    (when (and entry target)
      (values entry target))))

(fn reset-blocked [f row]
  "Grund, aus dem der Rücksetzpfeil der Zeile bei Aufnahme nicht schreiben darf: Der Pfeil führte sonst
  `documents.replace` der Szene aus und umginge den Schreibhaken. Sonst nil."
  (let [(entry target) (field-claim f row)]
    (when (and entry target) (t :app.timeline.record_reset))))

(fn claims? [f row]
  "Ob der Schreibhaken diese Zeile jetzt übernimmt (für den Inspektor, ohne zu schreiben); true oder nil."
  (let [(entry target) (field-claim f row)]
    (and entry target true)))

(fn field-write [f row typed given]
  "Schreibhaken des Inspektors (Option :field-write): Bei Aufnahme schreibt ein geführtes Feld seinen Wert als Schlüssel
  an der Marke statt in die Szene. Ein Zug sammelt alle Schritte in einer Gruppe; eine getippte Zahl ist ein Schritt.
  `typed` ist der Wert in der Form des Dokuments (Vektor und Farbe als Liste), `given` die Form des Widgets.
  Liefert {:ok true} (geschrieben) oder {:ok false :reason}, sonst nil (der gewohnte Weg schreibt)."
  (let [state (store)
        p (preview-store)
        (entry target) (field-claim f row)
        data (and row.doc row.doc.data)]
    (when entry
      (if (and (= (tostring row.component) "transform") (parent-locked? data row.unit))
          ;; Das Register führt Weltlagen, die Zeile zeigt die lokale Lage eines Kinds; aufnehmen ginge
          ;; nur mit falschem Wert. Abgelehnt, die Szene bleibt unberührt.
          (do (message f :app.timeline.key_parent)
              {:ok false :reason (t :app.timeline.key_parent)})
          (let [unit (tostring row.unit)
                value (or typed given)
                holder-key (and p p.self-key)
                write (fn [] (record-value f entry unit target value holder-key))]
            (if (inspector-drag? row)
                (do
                  (begin-drag f state entry)
                  (let [(ok reason) (write)]
                    (if ok {:ok true} {:ok false :reason (tostring reason)})))
                (let [(ok reason) (around-group f entry write)]
                  (if ok {:ok true} {:ok false :reason (tostring reason)}))))))))

(fn gizmo-eligible? [target mode]
  "Ob die Aufnahme am Transform-Griff dieses Ziel schreiben darf: eine Art mit Spurziel, ein Knoten mit Dokument und
  ohne `parent`, angehängten Knochen oder Blickkamera (dieselbe Prüfung vor der ersten Bewegung)."
  (let [node (and target target.node)]
    (and target target.key target.entity node mode (. MODE-TARGETS mode)
         (not node.parent) (not node.attached-bone) (not node.view-camera))))

(fn gizmo-begin [targets mode]
  "Beginn-Haken des Griffs (gizmo.set-begin-hook!): Bei Aufnahme nur zulässige Ziele (sonst `:block`), bei
  Vorschau ohne Aufnahme kein geführtes Ziel; die Aufnahme übernimmt die Schreibbefehle (`:write`, keine Gruppe des
  Szenendokuments). Sonst nil (der gewohnte Weg)."
  (let [state (store)
        p (preview-store)
        f (frame-state)
        entry (and f (current-entry f))
        target-name (. MODE-TARGETS mode)
        guided? (fn [target]
                  (and entry target-name target.key
                       (track-for entry (tostring target.key) target-name (and p p.self-key))
                       true))]
    (if state.on
        (if (not entry)
            :block
            (if (accumulate [ok true _ target (ipairs targets) &until (not ok)]
                  (gizmo-eligible? target mode))
                :write
                (do (message f :app.timeline.key_parent) :block)))
        (when (and p (= true p.on))
          (when (accumulate [any false _ target (ipairs targets) &until any] (guided? target))
            (message f :app.timeline.guided)
            :block)))))

(fn gizmo-write [target mode x y z rx ry rz sx sy sz]
  "Schreibhaken des Griffs (gizmo.set-write-hook!): Bei Aufnahme schreibt ein Zug am Transform-Griff Schlüssel statt
  `transform` der Szene. Bei Vorschau ohne Aufnahme bleibt ein geführtes Ziel unberührt (der Zug fällt nicht bis in
  die Szene durch); ein unzulässiges Ziel der Aufnahme ebenso. Ohne Vorschau und ohne Aufnahme schreibt der
  gewohnte Weg."
  (let [state (store)
        p (preview-store)
        node target.node]
    (when (or state.on (and p (= true p.on)))
      (let [f (frame-state)
            entry (and f (current-entry f))
            target-name (. MODE-TARGETS mode)
            holder-key (and p p.self-key)
            eligible (gizmo-eligible? target mode)
            guided (and target-name entry target.key
                        (track-for entry (tostring target.key) target-name holder-key))]
        (if state.on
            (if (and eligible entry target-name)
                (do
                  (begin-drag f state entry)
                  (let [(ok reason) (record-value f entry (tostring target.key) target-name
                                                  (case mode :translate [x y z] :rotate [rx ry rz] _ [sx sy sz])
                                                  holder-key)]
                    (when (not ok)
                      (message f :app.timeline.record_rejected {:target (tostring target-name)})))
                  ;; Auch ein abgelehnter Wert gehört gefangen: Die Szene bleibt unberührt.
                  true)
                (do
                  (when (not eligible) (message f :app.timeline.key_parent))
                  true))
            (if guided
                (do (message f :app.timeline.guided) true)
                nil))))))

;; Nach dem Laden des Skripts (auch F5) hängen die Haken des Griffs an der Aufnahme.
(gizmo.set-write-hook! gizmo-write)
(gizmo.set-begin-hook! gizmo-begin)

;;; Der rote Rand der Ansicht

(fn border-box [state parent]
  (when (not (and state.border (engine.element? state.border)))
    (let [ids {}]
      (set state.border
           (ui.build-under [:free {:id "timeline.record.border" :rect [0 0 0 0] :hidden true}
                            [:box {:id "timeline.record.top" :style :scroll-mark-error :pointer {:ignore true}}]
                            [:box {:id "timeline.record.bottom" :style :scroll-mark-error :pointer {:ignore true}}]
                            [:box {:id "timeline.record.left" :style :scroll-mark-error :pointer {:ignore true}}]
                            [:box {:id "timeline.record.right" :style :scroll-mark-error :pointer {:ignore true}}]]
                           {:parent parent :ids ids}))
      (set state.border-ids ids)))
  state.border)

(fn border-part [state name]
  (. state.border-ids name))

(fn hide-border [state]
  (when (and state.border (engine.element? state.border))
    (engine.set-element-hidden state.border true))
  (set state.border-shown false))

(fn place-border [f state on]
  "Vier Streifen in der Fehlerfarbe um das Bild der 3D-Ansicht. Ohne Aufnahme oder
  ohne sichtbare Szene ist nichts zu sehen."
  (let [scene (. f :scene)
        rect (and scene scene.ui scene.ui.viewport-rect)]
    (if (and on rect)
        (let [border (border-box state (. f.pane-ids :view))
              (x y w h) (table.unpack rect)
              t BORDER
              w (math.max 1 w)
              h (math.max 1 h)]
          (engine.set-element-hidden border false)
          (engine.set-element-rect (border-part state "timeline.record.top") x y w (math.min t h))
          (engine.set-element-rect (border-part state "timeline.record.bottom") x (+ y (math.max 0 (- h t))) w
                                   (math.min t h))
          (engine.set-element-rect (border-part state "timeline.record.left") x (+ y t) (math.min t w)
                                   (math.max 1 (- h (* 2 t))))
          (engine.set-element-rect (border-part state "timeline.record.right") (+ x (math.max 0 (- w t))) (+ y t)
                                   (math.min t w) (math.max 1 (- h (* 2 t))))
          (set state.border-shown true))
        (hide-border state))))

;;; Ein und aus

(fn set-on [f on]
  "Schaltet die Aufnahme. An verlangt eine offene Zeitleiste mit Vorschau; aus schließt eine offene Gruppe."
  (let [state (store)
        p (preview-store)]
    (if (not on)
        (do (end-drag f state)
            (set state.on false)
            (place-border f state false)
            (message f :app.timeline.record_off)
            false)
        (if (not (and p p.on))
            (do (message f :app.timeline.record_needs_preview) false)
            (if (not (tab-open? f))
                (do (message f :app.timeline.record_needs_tab) false)
                (do (set state.on true)
                    (message f :app.timeline.record_on)
                    true))))))

(fn stop [f]
  "Aufnahme aus ohne Meldung (Schließen, Spielen, Szenenwechsel, Vorschau aus)."
  (let [state (store)]
    (when state.on
      (set state.on false)
      (end-drag f state)
      (place-border f state false))))

;;; Schritt

(fn input-dragging? [f s]
  "Ob gerade ein Zug läuft (Inspektorfeld, Griff, Widget): dann sammelt die Aufnahme ihre Schlüssel in einer Gruppe."
  (let [inspector (and f.scene f.scene.ui f.scene.ui.inspector)]
    (or (and s s.view (widget.dragging? s.view))
        (gizmo.dragging?)
        (and inspector (not= nil inspector.drag-row)))))

(fn inspector-cancel-count [f]
  "Wie oft der Inspektor einen Zug abgebrochen hat (Widget meldet `drag-cancelled`); die Aufnahme vergleicht den Stand
  beim Beginn und beim Ende ihres Zugs."
  (let [inspector (and f.scene f.scene.ui f.scene.ui.inspector)]
    (or (and inspector inspector.drag-cancelled-total) 0)))

(fn step [f s entry]
  "Je Schritt: Aufnahme aus, wenn Reiter, Vorschau, Szene oder das aktive Dokument nicht mehr passen; die Gruppe eines
  Zugs schließen oder bei Abbruch zurücknehmen; den Rand der Ansicht legen."
  (let [state (store)
        p (preview-store)
        record (scene-edit.current)
        active (and f.session (let [a (session-lib.active f.session)] (and a (session-lib.path a))))]
    (when state.on
      (when (or (not (tab-open? f)) (not (and p p.on)) (not entry)
                (not (and record (= record.path p.scene-path) (= active p.scene-path)))
                (scene-edit.isolated? record))
        (stop f)))
    (when (and state.drag (not (input-dragging? f s)))
      (let [drag state.drag
            cancelled (or (> (gizmo.cancel-count) (or drag.cancelled 0))
                          (> (inspector-cancel-count f) (or drag.inspector-cancelled 0)))]
        (if cancelled (cancel-drag f state) (end-drag f state))))
    (place-border f state state.on)
    state.on))

{: store : set-on : stop : step : key-of : press-key : value-for : accepts?
 : live-of : live-stamp : guided-reason : field-write : gizmo-write : target-of : game-field?
 : claims? : reset-blocked : write-key}
