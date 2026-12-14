;; Animationen nachbessern im Bereich „Animationen“ des Modellreiters (editor_model_clips.fnl). Jede Änderung
;; ist ein Befehl am Dokument der <Quelle>.clips (clip_document.fnl): der Datei neben der glb, aus der die gewählte
;; Animation kommt (eigene Animationen: die glb des Modells, übernommene: die Quelle der Zeile clips). Die Datei gilt für
;; alle Modelle dieser Quelle; der Kopf des Inspektors sagt es. Das Dokument ist versteckt in der Sitzung offen (kein
;; Reiter, wie die Projektdatei des Einstellungsfensters); Rückgängig und Wiederholen laufen über die editorweite
;; Geschichte, Strg+S im Reiter des Modells speichert es mit (save-companions).
;;
;; Zeitleiste: Ihre Zeit ist die Zeit des Originals (Sekunden der glb, wie trim in der Datei). Drei Bereiche: „Original“
;; (ganz, ohne Griffe), „Ausschnitt“ (trim, Wiedergabebereich, Griffe an beiden Rändern, Grenzen 0 bis Dauer) und „Naht“
;; (loop seam: von Ende − Naht bis Ende, nur der Anfang zieht). Ereignisse sind Punktmarken (Ereignisse der glb grau,
;; verschobene blau, neue türkis): Ziehen verschiebt, Klick in die Spur legt eins an, Doppelklick benennt um, Entf
;; löscht (Ereignis der glb: off=true). Spuren zeigen die Schlüssel der nachgebesserten Animation, zurückgerechnet auf
;; die Zeit des Originals (start + t · Tempo); die Wiedergabe läuft mit dem Tempo der Animation.
;;
;; Nach jedem Schritt der Geschichte (Befehl, Rückgängig, Wiederholen, Inspektor) meldet step die Nachbesserungen der
;; Datei der Engine (model_rules.clip-edits) und baut nur das Modell der Bühne neu (rebuild-model,
;; nicht alle Modelle der Quelle). Dieselbe Modelldatei in der Szene folgt damit sofort; andere Modelle derselben Quelle
;; baut erst das Speichern neu. „Original“ (Leiste des Reiters) meldet für die Quelle keine Nachbesserung und zeigt so die
;; Animation der glb.
;;
;; Versatz einzelner Knochen (Unreal „Additive Layer Track“): Abschnitt „Versatz“ des gewählten Knochens im
;; Inspektor (offset über den ganzen Ablauf), Werkzeug „Schlüssel an der Marke“ (set-key); die Schlüssel stehen als Rauten
;; in einer eigenen Spur „<Knochen> · Versatz“ unter der Spur des Knochens (eigener Ton, ziehbar: move-key, Entf:
;; remove-key), ihre Werte im Inspektor, wenn die Marke auf einem steht.
;;
;; Wertkurven (Unity „Curves“ am Clip, Unreal „Anim Curves“): Abschnitt „Kurven“ im Inspektor mit „+“ (neue Kurve,
;; Schlüssel an der Marke); je Kurve eine Spur „Kurve · <Name>“ (Rauten im Ton 3, ziehbar: move-key, Entf: remove-key),
;; geerbte grau daneben. Klick auf die Spur wählt die Kurve: Abschnitt „Kurve: <Name>“ (Name, „+“ Schlüssel an der Marke
;; mit dem Wert, den die Kurve dort hat) und, wenn die Marke auf einem Schlüssel steht, „Schlüssel: <Name>“ (Zeit, Wert).

(local engine (require :engine))
(local ct (require :clip_text))
(local cd (require :clip_document))
(local rules (require :model_rules))
(local clip-files (require :clip_files))
(local model-files (require :model_files))
(local glb-clips (require :glb_clips))
(local keyframes (require :keyframes))
(local session-lib (require :editor_session))
(local documents (require :documents))
(local editor-widgets (require :ui_widgets_editor))
(local metrics (require :ui_metrics))
(local {: t} (require :lang))
(local {:callbacks app-callbacks} (require :editor_app_state))

;; Farben der Marken (Index der Palette der Zeitleiste): Ereignis der glb grau, verschoben blau, neu türkis.
(local COLOR-GLB 1)
(local COLOR-MOVED 6)
(local COLOR-NEW 5)
;; Ton der Rauten des Versatzes (Violett der Palette; Grau, Türkis und Blau tragen die Ereignisse).
(local TONE-OFFSET 7)
;; Geerbte Schlüssel des Versatzes (grau, nicht ziehbar).
(local TONE-INHERITED 1)
;; Eigene Rauten der Wertkurven ohne Ton (hell wie die Schlüssel der Knochen), geerbte im Ton TONE-INHERITED (der dunkle
;; Ton 3 wäre von geerbten nicht zu unterscheiden).
;; Gleich im Sinn von settle (wie clip_text).
(local SAME 1e-4)
;; Art einer Tangente als Wort des Kurvenmodells (keyframes) und zurück; none: linear.
(local tangent-words {"auto" :auto "flat" :flat "free" :free "broken" :broken})
(local tangent-texts {:auto "auto" :flat "flat" :free "free" :broken "broken"})
;; Auswahl des Wegs der Wurzel (Zeile root motion=), in der Folge des Inspektors.
(local MOTIONS ["none" "xz" "xyz" "y" "x" "z"])

(fn clean [x]
  "Zeit aus der Zeitleiste auf Mikrosekunden gerundet: 0,75 − 3/30 schreibt die Datei als 0.65, nicht 0.6500000000000001."
  (/ (math.floor (+ (* x 1000000) 0.5)) 1000000))

(fn message [text]
  (let [callback (. app-callbacks "document-message")]
    (when callback (callback text))))

(fn file-name [path] (or (and path (path:match "([^/]+)$")) path))

(fn short-name [clip]
  "Name der Animation in ihrer Quelle (ohne „quelle/“)."
  (if clip.source (or (clip.name:match "^[^/]*/(.*)$") clip.name) clip.name))

(fn source-glb [c clip]
  "Die Datei mit den Abläufen der Animation (Projektpfad): die glb des Modells oder die Quelle ihrer Zeile clips."
  (let [path (if clip.source (. c.paths clip.source) c.model)
        plain (and path (or (path:match "^(.-)#") path))
        lower (string.lower (or plain ""))]
    (when (or (= (lower:sub -4) ".glb") (= (lower:sub -5) ".gltf")) plain)))

;;; Dokument der .clips (versteckt in der Sitzung)

(fn docs-of [s]
  (when (not s.clip-docs) (set s.clip-docs {}))
  s.clip-docs)

(fn open-entry [f s glb]
  "Der Eintrag der .clips zur Quelle glb: offen versteckt (gibt es die Datei nicht, ein neues Dokument, das erst
  Speichern anlegt). Gemerkt je Quelle in s.clip-docs."
  (let [known (. (docs-of s) glb)]
    (if (and known (= (session-lib.find-entry f.session (session-lib.path known.entry)) known.entry)) known
        (let [path (ct.clips-path glb)
              (entry _cause) (session-lib.open-new f.session path "clips 1\n" :clips {:activate false :hidden true})]
          (when (and entry (= entry.doc.format :clips))
            (tset (docs-of s) glb {:entry entry :applied entry.doc.revision :glb glb :at entry.doc.at})
            (. (docs-of s) glb))))))

(fn open-data [s glb]
  "Stand des offenen Dokuments der .clips zur Quelle glb, oder nil (nicht offen)."
  (let [holder (and glb (. (docs-of s) glb))]
    (and holder holder.entry.doc.data)))

(fn chain-of [data name]
  "Der Ablauf und seine Quellabläufe in der Datei, von der Wurzel (Ablauf der glb) zum Ablauf selbst."
  (let [out []]
    (var at name)
    (var steps 0)
    (while (and at (< steps 64))
      (table.insert out 1 at)
      (set at (and (ct.clip-line data at) (ct.source-of data at)))
      (set steps (+ steps 1)))
    out))

(fn base-of [data name]
  "Der Ablauf der glb, aus dem name entsteht (er selbst, wenn er keiner abgeleiteter ist)."
  (. (chain-of data name) 1))

(fn events-of [data name]
  "Ereigniszeilen über die Kette (wie clip_text resolved): Ereignisse der glb nach Name#n (die letzte Angabe gilt),
  neue hintereinander. Liefert keyed (Name#n → {:at :off :own}) und neue [{:event :at :own}]."
  (let [keyed {}
        fresh []]
    (each [_ link (ipairs (chain-of data name))]
      (each [_ op (ipairs (ct.event-ops-of data link))]
        (if (> op.ordinal 0)
            (tset keyed (.. op.event "#" op.ordinal) {:at op.at :off op.off :own (= link name)})
            (when op.at (table.insert fresh {:event op.event :at op.at :own (= link name)})))))
    (values keyed fresh)))

;;; Werte eines Ablaufs

(fn inherited [data name item field default]
  "Der geerbte Wert eines Felds: der des Quellablaufs samt Nachbesserung, sonst default (Original der glb)."
  (let [source (and (ct.clip-line data name) (ct.source-of data name))
        value (and source (ct.effective data source item field))]
    (if (= value nil) default value)))

(fn moving-node [c clip]
  "Die Vorgabe des Knotens der Wurzel: der erste Knoten mit Schlüsseln (Folge des Gerüsts, Eltern vor
  Kindern), dessen Ort sich über den Ablauf wirklich ändert (Anfang, Mitte, Ende); ein ruhender Behälter „Root“ eines
  Exports mit Schlüsseln an jedem Knochen zählt nicht. Ohne solchen Knoten der erste mit Schlüsseln."
  (let [entity c.entity
        tracks (or c.tracks [])
        first (. tracks 1)]
    (if (not (and entity clip.index first)) (and first first.name)
        (let [was (engine.animation-time entity)
              duration (or (engine.animation-duration entity clip.index) 0)
              spots {}]
          (each [k t (ipairs [0 (* 0.5 duration) duration])]
            (engine.set-animation-time entity t)
            (each [_ track (ipairs tracks)]
              (let [(x y z) (engine.node-position entity track.name)
                    row (or (. spots track.name) [])]
                (tset row k [(or x 0) (or y 0) (or z 0)])
                (tset spots track.name row))))
          (engine.set-animation-time entity was)
          (var found nil)
          (each [_ track (ipairs tracks) &until found]
            (let [[a b e] (. spots track.name)]
              (each [_ other (ipairs [b e]) &until found]
                (for [i 1 3]
                  (when (> (math.abs (- (. other i) (. a i))) 1e-4) (set found track.name))))))
          (or found first.name)))))

(fn context [f s c clip]
  "Was die Zeitleiste und der Inspektor zur Animation brauchen, oder nil, wenn sie sich nicht nachbessern lässt (keine
  glb als Quelle). e.original: Ansicht ohne Nachbesserung."
  (let [glb (source-glb c clip)
        holder (and glb f.session (open-entry f s glb))]
    (when holder
      (let [data holder.entry.doc.data
            name (short-name clip)
            base (base-of data name)
            info (glb-clips.read (or (engine.asset-file glb) glb))
            original (and info (. info base))
            speed (or (ct.effective data name "speed" "factor") 1)
            start (or (ct.effective data name "trim" "start") 0)
            engine-duration (or clip.duration 0)
            d0 (or (and original original.duration) (+ start (* engine-duration speed)))
            finish (math.min d0 (or (ct.effective data name "trim" "end") d0))
            seam (math.min (or (ct.effective data name "loop" "seam") 0) (math.max 0 (- finish start)))]
        {: glb :holder holder :entry holder.entry :file (ct.clips-path glb) : name : base :info original
         :derived (not= base name) : speed : start :end finish : seam : d0 : engine-duration
         :original (= s.clips-original true)
         ;; Gespiegelt (eigene Zeile mirror) und die Namensregeln der Datei für die Namen der Ereignisse.
         :mirrored (and (not= base name) (= (ct.value-at data name "mirror" "axis") "x"))
         :rules (ct.mirror-names data)
         ;; Wurzel und Tempo des Gehens. Vorgabe des Knotens ist die Wurzel der Bewegung (moving-node).
         :root-node (ct.effective data name "root" "node")
         :motion-root (moving-node c clip)
         :node-names (icollect [_ node (ipairs (or c.nodes []))] node.name)
         :pace (let [p (and c.entity clip.index (engine.animation-pace c.entity clip.index))]
                 (if (and p (> p 0)) (/ (math.floor (+ (* p 1000) 0.5)) 1000) 0))}))))

(fn refresh-context [old new]
  "Übernimmt den neuen Stand in die alte Tabelle, wenn Datei und Ablauf dieselben sind (der Inspektor hält sie in seinen
  Rückrufen); sonst gilt die neue."
  (if (and old new (= old.file new.file) (= old.name new.name))
      (do (each [k _ (pairs old)] (when (= nil (. new k)) (tset old k nil)))
          (each [k v (pairs new)] (tset old k v))
          old)
      new))

(fn axis-of-engine [e t]
  "Zeit des Originals zu einer Zeit der Animation in der Engine."
  (if e.original t (+ e.start (* t e.speed))))

(fn engine-of-axis [e x]
  "Zeit der Animation in der Engine zu einer Zeit des Originals (begrenzt auf ihre Dauer)."
  (let [t (if e.original x (/ (- x e.start) e.speed))]
    (math.max 0 (math.min e.engine-duration t))))

;;; Zeitleiste

(fn markers-of [e]
  (let [data e.entry.doc.data
        (keyed fresh) (events-of data e.name)
        out []]
    (each [_ event (ipairs (or (and e.info e.info.events) []))]
      (let [key (.. event.name "#" event.ordinal)
            op (. keyed key)]
        (when (not (and op op.off (not e.original)))
          (table.insert out {:id (.. "glb:" key)
                             :start (if (and op op.at (not e.original)) (+ e.start op.at) event.at)
                             ;; In einer gespiegelten Animation meldet die Engine den gespiegelten Namen.
                             :text (if (and e.mirrored (not e.original)) (ct.mirror-name event.name e.rules) event.name)
                             :color (if (and op op.at (not e.original)) COLOR-MOVED COLOR-GLB)}))))
    (when (not e.original)
      (each [_ event (ipairs fresh)]
        ;; Auch neue Ereignisse heißen in einer gespiegelten Animation, wie die Engine sie meldet.
        (table.insert out {:id (.. "new:" event.event "@" (ct.format-number event.at)) :start (+ e.start event.at)
                           :text (if e.mirrored (ct.mirror-name event.event e.rules) event.event) :color COLOR-NEW})))
    out))

(fn own-keys [e]
  "Die eigenen Schlüssel des Versatzes je Knoten: Knoten → [{:at :rotation :position}] (Zeit der Datei)."
  (let [out {}]
    (each [_ k (ipairs (ct.keys-of e.entry.doc.data e.name))]
      (when (not (. out k.node)) (tset out k.node []))
      (table.insert (. out k.node) k))
    out))

(fn resolved-offsets [e]
  "Die Versätze, die für den Ablauf gelten (eigene und geerbte, wie clip_text.edits sie der Engine meldet)."
  (or (accumulate [found nil _ edit (ipairs (ct.edits e.entry.doc.data)) &until found]
        (when (= edit.name e.name) edit.offsets))
      []))

(fn inherited-keys [e]
  "Geerbte Schlüssel je Knoten, wie man sie sieht: Schicht danach ohne die eigenen, Schicht davor
  (gespiegelt: am Partnerknoten, über die Namensregeln). Knoten → [Zeit der Datei]."
  (let [own (own-keys e)
        out {}]
    (each [_ o (ipairs (resolved-offsets e))]
      (when o.at
        (let [node (if (and o.before e.mirrored) (ct.mirror-name o.node e.rules) o.node)
              mine (and (not o.before)
                        (accumulate [hit false _ k (ipairs (or (. own o.node) [])) &until hit]
                          (< (math.abs (- k.at o.at)) 1e-4)))]
          (when (not mine)
            (when (not (. out node)) (tset out node []))
            (table.insert (. out node) o.at)))))
    out))

(fn inherited-offset-hint [e node]
  "Name des Knotens der Quelle, dessen Versatz in einem gespiegelten Ablauf an node sichtbar wirkt
  (Schicht vor dem Spiegeln), sonst nil."
  (when e.mirrored
    (accumulate [found nil _ o (ipairs (resolved-offsets e)) &until found]
      (when (and o.before (= (ct.mirror-name o.node e.rules) node)) o.node))))

(fn offset-track-id [node] (.. "offset:" node))
(fn curve-track-id [name] (.. "curve:" name))

(fn own-curve-keys [e]
  "Die eigenen Schlüssel der Wertkurven: Name → [{:at :value}] (Zeit der Datei) und die Namen in Dateifolge."
  (let [out {}
        names []]
    (each [_ k (ipairs (ct.curve-keys-of e.entry.doc.data e.name))]
      (when (not (. out k.name))
        (tset out k.name [])
        (table.insert names k.name))
      (table.insert (. out k.name) k))
    (values out names)))

(fn inherited-curve-keys [e]
  "Geerbte Schlüssel der Wertkurven, wie die Engine sie nennt (in einer gespiegelten Animation die Namen über die
  Namensregeln gespiegelt): Name → [{:at :value}] und die Namen in Folge."
  (let [out {}
        names []]
    (each [_ k (ipairs (ct.inherited-curve-keys e.entry.doc.data e.name))]
      (let [name (if (and k.mirrored e.mirrored) (ct.mirror-name k.name e.rules) k.name)]
        (when (not (. out name))
          (tset out name [])
          (table.insert names name))
        (table.insert (. out name) k)))
    (values out names)))

(fn curve-names [e]
  "Alle Kurven der Animation (eigene zuerst, dann nur geerbte), Namen wie in der Engine."
  (let [(_ own) (own-curve-keys e)
        (_ inherited) (inherited-curve-keys e)
        out (icollect [_ name (ipairs own)] name)]
    (each [_ name (ipairs inherited)]
      (when (not (accumulate [seen false _ known (ipairs out)] (or seen (= known name)))) (table.insert out name)))
    out))

(fn merged-curve-keys [e name]
  "Eigene und geerbte Schlüssel der Kurve name als eine Folge, wie die Engine sie zur
  Laufzeit zusammenlegt (ein eigener ersetzt einen geerbten derselben Zeit), nach der Zeit. Je Schlüssel :own (eigener
  Schlüssel), :at, :value, :tangent (Wort des Kurvenmodells), :slope/:in/:out. Getrennt gezeichnet ergäben eigene und
  geerbte zwei Konstanten statt eines Übergangs. Über die Schichtgrenze gilt
  dieselbe Regel wie im Kern (ct.same-inherited-time?: real(c_float), END_TOLERANCE), nicht SAME in doppelter
  Genauigkeit; sonst zeigte das Fenster zwei Schlüssel (4096/4096.0002), wo der Kern einen hat."
  (let [(own) (own-curve-keys e)
        (inherited) (inherited-curve-keys e)
        item (fn [k own?]
               (let [copy {:at k.at :value k.value :own own? :tangent (or (. tangent-words k.tangent) :none)}]
                 (when (= k.tangent "free") (set copy.slope k.slope))
                 (when (= k.tangent "broken") (set copy.in k.in) (set copy.out k.out))
                 copy))
        mine (icollect [_ k (ipairs (or (. own name) []))] (item k true))
        keys (icollect [_ k (ipairs mine)] k)]
    ;; Nur geerbt gegen eigen (wie merge-curves und set_curves); eigene bleiben alle.
    (each [_ k (ipairs (or (. inherited name) []))]
      (when (not (accumulate [hit false _ o (ipairs mine)] (or hit (ct.same-inherited-time? o.at k.at))))
        (table.insert keys (item k false))))
    (table.sort keys (fn [a b] (< a.at b.at)))
    keys))

(fn timeline-data [e tracks]
  "Daten der Zeitleiste: Spuren (Schlüssel auf die Zeit des Originals umgerechnet), Bereiche und Ereignisse. Unter
  der Spur eines Knochens mit eigenen Schlüsseln des Versatzes eine Spur „<Knochen> · Versatz“ (ziehbar, eigener Ton)."
  (let [keyed (if e.original {} (own-keys e))
        inheriting (if e.original {} (inherited-keys e))
        mapped []
        frame (/ 1 30)]
    ;; Je Wertkurve eine Spur vor den Knochen (sonst hinter 60 Knochenspuren), eigene ziehbar, geerbte blass daneben
    ;; (ein Klick wählt auch sie).
    (when (not e.original)
      (let [(own) (own-curve-keys e)
            (inherited) (inherited-curve-keys e)]
        (each [_ name (ipairs (curve-names e))]
          (when (. own name)
            (table.insert mapped {:id (curve-track-id name) :name (t :app.model.edit.curve_track {: name}) :editable true
                                  :keys (icollect [_ k (ipairs (. own name))] (+ e.start k.at))}))
          (when (. inherited name)
            (table.insert mapped {:id (.. "curve-inherited:" name) :name (t :app.model.edit.curve_track_inherited {: name})
                                  :tone TONE-INHERITED
                                  :keys (icollect [_ k (ipairs (. inherited name))] (+ e.start k.at))})))))
    (each [_ track (ipairs tracks)]
      (table.insert mapped {:id track.id :name track.name
                            :keys (icollect [_ k (ipairs track.keys)] (axis-of-engine e k))})
      (let [keys (. keyed track.name)
            inherited (. inheriting track.name)]
        (when keys
          (table.insert mapped {:id (offset-track-id track.name) :name (t :app.model.edit.offset_track {:name track.name})
                                :editable true :tone TONE-OFFSET
                                :keys (icollect [_ k (ipairs keys)] (+ e.start k.at))}))
        ;; Geerbte Schlüssel in einer eigenen Spur, nur zum Ansehen (grau).
        (when inherited
          (table.insert mapped {:id (.. "offset-inherited:" track.name)
                                :name (t :app.model.edit.offset_track_inherited {:name track.name})
                                :tone TONE-INHERITED :keys (icollect [_ at (ipairs inherited)] (+ e.start at))}))))
    {:tracks mapped
     :markers (markers-of e)
     :ranges (if e.original
                 [{:id :original :label (t :app.model.edit.original_range) :start 0 :end e.d0 :shade true :kind :playback
                   :handles :none}
                  {:id :trim :label (t :app.model.edit.trim) :start e.start :end e.end :handles :none}
                  {:id :seam :label (t :app.model.edit.seam) :start (- e.end e.seam) :end e.end :handles :none
                   :label-outside true}]
                 [{:id :original :label (t :app.model.edit.original_range) :start 0 :end e.d0 :handles :none}
                  {:id :trim :label (t :app.model.edit.trim) :start e.start :end e.end :shade true :kind :playback
                   :min 0 :max e.d0}
                  {:id :seam :label (t :app.model.edit.seam) :start (- e.end e.seam) :end e.end :handles :start :label-outside true
                   :min e.start :max (math.max e.start (- e.end frame))}])}))

(fn timeline-options [e]
  "Angaben der Zeitleiste zum Nachbessern (ohne Original: nur ansehen)."
  (if e.original
      {:editable false :rate 1 :marker-label (t :app.model.edit.events)}
      {:editable {:ranges true :markers true} :rate e.speed :marker-label (t :app.model.edit.events)
       :marker-text (t :app.model.edit.event_default) :marker-colors false :marker-sections false
       :on-range "model-animation-range" :on-marker "model-animation-event"
       ;; Rauten des Versatzes ziehen und löschen.
       :on-move "model-animation-key" :on-delete "model-animation-key-delete"
       ;; Die angeklickte Raute zeigt der Inspektor (die Marke springt zu ihr).
       :on-select "model-animation-selection"}))

;;; Befehle

(fn run-group [f e label commands]
  "Befehle als ein Schritt der Geschichte; abgelehnt: Meldung, nichts geändert."
  (let [entry e.entry]
    (session-lib.begin-group f.session entry label)
    (var failed nil)
    (each [_ command (ipairs commands) &until failed]
      (when command
        (let [(units reason) (session-lib.run f.session entry command)]
          (when (not units) (set failed reason)))))
    (if failed
        (do (session-lib.cancel-group f.session entry)
            (message (t :app.model.rejected {:cause (tostring failed)}))
            false)
        (do (session-lib.end-group f.session entry) true))))

(fn field-commands [e item field value original]
  "set-field und danach settle gegen den geerbten Wert (ein Wert gleich dem Original ist keine Abweichung)."
  [{:do :set-field :clip e.name : item : field : value}
   {:do :settle :clip e.name : item : field : original}])

(fn on-range [f e data]
  "Ende eines Zugs an Ausschnitt oder Naht (Phase :end): ein Schritt der Geschichte."
  (when (and (not e.original) data (= data.phase :end))
    (let [doc e.entry.doc.data]
      (case data.id
        :trim (let [starts (when (>= (math.abs (- data.start e.start)) SAME)
                             (field-commands e "trim" "start" (clean (math.max 0 data.start))
                                             (inherited doc e.name "trim" "start" 0)))
                    ends (when (>= (math.abs (- data.end e.end)) SAME)
                           (field-commands e "trim" "end" (clean (math.min e.d0 data.end))
                                           (inherited doc e.name "trim" "end" e.d0)))
                    ;; Wandert der Ausschnitt nach rechts über sein altes Ende, kommt das Ende zuerst: set-field lehnt
                    ;; einen umgekehrten Ausschnitt ab.
                    order (if (>= data.start e.end) [(or ends []) (or starts [])] [(or starts []) (or ends [])])
                    commands []]
                (each [_ part (ipairs order)]
                  (each [_ c (ipairs part)] (table.insert commands c)))
                (when (> (length commands) 0) (run-group f e "trim" commands)))
        :seam (let [seam (clean (- e.end data.start))]
                (if (< seam 0.0005)
                    (when (ct.value-at doc e.name "loop" "seam")
                      (run-group f e "seam" [{:do :reset-field :clip e.name :item "loop" :field "seam"}]))
                    (run-group f e "seam" (field-commands e "loop" "seam" seam (inherited doc e.name "loop" "seam" 0)))))
        _ nil))))

(fn parse-marker [id]
  "Art und Angaben einer Marke: glb (Name, Nummer) oder neu (Name, Zeit)."
  (let [(name ordinal) (id:match "^glb:(.-)#(%d+)$")]
    (if name (values :glb name (tonumber ordinal))
        (let [(fresh at) (id:match "^new:(.-)@([^@]*)$")]
          (when fresh (values :new fresh (tonumber at)))))))

(fn glb-time [e name ordinal]
  (accumulate [found nil _ event (ipairs (or (and e.info e.info.events) [])) &until found]
    (when (and (= event.name name) (= event.ordinal ordinal)) event.at)))

(fn on-marker [f e data]
  "Ereignisse als Marken: verschieben, anlegen, umbenennen, löschen; je ein Schritt der Geschichte."
  (when (and (not e.original) data)
    (let [(kind name number) (if data.id (parse-marker data.id) nil)
          at-of (fn [x] (clean (math.max 0 (- x e.start))))]
      (case data.kind
        :new (run-group f e "event" [{:do :add-event :clip e.name :event (or data.text (t :app.model.edit.event_default))
                                      :at (at-of data.start)}])
        :move (if (= kind :glb)
                  (let [original (glb-time e name number)]
                    (if (and original (< (math.abs (- data.start original)) SAME))
                        (run-group f e "event" [{:do :reset-event :clip e.name :event name :ordinal number}])
                        (run-group f e "event" [{:do :set-event :clip e.name :event name :ordinal number
                                                 :at (at-of data.start)}])))
                  (= kind :new)
                  (run-group f e "event" [{:do :move-event :clip e.name :event name :at number :to (at-of data.start)}]))
        :text (if (= kind :glb)
                  ;; Ein Ereignis der glb behält seinen Namen (Name#n zählt in der glb): abschalten und neu anlegen.
                  (let [x (+ e.start (or (. (events-of e.entry.doc.data e.name) (.. name "#" number) :at)
                                         (- (or (glb-time e name number) 0) e.start)))]
                    (run-group f e "event" [{:do :set-event :clip e.name :event name :ordinal number :off true}
                                            {:do :add-event :clip e.name :event data.text :at (at-of x)}]))
                  (= kind :new)
                  (run-group f e "event" [{:do :rename-event :clip e.name :event name :at number :name data.text}]))
        :delete (if (= kind :glb)
                    (run-group f e "event" [{:do :set-event :clip e.name :event name :ordinal number :off true}])
                    (= kind :new)
                    (run-group f e "event" [{:do :remove-event :clip e.name :event name :at number}]))
        _ nil))))

(fn derive-mirrored [f s c clip]
  "„Gespiegelt ableiten“ (Kontextmenü der Liste): ein abgeleiteter Ablauf „<Name> gespiegelt“ mit mirror axis=x,
  ein Schritt der Geschichte. Der Name ist frei in der Datei und unter den Animationen des Modells. Liefert ihn oder nil."
  (let [e (context f s c clip)]
    (when (and e (not e.original))
      (let [data e.entry.doc.data
            prefix (or (clip.name:match "^([^/]*/)") "")
            taken (fn [name]
                    (or (ct.clip-line data name)
                        (accumulate [found false _ other (ipairs (or c.clips [])) &until found]
                          (= other.name (.. prefix name)))))
            base (t :app.model.edit.mirrored_name {:name e.name})]
        (var name base)
        (var number 1)
        (while (taken name)
          (set number (+ number 1))
          (set name (.. base " " number)))
        (when (run-group f e "mirror" [{:do :derive-mirrored :source e.name : name}])
          name)))))

(fn node-of-track [id]
  "Der Knoten einer Spur des Versatzes („versatz:<Knoten>“), sonst nil."
  (and (= (type id) :string) (id:match "^offset:(.*)$")))

(fn curve-of-track [id]
  "Der Name der Kurve einer Spur („kurve:<Name>“, auch „curve-inherited:<Name>“), sonst nil."
  (and (= (type id) :string) (or (id:match "^curve:(.*)$") (id:match "^curve%-inherited:(.*)$"))))

(fn on-key-move [f e data]
  "Rauten des Versatzes gezogen: je Schlüssel move-key, alle in einem Schritt der Geschichte. Nach rechts zuerst
  die späten, nach links die frühen (sonst stieße ein Schlüssel an seinen Nachbarn, der gleich wegrückt). Ebenso
  die Rauten der Wertkurven (:curve statt :node)."
  (when (and (not e.original) data data.moves)
    (let [moves (icollect [_ move (ipairs data.moves)]
                  (let [node (node-of-track move.track)
                        curve (and (= (type move.track) :string) (move.track:match "^curve:(.*)$"))]
                    (when (or node curve) {: node : curve :at (clean (math.max 0 (- move.from e.start)))
                                           :to (clean (- move.to e.start))})))
          early (accumulate [hit false _ m (ipairs moves)] (or hit (< m.to 0)))]
      (table.sort moves (fn [a b] (if (> a.to a.at) (> a.at b.at) (< a.at b.at))))
      ;; Vor den Anfang des Ausschnitts gezogen: abgelehnt mit Meldung (auf 0 gerückt fielen mehrere Schlüssel dort
      ;; zusammen, und das zweite move-key scheiterte).
      (if early
          (message (t :app.model.rejected {:cause (t :app.model.edit.key_before_start)}))
          (> (length moves) 0)
        (run-group f e "key" (icollect [_ m (ipairs moves)]
                               {:do :move-key :clip e.name :node m.node :curve m.curve :at m.at :to m.to}))))))

;;; Kurvenfenster der Wertkurven (Schalter „Kurven“ der Leiste)

(fn window-keys [e keys]
  "Schlüssel einer Kurve für das Kurvenfenster: Zeit des Originals (wie die Zeitleiste: Start + Zeit der Datei, die
  Sekunden bei Tempo 1 nennt), Tangenten wie der Kern. Ein Abschnitt ist glatt (Hermite), sobald einer seiner beiden
  Schlüssel eine Tangente hat; sonst linear. Die Steigungen gelten je Sekunde der Zeitachse des Fensters; das ist
  dieselbe Achse wie die der Datei (bei Tempo 1), also unverändert (durch das Tempo geteilt
  zeichnete Tempo 2 die halbe Dateisteigung, und ein Griffzug speicherte die doppelte). Geerbte
  Schlüssel sind zum Ansehen (:editable false, :dim)."
  (icollect [i k (ipairs keys)]
    (let [next (. keys (+ i 1))]
      {:at (+ e.start k.at) :value k.value :tangent k.tangent
       :editable (not= k.own false) :dim (= k.own false)
       :ease (if (and next (or (not= k.tangent :none) (not= next.tangent :none))) :smooth :linear)
       :slope k.slope :in k.in :out k.out})))

(fn curve-data [e]
  "Daten des Kurvenfensters: je Kurve eine Kurve, wie die Engine sie zur Laufzeit rechnet (eigene und geerbte
  Schlüssel zusammengelegt); eigene Schlüssel sind bearbeitbar, geerbte nur zum Ansehen. Eine
  Kurve mit nur geerbten Schlüsseln heißt „(geerbt)“ und ist ganz zum Ansehen. Eigene Schlüssel tragen ihre Tangente
  wie der Kern (Auto/Flach/Frei/Gebrochen), die Leiste des Fensters ist frei; ohne Tangente bleibt ein Abschnitt
  linear."
  (let [out []]
    (when (not e.original)
      (each [_ name (ipairs (curve-names e))]
        (let [keys (merged-curve-keys e name)
              own? (accumulate [found false _ k (ipairs keys) &until found] k.own)]
          (if own?
              (table.insert out {:id (curve-track-id name) :name name :editable true
                                 :keys (window-keys e keys)})
              (table.insert out {:id (.. "curve-inherited:" name) :name (t :app.model.edit.curve_inherited {: name})
                                 :editable false
                                 :keys (window-keys e keys)})))))
    {:curves out}))

(fn on-curve-move [f e data]
  "Rauten im Kurvenfenster gezogen: Zeit über move-key (nach rechts die späten zuerst), Wert über set-key an der
  neuen Zeit; alles ein Schritt der Geschichte."
  (when (and (not e.original) data data.moves)
    (let [moves (icollect [_ move (ipairs data.moves)]
                  (let [curve (and (= (type move.curve) :string) (move.curve:match "^curve:(.*)$"))]
                    (when curve {: curve :at (clean (math.max 0 (- move.from e.start))) :to (clean (- move.to e.start))
                                 :value (clean move.value) :changed (not= move.value move.value-from)})))
          early (accumulate [hit false _ m (ipairs moves)] (or hit (< m.to 0)))]
      (table.sort moves (fn [a b] (if (> a.to a.at) (> a.at b.at) (< a.at b.at))))
      (if early
          (message (t :app.model.rejected {:cause (t :app.model.edit.key_before_start)}))
          (> (length moves) 0)
          (let [commands []]
            (each [_ m (ipairs moves)]
              (when (> (math.abs (- m.to m.at)) SAME)
                (table.insert commands {:do :move-key :clip e.name :curve m.curve :at m.at :to m.to})))
            (each [_ m (ipairs moves)]
              (when m.changed
                (table.insert commands {:do :set-key :clip e.name :curve m.curve :at m.to :value m.value})))
            (when (> (length commands) 0) (run-group f e "curve" commands)))))))

(fn on-curve-delete [f e data]
  "Entf im Kurvenfenster: remove-key je eigenem Schlüssel."
  (when (and (not e.original) data data.keys)
    (let [commands (icollect [_ k (ipairs data.keys)]
                     (let [curve (and (= (type k.curve) :string) (k.curve:match "^curve:(.*)$"))]
                       (when curve {:do :remove-key :clip e.name : curve :at (clean (math.max 0 (- k.at e.start)))})))]
      (when (> (length commands) 0) (run-group f e "curve" commands)))))

(fn on-curve-add [f e data]
  "Doppelklick auf eine eigene Kurve legt einen Schlüssel mit dem Wert dort an."
  (let [curve (and (not e.original) data (= (type data.curve) :string) (data.curve:match "^curve:(.*)$"))
        at (and curve (- data.at e.start))]
    (when (and curve (>= at 0))
      (run-group f e "curve" [{:do :set-key :clip e.name : curve :at (clean at) :value (clean data.value)}]))))

(fn on-key-delete [f e data]
  "Entf an gewählten Rauten des Versatzes: remove-key, ein Schritt der Geschichte."
  (when (and (not e.original) data data.keys)
    (let [commands (icollect [_ k (ipairs data.keys)]
                     (let [node (node-of-track k.track)
                           curve (and (= (type k.track) :string) (k.track:match "^curve:(.*)$"))]
                       (when (or node curve)
                         {:do :remove-key :clip e.name : node : curve :at (clean (math.max 0 (- k.time e.start)))})))]
      (when (> (length commands) 0) (run-group f e "key" commands)))))

(fn quat-mul [a b]
  (let [[ax ay az aw] a [bx by bz bw] b]
    [(+ (* aw bx) (* ax bw) (* ay bz) (- (* az by))) (+ (* aw by) (- (* ax bz)) (* ay bw) (* az bx))
     (+ (* aw bz) (* ax by) (- (* ay bx)) (* az bw)) (- (* aw bw) (* ax bx) (* ay by) (* az bz))]))

(fn euler-quat [[x y z]]
  "Grad wie transform.rotation (Ry · Rx · Rz) als Quaternion, wie offset_turn in clip_edits.f90."
  (let [h (/ math.pi 360)]
    (quat-mul [0 (math.sin (* y h)) 0 (math.cos (* y h))]
              (quat-mul [(math.sin (* x h)) 0 0 (math.cos (* x h))] [0 0 (math.sin (* z h)) (math.cos (* z h))]))))

(fn quat-euler [[x y z w]]
  "Grad (x, y, z) einer Quaternion, zerlegt als Ry · Rx · Rz (Umkehrung von euler-quat)."
  (let [r12 (* 2 (- (* y z) (* x w)))
        r10 (* 2 (+ (* x y) (* z w)))
        r11 (- 1 (* 2 (+ (* x x) (* z z))))
        r02 (* 2 (+ (* x z) (* y w)))
        r22 (- 1 (* 2 (+ (* x x) (* y y))))
        r01 (* 2 (- (* x y) (* z w)))
        r00 (- 1 (* 2 (+ (* y y) (* z z))))]
    ;; Bei x = ±90 Grad (kardanische Blockade) sind y und z nicht getrennt bestimmbar; dann z = 0
    ;; und y aus der ersten Zeile (R00 = cos(y ∓ z), R01 = ±sin(y ∓ z)).
    (if (> (math.abs r12) (- 1 1e-10))
        (let [s (if (< r12 0) 1 -1)]
          [(* s 90) (math.deg (math.atan2 (* s r01) r00)) 0])
        [(math.deg (math.asin (math.max -1 (math.min 1 (- r12))))) (math.deg (math.atan2 r02 r22))
         (math.deg (math.atan2 r10 r11))])))

(fn slerp [a b f]
  "Wie slerp in animation.f90: kurzer Weg, nahe gleiche Drehungen linear."
  (var cosine (accumulate [s 0 i v (ipairs a)] (+ s (* v (. b i)))))
  (var target b)
  (when (< cosine 0) (set target (icollect [_ v (ipairs b)] (- v))) (set cosine (- cosine)))
  (let [q (if (> cosine 0.9995)
              (icollect [i v (ipairs a)] (+ (* (- 1 f) v) (* f (. target i))))
              (let [angle (math.acos cosine) sine (math.sin angle)]
                (icollect [i v (ipairs a)] (/ (+ (* (math.sin (* (- 1 f) angle)) v) (* (math.sin (* f angle)) (. target i))) sine))))
        n (math.sqrt (accumulate [s 0 _ v (ipairs q)] (+ s (* v v))))]
    (icollect [_ v (ipairs q)] (/ v n))))

(fn curve-keys [e node]
  "Die Schlüssel, die nach dem Spiegeln am Knoten gelten (eigene und geerbte), nach der Zeit."
  (let [keys (icollect [_ o (ipairs (resolved-offsets e))] (when (and o.at (not o.before) (= o.node node)) o))]
    (table.sort keys (fn [a b] (< a.at b.at)))
    keys))

(fn curve-at [keys at]
  "Drehung und Ort der Schlüsselkurve zur Zeit at, wie der Kern sie rechnet (Slerp, Ort linear,
  außen gehalten; ohne Schlüssel 0); die Drehung zurück in Grad. So übernimmt ein neuer Schlüssel genau, was dort gilt."
  (let [n (length keys)
        turn (fn [k] (euler-quat k.rotation))
        between (fn []
                  (var found nil)
                  (for [i 1 (- n 1) &until found]
                    (let [k (. keys i) next (. keys (+ i 1))]
                      (when (and (>= at k.at) (<= at next.at))
                        (let [f (if (> next.at k.at) (/ (- at k.at) (- next.at k.at)) 0)]
                          (set found [(slerp (turn k) (turn next) f)
                                      (fcollect [j 1 3] (+ (* (- 1 f) (. k.position j)) (* f (. next.position j))))])))))
                  found)
        [q p] (if (= n 0) [[0 0 0 1] [0 0 0]]
                  (<= at (. keys 1 :at)) [(turn (. keys 1)) (. keys 1 :position)]
                  (>= at (. keys n :at)) [(turn (. keys n)) (. keys n :position)]
                  (between))]
    (values (icollect [_ v (ipairs (quat-euler q))] (clean v)) (icollect [_ v (ipairs p)] (clean v)))))

(fn add-key-at [f e x]
  "Werkzeug „Schlüssel an der Marke“ im Abschnitt Versatz: ein Schlüssel des gewählten Knochens an der Marke mit
  dem Wert, den die Kurve dort hat (eigene und geerbte Schlüssel, Slerp wie der Kern; ohne Schlüssel 0). In einem
  abgeleiteten Ablauf setzt er so keinen Null-Schlüssel in die geerbte Kurve."
  (when (and e (not e.original) e.node)
    (let [at (clean (math.max 0 (- x e.start)))
          (rotation position) (curve-at (curve-keys e e.node) at)
          zero? (fn [v] (and (= (. v 1) 0) (= (. v 2) 0) (= (. v 3) 0)))]
      ;; Ein Null-Schlüssel steht ohne Felder in der Datei (key Knoten at=…).
      (run-group f e "key" [{:do :set-key :clip e.name :node e.node : at
                             :rotation (when (not (zero? rotation)) rotation)
                             :position (when (not (zero? position)) position)}]))))

(fn key-here [e]
  "Der eigene Schlüssel des gewählten Knochens unter der Marke (dasselbe Bild), sonst nil."
  (when (and e e.node e.here (not e.original))
    (let [half (/ 0.5 (or e.fps 30))]
      (accumulate [found nil _ k (ipairs (or (. (own-keys e) e.node) [])) &until found]
        (when (< (math.abs (- (+ e.start k.at) e.here)) half) k)))))

(fn curve-keys-with-inherited [e name]
  "Eigene und geerbte Schlüssel der Kurve name (ein eigener ersetzt einen geerbten derselben Zeit), nach der
  Zeit. Art als Wort (keyframes), keine als :none; dieselbe Zusammenlegung wie im Kurvenfenster
  (merged-curve-keys)."
  (let [keys (merged-curve-keys e name)]
    ;; Ein Abschnitt ist glatt (Hermite), sobald einer seiner beiden Schlüssel eine Tangente hat; sonst linear.
    (each [i k (ipairs keys)]
      (let [next (. keys (+ i 1))]
        (set k.ease (if (and next (or (not= k.tangent :none) (not= next.tangent :none))) :smooth :linear))))
    keys))

(fn curve-value-at [e name at]
  "Wert der Kurve name zur Zeit at (Zeit der Datei), wie der Kern ihn rechnet: eigene und geerbte Schlüssel (ein
  eigener ersetzt einen geerbten derselben Zeit), Hermite mit Tangenten wie keyframes, außen gehalten; ohne Schlüssel 0."
  (let [keys (curve-keys-with-inherited e name)
        n (length keys)]
    (if (= n 0) 0
        (let [track (keyframes.prepare keys 1)]
          (or (keyframes.sample track at) 0)))))

(fn add-curve-key-at [f e name x]
  "„+“ im Abschnitt einer Kurve: ein Schlüssel an der Marke mit dem Wert, den die Kurve dort hat (in einer neuen
  Kurve 0)."
  (when (and e (not e.original) name)
    (let [at (clean (math.max 0 (- x e.start)))]
      (run-group f e "curve" [{:do :set-key :clip e.name :curve name : at :value (clean (curve-value-at e name at))}]))))

(fn add-curve-at [f e x]
  "„+“ im Abschnitt Kurven: eine neue Kurve mit freiem Namen („Kurve“, „Kurve2“ …) und einem Schlüssel 0 an der
  Marke. Liefert ihren Namen (die Ansicht wählt sie) oder nil."
  (when (and e (not e.original))
    (let [taken (collect [_ name (ipairs (curve-names e))] (values name true))
          base (t :app.model.edit.curve_default)]
      (var name base)
      (var number 1)
      (while (. taken name)
        (set number (+ number 1))
        (set name (.. base number)))
      (when (run-group f e "curve" [{:do :set-key :clip e.name :curve name :at (clean (math.max 0 (- x e.start)))
                                     :value 0}])
        name))))

(fn curve-key-here [e]
  "Der eigene Schlüssel der gewählten Kurve unter der Marke (dasselbe Bild), sonst nil."
  (when (and e e.curve e.here (not e.original))
    (let [half (/ 0.5 (or e.fps 30))
          (own) (own-curve-keys e)]
      (accumulate [found nil _ k (ipairs (or (. own e.curve) [])) &until found]
        (when (< (math.abs (- (+ e.start k.at) e.here)) half) k)))))

(fn on-curve-tangent [f e data]
  "Griff losgelassen oder Knopf der Leiste im Kurvenfenster: set-tangent je Schlüssel, alles ein
  Schritt der Geschichte. Die Zeitachse des Fensters ist die des Originals (Start + Zeit der Datei, Sekunden bei
  Tempo 1); eine Steigung je Sekunde dieser Achse ist dieselbe Zahl wie die der Datei, also ohne Tempofaktor."
  (when (and (not e.original) data data.changes)
    (let [commands (icollect [_ change (ipairs data.changes)]
                     (let [curve (and (= (type change.curve) :string) (change.curve:match "^curve:(.*)$"))
                           at (clean (math.max 0 (- change.at e.start)))]
                       (when (and curve (. tangent-texts change.tangent))
                         (case change.tangent
                           :free {:do :set-tangent :clip e.name :curve curve :at at :tangent :free
                                  :slope (clean change.slope)}
                           :broken {:do :set-tangent :clip e.name :curve curve :at at :tangent :broken
                                    :in (clean change.in) :out (clean change.out)}
                           _ {:do :set-tangent :clip e.name :curve curve :at at :tangent change.tangent}))))]
      (when (> (length commands) 0) (run-group f e "curve" commands)))))

(fn on-curve-ease [f e data]
  "Knopf der Interpolation im Kurvenfenster. Glatt setzt automatische Tangenten, wo keine sind;
  Linear nimmt dem Schlüssel und seinem nächsten die Tangente (der Abschnitt rechnet wieder linear).
  „Der nächste“ ist der Nachfolger in der zusammengelegten Kurve, so wie die Laufzeit sie rechnet; liegt
  ein geerbter Schlüssel dazwischen, bleibt die Tangente eines späteren, unbeteiligten eigenen Schlüssels.
  Trägt der geerbte Nachfolger selbst eine Tangente, bliebe der Abschnitt glatt: abgelehnt mit Meldung. Stufe gibt es
  für Wertkurven der Abläufe nicht (Meldung)."
  (when (and (not e.original) data data.changes)
    (let [commands []]
      (var step? false)
      (var smooth-inherited nil)
      (each [_ change (ipairs data.changes)]
        (let [curve (and (= (type change.curve) :string) (change.curve:match "^curve:(.*)$"))
              at (clean (math.max 0 (- change.at e.start)))]
          (when curve
            ;; Der gewählte Schlüssel ist der an change.index des Fensters (dieselbe Folge wie
            ;; merged-curve-keys), nur wenn er eigen ist; sonst der eigene zur Zeit. Die Suche nach der Zeit traf bei
            ;; geerbt 4096.00024 neben eigen 4096.00025 zuerst den geerbten, „Linear“ blieb wirkungslos.
            (let [keys (merged-curve-keys e curve)
                  given (and (= (type change.index) :number) (. keys change.index))
                  here (if (and given given.own (< (math.abs (- given.at at)) SAME)) change.index
                           (accumulate [found nil i k (ipairs keys) &until found]
                             (when (and k.own (< (math.abs (- k.at at)) SAME)) i)))
                  target (and here (. keys here))
                  after (and here (. keys (+ here 1)))]
              (case change.ease
                :smooth (when (and target target.own (= target.tangent :none))
                          (table.insert commands {:do :set-tangent :clip e.name :curve curve :at at :tangent :auto}))
                :linear (when (and target target.own)
                          (if (and after (not after.own) (not= after.tangent :none))
                              (set smooth-inherited after.at)
                              (each [_ k (ipairs (if after [target after] [target]))]
                                (when (and k.own (not= k.tangent :none))
                                  (table.insert commands {:do :set-tangent :clip e.name :curve curve :at k.at
                                                          :tangent :none})))))
                :step (set step? true))))))
      ;; Ist ein Abschnitt der Auswahl gesperrt, lehnt „Linear“ die ganze Gruppe ab (sonst liefen
      ;; die übrigen Abschnitte trotz Meldung).
      (if smooth-inherited
          (message (t :app.model.edit.curve_inherited_smooth {:time (ct.format-number smooth-inherited)}))
          (do (when step? (message (t :app.model.edit.curve_step)))
              (when (> (length commands) 0) (run-group f e "curve" commands)))))))

(fn add-event-at [f e x]
  "Werkzeug „+“ im Abschnitt Ereignisse: ein neues Ereignis an der Abspielmarke."
  (when (and e (not e.original))
    (run-group f e "event" [{:do :add-event :clip e.name :event (t :app.model.edit.event_default)
                             :at (clean (math.max 0 (- x e.start)))}])))

;;; Anwenden: Nachbesserungen der Datei an die Engine, das Modell der Bühne neu bauen

(fn apply-holder [holder empty]
  "Meldet die Nachbesserungen des Dokuments (oder mit empty keine: Original) der Engine."
  (let [(ok problem) (pcall rules.clip-edits holder.glb (if empty [] (ct.edits holder.entry.doc.data)))]
    ;; Laufende Animationsgraphen schlagen ihre Abläufe neu nach.
    (clip-files.note-change)
    (when (not ok) (message (tostring problem)))))

(fn tell-rejected [s]
  "Nach dem Neubau: Bleibt ein gespiegelter Ablauf ungespiegelt (Ruhelage kein Spiegelbild), sagt die
  Statuszeile es mit beiden Namen des Paars (Bericht der Engine je Datei, einmal je neuem Stand)."
  (each [_ holder (pairs (docs-of s))]
    (let [text (or (engine.model-clip-edits-report holder.glb) "")
          cause (text:match "Abläufe bleiben ungespiegelt: ([^;]*)")]
      (when (not= holder.report text)
        (set holder.report text)
        (when cause (message (t :app.model.edit.mirror_rejected {: cause})))))))

(fn rebuild-stage [s]
  "Baut nur das Modell der Bühne neu (Risiko 6: nicht alle Modelle der Quelle)."
  (when (and s.model (engine.model-valid? s.model))
    (engine.rebuild-model s.model)))

(fn rebuild-users [s glbs]
  "Ist der Bereich nicht vorn (Rückgängig aus einem anderen Reiter), bauen die geladenen Modelle der
  Quellen neu, sonst folgte die Engine erst, wenn der Modellreiter wieder vorn ist."
  (let [done {}]
    (each [_ glb (ipairs glbs)]
      (each [_ model (ipairs (model-files.users-of glb))]
        (when (and (not (. done model)) (engine.model-valid? model))
          (tset done model true)
          (engine.rebuild-model model))))))

(fn step [f s]
  "Je Schritt, auch wenn der Reiter nicht vorn ist (editor_model.step): Änderungen am Dokument der .clips, die an der
  Sitzung vorbei geschahen (Inspektor über documents.run), kommen als Aktion in die editorweite Geschichte (sonst
  nähme Strg+Z danach eine andere Aktion zurück oder meldete sie als überholt). Hat sich ein Dokument seit dem
  letzten Anwenden geändert (Befehl, Rückgängig, Wiederholen) und ist keine Gruppe offen, gelten seine Nachbesserungen:
  Ist der Bereich Animationen gebaut, baut die Bühne neu, sonst die geladenen Modelle der Quelle. Liefert true
  nach einem Neubau."
  (var changed false)
  (let [glbs []]
    (each [_ holder (pairs (docs-of s))]
      (let [entry holder.entry
            doc entry.doc]
        (when (and f.session holder.at (< holder.at doc.at) (not doc.group)
                   (= (session-lib.find-entry f.session (session-lib.path entry)) entry))
          (session-lib.note-change f.session entry holder.at))
        (when (not doc.group) (set holder.at doc.at))
        (when (and (not= holder.applied doc.revision) (not doc.group))
          (set holder.applied doc.revision)
          (apply-holder holder s.clips-original)
          (table.insert glbs holder.glb)
          (set changed true))))
    (when changed
      (if s.clips (rebuild-stage s) (rebuild-users s glbs))
      (tell-rejected s)))
  changed)

(fn set-original [s on]
  "„Original“: die Quellen der offenen Dokumente ohne Nachbesserung (an) oder mit (aus); baut die Bühne neu."
  (set s.clips-original (= on true))
  (each [_ holder (pairs (docs-of s))] (apply-holder holder s.clips-original))
  (rebuild-stage s))

(fn leave [s]
  "Beim Abbau des Bereichs: Steht „Original“ noch an, gelten die Nachbesserungen wieder."
  (when s.clips-original
    (set s.clips-original false)
    (each [_ holder (pairs (docs-of s))] (apply-holder holder false))
    (rebuild-stage s)))

(fn save-companions [f s save-entry]
  "Strg+S im Reiter des Modells: speichert die geänderten .clips mit, liest sie für die Schicht neu (clip_files) und
  baut die übrigen geladenen Modelle derselben Quelle neu (die Szene beim Speichern). Der erste
  Konflikt oder Fehler hält an (sein Dialog bleibt stehen) und liefert false; sonst true."
  (var ok true)
  (each [_ holder (pairs (docs-of s)) &until (not ok)]
    (let [entry holder.entry]
      (when (and (session-lib.find-entry f.session (session-lib.path entry)) (documents.dirty? entry.doc))
        (if (save-entry f entry)
            (do
              (clip-files.forget holder.glb)
              (clip-files.register holder.glb)
              (each [_ model (ipairs (model-files.users-of holder.glb))]
                (when (and (not= model s.model) (engine.model-valid? model))
                  (engine.rebuild-model model))))
            (set ok false)))))
  ok)

(fn dirty? [e] (and e e.entry (documents.dirty? e.entry.doc)))

;;; Inspektor des Ablaufs: Felder der .clips mit Erbe gegen die glb

(fn unit [e item] (cd.part-unit e.name item))

(fn number-field [name label default extra]
  (let [field {: name : label : default :type :number :unit "s" :step 0.01 :min 0}]
    (each [k v (pairs (or extra {}))] (tset field k v))
    field))

(fn plan-of [e]
  (let [data e.entry.doc.data
        mirrored (and e.derived (ct.value-at data e.name "mirror" "axis"))
        groups [{:component (unit e "trim")
                 :fields [(number-field "start" (t :app.model.edit.trim_start)
                                        (inherited data e.name "trim" "start" 0) {:max e.d0})
                          (number-field "end" (t :app.model.edit.trim_end)
                                        (inherited data e.name "trim" "end" e.d0) {:max e.d0})]}
                ;; Wurzel (Unity „Bake Into Pose“ aus, Unreal „Enable Root Motion“): Knoten, Weg, Drehung.
                {:component (unit e "root")
                 :fields [{:name "node" :type :enum :label (t :app.model.edit.root_node) :unit ""
                           :choices e.node-names
                           :default (inherited data e.name "root" "node" (or e.motion-root ""))}
                          {:name "motion" :type :enum :label (t :app.model.edit.root_motion) :unit ""
                           :choices MOTIONS :labels (collect [_ m (ipairs MOTIONS)] (values m (t (.. "app.model.edit.motion_" m))))
                           :default (inherited data e.name "root" "motion" "none")}
                          {:name "turn" :type :boolean :label (t :app.model.edit.root_turn) :unit ""
                           :default (= (inherited data e.name "root" "turn" "none") "y")}]}
                {:component (unit e "loop")
                 :fields [(number-field "seam" (t :app.model.edit.seam) (inherited data e.name "loop" "seam" 0)
                                        {:max 60})]}
                {:component (unit e "speed")
                 :fields [(number-field "factor" (t :app.model.edit.speed_factor)
                                        (inherited data e.name "speed" "factor" 1)
                                        {:unit "" :min 0.01 :max 100})]}
                {:component (unit e "pace")
                 :fields [(number-field "natural" (t :app.model.edit.pace_natural)
                                        (inherited data e.name "pace" "natural" e.pace)
                                        {:unit "m/s" :min 0.01 :max 100})]}
                {:component (unit e "events") :fields []}]
        (keyed fresh) (events-of data e.name)]
    ;; Spiegeln nur in abgeleiteten Animationen (kein Schalter am Original); Namensregeln der Datei über den
    ;; Abschnitten, sobald sie gespiegelt ist oder die Datei eigene Regeln nennt.
    (when e.derived
      (table.insert groups 2 {:component (unit e "mirror")
                              :fields [{:name "axis" :type :boolean :label (t :app.model.edit.mirror_axis) :unit ""
                                        :default false}]}))
    (when (or mirrored (ct.mirror-names data))
      (table.insert groups 1 {:component (cd.part-unit "" "mirror-names")
                              :fields [{:name "names" :type :text :label (t :app.model.edit.mirror_names_field) :unit ""
                                        :default (t :app.model.edit.mirror_names_builtin)}]}))
    ;; Versatz des gewählten Knochens (über den ganzen Ablauf), darunter der Schlüssel unter der Marke; oben im
    ;; Inspektor (wie die Details des gewählten Knochens in Unreal), vor den Abschnitten des ganzen Ablaufs.
    (when (and e.node (not e.original))
      (local top (if (= (. groups 1 :component) (cd.part-unit "" "mirror-names")) 2 1))
      (table.insert groups top {:component (unit e (cd.offset-key e.node))
                            :fields [{:name "rotation" :type :vector3 :label (t :app.model.edit.offset_rotation) :unit "°"
                                      :step 0.5 :default (or (ct.inherited-offset data e.name e.node "rotation") [0 0 0])}
                                     {:name "position" :type :vector3 :label (t :app.model.edit.offset_position) :unit "m"
                                      :step 0.005 :default (or (ct.inherited-offset data e.name e.node "position") [0 0 0])}]})
      (let [k (key-here e)]
        (when k
          (table.insert groups (+ top 1) {:component (unit e (cd.key-key e.node k.at))
                                :fields [(number-field "at" (t :app.model.edit.key_at) k.at)
                                         {:name "rotation" :type :vector3 :label (t :app.model.edit.offset_rotation)
                                          :unit "°" :step 0.5 :default (or k.rotation [0 0 0])}
                                         {:name "position" :type :vector3 :label (t :app.model.edit.offset_position)
                                          :unit "m" :step 0.005 :default (or k.position [0 0 0])}]}))))
    ;; Abschnitt Kurven (mit „+“) und darunter je Kurve eine Zeile zum Wählen, vor dem Abschnitt der Ereignisse; die
    ;; gewählte Kurve samt Schlüssel unter der Marke oben.
    (when (not e.original)
      (let [at (accumulate [found (+ (length groups) 1) i g (ipairs groups) &until (<= found (length groups))]
                 (if (= g.component (unit e "events")) i found))
            names (curve-names e)]
        (table.insert groups at {:component (unit e "curves") :fields []})
        (each [i name (ipairs names)]
          (table.insert groups (+ at i) {:component (unit e (.. "curve-entry " name)) :fields []})))
      (when e.curve
        (local top (if (= (. groups 1 :component) (cd.part-unit "" "mirror-names")) 2 1))
        (local (own) (own-curve-keys e))
        ;; Eine nur geerbte Kurve hat keinen eigenen Namen zum Umbenennen, aber „+“ (eigener Schlüssel).
        (table.insert groups top {:component (unit e (cd.curve-key e.curve))
                                  :fields (if (. own e.curve)
                                              [{:name "name" :type :text :label (t :app.model.edit.curve_name) :unit ""
                                                :default e.curve}]
                                              [])})
        (let [k (curve-key-here e)]
          (when k
            (table.insert groups (+ top 1) {:component (unit e (cd.curve-key-key e.curve k.at))
                                  :fields [(number-field "at" (t :app.model.edit.key_at) k.at)
                                           {:name "value" :type :number :label (t :app.model.edit.curve_value) :unit ""
                                            :step 0.01 :min -1000000 :max 1000000 :default k.value}]})))))
    (each [_ event (ipairs (or (and e.info e.info.events) []))]
      (let [op (. keyed (.. event.name "#" event.ordinal))]
        (table.insert groups
                      {:component (unit e (cd.event-key event.name event.ordinal))
                       :fields [(number-field "at" (t :app.model.edit.event_at)
                                              (if (and op op.at (not op.own)) op.at (math.max 0 (- event.at e.start))))
                                {:name "on" :type :boolean :label (t :app.model.edit.event_on)
                                 :default (not (and op op.off (not op.own))) :unit ""}]})))
    (each [_ event (ipairs fresh)]
      (when event.own
        (table.insert groups
                      {:component (unit e (cd.new-event-key event.event event.at))
                       :fields [{:name "name" :type :text :label (t :app.model.edit.event_name) :default event.event
                                 :unit ""}
                                (number-field "at" (t :app.model.edit.event_at) event.at)]})))
    groups))

(fn signature [plan]
  "Text des Plans (Abschnitte, Felder, geerbte Werte): ändert er sich, baut der Inspektor neu."
  (let [parts []]
    (each [_ group (ipairs plan)]
      (table.insert parts group.component)
      (each [_ field (ipairs group.fields)]
        (table.insert parts (.. field.name "=" (tostring field.default)))))
    (table.concat parts "|")))

(fn item-of-component [component]
  (let [(_ item) (cd.split-unit component)] item))

(fn offset-parts [item]
  "Versatz (Knoten) aus „offset Knoten“ oder Schlüssel (Knoten, Zeit) aus „key Knoten@Zeit“."
  (let [node (item:match "^offset (.*)$")]
    (if node (values :offset node)
        (let [(knode at) (item:match "^key (.-)@([^@]*)$")]
          (when knode (values :key knode (tonumber at)))))))

(fn entry-of [item]
  "Der Name einer Zeile der Liste im Abschnitt Kurven („curve-entry Name“), sonst nil."
  (item:match "^curve%-entry (.*)$"))

(fn curve-parts [item]
  "Kurve (Name) aus „curve Name“ oder Schlüssel (Name, Zeit) aus „curve Name@Zeit“."
  (let [(name at) (item:match "^curve (.-)@([^@]*)$")]
    (if name (values :curve-key name (tonumber at))
        (let [plain (item:match "^curve (.*)$")]
          (when plain (values :curve plain))))))

(fn event-parts [item]
  "Ereignis der glb (Name, Nummer) oder neues (Name, Zeit) aus „event Name#n“ oder „event Name@Zeit“."
  (let [(name ordinal) (item:match "^event (.-)#(%d+)$")]
    (if name (values :glb name (tonumber ordinal))
        (let [(fresh at) (item:match "^event (.-)@([^@]*)$")]
          (when fresh (values :new fresh (tonumber at)))))))

(fn scheme-of [f e]
  (let [data-of (fn [] e.entry.doc.data)]
    {:plan (fn [_data _unit] (plan-of e))
     :label (fn [_data _unit]
              (.. (t :app.model.edit.file {:file (file-name e.file) :source (file-name e.glb)})
                  (if (dirty? e) " •" "")))
     :info (fn [component]
             (let [item (item-of-component component)
                   (kind name number) (event-parts (or item ""))]
               (case item
                 "trim" {:label (t :app.model.edit.trim) :description (t :app.model.edit.trim_hint)}
                 "loop" {:label (t :app.model.edit.loop) :description (t :app.model.edit.loop_hint)}
                 "speed" {:label (t :app.model.edit.speed) :description (t :app.model.edit.speed_hint)}
                 "root" {:label (t :app.model.edit.root) :description (t :app.model.edit.root_hint)}
                 "pace" {:label (t :app.model.edit.pace) :description (t :app.model.edit.pace_hint)}
                 "mirror" {:label (t :app.model.edit.mirror) :description (t :app.model.edit.mirror_hint)}
                 "mirror-names" {:label (t :app.model.edit.mirror_names) :description (t :app.model.edit.mirror_names_hint)}
                 "events" {:label (t :app.model.edit.events) :description (t :app.model.edit.events_hint)}
                 "curves" {:label (t :app.model.edit.curves) :description (t :app.model.edit.curves_hint)}
                 _ (if (entry-of (or item ""))
                       (let [name (entry-of item)
                             (own) (own-curve-keys e)]
                         {:label (if (. own name) name (t :app.model.edit.curve_inherited {: name}))
                          :description (t :app.model.edit.curve_entry_hint)})
                       (= (curve-parts (or item "")) :curve)
                       {:label (t :app.model.edit.curve {:name (select 2 (curve-parts item))})
                        :description (t :app.model.edit.curve_hint)}
                       (= (curve-parts (or item "")) :curve-key)
                       {:label (t :app.model.edit.curve_key {:name (select 2 (curve-parts item))})
                        :description (t :app.model.edit.curve_key_hint)}
                        (= (offset-parts (or item "")) :offset)
                       (let [node (select 2 (offset-parts item))
                             source (inherited-offset-hint e node)]
                         {:label (if source (t :app.model.edit.offset_mirrored {:name node})
                                     (t :app.model.edit.offset {:name node}))
                          :description (if source (t :app.model.edit.offset_mirrored_hint {:name node :source source})
                                           (t :app.model.edit.offset_hint))})
                       (= (offset-parts (or item "")) :key)
                       {:label (t :app.model.edit.key {:name (select 2 (offset-parts item))})
                        :description (t :app.model.edit.key_hint)}
                       (= kind :glb) {:label (t :app.model.edit.event_glb {:name name :number number})
                                      :description (t :app.model.edit.event_glb_hint)}
                       {:label (t :app.model.edit.event_new {:name (or name "?")})
                        :description (t :app.model.edit.event_new_hint)}))))
     :command (fn [kind component field value]
                (let [item (item-of-component component)
                      (ekind name number) (event-parts (or item ""))
                      (okind node at) (offset-parts (or item ""))
                      (ckind curve cat) (curve-parts (or item ""))]
                  (if (= ckind :curve)
                      (do
                        ;; Die umbenannte Kurve bleibt gewählt (auch nach Rückgängig).
                        (set e.holder.renamed {:from curve :to value :fresh true})
                        {:do :rename-curve :clip e.name : curve :name value})
                      (= ckind :curve-key)
                      (if (= field "at")
                          {:do :move-key :clip e.name : curve :at cat :to value}
                          {:do :set-key :clip e.name : curve :at cat :value value})
                      (= okind :offset)
                      (if (= kind :reset-field)
                          {:do :reset-field :clip e.name :item "offset" : node : field}
                          {:do :set-field :clip e.name :item "offset" : node : field : value})
                      (= okind :key)
                      (if (= field "at")
                          {:do :move-key :clip e.name : node : at :to value}
                          {:do :set-key :clip e.name : node : at field value})
                      (= item "mirror-names")
                      (if (or (= kind :reset-field) (= value "") (= value (t :app.model.edit.mirror_names_builtin)))
                          {:do :reset-mirror-names}
                          {:do :set-mirror-names : value})
                      ;; Spiegeln als Schalter (axis=x an, aus nimmt die Zeile heraus).
                      (= item "mirror")
                      (if (or (= kind :reset-field) (not value))
                          {:do :reset-field :clip e.name : item :field "axis"}
                          {:do :set-field :clip e.name : item :field "axis" :value "x"})
                      (= ekind :glb)
                      (if (or (= kind :reset-field) (and (= field "on") (= value true)))
                          {:do :reset-event :clip e.name :event name :ordinal number}
                          (= field "on")
                          {:do :set-event :clip e.name :event name :ordinal number :off true}
                          {:do :set-event :clip e.name :event name :ordinal number :at value})
                      (= ekind :new)
                      (if (= kind :reset-field) {:do :remove-event :clip e.name :event name :at number}
                          (= field "name") {:do :rename-event :clip e.name :event name :at number :name value}
                          {:do :move-event :clip e.name :event name :at number :to value})
                      (or (= kind :reset-field) (and (= item "loop") (= (type value) :number) (< value 0.0005))
                          (and (= item "root") (= field "turn") (not value)))
                      {:do :reset-field :clip e.name : item : field}
                      ;; Drehung als Schalter (turn=y); ohne Knoten nennt der Befehl die Wurzel der Bewegung.
                      (= item "root")
                      {:do :set-field :clip e.name : item : field :value (if (= field "turn") "y" value)
                       :node (or e.root-node e.motion-root)}
                      {:do :set-field :clip e.name : item : field : value})))
     :field-state (fn [data _unit component field]
                    (let [item (item-of-component component)
                          (ekind name number) (event-parts (or item ""))
                          (okind node) (offset-parts (or item ""))]
                      (if (or (curve-parts (or item "")) (entry-of (or item ""))) nil
                          (= okind :offset)
                          (if (ct.offset-value data e.name node field) :overridden :inherited)
                          (= okind :key) nil
                          (= ekind :glb)
                          (let [line (accumulate [found nil _ op (ipairs (ct.event-ops-of data e.name)) &until found]
                                       (when (and (= op.event name) (= op.ordinal number)) op))]
                            (if (and line (if (= field "on") line.off (not= nil line.at))) :overridden :inherited))
                          (= ekind :new) nil
                          (= item "events") nil
                          (= item "mirror-names") (if data.mirror-line :overridden :inherited)
                          (ct.field-state data e.name item field))))
     :reset-hint (fn [component]
                   (let [(ekind) (event-parts (or (item-of-component component) ""))]
                     (if (= ekind :new) (t :app.model.edit.event_remove)
                         (= (item-of-component component) "mirror-names") (t :app.model.edit.mirror_names_reset)
                         e.derived (t :app.model.edit.reset_source)
                         (t :app.model.edit.reset_glb))))
     :settle-field (fn [data _unit component field]
                     (let [item (item-of-component component)
                           (ekind name number) (event-parts (or item ""))
                           (okind node) (offset-parts (or item ""))]
                       (if (= okind :offset)
                           ;; Ein Versatz gleich dem geerbten (oder 0) ist keine Abweichung.
                           (when (ct.offset-value data e.name node field)
                             {:do :settle :clip e.name :item "offset" : node : field
                              :original (or (ct.inherited-offset data e.name node field) [0 0 0])})
                           (= ekind :glb)
                           (let [original (glb-time e name number)
                                 op (accumulate [found nil _ op (ipairs (ct.event-ops-of data e.name)) &until found]
                                      (when (and (= op.event name) (= op.ordinal number)) op))]
                             (when (and op op.at (not op.off) original
                                        (< (math.abs (- op.at (math.max 0 (- original e.start)))) SAME))
                               {:do :reset-event :clip e.name :event name :ordinal number}))
                           (or (= item "trim") (= item "loop") (= item "speed") (= item "pace"))
                           ;; pace: nur gegen einen geerbten Wert der Quelle; der Wert der Engine enthält die eigene Zeile.
                           (let [defaults {"trim.start" 0 "trim.end" e.d0 "loop.seam" 0 "speed.factor" 1}
                                 original (inherited data e.name item field (. defaults (.. item "." field)))]
                             (when (ct.value-at data e.name item field)
                               {:do :settle :clip e.name : item : field : original})))))
     :settle-writes true
     :on-reject (fn [reason] (message (t :app.model.rejected {:cause (tostring reason)})))
     : data-of}))

(fn inspector-remove [c]
  (when c.inspector
    (editor-widgets.inspector-remove c.inspector)
    (set c.inspector nil)
    (set c.inspector-signature nil)))

(fn inspector-build [f c e rect]
  "Baut den Inspektor des Ablaufs (neu, wenn sich der Plan geändert hat; sonst nur umlegen)."
  (if (not e)
      (inspector-remove c)
      (let [sig (.. e.file "|" e.name "|" (signature (plan-of e)) "|" (tostring (dirty? e)) "|" (tostring e.original))]
        (if (and c.inspector (= sig c.inspector-signature))
            (when (= false (editor-widgets.set-rect c.inspector rect))
              (inspector-remove c)
              (inspector-build f c e rect))
            (do
              (inspector-remove c)
              (set c.inspector-signature sig)
              (set c.inspector (editor-widgets.inspector {:parent (. f.pane-ids :inspector) :rect rect
                                                          :doc e.entry.doc :unit e.name :scheme (scheme-of f e)
                                                          ;; „Original“ zeigt nur an, wie die Zeitleiste.
                                                          :read-only (when e.original
                                                                       (fn [_component _unit] (t :app.model.edit.original_locked)))
                                                          :font (. f.fonts :body) :size (metrics.get :font-body)
                                                          :collapsed (or c.collapsed {}) :area [f.width f.height]
                                                          :on-tool "model-animation-tool"
                                                          :header-tools
                                                          (fn [component _unit]
                                                            (let [item (or (item-of-component component) "")
                                                                  (ekind) (event-parts item)]
                                                              (if (= item "events")
                                                                  [{:id :event-add :symbol "plus" :place :header
                                                                    :hint (t :app.model.edit.event_add)}]
                                                                  ;; Neue Kurve, Schlüssel an der Marke, löschen.
                                                                  (= item "curves")
                                                                  [{:id :curve-add :symbol "plus" :place :header
                                                                    :hint (t :app.model.edit.curve_add)}]
                                                                  (entry-of item)
                                                                  [{:id :curve-select :symbol "chevron-right" :place :header
                                                                    :hint (t :app.model.edit.curve_select)}]
                                                                  (= (curve-parts item) :curve)
                                                                  [{:id :curve-key-add :symbol "plus" :place :header
                                                                    :hint (t :app.model.edit.key_add)}]
                                                                  (= (curve-parts item) :curve-key)
                                                                  [{:id :curve-key-remove :symbol "delete" :place :menu
                                                                    :label (t :app.model.edit.key_remove)}]
                                                                  ;; Schlüssel an der Marke, Schlüssel löschen.
                                                                  (= (offset-parts item) :offset)
                                                                  [{:id :key-add :symbol "plus" :place :header
                                                                    :hint (t :app.model.edit.key_add)}]
                                                                  (= (offset-parts item) :key)
                                                                  [{:id :key-remove :symbol "delete" :place :menu
                                                                    :label (t :app.model.edit.key_remove)}]
                                                                  (= ekind :new)
                                                                  [{:id :event-remove :symbol "delete" :place :menu
                                                                    :label (t :app.model.edit.event_remove)}]
                                                                  [])))})))))))

(fn on-tool [f e id component time]
  (case id
    :event-add (add-event-at f e time)
    :key-add (add-key-at f e time)
    :curve-add (add-curve-at f e time)
    :curve-select (entry-of (or (item-of-component component) ""))
    :curve-key-add (let [(kind name) (curve-parts (or (item-of-component component) ""))]
                     (when (= kind :curve) (add-curve-key-at f e name time)))
    :curve-key-remove (let [(kind name at) (curve-parts (or (item-of-component component) ""))]
                        (when (= kind :curve-key)
                          (run-group f e "curve" [{:do :remove-key :clip e.name :curve name : at}])))
    :key-remove (let [(okind node at) (offset-parts (or (item-of-component component) ""))]
                  (when (= okind :key)
                    (run-group f e "key" [{:do :remove-key :clip e.name : node : at}])))
    :event-remove (let [(ekind name number) (event-parts (or (item-of-component component) ""))]
                    (when (= ekind :new)
                      (run-group f e "event" [{:do :remove-event :clip e.name :event name :at number}])))
    _ nil))

(fn label-keys []
  "Die Sprachschlüssel, die dieses Modul zusammensetzt (für die Prüfung auf fehlende Schlüssel)."
  (icollect [_ m (ipairs MOTIONS)] (.. "app.model.edit.motion_" m)))

{: context : refresh-context : timeline-data : timeline-options : axis-of-engine : engine-of-axis : on-range : on-marker : step
 : set-original : leave : save-companions : inspector-build : inspector-remove : on-tool : dirty? : short-name
 : source-glb : events-of : add-event-at : derive-mirrored : open-data : on-key-move : on-key-delete : add-key-at
 : key-here : curve-data : on-curve-move : on-curve-delete : on-curve-add : on-curve-tangent : on-curve-ease
 : node-of-track : euler-quat : quat-euler : curve-of-track : curve-key-here : curve-names : curve-value-at
 : label-keys}
