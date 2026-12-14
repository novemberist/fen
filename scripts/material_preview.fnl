;; Ein Material auf ein fremdes Modell legen, für Vorschau und Kleinbilder: dieselben Setzer und derselbe
;; übersetzte Graph wie im Spiel und im Materialreiter, aber ohne Dokument und ohne Editorzustand. Die Bühne des
;; Materialreiters (editor_material.fnl) macht dasselbe für das offene Material; hier
;; steht der Weg für Materialdateien, die niemand geöffnet hat (der Browser zeigt sie alle).
;;
;;   (local preview (require :material_preview))
;;   (local holder {: program-key nil})
;;   (preview.apply engine "assets/editor/models/preview_sphere.glb" document holder name read link true)
;;   (preview.release engine "assets/editor/models/preview_sphere.glb" holder)
;;
;; Die Reihenfolge ist die des Spiels: Regeln vor dem Laden über die Setzer (der Graph über die Materialregel),
;; danach die Werte am Teil. Ein geladenes Modell nimmt die Regel erst mit rebuild-model an; ohne
;; Programm bleibt es bei den Werten, die auch im Spiel sofort wirken. Die Eigenschaften (Mischart, Beleuchtung,
;; Umgebung, Texturen, Oberfläche) kommen aus `materials.fnl` — derselbe Anwender wie im Spiel, kein zweiter.
;;
;; Der Zustand je Teil ist (Modell, Materialname): Jeder Name hat seinen eigenen Halter mit Programmstand und
;; Karten. Ein Neuaufbau des Modells stellt danach **alle** hier angewandten Teile wieder her, nicht nur den
;; gerade bearbeiteten.
(local mg (require :material_graph))
(local groups (require :material_groups))
(local mt (require :material_text))
(local graph-apply (require :material_apply))
(local materials (require :materials))
(local chain-lib (require :material_chain))

;; parts[modell][name] = {:name :document :compiled :holder}; über F5 hinweg wie der Programmspeicher.
(local parts (or (rawget _G :__engine-material-preview-parts)
                 (let [fresh {}] (rawset _G :__engine-material-preview-parts fresh) fresh)))
;; Ein leeres Material: Es nimmt über die Setzer mit reset den Vorschaustand zurück (Material ohne Oberfläche).
(local EMPTY (values (mt.read-text "material 1")))

(fn holder-for [model name]
  "Der Halter eines Teils: Programmstand und Karten, getrennt je Modell und Materialnamen."
  (let [by-model (or (. parts model) (let [fresh {}] (tset parts model fresh) fresh))
        key (tostring name)
        entry (. by-model key)]
    (if entry entry
        (let [fresh {:name name :document nil :compiled nil :holder {:program-key nil}}]
          (tset by-model key fresh)
          fresh))))

(fn remember [model name document compiled holder link foreign]
  (let [entry (holder-for model name)]
    (set entry.link link)
    (set entry.foreign foreign)
    (set entry.name name)
    (set entry.document document)
    (set entry.compiled compiled)
    (set entry.holder holder)
    entry))

(fn apply-values [engine model entry]
  "Die Werte eines Teils, ohne Regel und ohne Neuaufbau (für den Stand nach einem Neuaufbau). Ohne
  angeschlossene Oberfläche (`output surface=false`) wirkt die Datei nicht: Dann nimmt ein leeres Dokument den
  Vorschaustand zurück, und das Modell zeigt wieder die glb (bzw. die Vorgaben der Engine)."
  (when (and entry entry.document)
    (let [off (mt.output-off? entry.document)
          document (if off EMPTY entry.document)
          compiled (and (not off) entry.compiled)
          holder entry.holder
          ;; An einem fremden Körper gelten Mischart, Schwelle und Alpha-Faktor des glb-Glieds des Materials.
          link (and entry.foreign entry.link)]
      (materials.apply-properties engine model entry.name document true link)
      ;; Kein Satz; Bildknoten sind Programmkarten oder Teilkarten der Regel.
      (when compiled (graph-apply.clocks engine compiled))
      (materials.apply-surface engine model entry.name document compiled true nil nil link))))

(fn set-rules [engine model name rules kinds]
  "Setzt die in kinds genannten Regeln eines Teils (rules {:compiled :maps :sided :blend}; nil nimmt sie zurück) und
  liefert die Kennung des Programms, dazu true, wenn eines verlangt war und der Vorrat keines gab. Sie gelten erst nach
  dem Neuaufbau."
  (let [rules (or rules {})
        program (and kinds.program rules.compiled (graph-apply.program-rule engine model name rules.compiled))]
    (when (and kinds.program (not program)) (engine.set-model-material-program model name nil))
    (when kinds.maps (engine.set-model-maps model name rules.maps))
    (when kinds.sided (engine.set-model-two-sided model name rules.sided))
    (when kinds.blend (engine.set-model-blend-rule model name rules.blend))
    (values program (and kinds.program rules.compiled rules.compiled.program (not program) true))))

(fn prepare [engine model document holder name read link foreign]
  "Übersetzt eine gelesene Materialdatei für einen Teil und liefert den Auftrag für apply-all, ohne etwas zu setzen:
  changed, set (Regeln setzen), accept (nach dem Neuaufbau; erst hier gehört dem Halter der neue Stand) und back (Regeln
  zurück auf den gebauten Stand, holder.built). Argumente wie apply."
  (let [;; Ohne Feld gilt die Mischart des glb-Glieds (material_chain.mixing), sonst deckend; Tiefenausblenden
        ;; und der Alpha-Eingang hängen daran.
        compiled (groups.compile document (or read (materials.group-reader))
                                 {:blend (. (chain-lib.mixing document link) :blend)})
        signature (mg.signature {:program compiled.program :maps compiled.maps})
        key (graph-apply.program-key compiled)
        off (mt.output-off? document)
        ;; Oberfläche getrennt: Eine zuvor gesetzte Regel fällt am geladenen Modell erst mit dem Neuaufbau.
        program-gone (and off holder.program-key)
        program-changed (and (not off) (not= signature holder.program-signature))
        ;; Karten und Zweiseitig sind Regeln vor dem Laden; nil nimmt sie zurück (dann gilt die glb). Der
        ;; Halter merkt, was gesetzt ist; die Regel bleibt in der Engine auch über das Entfernen des Modells hinaus.
        maps (when (not off) (materials.map-set document compiled))
        maps-key (and maps (mg.signature maps))
        sided (when (not off) (materials.two-sided-of document))
        ;; Tiefenausblenden verlangt die Mischart schon beim Laden; die Datei setzt sie sonst erst
        ;; danach. Regel vor dem Neuaufbau, nil nimmt sie zurück.
        blend (when (not off) compiled.blend-rule)
        rules {:compiled (when (not off) compiled) : maps : sided : blend}
        kinds {:program (or program-gone program-changed) :maps (not= maps-key holder.maps-key)
               :sided (not= sided holder.two-sided) :blend (not= blend holder.blend-rule)}
        job {: name : document : compiled : holder : link : foreign
             :changed (or kinds.program kinds.maps kinds.sided kinds.blend)}]
    (var program nil)
    (set job.set (fn []
                  (let [(id missing) (set-rules engine model name rules kinds)]
                    (set program id)
                    missing)))
    (set job.accept
         (fn []
           (let [previous holder.program-key]
             (when program-changed (set holder.program program))
             (set holder.two-sided sided)
             (set holder.maps-key maps-key)
             (set holder.blend-rule blend)
             (set holder.program-signature (when (not program-gone) signature))
             (set holder.built rules)
             (when kinds.program
               (set holder.program-key (when (not program-gone) key))
               (when (and previous (not= previous holder.program-key))
                 (graph-apply.release engine model name previous))))))
    (set job.back
         (fn []
           (set-rules engine model name holder.built kinds)
           (when (and program-changed key (not= key holder.program-key))
             (graph-apply.release engine model name key))))
    job))

(fn attempt [engine model jobs]
  "Regeln aller Aufträge setzen und das Modell einmal bauen. Scheitert der Bau, gehen alle zurück (Muster: renew
  in materials.fnl). Ein noch nicht geladenes Modell übernimmt die Regeln beim Laden. Bekommt einer von mehreren Aufträgen
  kein Programm, wird nicht gebaut und alle gehen zurück; der zweite Wert ist dann true."
  (engine.set-model-rules-live model true)
  (let [several (> (length jobs) 1)
        missing (accumulate [found false _ job (ipairs jobs)] (or (job.set) found))
        short (and several missing)
        built (and (not short) (or (engine.rebuild-model model) (not (engine.model-valid? model))))]
    (if built
        (each [_ job (ipairs jobs)] (set job.applied true) (job.accept))
        (do
          (engine.set-model-rules-live model true)
          (each [_ job (ipairs jobs)] (job.back))
          (engine.set-model-rules-live model false)))
    (values built short)))

(fn build [engine model jobs]
  "Ein Neuaufbau für alle geänderten Aufträge; ohne Änderung keiner. Scheitert er, bleibt das ganze Modell beim gebauten
  Stand (kein Weg je Teil). Nur wenn der Vorrat nicht alle Programme zugleich hergibt, bauen die Aufträge nacheinander (jeder
  gibt sein altes Programm frei), bis ein Neuaufbau scheitert. Liefert, ob gebaut wurde; job.applied sagt, welcher Auftrag
  gilt."
  (let [changed (icollect [_ job (ipairs jobs)]
                  (do (set job.applied (not job.changed))
                      (when job.changed job)))]
    (if (= (length changed) 0) false
        (let [(built short) (attempt engine model changed)]
          (if (not short) built
              (do
                (var any false)
                (var going true)
                (each [_ job (ipairs changed) &until (not going)]
                  (let [done (attempt engine model [job])]
                    (if done (set any true) (set going false))))
                any))))))

(fn apply-all [engine model jobs own]
  "Alle Aufträge (prepare) an ein Modell, mit einem Neuaufbau (Ausnahme: build); danach die Werte: nach einem Neuaufbau aller
  hier angewandten Teile (er verwirft sie), sonst die der Aufträge. own (Materialreiter am Modell selbst): ein Auftrag
  {:name :changed :set :accept :back}, der mitgebaut wird und seine Werte selbst setzt."
  (let [built (build engine model (if own [own (table.unpack jobs)] jobs))]
    (each [_ job (ipairs jobs)]
      (when job.applied
        (let [entry (remember model job.name job.document job.compiled job.holder job.link job.foreign)]
          (when (not built) (apply-values engine model entry)))))
    (when built
      (each [key entry (pairs (or (. parts model) {}))]
        (when (not (and own (= key (tostring own.name))))
          (apply-values engine model entry))))
    built))

(fn apply [engine model document holder name read link foreign]
  "Regel, Programm und Werte einer gelesenen Materialdatei an das Modell. holder merkt den Programmstand dieses
  Teils; dieselbe Fassung wird nicht neu gesetzt. Ein neuer Programmstand, andere Karten (`maps`)
  oder ein anderes Zweiseitig setzen erst alle Regeln und bauen das Modell dann **einmal** um (nicht je
  Art ein Neuaufbau); danach folgen die Werte aller anderen hier angewandten Teile. read ist der Leser der
  Knotengruppen (der Editor gibt die offene Fassung vor der Platte), Vorgabe der des Spiels. link: das
  glb-Glied des Materials (materials.link-of am Modell, an dem die Datei liegt; nil ohne), nicht das des Körpers;
  foreign: model ist ein fremder Körper (Kugel, Würfel, Tafel, Kleinbild), dann setzt das Anwenden auch Mischart,
  Schwelle und Alpha-Faktor des Glieds. Mehrere Teile mit einem Neuaufbau: prepare und apply-all."
  (let [job (prepare engine model document holder name read link foreign)]
    (apply-all engine model [job])
    job.compiled))

(fn release [engine model holder name]
  "Gibt das Programm dieses Besitzers frei (vor dem Entfernen des Vorschaumodells)."
  (when (and holder holder.built)
    (engine.set-model-rules-live model true)
    (when holder.program-key
      (graph-apply.drop-maps engine model name holder.built.compiled nil)
      (engine.set-model-material-program model name nil))
    (when holder.maps-key (engine.set-model-maps model name nil))
    (when (not= holder.two-sided nil) (engine.set-model-two-sided model name nil))
    (when holder.blend-rule (engine.set-model-blend-rule model name nil))
    (engine.set-model-rules-live model false))
  (when (and holder holder.program-key)
    (graph-apply.release engine model name holder.program-key)
    (set holder.program-key nil))
  (when holder
    (set holder.maps-key nil)
    (set holder.two-sided nil)
    (set holder.blend-rule nil)
    (set holder.program nil)
    (set holder.built nil)
    (set holder.program-signature nil))
  (let [by-model (and model (. parts model))]
    (when by-model (tset by-model (tostring name) nil)))
  true)

{: apply : prepare : apply-all : build : set-rules : release : apply-values}
