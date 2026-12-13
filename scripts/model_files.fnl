;; Einstellungen je Modell anwenden: <Modell>.model neben der Datei des Modells (Format model_text.fnl). Die Schicht
;; hängt immer an (engine.fnl), wie die Materialdateien: Vor dem ersten Laden eines Modells liest sie seine Datei einmal
;; und gibt die Regeln vor dem Laden an die Engine (Pfadschalter unter import, automatische Detailstufen, Rundung,
;; abgeleitete Karten, Vergrößern); nach dem ersten spawn die Werte am geladenen Modell (Sichtweite, Wind). Ohne Datei
;; geschieht nichts als ein Blick, ob es sie gibt (einmal je Modell): Jedes Bild bleibt bitgleich.
;;
;; Rangfolge: Was eine Szene an der Komponente model nennt (lod, draw-distance), kommt danach und gewinnt; eine
;; Regel der .material eines Teils gewinnt vor der Regel des Modells (Engine: Material vor Modell vor global).
;;
;;   (local model-files (require :model_files))
;;   (model-files.report "assets/models/kiste.glb")      ; {:file … :settings {…}} oder nil ohne Datei
;;   (model-files.apply-live "assets/models/kiste.glb" document)   ; Editor: Stand eines offenen Dokuments anwenden
(local mt (require :model_text))
(local rules (require :model_rules))
(local lookup (require :material_lookup))
(local clip-files (require :clip_files))

(local state (or (rawget _G :__engine-model-files)
                 (let [fresh {:documents {} :before {} :after {} :told {} :told-count 0}]
                   (rawset _G :__engine-model-files fresh)
                   fresh)))
(local TOLD_MOST 20)

(fn tell [text]
  (when (not (. state.told text))
    (tset state.told text true)
    (set state.told-count (+ state.told-count 1))
    (when (<= state.told-count TOLD_MOST)
      (print (.. "Modelldatei: " text)))))

(fn read-all [path]
  (let [file (and path (io.open path "rb"))]
    (when file
      (let [text (file:read "*a")]
        (file:close)
        text))))

(fn document-of [model]
  "Das gelesene Dokument zur Datei eines Modells, oder false (keine Datei, Fehler mit Meldung)."
  (let [raw (mt.settings-path model)
        clean (lookup.project-path raw)]
    (if (not clean)
        ;; Wie die Materialdateien: Ein Pfad außerhalb des Projekts (absolut oder mit ..) liest die Schicht nicht; gibt
        ;; es dort eine Datei, sagt sie es einmal (nicht still).
        (let [file (and raw (io.open raw "rb"))]
          (when file
            (file:close)
            (tell (.. raw ": Pfad im Projekt erwartet (nicht absolut, ohne ..); nicht angewandt")))
          false)
        (let [known (. state.documents clean)]
          (if (not= known nil) known
              (let [text (read-all (state.engine.asset-file clean))
                    (document cause) (if text (mt.read-text text clean) (values false nil))]
                (when (and text (not document)) (tell cause))
                (when document
                  (each [_ problem (ipairs document.problems)] (tell problem)))
                (tset state.documents clean (or document false))
                (or document false)))))))

(fn safely [model action ...]
  (let [(ok cause) (pcall action ...)]
    (when (not ok) (tell (.. model ": " (tostring cause))))))

(fn rule-set [options]
  "Ein Satz der Datei für model_rules: false, sonst die Tabelle (Auswahlen sind Wörter wie :threshold)."
  options)

(fn apply-import [model given]
  (let [v given]
    (when (not= v.full-materials nil) (rules.full-materials model v.full-materials))
    (when v.tangents (rules.tangent-handedness model v.tangents))
    (when v.skin-weights (rules.skin-weights model v.skin-weights))
    (when v.skin-normals (rules.skin-normals model v.skin-normals))
    (when (not= v.keep-nodes nil) (rules.keep-nodes model v.keep-nodes))
    (when (not= v.source-normals nil) (rules.source-normals model v.source-normals))
    (when (not= v.material-uvs nil) (rules.material-uvs model v.material-uvs))))

(fn apply-before [model document]
  "Was vor dem Laden gilt, in fester Folge."
  (let [s (mt.settings document)]
    (when s.import (apply-import model s.import))
    (when (and s.detail (not= s.detail.auto nil))
      (rules.auto-detail model s.detail.auto s.detail.tolerance))
    (when (not= s.derived nil) (rules.derived-maps model nil (rule-set s.derived)))
    ;; Ablaufquellen; ohne Zeile clips nimmt der leere Satz alte Quellen zurück.
    (rules.clip-sources model (or s.clips []))))

(fn apply-after [model document]
  "Was am geladenen Modell gilt."
  (let [s (mt.settings document)]
    (when (and s.detail (not= s.detail.draw-distance nil)) (rules.draw-distance model s.detail.draw-distance))))

(fn register-clips [model sources]
  "Nachbesserungen (<Datei>.clips) der glb des Modells und jeder Ablaufquelle vor dem Laden melden."
  (safely model clip-files.register model)
  (each [_ source (ipairs (or sources []))]
    (when source.from (safely model clip-files.register source.from))))

(fn before-load [model]
  (when (not (. state.before model))
    (tset state.before model true)
    (let [document (document-of model)]
      (if document
          (safely model apply-before model document)
          ;; Ohne Datei gibt es keine Quellen; eine entfernte .model nimmt ihre zurück.
          (safely model rules.clip-sources model []))
      (register-clips model (and document (. (mt.settings document) :clips))))))

(fn after-load [model]
  (when (and (not (. state.after model)) (state.engine.model-valid? model))
    (tset state.after model true)
    (let [document (document-of model)]
      (when document (safely model apply-after model document)))))

(fn load-time [settings]
  "Was erst beim Laden wirkt (import, automatische Detailstufen, Ablaufquellen), als Text zum Vergleich."
  (let [parts []]
    (each [_ section (ipairs [:import :detail])]
      (let [given (or (and settings (. settings section)) nil)]
        (each [_ field (ipairs (. mt.by-name section :fields))]
          (when (or (= section :import) (= field.name "auto") (= field.name "tolerance"))
            (table.insert parts (tostring (when given (. given field.name))))))))
    (each [_ source (ipairs (or (and settings settings.clips) []))]
      (table.insert parts (.. "clips:" source.from ":" (or source.positions "root"))))
    (table.concat parts " ")))

(fn apply-live [model document]
  "Editor: den Stand eines (offenen) Dokuments an einem Modell anwenden, auch was fehlt (nil erbt, 0 hebt auf). Regeln
  vor dem Laden (import, automatische Detailstufen) gelten erst beim nächsten Laden; liefert true, wenn eine davon
  vom gelesenen Stand der Datei abweicht."
  (let [s (mt.settings document)
        old (document-of model)]
    (safely model rules.derived-maps model nil (if (= s.derived nil) nil (rule-set s.derived)))
    (safely model rules.clip-sources model (or s.clips []))
    (register-clips model s.clips)
    (when (state.engine.model-valid? model)
      (safely model rules.draw-distance model (or (and s.detail s.detail.draw-distance) 0)))
    (not= (load-time (and old (mt.settings old))) (load-time s))))

(fn forget [model]
  "Vergisst den gelesenen Stand der Datei eines Modells (Editor nach dem Speichern, F6): das nächste Laden liest neu."
  (let [clean (lookup.project-path (mt.settings-path model))]
    (when clean (tset state.documents clean nil)))
  (tset state.before model nil)
  (tset state.after model nil))

(fn detail-wish [model]
  "Was die Datei des Modells zu automatischen Detailstufen sagt (true, false) oder nil ohne Angabe."
  (let [document (document-of model)
        s (when document (mt.settings document))]
    (when (and s s.detail) s.detail.auto)))

(fn report [model]
  "Die Datei eines Modells und was sie sagt, oder nil ohne Datei."
  (let [document (document-of model)]
    (when document {:file (mt.settings-path model) :settings (mt.settings document)})))

(fn users-of [glb]
  "Die gemerkten Modellpfade, deren Abläufe aus der Datei glb kommen (die glb selbst oder eine Zeile clips ihrer
  .model), sortiert. Der Editor baut sie nach dem Speichern einer <glb>.clips neu, wenn sie geladen sind."
  (let [wanted (lookup.project-path (or (and (= (type glb) :string) (glb:match "^(.-)#")) glb))
        out []]
    (when wanted
      (each [model (pairs state.before)]
        (let [own (lookup.project-path (or (model:match "^(.-)#") model))
              document (document-of model)
              sources (or (and document (. (mt.settings document) :clips)) [])]
          (when (or (= own wanted)
                    (accumulate [hit false _ source (ipairs sources) &until hit]
                      (= (lookup.project-path source.from) wanted)))
            (table.insert out model)))))
    (table.sort out)
    out))

;;; Einhängen (wie materials.fnl)

(fn pack-results [...] (doto [...] (tset :n (select :# ...))))

(fn wrap-load [exports name after?]
  (let [original (. exports name)]
    (tset exports name
          (fn [path ...]
            (when (= (type path) :string) (before-load path))
            (let [results (pack-results (original path ...))]
              (when (and after? (= (type path) :string)) (after-load path))
              (unpack results 1 results.n))))))

;; Was außer spawn, preload, scatter-layer und set-model ein Modell nach seinem Pfad laden kann (model_number in der
;; Engine): jede Funktion model-… und set-model-… und die hier genannten.
(local LOADERS [:hold-model :edit-mesh :set-node-billboard :decal-model-entity])
;; Erzeugen ein Modell unter einem Namen, keine Datei: Eine Begleitdatei gibt es dafür nicht. entity-blends fragt
;; nur die Teilzahl des Modells, das die Entity schon trägt, und lädt nichts.
(local SKIPPED [:mesh :far-finish :text-model :entity-blends])

(fn loader? [name]
  (or (not= nil (name:find "^model%-")) (not= nil (name:find "^set%-model%-"))
      (accumulate [found false _ other (ipairs LOADERS) &until found] (= other name))))

(fn wrap-queries [exports]
  "Vor jedem Aufruf, der ein Modell als erstes laden kann, gelten die Regeln vor dem Laden, einmal je Pfad; ein zweiter
  Aufruf kostet nur eine Suche in einer Tabelle."
  (let [names (icollect [name value (pairs exports)]
                (when (and (= (type value) :function) (loader? name)) name))]
    (table.sort names)
    (each [_ name (ipairs names)]
      (let [original (. exports name)]
        (tset exports name (fn [path ...]
                             (when (= (type path) :string) (before-load path))
                             (original path ...)))))))

(fn forget-all []
  "Weltleeren und Projektwechsel (Editor): Was über Dateien gemerkt ist, gilt nicht mehr (eine im Projekt A
  fehlende kiste.model verdeckte sonst die in Projekt B). Die Regeln der Engine bleiben, wie sie sind; die
  Quellenliste je Modell geht ebenfalls, gelesene Gerüste bleiben im Vorrat."
  (each [key (pairs state.documents)] (tset state.documents key nil))
  (each [key (pairs state.before)] (tset state.before key nil))
  (each [key (pairs state.after)] (tset state.after key nil))
  (rules.forget-clip-sources)
  (clip-files.forget-all))

(fn install [exports]
  (set state.engine exports)
  (clip-files.install exports)
  (when exports.on-clear (exports.on-clear :model-files forget-all))
  (wrap-queries exports)
  (wrap-load exports :spawn true)
  (wrap-load exports :preload false)
  (wrap-load exports :scatter-layer true)
  (let [set-model exports.set-model]
    (set exports.set-model (fn [entity path ...]
                             (when (= (type path) :string) (before-load path))
                             (let [result (set-model entity path ...)]
                               (when (= (type path) :string) (after-load path))
                               result))))
  (let [release exports.release-unused-models]
    (set exports.release-unused-models
         (fn [...]
           (let [count (release ...)]
             (when (> count 0)
               (each [model (pairs state.after)]
                 (when (not (exports.model-valid? model)) (tset state.after model nil))))
             count))))
  exports)

{: install : report : apply-live : forget : forget-all : before-load : after-load : detail-wish : users-of}
