;; Regeln je Modell und Material an die Engine: die Setzer set-model-auto-detail, -draw-distance, -derived-maps und die
;; neun Pfadschalter vor dem Laden (set-model-full-materials …). Sie sind kein Teil des Moduls engine: Einstellungen je
;; Modell stehen in <Modell>.model neben der Datei (model_files.fnl), Regeln je Material in der .material
;; (materials.fnl). Diese beiden Schichten, scenes.fnl (Felder lod, draw-distance der Komponente model) und die
;; Prüfungen der Engine rufen die nativen Setzer über dieses Modul; Spiele schreiben die Datei.
;;
;;   (local rules (require :model_rules))
;;   (rules.derived-maps "assets/models/kiste.glb" nil {:strength 3})   ; nil als Material: das Modell
;;   (rules.derived-maps path "Holz" false)   ; false schaltet aus, nil nimmt die eigene Regel zurück
;;
;; Rangfolge: Materialname vor Modell vor globaler Vorgabe; eine Tabelle ist ein vollständiger Satz (fehlende Felder
;; mit der Vorgabe der Engine); Regeln überstehen Weltleeren, Freigeben und Neuladen.
(local c (require :engine_c))

(local derived-off {:normal false :surface false})
(fn derived-maps [model material options]
  "Fehlende PBR-Karten aus der Farbtextur: options vollständiger Satz (normal/surface/wrap true, strength 2,
  blur/highpass 0, invert-height/invert-roughness false, rough-min/max 0.35/0.9, contrast 1, variance 0, metal 0,
  metal-rule :fixed oder :threshold, threshold 0.7, lightmap-relief 0, lightmap-occlusion false); false aus, nil erbt.
  model nil gilt global."
  (let [p (if (= options false) derived-off (or options derived-off))]
    (c.engine_set_derived_maps (or model "") (or material "") (= options nil)
      (not= p.normal false) (not= p.surface false) (not= p.wrap false)
      (= p.invert-height true) (= p.invert-roughness true)
      (or p.blur 0) (or p.highpass 0) (or p.strength 2)
      (or p.rough-min 0.35) (or p.rough-max 0.9) (or p.contrast 1) (or p.variance 0)
      (if (= p.metal-rule :threshold) 1 0) (or p.metal 0) (or p.threshold 0.7)
      (or p.lightmap-relief 0) (= p.lightmap-occlusion true))))

(fn auto-detail [path on tolerance]
  "Automatische Detailstufen wünschen (on) oder verbieten (false); tolerance eigene Schwelle in Bildpunkten (0: die
  allgemeine). Vor dem Laden; die Schwelle gilt sofort."
  (c.engine_model_set_auto_detail path (not= on false) (or tolerance 0)))

;; Je Modell, am geladenen Modell (lädt es sonst).
(fn draw-distance [path distance] (c.engine_model_set_draw_distance path (or distance 0)))

;; Pfadschalter vor dem Laden: nach dem Laden gilt derselbe Wert
;; still, ein anderer wird mit Hinweis abgewiesen.
(fn full-materials [path on] (c.engine_set_model_full_materials path (= on true)))
(fn tangent-handedness [path mode] (c.engine_set_model_tangent_handedness path (if (= mode :interpolated) 1 0)))
(fn skin-weights [path mode] (c.engine_set_model_skin_weights path (if (= mode :raw) 1 0)))
(fn skin-normals [path mode] (c.engine_set_model_skin_normals path (if (= mode :weighted) 1 0)))
(fn keep-nodes [path on] (c.engine_set_model_keep_nodes path (= on true)))
(fn source-normals [path on] (c.engine_set_model_source_normals path (= on true)))
(fn material-uvs [path on] (c.engine_set_model_material_uvs path (= on true)))

;; Ablaufquellen (Animationsbibliotheken) vor dem Laden. sources: Folge {:from Pfad :positions :root|:all} in der
;; Reihenfolge des Vorrangs; eine leere Folge nimmt die Quellen zurück. Die Engine liest jede Quelle je Lauf einmal.
(fn clip-sources [path sources]
  (c.engine_model_clip_sources_clear path)
  (each [_ source (ipairs (or sources []))]
    (when (and source source.from (not= source.from ""))
      (c.engine_model_clip_source path source.from "" (not= source.positions "root")))))

(fn forget-clip-sources [] (c.engine_model_clip_sources_forget_all))

;; Achsen der Zeile root motion= als Bits für die Engine.
(local motion-bits {:none 0 :x 1 :y 2 :z 4 :xz 5 :xyz 7})
;; Art der Tangente eines Wertkurvenschlüssels (clip_edits TANGENT_*); ohne Angabe linear.
(local tangent-bits {"none" 0 "auto" 1 "flat" 2 "free" 3 "broken" 4})

;; Nachbesserungen einer Datei mit Abläufen (<Datei>.clips, clip_text.edits) vor dem Laden; eine leere Folge nimmt
;; sie zurück. Die Engine wendet sie an der Datei an, bevor ihre Abläufe einem Modell zugeordnet werden.
(fn clip-edits [path edits]
  (c.engine_model_clip_edits_clear path)
  (each [_ edit (ipairs (or edits []))]
    (c.engine_model_clip_edit path edit.name (or edit.base edit.name) (= edit.derived true) (= edit.has-trim true)
      (or edit.trim-start 0) (or edit.trim-end -1) (or edit.seam 0) (or edit.speed 1))
    (each [_ event (ipairs (or edit.events []))]
      (c.engine_model_clip_edit_event path edit.name event.name (or event.ordinal 0) (not= event.at nil)
        (or event.at 0) (= event.off true)))
    ;; Wurzel (Achsen als Bits 1 x, 2 y, 4 z) und Tempo des Gehens; ohne die Zeilen kein Aufruf.
    (when edit.root-node
      (c.engine_model_clip_edit_root path edit.name edit.root-node (or (. motion-bits (or edit.motion "none")) 0)
        (= edit.turn "y")))
    (when edit.pace
      (c.engine_model_clip_edit_pace path edit.name edit.pace))
    ;; Spiegeln (Achse x).
    (when edit.mirror
      (c.engine_model_clip_edit_mirror path edit.name 1))
    ;; Versatz je Knoten (offset ohne Zeit, key mit Zeit; Grad und Meter); ohne Zeilen kein Aufruf.
    (each [_ o (ipairs (or edit.offsets []))]
      (let [[rx ry rz] o.rotation
            [px py pz] o.position]
        (c.engine_model_clip_edit_offset path edit.name o.node (not= o.at nil) (or o.at 0) rx ry rz px py pz
          (= o.before true))))
    ;; Schlüssel der Wertkurven (geerbte vor eigenen); ohne Zeilen kein Aufruf. Art der Tangente (ohne
    ;; Angabe 0: linear) und Steigungen je Sekunde; bei frei gilt in für beide Seiten.
    (each [_ k (ipairs (or edit.curves []))]
      (c.engine_model_clip_edit_curve path edit.name k.name k.at k.value (= k.before true) (= k.inherited true)
        (or (. tangent-bits (or k.tangent "none")) 0) (or k.slope k.in 0) (or k.slope k.out 0))))
  ;; Namensregeln der Datei (Zeile mirror-names), Stücke im Wechsel links, rechts durch Tabulator; ohne Zeile
  ;; kein Aufruf (die eingebauten gelten).
  (let [pairs (and edits edits.mirror-names)]
    (when (and pairs (> (length pairs) 0))
      (c.engine_model_clip_mirror_names path
        (table.concat (icollect [_ [a b] (ipairs pairs)] (.. a "\t" b)) "\t")))))

{: derived-maps : auto-detail : draw-distance
 : full-materials : tangent-handedness : skin-weights : skin-normals
 : keep-nodes : source-normals : material-uvs : clip-sources : forget-clip-sources : clip-edits}
