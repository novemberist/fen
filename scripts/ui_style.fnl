;; Stilangaben eines Elements prüfen und beim Aufbau setzen. Die Rolle ist ein Name aus dem Thema (ui_theme.fnl);
;; die Werte je Zustand stehen im nativen Stilvorrat (src/scene/ui_style_data.f90). Ohne Rolle ändert sich nichts.
(local engine (require :engine))

(local units {:canvas 0 :dp 1 :pixels 2})
(local known {:style true :selected true :units true})

(fn role-name [style]
  (if (= (type style) :string) style (= (type style) :number) (tostring style) nil))

(fn validate [props]
  (when (not= props.style nil)
    (assert (role-name props.style) "ui: style braucht einen Namen")
    (assert (or (= (type props.style) :string) (= (type props.style) :keyword))
            "ui: style braucht einen Namen"))
  (when (not= props.selected nil)
    (assert (= (type props.selected) :boolean) "ui: selected braucht einen Wahrheitswert"))
  (when (not= props.units nil)
    (assert (. units props.units) "ui: units muss canvas, dp oder pixels sein")))

;; Vor den übrigen Eigenschaften aufrufen: Innenabstand, Schrift und Größe des Stils sind Vorgaben, die ausdrückliche
;; Angaben danach überschreiben.
(fn apply [id p root?]
  (when p.units
    (assert root? "ui: units gehört nur an die Wurzel")
    (engine.set-ui-units p.units))
  (when p.style
    (let [role (engine.style-role (role-name p.style))]
      (assert (> role 0) "ui: keine Stilrolle mehr frei")
      (engine.set-element-style id role)))
  (when (not= p.selected nil)
    (engine.set-element-selected id p.selected)))

{: known : validate : apply}
