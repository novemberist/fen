;; Werkzeugschicht der Widgets über ui. Sie baut Widgets aus einem Schema mit stabilen Kennungen je Teil und
;; führt über ui_roots die Wurzelliste (mehrere Wurzeln mit Textfeldern, Menüs und Popups je Schritt). Bedient wird
;; alles mit einem Aufruf je Schritt, ui.step; Rückrufe sind Namen, die Funktionen kommen aus dem aktuellen Skript (F5).
;;
;;   (local widgets (require :ui_widgets))
;;   (local ui (require :ui))
;;   (let [(root ids routes) (ui.build [:free {:owner :window :layer 4}])]
;;     (widgets.add-root :main root routes)
;;     (set engine.state.ui root))
;;   (let [probe (widgets.build :probe {:label "Hallo"} {:parent root})]
;;     (widgets.set-part-text probe :label "Welt"))
;;   ;; je Schritt, einmal: (ui.step callbacks)
;;
;; Die Wurzelliste und die gebauten Widgets liegen in engine.state (F5); dieses Modul hält nichts Lebendes selbst.
(local engine (require :engine))
(local ui (require :ui))
(local roots (require :ui_roots))
(local schema (require :ui_widgets_schema))

(fn store []
  (roots.store))

(fn set-watch [name handler]
  "Meldet einen Wächter für Einträge dieser Art an (etwa :popup); ui.step ruft ihn je Wurzel."
  (roots.set-watch name handler))

(fn set-watch-after [name handler]
  "Meldet einen Nachläufer für Einträge dieser Art an: Er läuft nach der Weiterleitung derselben Wurzel, also nach
  ui_text.step und den Rückrufen (etwa für den Platzhalter eines Suchfelds im selben Schritt)."
  (roots.set-watch-after name handler))

(fn add-root [name root routes options]
  "Nimmt eine Wurzel in die Wurzelliste. options: :watch (Name eines Wächters) und :watches (Liste mehrerer Wächter;
  beide Formen dürfen nebeneinander stehen), :fill (true: die Wurzel füllt die Fläche der Oberfläche und folgt ihr bei
  Größenänderungen). ui.step leitet je Wurzel einmal je Schritt weiter; eine tote Wurzel fällt aus der Liste."
  (roots.add-root name root routes options))

(fn root-of [name]
  "Eintrag der Wurzelliste oder nil."
  (roots.root-of name))

(fn entry-of-root [root]
  "Eintrag der Wurzelliste zu einer Wurzelkennung oder nil."
  (roots.entry-of-root root))

(fn add-watch [name watch-name]
  "Ergänzt einen weiteren Wächter an einer Wurzel der Liste (etwa :menu-bar neben :basic). Liefert den Eintrag oder
  nil; derselbe Wächter steht höchstens einmal daran (:watch zählt mit)."
  (roots.add-watch name watch-name))

(fn ensure-root [name root routes options]
  "Nimmt die Wurzel auf, falls sie noch nicht in der Liste steht; sonst ergänzt sie die genannten Wächter. So können
  mehrere Widgetarten (Grundelemente, Menüs, Popups) dieselbe Wurzel bedienen."
  (roots.ensure-root name root routes options))

(fn remove-root [name]
  "Nimmt eine Wurzel aus der Liste (die Elemente bleiben, bis der Aufrufer sie entfernt). Liefert den Eintrag oder nil."
  (roots.remove-root name))

(fn next-prefix []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "widget-" state.counter)))

(fn build [name props options]
  "Baut ein Widget nach seinem Schema unter options.parent (vor options.before) und liefert die Instanz mit den
  Kennungen ihrer Teile. options: :parent :before :prefix :ids :routes :handles :unit-scale.
  Die Instanz liegt in engine.state (F5); ihre :state-Tabelle ist der Zustand des Widgets."
  (let [spec (assert (schema.lookup name) (.. "ui_widgets: unbekanntes Widget: " (tostring name)))
        opts (or options {})
        prefix (or opts.prefix (next-prefix))
        ids (or opts.ids {})
        routes (or opts.routes {:shortcuts {} :edits {}})
        neighbors []
        description (schema.plan spec props prefix)
        root (ui.build-under description {:parent opts.parent :before opts.before :ids ids :routes routes
                                           :neighbors neighbors :handles opts.handles
                                           :unit-scale opts.unit-scale})
        parts {}]
    (each [_ entry (ipairs spec.parts)]
      (let [part (. entry 1)]
        (tset parts part (. ids (.. prefix "." (tostring part))))))
    (let [(ok problem) (pcall ui.finish-focus neighbors ids)]
      (when (not ok)
        (engine.remove-element root)
        (error problem 0)))
    (let [instance {:schema spec :name name :prefix prefix :root root :parts parts :routes routes
                    :state (schema.state spec) :props (schema.properties spec props) :ids ids}]
      (tset (. (store) :instances) prefix instance)
      instance)))

(fn part [instance name]
  "Kennung eines Teils des Widgets oder nil."
  (. instance.parts name))

(fn set-part-text [instance name text]
  "Setzt den Text eines Textteils."
  (let [id (assert (. instance.parts name) (.. "ui_widgets: kein Teil " (tostring name)))]
    (engine.set-element-text id text)))

(fn remove [instance]
  "Entfernt das Widget mit seinem Teilbaum und aus dem Bestand."
  (when (engine.element? instance.root) (engine.remove-element instance.root))
  (tset (. (store) :instances) instance.prefix nil))

(fn instance-of [prefix]
  "Gebautes Widget nach seinem Präfix oder nil."
  (. (. (store) :instances) prefix))

{:add-root add-root :add-watch add-watch :ensure-root ensure-root :entry-of-root entry-of-root
 :root-of root-of :remove-root remove-root :build build :part part
 :set-part-text set-part-text :remove remove :instance-of instance-of :set-watch set-watch
 :set-watch-after set-watch-after :store store}
