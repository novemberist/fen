;; Oberflächen aus Textdateien in den nativen Elementspeicher: bauen und nach #name neuladen.
;;
;;   (local source (require :ui_source))
;;   (let [(root ids routes document cause) (source.build-file "assets/ui/example.ui")]
;;     (if root
;;         (do (set engine.state.root root) (set engine.state.ids ids) ...)
;;         (print cause)))
;;   ;; Datei geändert:
;;   (let [(fresh cause) (source.renew-file document)]
;;     (when fresh (set engine.state.root fresh.native.root)))
;;
;; Der Bau geht über ui.build: Dieselbe Beschreibung ergibt denselben Baum wie aus Fennel-Daten. Beim Neuladen
;; vergleicht source.signature die Teilbäume; ein geänderter benannter Teilbaum wird als Ganzes ersetzt (neue Kennungen
;; im Teilbaum, alte weg), unveränderte Geschwister behalten ihre Kennungen und damit Fokus, Bildlauf und Textzustand.
;; Strukturänderungen ersetzen den nächsten benannten Vorfahren; ändert sich die Wurzel selbst, wird der ganze Baum
;; neu gebaut. Läuft nur mit Engine. Format und Beschreibung: ui_source_text.fnl.
(local engine (require :engine))
(local ui (require :ui))
(local source (require :ui_source_text))

;;; Dateien lesen

(fn read-asset [path]
  "Eine Datei des Projekts lesen (Pfade wie import in Szenendateien)."
  (let [resolved (engine.asset-file path)]
    (if (not resolved) (values nil (.. path ": lässt sich nicht öffnen"))
        (source.default-read resolved))))

(fn read-options [options]
  (let [given (or options {})
        merged {}]
    (each [key value (pairs given)] (tset merged key value))
    (when (not merged.read-file) (set merged.read-file read-asset))
    merged))

;;; Bauen

(fn attach-document [document handles]
  "Setzt element.handle für jedes Quellelement aus der expandierten Beschreibung → Kennung. Auch die eingerückten
  Zeilen einer Widgetzeile liegen im expandierten Baum und bekommen so ihre Kennung."
  (each [_ element (ipairs document.elements)]
    (let [handle (and element.expanded (. handles element.expanded))]
      (when (not handle) (error "ui_source: keine Kennung für ein Element" 0))
      (set element.handle handle))))

(fn attach-subtree [element handles]
  "Wie attach-document für einen ersetzten Teilbaum."
  (let [handle (and element.expanded (. handles element.expanded))]
    (when (not handle) (error "ui_source: keine Kennung für ein Element" 0))
    (set element.handle handle))
  (each [_ child (ipairs element.children)] (attach-subtree child handles)))

(fn build-document [document]
  "Baut die Beschreibung des Dokuments; nil und der Grund, wenn ui ablehnt. Widgetzeilen werden vor ui.build
  expandiert; der Text der Datei bleibt die Widgetzeile."
  (let [handles {}
        (ok-expanded expanded) (pcall source.expand-document document)]
    (if (not ok-expanded)
        (values nil (or (and (= (type expanded) :table) expanded.ui-error)
                        (.. document.name ": " (tostring expanded))))
        (let [(ok root ids routes) (pcall ui.build expanded handles)]
          (if (not ok)
              (values nil (.. document.name ": " (tostring root)))
              (do
                (attach-document document handles)
                (set document.native {:root root :ids ids :routes routes})
                (values root ids routes document)))))))

(fn build-file [path options]
  "Liest eine .ui-Datei und baut sie. Liefert root, ids, routes, document oder nil und die Ursache."
  (let [settings (read-options options)
        (document cause) (source.read-file path settings)]
    (if (not document)
        (values nil cause)
        (let [(root a b built) (build-document document)]
          (if root
              (do (set built.options settings) (values root a b built))
              (values nil a))))))

(fn build [text name options]
  "Wie build-file für Text (name steht in Meldungen und als Ausgangspunkt für include-Pfade)."
  (let [settings (read-options options)
        (document cause) (source.read text name settings)]
    (if (not document)
        (values nil cause)
        (let [(root a b built) (build-document document)]
          (if root
              (do (set built.options settings) (values root a b built))
              (values nil a))))))

(fn remove [document]
  "Nimmt den gebauten Baum heraus (etwa für Prüfungen und zum Aufräumen)."
  (when (and document document.native)
    (engine.remove-element document.native.root)
    (set document.native nil))
  true)

;;; Neuladen nach #name

(fn copy-table [source-table]
  (let [copy {}]
    (each [key value (pairs source-table)] (tset copy key value))
    copy))

(fn copy-routes [routes]
  (let [copy {}]
    (each [key value (pairs routes)]
      (when (not (or (= key :shortcuts) (= key :edits))) (tset copy key value)))
    (tset copy :shortcuts (copy-table routes.shortcuts))
    (tset copy :edits (copy-table routes.edits))
    copy))

(fn copy-handles [old new]
  "Übernimmt die Kennungen eines unveränderten Teilbaums."
  (set new.handle old.handle)
  (for [index 1 (length old.children)]
    (copy-handles (. old.children index) (. new.children index))))

(fn own-signature [element]
  "Die Schreibweise eines Elements ohne Kinder; ändert sich die Art oder eine Eigenschaft, ist sie anders."
  (source.write-description [element.kind element.props]))

(fn children-match? [old new]
  "Ob zwei Kinderlisten Stelle für Stelle denselben Namen (oder beide keinen) tragen."
  (if (not= (length old) (length new)) false
      (let [good [true]]
        (for [index 1 (length old) &until (not (. good 1))]
          (let [left (. old index)
                right (. new index)]
            (when (not (or (and left.name right.name (= left.name right.name))
                           (and (not left.name) (not right.name))))
              (set (. good 1) false))))
        (. good 1))))

(fn forget-names [element ids routes]
  "Vergisst die Namen und Rückrufe eines ersetzten Teilbaums in den Kopien."
  (when element.name (tset ids element.name nil))
  (when element.handle
    (tset routes.shortcuts element.handle nil)
    (tset routes.edits element.handle nil))
  (each [_ child (ipairs element.children)] (forget-names child ids routes)))

(fn forget-expanded [tree ids routes]
  "Vergisst die Kennungen eines expandierten (alten) Teilbaums in den Kopien; Widgetteile haben keine Quellnamen."
  (when tree
    (let [id (. tree 2 :id)]
      (when id
        (tset ids id nil)
        (tset routes id nil)
        (tset routes.edits id nil)))
    (for [index 3 (length tree)] (forget-expanded (. tree index) ids routes))))

(fn replace-subtree [old new parent context]
  "Baut new vor old unter parent; die alte Kennung fällt erst nach Erfolg aller Bauten weg. Eine Widgetzeile wird als
  Ganzes expandiert und gebaut."
  (forget-names old context.ids context.routes)
  (forget-expanded old.expanded context.ids context.routes)
  (let [root (ui.build-under (source.expand (source.element-description new))
                              {:parent parent :before old.handle :ids context.ids :routes context.routes
                               :neighbors context.neighbors :handles context.handles
                               :unit-scale context.unit-scale})]
    (table.insert context.created root)
    (attach-subtree new context.handles)
    (table.insert context.replaced old)
    root))

(fn renew-children [old new parent context]
  "Vergleicht die Kinder zweier Elemente; ersetzt geänderte Teilbäume. Eine Widgetzeile wird als Ganzes ersetzt, auch
  wenn nur eine eingerückte Zeile darin wechselt; ihre Teile haben keine eigenen Quellzeilen, an denen ein kleinerer
  Ersatz hinge."
  (each [index old-child (ipairs old.children)]
    (let [new-child (. new.children index)]
      (if (= (source.signature old-child) (source.signature new-child))
          (copy-handles old-child new-child)
          (if (or old-child.widget new-child.widget)
              (replace-subtree old-child new-child parent context)
              (if (and (= (own-signature old-child) (own-signature new-child))
                       (children-match? old-child.children new-child.children))
                  ;; Nur Nachfahren geändert: Das Element behält seine Kennung, der kleinste geänderte Teilbaum wird ersetzt.
                  (do
                    (set new-child.handle old-child.handle)
                    (renew-children old-child new-child old-child.handle context))
                  (replace-subtree old-child new-child parent context)))))))

(fn full-rebuild [document]
  (let [(ok root ids routes) (pcall build-document document)]
    (if (and ok root)
        (do
          (when (and document.old-root (engine.element? document.old-root))
            (engine.remove-element document.old-root))
          (values document (length document.elements)))
        (values nil (if ok (.. document.name ": " (tostring ids))
                        (.. document.name ": " (tostring root)))))))

(fn renew-document [document fresh]
  "Vergleicht das neue Dokument mit dem alten und überträgt nur geänderte Teilbäume. Liefert das neue Dokument oder
  nil und den Grund; bei einem Fehler bleibt der alte Baum stehen."
  (let [native document.native
        old-root document.root
        new-root fresh.root]
    (if (not native)
        (values nil "ui_source: der Baum war nicht gebaut")
        (if (= (source.signature old-root) (source.signature new-root))
            (do
              (copy-handles old-root new-root)
              (set fresh.native native)
              (values fresh 0))
            (let [same-own (= (own-signature old-root) (own-signature new-root))
                  same-shape (and same-own (children-match? old-root.children new-root.children))]
              (if (or (not same-shape) old-root.widget new-root.widget)
                  ;; Wurzel geändert (Art, Eigenschaft, Kinderfolge) oder selbst eine Widgetzeile: den ganzen Baum
                  ;; neu bauen.
                  (do
                    (set fresh.old-root native.root)
                    (full-rebuild fresh))
                  (let [context {:ids (copy-table native.ids) :routes (copy-routes native.routes)
                                 :neighbors [] :handles {}
                                 :unit-scale (if (= (engine.ui-units) :dp) (engine.ui-scale) 1)
                                 :created [] :replaced []}]
                    (set new-root.handle native.root)
                    (let [(ok problem) (pcall (fn []
                                                (renew-children old-root new-root native.root context)
                                                (ui.finish-focus context.neighbors context.ids)))]
                      (if (not ok)
                          (do
                            (each [_ root (ipairs context.created)]
                              (when (engine.element? root) (engine.remove-element root)))
                            (values nil (or (and (= (type problem) :table) problem.ui-error)
                                            (.. fresh.name ": " (tostring problem)))))
                          (do
                            (each [_ old (ipairs context.replaced)]
                              (when (and old.handle (engine.element? old.handle))
                                (engine.remove-element old.handle)))
                            (set fresh.native {:root native.root :ids context.ids :routes context.routes})
                            (values fresh (length context.created))))))))))))

(fn renew-file [document options]
  "Liest die Datei von document neu und überträgt geänderte Teilbäume. Liefert das neue Dokument und die Zahl der
  ersetzten Teilbäume oder nil und den Grund."
  (let [settings (read-options (or options document.options))
        (fresh cause) (source.read-file document.name settings)]
    (if (not fresh)
        (values nil cause)
        (let [(result count) (renew-document document fresh)]
          (if result
              (do (set result.options settings) (values result count))
              (values nil count))))))

(fn renew [document text name options]
  "Wie renew-file für neuen Text (name: Pfad, unter dem includes aufgelöst werden)."
  (let [settings (read-options (or options document.options))
        (fresh cause) (source.read text (or name document.name) settings)]
    (if (not fresh)
        (values nil cause)
        (let [(result count) (renew-document document fresh)]
          (if result
              (do (set result.options settings) (values result count))
              (values nil count))))))

{: build : build-file : remove : renew : renew-file : read-asset}
