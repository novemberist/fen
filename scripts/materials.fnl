;; Materialdateien anwenden. Die Schicht hängt immer an (engine.fnl); Suchorte sind der Ordner eines Modells
;; (<modell>.materials/) und `materials/` im Projekt.
;;
;; Sie geht über die vorhandenen Setzer in fester Folge. Regeln vor dem Laden (derived, height, parallax,
;; sampler) sind Stufe „Material“ der Rangfolgen der Engine, sie brauchen das Modell nicht und treffen nur Teile dieses
;; Namens; Werte am Teil (specular, blend …) brauchen das geladene Modell und folgen nach dem ersten spawn.
;; Danach gesetzte Werte eines Skripts gewinnen.
;;
;;   (local materials (require :materials))
;;   (materials.report "assets/models/kiste.glb")   ; je Teil {:part :material :file :why :shadows}
;;   (materials.report-text "assets/models/kiste.glb")   ; dasselbe als Text
(local mt (require :material_text))
(local catalog (require :material_nodes))
(local chain-lib (require :material_chain))
(local book-lib (require :material_book))
(local lookup (require :material_lookup))
(local graph-compiler (require :material_graph))
(local groups (require :material_groups))
(local graph-apply (require :material_apply))
(local glb-materials (require :glb_materials))
(local users (require :material_users))
(local params (require :materials_params))
(local {: read-bounded} (require :text_lines))

;; Überlebt F5, wie die Einstellungen an den Modellen. chains: je Datei die aufgelöste Kette ihres Elternmaterials
;; (material_chain.fnl); reapply und read-shared vergessen sie wie documents.
(local state (or (rawget _G :__engine-materials)
                 (let [fresh {:told {} :told-count 0 :documents {} :chains {} :rules {} :local {} :maps {}
                              :timed [] :programs {}}]
                   (rawset _G :__engine-materials fresh)
                   fresh)))
;; Je Modell ein Regeleintrag samt glb-Gliedern und angewandten Werten. Ein freigegebenes Modell behält nur
;; :released, damit beim nächsten Laden auch fortgefallene native Regeln zurückgenommen werden.
(fn rules-of [model]
  (let [record (. state.rules model)]
    (when (= :table (type record)) record)))

(when (or state.values state.applied-links)
  ;; F5 übernimmt beide älteren Fassungen dieses Stands.
  (each [model known (pairs state.rules)]
    (when (= true known) (tset state.rules model {:prepared true})))
  (each [model used (pairs (or state.values {}))]
    (when (and used (not= :released (. state.rules model)))
      (let [record (or (rules-of model) {})]
        (set record.values true)
        (set record.loaded true)
        (tset state.rules model record))))
  (each [key link (pairs (or state.applied-links {}))]
    (if (= :table (type link))
        (let [record (rules-of key)]
          (when record (set record.applied-links link)))
        (let [(model material) (key:match "^(.-)%z(.*)$")
              (blend alpha cutoff) (link:match "^([^/]+)/([^/]+)/([^/]+)$")
              record (and model (rules-of model))]
          (when (and record blend)
            (when (not record.applied-links) (set record.applied-links {}))
            (tset record.applied-links material {: blend :alpha (tonumber alpha) :cutoff (tonumber cutoff)})))))
  (set state.values nil)
  (set state.applied-links nil))
(local TOLD_MOST 20)
;; Wie der Dateiwächter der Kleinbilder: Die Änderungszeit der Engine hat nur ganze Sekunden.
(local CONTENT-TRUST-SECONDS 2)
;; Der gelesene Text je Dokument (schwache Schlüssel): reapply vergleicht damit, welche Modelle eine geänderte Datei
;; tragen. Nicht in state: Nach F5 beginnt die Tafel leer, die Dokumente werden ohnehin neu gelesen.
(local texts (setmetatable {} {:__mode :k}))
;; Neuladen (F6): die Dokumente und Ketten von vorher; gleicher Text behält sie samt Übersetzung (document-of,
;; chain-of). round: nil, solange jede gemerkte Übersetzung gilt; ein F6 setzt eine neue Marke, dann gilt eine erst nach
;; dem Vergleich ihrer Gruppen (still-valid?). Nicht in state: Nach F5 gilt, was gemerkt ist.
(local previous {:documents {} :chains {}})
(var round nil)
(var stamps {})
(var stamped false)
(var shared-list nil)
(var shared-folder nil)
(set state.books (or state.books {}))
(set state.ordered (or state.ordered {}))
(set state.released (or state.released {}))
;; Träger: je Streuschicht ihr Modell, je nahem Modellplatz der Platz seiner Fernfassung (follow-carriers).
(set state.layers (or state.layers {}))
(set state.details (or state.details {}))

(fn reading []
  {:documents state.documents :chains state.chains :index state.index :local state.local
   :shared-rules state.shared-rules :compiled {}})
(set state.reading (or state.reading (reading)))
;; Der erste F5 nach einem älteren Stand übernimmt auch für bereits vorgeladene Modelle die Übersetzung ihres Baus.
(each [_ chain (pairs state.chains)]
  (when (and chain chain.merged.compiled-by)
    (tset state.reading.compiled chain.merged chain.merged.compiled-by)
    (set chain.merged.compiled-by nil)))
(each [_ record (pairs state.rules)]
  (when (and (= :table (type record)) record.prepared (not record.values) (not record.reading))
    (set record.reading state.reading)))

(fn tell [text again]
  "Eine Meldung, jede einmal, höchstens TOLD_MOST. again meldet einen neuen Fehlerzustand beim Erneuern."
  (when (or again (not (. state.told text)))
    (tset state.told text true)
    (set state.told-count (+ state.told-count 1))
    (when (<= state.told-count TOLD_MOST)
      (print (.. "Materialdatei: " text)))))

(fn usable [document unit]
  "Die Zeile, wenn sie steht und ihre Werte gelten; eine Zeile mit falschem Wert wirkt nicht (das meldet der Leser)."
  (let [line (mt.line-of document unit)]
    (when (and line (not line.bad)) line)))

(fn shading-of [document]
  "Das Shading-Modell, das die Datei ausdrücklich wählt (`surface shading=…`), sonst nil: Dann erbt es (Elternmaterial
  in der Kette, sonst die glb) und die Zeilen der Zusätze wirken."
  (let [value (and (usable document "surface") (mt.value-at document "surface" "shading"))]
    (when (catalog.shading-of value) value)))

(fn line-signature [line]
  "Was eine Zeile sagt, ohne Einrückung, Leerraum und Kommentar am Ende."
  (table.concat (icollect [_ part (ipairs line.parts)] part.raw) " "))

(fn safely [path action ...]
  "Ein Setzer, der eine falsche Angabe ablehnt, hält das Spiel nicht auf."
  (let [(ok cause) (pcall action ...)]
    (when (not ok) (tell (.. path ": " (tostring cause))))
    ok))

;; Aufgelöste Pfade, nur während ein F6 liest (reload-begin, reread; with-memo): Je Runde wird ein Pfad höchstens einmal
;; gefragt. Sonst nil, dann fragt jeder Aufruf.
(var memo nil)

(fn with-memo [action ...]
  "Ruft action mit einem Vorrat aufgelöster Pfade; er endet mit dem Aufruf, auch wenn er wirft. Liefert ok und Grund."
  (set memo {})
  (let [(ok cause) (pcall action ...)]
    (set memo nil)
    (values ok cause)))

(fn once [key ask ...]
  "Das Ergebnis von ask, im Vorrat unter key gemerkt (auch nil)."
  (if (not memo) (ask ...)
      (do (when (= nil (. memo key)) (tset memo key [(ask ...)]))
          (. memo key 1))))

(fn canonical-of [path]
  (if memo (once (.. "c" path) state.engine.asset-canonical path) (state.engine.asset-canonical path)))

(fn read-root []
  (or (state.engine.workspace-directory) (state.engine.game-directory) "."))

(fn project-root []
  "Die Wurzel der Dateien des Projekts: der geöffnete Arbeitsbereich (Editor), sonst das Verzeichnis des Spiels. Eine
  Stelle für Spiel und Editor: Läse das Spiel über `asset-file` auch Dateien der Engine, der Editor nur die des
  Projekts, fehlten sie im Paket. Ohne Spiel (Skripte der Engine selbst, `--script`) ist die Engine das Projekt: das
  Arbeitsverzeichnis."
  (if memo (once :root read-root) (read-root)))

(fn read-roots []
  "Die Wurzeln, die `asset_path` (src/core/project.f90) einem Modellnamen voranstellt, als [wurzel präfix projekt]:
  der Arbeitsbereich und das Spielverzeichnis (Präfix leer) und, wo `<Wurzel>/assets` auf eine festgehaltene
  Umwandlergeneration zeigt, deren Pfad (pinned_path) mit dem Projektpfad `assets` an seiner Stelle. projekt ist das
  Verzeichnis, unter dem die Projektpfade dieser Wurzel liegen. Gefragt wird `asset-file` nach `<Wurzel>/assets`,
  nicht nach `assets`: Ein Projekt ohne eigenes assets/ bekäme sonst das der Engine als Wurzel, und eine Datei, die
  nur die Engine hat, gälte."
  (let [engine state.engine
        roots []
        add (fn [root]
              (when (and (= (type root) :string) (not= root ""))
                (table.insert roots [root "" root])
                (let [link (.. root "/assets")
                      target (and engine.asset-file (engine.asset-file link))]
                  (when (and (= (type target) :string) (not= target "") (not= target link))
                    (table.insert roots [target "assets" root])))))]
    ;; Einzeln anfügen, kein Literal [(arbeitsbereich) (spiel)] mit ipairs: Ohne Arbeitsbereich ist der erste Wert nil,
    ;; ipairs hörte dort auf, und die Spielwurzel fiele weg.
    (add (engine.workspace-directory))
    (add (engine.game-directory))
    roots))

(fn project-roots [] (if memo (once :roots read-roots) (read-roots)))

(fn project-file [path]
  "Der Pfad einer Datei des Projekts, wie ihn die Schicht liest: geprüft (nicht absolut, ohne ..) und wörtlich, ohne
  Wurzel davor. Ein Verweis in einer .material-Datei meint genau diese Stelle; nur Modellnamen
  übersetzt place-of."
  (lookup.project-path path))

(fn place-of [given]
  "Wo ein Modell liegt: {:name :model :folder :base} oder nil, wenn der Name außerhalb des Projekts liegt. :name ist
  der Name, wie die Engine ihn kennt; er bleibt für Setzer, Abfragen und Schlüssel, denn die Engine löst ihn über
  asset_path genau zu diesem Modell auf (ein gekürzter Name träfe bei zwei Wurzeln mit demselben Projektpfad zuerst den
  Arbeitsbereich). :model ist der Projektpfad für Suche und Abfrage (project-roots, lookup.model-project-path). Trägt
  der Name eine Wurzel, liegt sein Ordner <Stamm>.materials/ in genau dieser (:folder, so gelistet und gelesen) und
  :base das Projektverzeichnis dieser Wurzel: Auch ihre Elternmaterialien werden dort gelesen. Sonst wird im Projekt
  gesucht."
  (let [roots (project-roots)
        (model root) (lookup.model-project-path given roots)
        owner (when root (accumulate [found nil _ pair (ipairs roots) &until found]
                           (when (= (. pair 1) root) (. pair 3))))]
    (when model
      {:name given : model :folder (when root (lookup.model-folder given)) :base (or owner (project-root))})))

(var engine-assets nil)

(fn below? [physical root]
  (and root (not= root "") (or (= physical root) (= (physical:sub 1 (+ (length root) 1)) (.. root "/")))))

(fn inside? [physical base clean]
  "Ob der physische Pfad (ohne Verweise) in der Wurzel base liegt oder in ihrem aufgelösten assets-Ziel (auch einer
  festgehaltenen Umwandlergeneration). Die Grenze ist nicht nur lexikalisch: Ein Verweis im Projekt, der nach außen
  zeigt, liegt außerhalb, wie die Nachbardateien eines Modells in project.f90. Ausnahme wie beim Packen: Ein Verweis
  unter assets/ des Projekts (clean beginnt mit assets/) darf ins assets/ der Engine zeigen; der Packer kopiert sein
  Ziel, im Paket gilt die Datei also auch."
  (or (accumulate [found false _ where (ipairs [(.. base "/.") (.. base "/assets")]) &until found]
        (below? physical (canonical-of where)))
      (and (= (clean:sub 1 7) "assets/")
           (do (when (= engine-assets nil)
                 ;; Das assets der Engine im Arbeitsverzeichnis; ein absoluter Pfad lässt asset_path unverändert.
                 (set engine-assets (or (state.engine.asset-canonical "/proc/self/cwd/assets") false)))
               (below? physical engine-assets)))))

(fn location-of [clean base]
  "Wo eine Datei des Projekts liegt: unter base (Vorgabe: die Projektwurzel)."
  (.. (or base (project-root)) "/" clean))

(fn bounded-text [clean where base]
  "Der Text der Datei an der Stelle where (Projektpfad clean, Wurzel base) oder nil und der Grund: physisch gelesen,
  mit der Grenze von inside?. Eine Stelle für das Spiel (document-of) und den Inspektor des Editors (project-text)."
  (let [canonical (canonical-of where)
        physical (when (and canonical (not= canonical "")) canonical)]
    (if (and physical (not (inside? physical base clean)))
        (values nil (.. clean ": liegt außerhalb des Projekts (" physical ")"))
        (read-bounded (or physical where) mt.limits.bytes clean))))

(fn project-text [path]
  "Der Text einer Datei des Projekts (Projektpfad) oder nil und der Grund, mit derselben Wurzel und Grenze wie das
  Spiel; ohne Zwischenspeicher. Der Inspektor des Editors liest so."
  (let [clean (project-file path)]
    (if clean
        (bounded-text clean (location-of clean) (project-root))
        (values nil (.. (tostring path) ": Pfad im Projekt erwartet (nicht absolut, ohne ..)")))))

(fn outside-project? [path]
  "Ob path nicht im Projekt liegt: kein Projektpfad (absolut, mit ..) oder physisch außerhalb, über einen Verweis
  nach außen (dieselbe Grenze wie bounded-text). Eine Datei, die es noch nicht gibt, liegt nicht außerhalb. Der
  Materialreiter prüft das vor dem Blick in offene Reiter: Ein offener Reiter eines Verweises nach außen gälte sonst vor
  der Grenze."
  (let [clean (project-file path)]
    (if (not clean)
        true
        (let [canonical (state.engine.asset-canonical (location-of clean))]
          (and canonical (not= canonical "") (not (inside? canonical (project-root) clean)))))))

(var links {})

(fn link-at [given material known-place]
  (let [key (.. (project-root) "\0" (tostring given))
        known (and (= (type given) :string) (. links key))
        physical (if (not= (type given) :string) false
                     known known
                     (let [place (or known-place (place-of given))
                           clean (and place (glb-materials.plain-model (lookup.model-file place.model)))
                           file (and place (glb-materials.plain-model (lookup.model-file given)))
                           canonical (and file (canonical-of file))
                           found (and (= (type canonical) :string) (not= canonical "")
                                      (inside? canonical place.base clean) canonical)]
                       (when found (tset links key found))
                       (or found false)))
        info (and physical state.engine.file-info-absolute (state.engine.file-info-absolute physical))
        modified (and info info.modified)
        stamp (when (and (= (type modified) :number) (> modified 0)
                         (>= (- (os.time) modified) CONTENT-TRUST-SECONDS))
                (.. (tostring info.size) "@" (tostring modified)))]
    (when physical
      (glb-materials.link-of physical material (glb-materials.mesh-of given) stamp))))

(fn link-of [given material]
  "Das glb-Glied {:blend :alpha :cutoff} des Materials material am Modell given (Name, wie die Engine ihn kennt), oder
  nil: OBJ, eigene Formate, Unlesbares, Name doppelt mit verschiedenem Glied (glb_materials.fnl). Die Datei ist der
  Modellname ohne #mesh<N> und @lod1..9, aufgelöst wie das Modell (place-of, physischer Pfad über asset-canonical,
  Projektgrenze inside?); bei #mesh<N> zählt nur dieses Mesh. Der Ort wird je Projektwurzel und Modellname gemerkt
  (wie state.documents), bis reapply oder zum Leeren der Welt, nur wenn es die Datei
  gibt. Für das Glied in glb_materials gilt je Datei die Größe mit stabiler Änderungszeit, bei frischer oder
  unzuverlässiger Zeit der JSON-Inhalt."
  (link-at given material nil))

(fn link-print [link]
  (if link (.. (tostring link.blend) "/" (tostring link.alpha) "/" (tostring link.cutoff)) "-"))

(fn remember-rules [model applied loaded]
  (let [record (or (rules-of model) {})]
    (set record.reading (when (not record.values) state.reading))
    (set record.prepared true)
    (set record.applied-links (when (next applied) applied))
    (when loaded (set record.loaded true))
    (tset state.rules model record)))

(fn forget-links []
  "Vergisst die gelesenen Glieder (reapply, F6): Eine geänderte glb wird neu gelesen."
  (set links {})
  (glb-materials.forget))

(fn material-text [clean where base old]
  "Ein stabiler Stempel unter demselben gemeinsamen Ordner übernimmt nur den zuvor geprüften Text."
  (if (not stamped) (bounded-text clean where base)
      (let [name (clean:match "^materials/([^/]+)$")
            candidate (and name shared-folder (not= shared-folder "") (.. shared-folder "/" name))
            path (or candidate (canonical-of where))
            stat (if (and path (= (path:sub 1 1) "/")) state.engine.file-info-absolute state.engine.file-info)
            info (and path (not= path "") stat (stat path))
            time (?. info :modified)
            stamp (and (?. info :size) (> (or time 0) 0) (>= (- stamped time) CONTENT-TRUST-SECONDS)
                       (.. path "\0" info.size "@" time))
            same (and stamp (= stamp (. stamps where)) old (. texts old))]
        (if same same
            (let [(text cause) (bounded-text clean where base)]
              (tset stamps where (and text stamp))
              (values text cause))))))

(fn document-of [path location base]
  "Das gelesene Dokument einer Datei des Projekts, oder false (mit Meldung). Ein Pfad außerhalb des Projekts (absolut
  oder mit .., auch über einen Verweis nach außen) wird nicht gelesen; eine Datei, die nur die Engine hat, gilt nicht
  (wie im Editor und im Paket). location ist die Stelle, an der gelesen wird (Vorgabe: unter der Projektwurzel), base
  die Wurzel, in der sie liegen muss. Gelesen wird der physische Pfad, den asset_path samt festgehaltener
  Generation ergibt: dieselbe, in der list-directory gelistet hat, auch wenn assets inzwischen umgebogen ist."
  (let [clean (project-file path)]
    (if (not clean)
        (do (tell (.. (tostring path) ": Pfad im Projekt erwartet (nicht absolut, ohne ..)")) false)
        (let [where (or location (location-of clean base))
              known (. state.documents where)]
          (if (not= known nil) known
              (let [old (. previous.documents where)
                    (text read-cause) (material-text clean where (or base (project-root)) old)
                    (document cause) (if (not text) (values nil read-cause)
                                         (and old (= text (or (. texts old) (mt.write-text old)))) old
                                         (mt.read-text text clean))]
                (when (not document) (tell cause))
                (when document
                  (tset texts document text)
                  (each [_ problem (ipairs document.problems)] (tell problem)))
                (tset state.documents where (or document false))
                (or document false)))))))

(fn read-document [path location base]
  "Der Leser der Kette: das Dokument einer Datei oder nil und der Grund."
  (let [document (document-of path location base)]
    (if document document (values nil (.. path ": lässt sich nicht lesen")))))

(fn chain-of [path location base]
  "Die aufgelöste Kette einer Materialdatei (material_chain.fnl): {:documents :merged :paths} oder false, mit
  Meldung. Ein Kreis, ein fehlendes Elternmaterial oder ein Pfad außerhalb des Projekts heißt Rückfall auf die glb:
  Die Datei wirkt dann nicht. Einmal je Lauf und Datei; reapply vergisst sie wie die Dokumente. location und base wie
  bei document-of, für die erste Datei der Kette (die im Ordner eines Modells mit Wurzel); Elternmaterialien sind
  Projektpfade unter derselben Wurzel base (Vorgabe die Projektwurzel)."
  (let [clean (project-file path)]
    (if (not clean)
        (do (tell (.. (tostring path) ": Pfad im Projekt erwartet (nicht absolut, ohne ..)")) false)
        (let [where (or location (location-of clean base))
              known (. state.chains where)]
          (if (not= known nil) known
              (let [reader (fn [wanted]
                             (if (= wanted clean)
                                 (read-document wanted location base)
                                 (read-document wanted (location-of wanted base) base)))
                    old (. previous.chains where)
                    same (and old (accumulate [all true index wanted (ipairs old.paths) &until (not all)]
                                    (= (. old.documents index) (pick-values 1 (reader wanted)))))
                    (result reason) (if same old (chain-lib.resolve clean reader))]
                (when (not result) (tell reason))
                ;; Widersprüche über die Kette (orm neben Graubild aus einer anderen Datei), einmal je Kette.
                (when (and result (not= result.merged (. result.documents 1)))
                  (each [_ problem (ipairs result.merged.problems)] (tell problem)))
                (tset state.chains where (or result false))
                (or result false)))))))

(fn list-names [folder]
  "Die Dateinamen eines Ordners; ein absoluter Ordner (Modell in einer absoluten Wurzel) über die absolute Liste."
  (let [engine state.engine
        rows (if (= (folder:sub 1 1) "/") (engine.list-directory-absolute folder) (engine.list-directory folder))]
    (let [names (when rows (icollect [_ row (ipairs rows)] (when (= row.kind :file) row.name)))]
      (when (and stamped (= folder "materials"))
        (let [physical (canonical-of (location-of folder))
              listing (table.concat (or names []) "\0")]
          (when (or (not= listing shared-list) (not= physical shared-folder)) (set stamps {}))
          (set shared-list listing)
          (set shared-folder physical)))
      names)))

;;; Regeln vor dem Laden

(fn off-or [line]
  "Die Felder einer Regelzeile; off=true heißt false: ausdrücklich aus."
  (let [options (mt.options-of line)]
    (if (= options.off true) false options)))

(fn static-height-id [path]
  (let [known (. state.maps path)]
    (if (not= known nil) known
        (let [id (state.engine.height-map path)]
          (when (not id) (tell (.. "Höhenkarte " path " lässt sich nicht laden")))
          (tset state.maps path (or id false))
          (or id false)))))

;; Der Leser der Knotengruppen: derselbe Leser wie für Materialien (project-text: Projektgrenze, physische Grenze), je
;; Pfad einmal; reapply nimmt einen neuen. Nicht in state: Nach F5 liest er neu.
(var group-read nil)
(local group-texts {})

(fn group-reader []
  "Der Leser für material_groups.compile: Knotengruppen des Projekts, je Pfad einmal gelesen bis zum nächsten reapply
  oder F6. Den Text jeder gelesenen Gruppe merkt group-texts."
  (when (not group-read)
    (each [path (pairs group-texts)] (tset group-texts path nil))
    (set group-read (groups.text-reader (fn [path]
                                          (let [(text cause) (project-text path)]
                                            (tset group-texts path (or text false))
                                            (values text cause))))))
  group-read)

(fn group-text [path]
  ((group-reader) path)
  (. group-texts path))

(fn derived-rule [document]
  "Die Ableitungsregel der Datei: nil ohne gültige Zeile, false ausdrücklich aus (off=true), sonst ihre Felder."
  (let [line (usable document "derived")]
    (if line (off-or line) nil)))

(fn compile-graph [document options]
  "Die Übersetzung eines Materials über die Nahtstelle der Knotengruppen (Einbetten, dann material_graph.compile)."
  (groups.compile document (group-reader) (or options {})))

(fn still-valid? [compiled]
  "Ob eine gemerkte Übersetzung gilt: ohne F6 seitdem immer; danach, wenn sie fehlerfrei ist und die Texte ihrer
  Knotengruppen gleich sind."
  (or (= nil round) (= compiled.round round)
      (when (and (= 0 (length compiled.errors))
                 (accumulate [same true path text (pairs (or compiled.group-texts {})) &until (not same)]
                   (= text (group-text path))))
        (set compiled.round round)
        true)))

(fn reuse-compiled [compiled]
  "Ein erneut benutzter Graph meldet seine zwischenzeitlich freigegebenen Uhren wieder an."
  (when (?. compiled :clock-released)
    (table.insert state.timed compiled)
    (set compiled.clock-released nil))
  compiled)

(fn compiled-of [document link]
  "Die Übersetzung des Graphen einer Datei, einmal je Dokument und wirksamer Mischart; jeder Fehler am Kabel eine
  Meldung. Eine Kette (Elternmaterial) übersetzt das zusammengelegte Dokument: Aufrufe im Graphen des Elternmaterials
  betten so ein. link ist das glb-Glied des Modells, an dem die Datei liegt (link-of; nil ohne): Ohne Feld
  `surface blend` gilt dessen Mischart (material_chain.mixing). Gemerkt in reading.compiled je Dokument und
  Mischart: Ein gemeinsames Material an einer deckenden und einer durchsichtigen glb hat
  zwei Fassungen, keine verdrängt die andere."
  (let [blend (. (chain-lib.mixing document link) :blend)
        cache state.reading.compiled
        by (or (. cache document) (let [fresh {}] (tset cache document fresh) fresh))
        old (?. previous.compiled document blend)]
    (when (and (not (. by blend)) old (still-valid? old))
      (tset by blend (reuse-compiled old)))
    (when (not (and (. by blend) (still-valid? (. by blend))))
      (let [compiled (compile-graph document {: blend})]
        (tset by blend compiled)
        (set compiled.round round)
        (set compiled.group-texts (collect [_ path (ipairs (or compiled.groups []))] path (group-text path)))
        (when (> (length compiled.clocks) 0) (table.insert state.timed compiled))
        (each [_ problem (ipairs compiled.errors)]
          (tell (.. document.name (if problem.line (.. ":" problem.line) "") ": " problem.reason)))
        (each [_ note (ipairs (or compiled.notes []))]
          (tell (.. document.name (if note.line (.. ":" note.line) "") ": " note.reason)))))
    (. by blend)))

;; Die Teile, die diese Funktionen brauchen, stehen weiter unten; die Folge der Definitionen verlangt sie hier.
(fn model-key [model]
  "Der Schlüssel eines Modells in allen Tabellen je Modell: der Platz der Engine, also der Text, nach dem ihr Vorrat sucht
  (asset-file), nicht die physische Datei: Zwei Schreibweisen derselben Datei (mit ./, Verweis) sind zwei Plätze, jeder
  mit eigenem Bau und eigenen Werten. Leer: der Name selbst."
  (let [file (if memo (once (.. "f" model) state.engine.asset-file model) (state.engine.asset-file model))]
    (if (and (= (type file) :string) (> (length file) 0)) file model)))

(fn program-signature [compiled]
  "Was einen Neuaufbau verlangt: das Programm und seine Karten (ein anderes Bild in sample ändert nur maps; wie
  editor_material_preview)."
  (graph-compiler.signature {:program compiled.program :maps compiled.maps}))

(fn surface-domain [document]
  "Die Domäne der Datei (surface domain=), nil ohne Feld oder bei ungültiger Zeile surface (die Zeile wirkt dann
  nicht, wie im Übersetzer und im Schlüssel der Kleinbilder)."
  (and (usable document "surface") (mt.value-at document "surface" "domain")))

(fn decal-domain? [document]
  "Ein Material mit surface domain=decal gehört einem Decal (decal_materials.fnl), keinem Modell."
  (= (surface-domain document) "decal"))

(local MAP-FIELDS {:color true :normal true :orm true :occlusion true :rough true :metal true :emission true})

(fn map-set [document compiled]
  "Die Karten der Zeile `maps` für set-model-maps: je Feld der Pfad, ohne `height` (das trägt set-model-height).
  Nennt die Zeile orm und Graubilder zugleich, gilt orm (die Meldung kommt vom Leser). nil ohne Zeile oder ohne Karte:
  Dann gilt die glb (ein leerer Satz sperrte dagegen die Karten des Modells). compiled (Übersetzung des Graphen):
  ein abgesenktes sample (out.lowered) gilt für seinen Kanal vor dem Feld der Zeile, denn das Kabel führt an den Eingang;
  ohne compiled übersetzt map-set selbst, wenn die Datei einen Graphen hat."
  (let [maps (and document (usable document "maps"))
        result {}
        compiled (or compiled (and document (graph-compiler.has-graph? document) (not (mt.output-off? document))
                                   (compile-graph document)))]
    (when maps
      (each [key value (pairs (mt.options-of maps))]
        (when (and (. MAP-FIELDS key) (= (type value) :string) (> (length value) 0))
          (tset result key value))))
    (each [key value (pairs (or (and compiled compiled.lowered) {}))]
      (tset result key value))
    (when result.orm
      (set result.occlusion nil)
      (set result.rough nil)
      (set result.metal nil))
    (when (next result) result)))

(fn two-sided-of [document]
  "true oder false, wenn die Datei `surface two-sided=` nennt und die Zeile gilt; sonst nil (die glb entscheidet)."
  (let [value (and document (usable document "surface") (mt.value-at document "surface" "two-sided"))]
    (when (= (type value) :boolean) value)))

(fn material-height [model name path]
  (let [book (. state.books (model-key model))
        key (. (book-lib.call-of :set-model-height name nil nil) :key)
        old (?. book :native key)
        held (and (= (?. old :height-path) path) (?. old :value :height))
        id (if (and (rawget state.engine :material-file-height) (state.engine.material-reload-allowed?)
                    (not (state.engine.workspace-directory)))
               (state.engine.material-file-height model name path (or held -1))
               (static-height-id path))]
    (values (and id (> id 0) id) held)))

(fn collect-rules [out name document compiled]
  "Sammelt die Regeln einer Datei für ein Material, in fester Folge, ohne etwas zu setzen (out: gather). link: das glb-Glied
  für die Übersetzung."
  (let [add (fn [setter value slot]
              (let [call (book-lib.call-of setter name slot value)]
                (set call.from :file)
                (table.insert out.calls call)
                call))
        derived (derived-rule document)
        height (and (usable document "maps") (mt.value-at document "maps" "height"))
        parallax (usable document "parallax")]
    (when (not= derived nil) (add :derived-maps derived))
    ;; Das Bild steht in `maps height=`, Stärke und Lage in der Zeile height.
    (when (= (type height) :string)
      (let [line (usable document "height")
            options (if line (mt.options-of line) {})
            id (material-height out.owner name height)]
        (when id
          (set options.height id)
          (tset (add :set-model-height options) :height-path height))))
    (when parallax
      (let [options (off-or parallax)]
        (add :set-model-parallax (if (and options (= (next options) nil)) true options))))
    ;; Karten aus Bilddateien und Zweiseitig sind Regeln vor dem Laden (die Engine liest sie beim Laden der glb).
    (let [maps (map-set document compiled)
          sided (two-sided-of document)]
      (when maps (add :set-model-maps maps))
      (when (not= sided nil) (add :set-model-two-sided sided)))
    (each [_ line (ipairs document.lines)]
      (when (and (= line.name "sampler") (not line.bad))
        (add :set-model-map-sampler {:anisotropy (mt.value-at document (mt.unit-of line) "anisotropy")} line.key)))
    ;; Der Graph: Was nicht gebacken werden kann, läuft als Materialprogramm; dessen Regel steht vor dem Laden.
    (when (and compiled compiled.program)
      (let [engine (setmetatable {:set-model-program-map (fn [_ _ slot options]
                                                           (add :set-model-program-map options slot) true)
                                  :set-model-material-program (fn [_ _ options]
                                                                (add :set-model-material-program options) true)}
                                 {:__index state.engine})]
        (if (graph-apply.program-rule engine out.owner name compiled)
            (do
              (tset out.programs name {:key (graph-apply.program-key compiled)
                                       :signature (program-signature compiled) :owner out.owner : compiled})
              ;; Tiefenausblenden (scene-distance) braucht eine durchscheinende Mischart schon beim Laden; die
              ;; Mischart der Datei (samt Elternkette) kommt sonst erst danach (apply-blend). Ohne Feld nimmt der
              ;; Übersetzer die des glb-Glieds, ohne Glied deckend.
              (when (not= compiled.blend-rule nil) (add :set-model-blend-rule compiled.blend-rule)))
            ;; Der Vorrat der Programme ist voll.
            (set out.failed (.. name ": das Materialprogramm lässt sich nicht anlegen")))))))

(fn active-material? [document]
  (and document (not (mt.output-off? document)) (not (decal-domain? document))))

(fn has-rules? [document]
  "Ob die Datei Regeln vor dem Laden braucht. Ein Material ohne angeschlossene Oberfläche (Zeile `output surface=false`)
  wirkt nicht: auch seine Regeln und Programme bleiben aus."
  (and (active-material? document)
       (or (graph-compiler.has-graph? document) (mt.line-of document "derived")
           (mt.line-of document "parallax") (mt.line-of document "maps")
           (= (type (mt.value-at document "surface" "two-sided")) :boolean)
           (accumulate [found false _ line (ipairs document.lines) &until found] (= line.name "sampler")))))

(fn read-shared []
  "Liest den Bestand des gemeinsamen Ordners und die Regeldateien neu. Der lokale Bestand je Modell wird bei denselben
  Anlässen vergessen (Leserunde, reapply, F6); damit sieht ein Spiel eine inzwischen angelegte, gelöschte oder umbenannte
  Datei in materials/ ebenso wie eine im Ordner des Modells."
  (set state.index (lookup.new-index (lookup.shared-folders) list-names))
  (set state.shared-rules [])
  (each [file paths (pairs state.index.names)]
    (let [(chain) (chain-of (. paths 1))]
      (when (and chain (has-rules? chain.merged))
        (table.insert state.shared-rules file))))
  (table.sort state.shared-rules)
  (set state.reading.index state.index)
  (set state.reading.shared-rules state.shared-rules)
  state.index)

(fn refresh-reading [loading]
  "Eine neue Sicht auf die Dateien. Vorladen hält die alte Sicht bis zum ersten Aufstellen."
  (when (not loading) (set stamps {}))
  (each [_ field (ipairs [:documents :chains :compiled])]
    (let [cache (or (and loading (. previous field))
                    (if (= field :compiled) (setmetatable {} {:__mode :k}) {}))]
      (each [key value (pairs (. state.reading field))] (tset cache key value))
      (tset previous field cache)))
  (set state.documents {})
  (set state.chains {})
  (set state.local {})
  (set state.reading (reading))
  (set group-read nil)
  (set round {})
  (forget-links)
  (set stamped (and loading (os.time)))
  (let [(ok cause) (pcall read-shared)]
    (set stamped false)
    (when (not ok) (error cause 0)))
  (set state.round-step (and state.engine.step-number (state.engine.step-number)))
  (set state.freed nil))

(fn local-names [place]
  "Die Materialdateien im Ordner eines Modells, einmal je Modell und Lauf gelesen: Ein Projekt ohne solche Ordner
  fragt die Platte nicht je Teil, sondern einmal je Modell (reapply liest neu). Trägt der Name eine Wurzel, wird
  der Ordner in ihr gelistet."
  (when (not state.local) (set state.local {}))
  (let [known (. state.local place.name)]
    (if (not= known nil) known
        (let [names (lookup.model-names list-names (if place.folder place.name place.model))]
          (tset state.local place.name names)
          names))))

(fn local-location [place file]
  "Stelle und Wurzel der Datei file im Ordner des Modells: in der Wurzel, die der Name trägt (dort wurde gelistet),
  sonst nil (unter der Projektwurzel)."
  (when place.folder (values (.. place.folder "/" file) place.base)))

(fn free-programs [old kept]
  (each [name record (pairs (or old {}))]
    (when (not= record.key (?. kept name :key))
      (graph-apply.release state.engine record.owner name record.key))))

(fn forget-book [model key]
  "Nimmt die Regeln des Buchs zurück. Das Zurücknehmen an einem geladenen Modell braucht den offenen Zugang, ein freigegebenes
  Modell (auch im Paket) nimmt sie ohne ihn zurück."
  (let [book (. state.books key)]
    (when book
      (let [loaded (state.engine.model-valid? model)]
        (when loaded (state.engine.set-model-rules-live model true))
        (each [id (pairs book.native)] (book-lib.set-rule book model id nil))
        (when loaded (state.engine.set-model-rules-live model false)))
      (book-lib.drop-initial book)
      (each [_ call (pairs book.script)] (book-lib.unhold call))
      (tset state.books key nil))
    (free-programs (. state.programs key) {})
    (tset state.programs key nil)))

(fn gather [place out stands]
  "Sammelt die Regeln vor dem Bau. Bei einem fehlerhaften Material gilt dessen gezeigte Fassung."
  (when place
    (let [model place.name
          local-files (local-names place)
          seen {}
          collect-file
          (fn [file path where base]
            (let [name (file:sub 1 -10)
                  stand (?. stands name)
                  chain (when (not stand) (chain-of path where base))
                  document (if stand stand.document (and chain chain.merged))]
              (tset seen name true)
              (when (and document (has-rules? document))
                (let [link (if stand stand.link (link-at model name place))
                      compiled (if stand stand.compiled (when (graph-compiler.has-graph? document) (compiled-of document link)))]
                  (tset out.links name link)
                  (collect-rules out name document compiled)))))]
      (each [file (pairs local-files)]
        (collect-file file (.. (lookup.model-folder place.model) "/" file) (local-location place file)))
      (each [_ file (ipairs state.shared-rules)]
        (when (not (. local-files file))
          (collect-file file (. state.index.names file 1))))
      ;; Eine kaputte gemeinsame Datei steht gegebenenfalls nicht in shared-rules.
      (each [name stand (pairs (or stands {}))]
        (when (and (not (. seen name)) stand.document (has-rules? stand.document))
          (collect-rules out name stand.document stand.compiled))))))

(fn prepare-load [model loaded]
  "Vor dem Laden gelten die Skriptregeln, darüber die Materialdateien. Ein nacktes Modell braucht kein Buch."
  (when (not state.root) (set state.root (project-root)))
  (let [place (place-of model)
        key (when (next state.books) (model-key model))
        existing (and key (. state.books key))
        out {:calls [] :programs {} :links {} :owner (or (?. existing :owner) model)}]
    (when (or (next state.shared-rules) (and place (next (local-names place))))
      (gather place out))
    (let [key (or key (when (next out.calls) (model-key model)))]
      (when (or existing (next out.calls))
        (let [book (or existing (book-lib.book-of model))
              required (book-lib.overlay {:refused {}} book.script out.calls)
              (diff quads) (book-lib.differences book required out.calls)]
          (set book.owner out.owner)
          (set book.refused {})
          (each [_ id (ipairs diff)]
            (let [call (. required id)
                  (ok cause) (book-lib.set-rule book model id call)]
              (when (not ok)
                (when cause (tell (.. model ": " (tostring cause))))
                (when call
                  (tset book.refused id (book-lib.print-of call))
                  (when (= call.name :set-model-material-program)
                    (let [part call.material]
                      (free-programs {part (. out.programs part)} {})
                      (tset out.programs part nil)))))))
          (each [_ id (ipairs quads)] (book-lib.set-rule book model id (. required id)))
          (free-programs (. state.programs key) out.programs)
          (tset state.programs key out.programs)
          (tset state.released key nil))))
    (remember-rules model out.links loaded)
    place))

;;; Werte am geladenen Modell

(fn field [document unit key]
  (mt.value-at document unit key))

(fn file-values [engine model name]
  "Die Werte der Modelldatei für einen Teil (Name, nil: der erste): :file-scatter :file-coat aus model-part-material.
  nil, wenn die Engine sie nicht nennen kann (etwa ein aufzeichnender Ersatz im Drehbuch)."
  (var part (if name nil 1))
  (when (and name engine.model-parts engine.model-part-name)
    (for [index 1 (engine.model-parts model) &until part]
      (when (= (engine.model-part-name model index) name) (set part index))))
  (and part engine.model-part-material (engine.model-part-material model part)))

(fn apply-additions [engine model name document base shading]
  "Streuung, Klarlack und Glanzrichtung je Teil, je Feld: Was die Zeile nicht nennt, bleibt der Wert des Teils. Die
  Setzer nähmen eine fehlende Stärke sonst als Rücksetzen, und das zweite Feld fiele mit zurück. base nennt die Werte,
  aus denen ein fehlendes Feld erbt (:scatter [r g b Stärke], :coat [Stärke Rauheit Glanzstärke Drehung im Bogenmaß]);
  ohne Angabe die der Modelldatei. Ein fremder Vorschaukörper erbt so aus der glb, deren Werte dort schon stehen.
  shading: ein ausdrückliches beleuchtetes Shading-Modell; dann wirkt nur dessen Zeile."
  (let [usable (fn [document unit]
                 (and (or (not shading) (= shading unit)) (usable document unit)))]
  (when (or (usable document "scatter") (usable document "coat") (usable document "grain"))
    (let [file (file-values engine model name)
          scatter (or (and base base.scatter) (and file file.file-scatter) [1 1 1 0])
          coat (or (and base base.coat) (and file file.file-coat) [0 0.05 0 0])
          number (fn [unit key fallback]
                   (let [value (mt.value-at document unit key)]
                     (if (= (type value) :number) value fallback)))]
      (when (usable document "scatter")
        (let [rgb (mt.value-at document "scatter" "color")
              list (if (= (type rgb) :table) rgb scatter)]
          (engine.set-model-part-scatter model name (number "scatter" "amount" (. scatter 4))
                                         (. list 1) (. list 2) (. list 3))))
      (when (usable document "coat")
        (engine.set-model-part-coat model name (number "coat" "strength" (. coat 1)) (number "coat" "rough" (. coat 2))))
      (when (usable document "grain")
        (engine.set-model-part-grain model name (number "grain" "strength" (. coat 3))
                                     (number "grain" "turn" (math.deg (. coat 4)))))))))

;; Mischart und Deckkraft (wie Unreal Blend Mode, Opacity, Opacity Mask).

(fn blend-field [document]
  "Die Mischart, die die Datei ausdrücklich wählt (`surface blend=…`), sonst nil: Dann erbt sie (Elternmaterial in der
  Kette, sonst die glb)."
  (let [value (and (usable document "surface") (mt.value-at document "surface" "blend"))]
    (when (catalog.blend-of value) value)))

(fn file-blend [engine model name]
  "Die Mischart der Modelldatei für den Teil name (nil: der erste) als Name von surface blend=, oder nil (Modell nicht
  geladen). Was ein Material ohne Feld erbt (der Übersetzer braucht sie für Tiefenausblenden)."
  (let [file (file-values engine model name)
        mode (and file file.file-blend)]
    (when (= (type mode) :string) mode)))

(fn effective-blend [engine model name document]
  "Die Mischart, die gilt: das Feld, sonst die der glb (:file-blend des Teils); nil ohne beides."
  (or (blend-field document) (file-blend engine model name)))

(fn alpha-key [engine model name document link compiled]
  "Das Feld, das Alpha trägt: der Eingang, den die Übersetzung nennt (compiled.alpha.input), sonst nach der
  Mischart (mask ausgestanzt, opacity durchsichtig, addierend und multiply-add, sonst keins); ohne Übersetzung und
  ohne bekannte Mischart das genannte Feld (Deckkraft vor Maske: eine Datei ohne Graph). link: das glb-Glied an einem
  fremden Körper (dessen Mischart gilt dort vor der des Körpers)."
  (let [mode (or (blend-field document) (and link link.blend) (effective-blend engine model name document))]
    (if (and compiled compiled.alpha) compiled.alpha.input
        (catalog.blend-of mode) (catalog.alpha-input mode)
        (not= nil (mt.value-at document "surface" "opacity")) "opacity"
        (not= nil (mt.value-at document "surface" "mask")) "mask"
        nil)))

(fn apply-blend [engine model name document reset link]
  "Mischart und Schwelle: deckend ohne Ausstanzen, ausgestanzt deckend mit Schwelle (Feld cutoff, sonst die der glb,
  sonst 0,5 wie glTF), gerastert deckend mit der Schwelle :dither (das feste 4×4-Raster), die übrigen wie
  die Mischart der Engine (catalog.engine-blend: durchsichtig :alpha, addierend :add, die Zielmischungen unter ihrem
  Namen). Ohne Feld gilt die glb; eine Schwelle wirkt dann nur auf einem
  ausgestanzten Teil. link: das glb-Glied des Materials, nur an einem fremden Körper (Kugel, Würfel, Tafel, Kleinbild):
  Ohne Feld gilt dann seine Mischart statt der des Körpers, seine Schwelle vor der des Körpers."
  (let [blend (or (blend-field document) (and link link.blend))
        cutoff (and (usable document "surface") (mt.value-at document "surface" "cutoff"))]
    (if blend
        (do
          (engine.set-model-blend model name (catalog.engine-blend blend))
          (when (or (= blend "opaque") (= blend "masked") (= blend "dither"))
            (engine.set-model-alpha-cutoff
              model name
              (if (= blend "opaque") 0
                  (= blend "dither") :dither
                  (= (type cutoff) :number) cutoff
                  (and link (= (type link.cutoff) :number)) link.cutoff
                  (let [file (file-values engine model name)
                        own (and file file.file-alpha-cutoff)]
                    (if (and (= (type own) :number) (> own 0)) own 0.5))))))
        (do
          (when reset (engine.set-model-blend model name nil))
          (when (and (= (type cutoff) :number) (= (effective-blend engine model name document) "masked"))
            (engine.set-model-alpha-cutoff model name cutoff))))))

(fn apply-properties [engine model name document reset link]
  "Die Eigenschaften einer Datei am Teil, in fester Folge: Mischart, Beleuchtung, Glanz, Umgebung. Spiel,
  Materialreiter und Kleinbilder gehen denselben Weg; der Graph folgt getrennt (apply-surface, material_apply).
  reset (Vorschau): Auch fehlende Zeilen werden gesetzt (nil stellt die Modelldatei wieder her), damit kein Material
  die Werte des vorigen behält; ein vom Skript zugewiesener Bildsatz fällt dabei ab. link: das glb-Glied des Materials
  an einem fremden Körper (apply-blend)."
  (let [color (fn [unit key]
                (let [list (field document unit key)]
                  (when (= (type list) :table) list)))
        line? (fn [unit] (or reset (usable document unit)))]
    (apply-blend engine model name document reset link)
    ;; Unbeleuchtet ist ein Shading-Modell (surface shading=unlit); jedes andere ausdrückliche Modell schaltet es aus,
    ;; ohne Feld gilt die glb.
    (let [shading (shading-of document)]
      (if shading (engine.set-model-unlit model name (= shading "unlit"))
          reset (engine.set-model-unlit model name nil)))
    (when (line? "diffuse") (engine.set-model-diffuse model name (and (usable document "diffuse") (field document "diffuse" "model"))))
    (when (line? "specular")
      (let [rgb (or (color "specular" "color") [1 1 1])]
        (engine.set-model-specular model name (and (usable document "specular") (field document "specular" "factor"))
                                   (. rgb 1) (. rgb 2) (. rgb 3))))
    (when (line? "environment")
      ;; Die Engine merkt das Bild als Umgebung der Datei (folgt F6); eine Aufzeichnung kennt nur den Setzer.
      ((or (rawget engine :set-model-file-environment) engine.set-model-environment)
       model name (and (usable document "environment") (field document "environment" "path"))
       (and (usable document "environment") (field document "environment" "strength"))
       (and (usable document "environment") (field document "environment" "mode"))))
    ;; Vor apply-surface: Das Zurückstellen bringt die Faktoren von unter dem Satz wieder, die Datei setzt ihre danach.
    (when reset (engine.set-model-textures model name nil))))

(fn apply-surface [engine model name document compiled reset base built link]
  "Der Oberflächenknoten samt Samtglanz und Zusätzen am Teil; compiled ist die Übersetzung des Graphen (oder nil); was
  die Datei nicht nennt, bleibt der Stand der Modelldatei. reset (Vorschau): Auch fehlende Zeilen und Felder werden
  gesetzt (nil stellt die Modelldatei wieder her). base: woraus ein fehlendes Feld von Streuung, Klarlack und
  Glanzrichtung erbt (apply-additions; ein fremder Vorschaukörper nimmt die glb). built: die Übersetzung des am Modell
  gebauten Programms (built-compiled; false: keins), deren Vorgaben der Parameter gelten; nil nimmt compiled
  (Vorschau). link: das glb-Glied des Materials an einem fremden Körper: Sein Alpha-Faktor gilt ohne Feld statt dem des
  Körpers (am eigenen Modell sind beide gleich), auch mit reset ohne Farbe und Deckkraft. Den Alpha-Faktor bestimmt
  compiled.alpha: :live (ein Kabel am Eingang der Mischart wirkt) → 1, :default → Feld der Datei, sonst das Glied,
  sonst der Teil; einen gebackenen Satz gibt es nicht."
  (let [color (fn [unit key]
                (let [list (field document unit key)]
                  (when (= (type list) :table) list)))
        line (usable document "surface")
        ;; Ein abgesenktes sample oder Bild ersetzt seinen Eingang wie das Programm, dessen Stelle es nimmt:
        ;; Der Faktor ist dann 1, auch gegen den der glb (abgesenkt wird nur, wenn die Datei ihn nicht oder als 1 nennt).
        lowered (or (and compiled compiled.lowered) {})
        ;; Eine live Grundfarbe rechnet mal Grundfarbe der Engine (material_graph, out.tinted): Ihr Faktor ist
        ;; dann 1 wie beim Absenken; Eckpunktfarbe und Alpha-Faktor wirken wie auf der Teilkarte.
        tinted (and compiled compiled.tinted)
        ;; Wirkt ein Kabel am Eingang der Mischart (out.alpha :live), ist der Alpha-Faktor 1, auch ohne Zeile
        ;; surface (sonst bliebe im Schatten der Faktor der glb).
        wired (and compiled compiled.alpha (= compiled.alpha.kind :live))]
    (when (or reset line (next lowered) tinted wired)
      (let [base (if (or lowered.color tinted) [1 1 1] (color "surface" "base"))
            emission (color "surface" "emission")
            factor (fn [key setter]
                     (let [value (and line (field document "surface" key))]
                       (when (or reset (= (type value) :number)) (setter model name value))))
            number (fn [key setter]
                     (let [value (and line (field document "surface" key))]
                       (when (or reset (= (type value) :number)) (setter model name value))))]
        ;; Grundfarbe und Deckkraft gehen über denselben Setzer. Die Deckkraft ist das Feld, das unter der Mischart Alpha
        ;; trägt; wirkt ein Kabel dorthin (compiled.alpha :live), ist der Faktor 1 (das Programm trägt den Wert). Was
        ;; fehlt, bleibt der Wert der glb.
        (let [key (alpha-key engine model name document link compiled)
              own (and key line (field document "surface" key))
              alpha (if wired 1 (= (type own) :number) own nil)
              rgb base]
          (when (or reset rgb alpha)
            (if (and (not rgb) (not alpha) (not link))
                (engine.set-model-base-color model name)
                (let [file (file-values engine model name)
                      body (or (and file file.file-base) [1 1 1 1])
                      known (if link [(. body 1) (. body 2) (. body 3) link.alpha] body)
                      color (or rgb known)]
                  (engine.set-model-base-color model name (. color 1) (. color 2) (. color 3)
                                               (or alpha (. known 4)))))))
        (if lowered.emission
            (engine.set-model-emission model name 1 1 1)
            (when (or reset emission)
              (engine.set-model-emission model name (and emission (. emission 1)) (and emission (. emission 2))
                                         (and emission (. emission 3)))))
        (factor "rough" engine.set-model-roughness)
        (factor "metal" engine.set-model-metal)
        (if lowered.normal
            (engine.set-model-normal-strength model name 1)
            (number "normal" engine.set-model-normal-strength))
        (number "occlusion" engine.set-model-occlusion-strength)))
    ;; Eckpunkt-Ausgang: Wind am Eingang offset, sonst steht das Teil still. Immer gesetzt: Die Datei ist
    ;; der einzige Weg dorthin, ein entferntes Kabel nimmt den Wind zurück.
    (let [on (not (mt.output-off? document))]
      (engine.set-model-sway model name (or (and on compiled compiled.sway) 0))
      ;; Parameter: Vorgaben und Zeile param auch am geladenen Modell (ohne Neuaufbau); die Regel
      ;; vor dem Laden trägt sie schon (material_apply.program-rule).
      (let [source (if (= built nil) compiled built)]
       (when (and on source source.program source.params)
        (each [index quad (ipairs source.params)]
          (engine.set-model-material-params model name (- index 1) (. quad 1) (. quad 2) (. quad 3) (. quad 4))))))
    ;; Ein ausdrückliches Shading-Modell liest nur seinen Zusatz: Die übrigen stehen auf null (auch über der glb, wie ein
    ;; Modell in Unreal), ihre Zeilen wirken nicht. Unbeleuchtet liest keinen; dort bleibt alles stehen.
    (let [shading (shading-of document)
          lit (and shading (not= shading "unlit"))
          off (fn [line] (and lit (not= shading line)))]
      (when lit
        (when (off "scatter") (engine.set-model-part-scatter model name 0 1 1 1))
        (when (off "coat") (engine.set-model-part-coat model name 0 0.05))
        (when (off "sheen") (engine.set-model-part-sheen model name 0 0 0))
        (when (off "grain") (engine.set-model-part-grain model name 0 0)))
      (when (and (not (off "sheen")) (or reset (usable document "sheen")))
        (let [rgb (color "sheen" "color")]
          (engine.set-model-part-sheen model name (and rgb (. rgb 1)) (and rgb (. rgb 2)) (and rgb (. rgb 3)))))
      (apply-additions engine model name document base (and lit shading)))
    ;; Vorschau: Was die Datei nicht nennt, stellt die Modelldatei wieder her; bei einem ausdrücklichen beleuchteten
    ;; Modell nur dessen Zusatz (die übrigen stehen schon auf null).
    (let [shading (shading-of document)
          lit (and shading (not= shading "unlit"))
          restore (fn [line] (and reset (not (mt.line-of document line)) (or (not lit) (= shading line))))]
      (when (restore "scatter") (engine.set-model-part-scatter model name))
      (when (restore "coat") (engine.set-model-part-coat model name))
      (when (restore "grain") (engine.set-model-part-grain model name)))))

(fn scroll-of [document]
  "Wirksame Geschwindigkeit, nil ohne Zeile. Eine einzelne Zahl gilt für u, eine leere Zeile hält an."
  (when (and document (usable document "uv-scroll") (active-material? document))
    (let [speed (field document "uv-scroll" "speed")]
      (if (= (type speed) :table) speed [(or speed 0) 0]))))

(fn apply-scroll [engine model name speed]
  (engine.set-model-part-uv-scroll model name (?. speed 1) (?. speed 2)))

(fn apply-values [model name document path compiled key]
  "Die Werte einer Datei am Teil dieses Namens, in fester Folge; wie von Hand mit denselben Setzern. Ein Material ohne
  angeschlossene Oberfläche wirkt nicht: Das Modell zeigt, was die glb (bzw. die Engine ohne Datei) gibt. compiled: die
  Übersetzung, nach der Werte und Uhren gehen (hold; die festgehaltene, nie hier neu gerechnet)."
  (when (decal-domain? document)
    (tell (.. path ": ein Decal-Material (surface domain=decal) wirkt nicht auf einem Modell")))
  (when (not (or (mt.output-off? document) (decal-domain? document)))
    (let [engine state.engine]
      (apply-properties engine model name document)
      ;; Der Graph: Programm und Karten stehen schon als Regel vor dem Laden (auch Bildknoten); hier die Uhren
      ;; und die Werte der Oberfläche.
      (when compiled (graph-apply.clocks engine compiled))
      ;; Bei gleichem Programm dürfen Vorgaben und Parameternamen aus der neuen Datei kommen.
      (apply-surface engine model name document compiled nil nil
                     (params.program-defaults (?. state.programs (or key (model-key model)) name) compiled)))))

(fn part-entries-of [place skip-links snapshot]
  "Die Einträge je Teil eines Modells (place-of): Die Engine fragt nach dem Namen, den sie kennt, die Suche und die
  Abfrage nennen Projektpfade."
  (let [engine state.engine
        model place.name
        ;; In der Neuladerunde ist der tatsächliche Vorratspfad bereits bestimmt.
        ;; Alle Teile gehören zu diesem Modell, auch bei mehreren Suchwurzeln.
        query (if memo (model-key model) model)
        names (if snapshot (or (. snapshot.local model) {}) (local-names place))
        count (engine.model-parts query)
        result []]
    (for [part 1 count]
      (let [material (engine.model-part-name query part)
            hit (lookup.find (or (?. snapshot :index) state.index) place.model names material)
            entry {: part : material}]
        (when hit
          (let [(chain) (if snapshot
                            (. snapshot.chains (or (and (= hit.why :model) (local-location place (lookup.file-name material)))
                                                   (location-of hit.path)))
                            (= hit.why :model)
                            (chain-of hit.path (local-location place (lookup.file-name material)))
                            (chain-of hit.path))]
            (set entry.file hit.path)
            (set entry.why hit.why)
            (set entry.shadows hit.shadows)
            ;; Die Kette glb → Elternmaterial → Abweichungen: Was das Elternmaterial nennt, gilt; was es nicht
            ;; nennt, bleibt bei der glb. Fehlt ein Elternteil oder führt die Kette im Kreis, wirkt die Datei nicht
            ;; (Meldung, Rückfall auf die glb).
            (set entry.chain chain)
            (set entry.document (and chain chain.merged))
            (set entry.parent (and chain (mt.parent-path (. chain.documents 1))))
            ;; Die Datei steht da, ihre Kette gilt aber nicht (fehlendes Elternmaterial, Kreis): Es gilt die glb.
            (set entry.broken (not chain))
            (set entry.path hit.path)
            ;; Das glb-Glied: die Mischart der glb unter der Kette, für die Übersetzung.
            (set entry.link (and (not skip-links) (active-material? entry.document) (link-at model material place)))))
        (table.insert result entry)))
    result))

(fn part-entries [given skip-links]
  "Je Teil des Modells (Nummer ab 1): {:part :material :file :why :path :document :shadows}; ohne Treffer nur
  Teil und Material. Der Modellname wird auf seinen Ort übersetzt (place-of); liegt er außerhalb des Projekts, gibt
  es keine Einträge."
  (let [place (place-of given)]
    (if place (part-entries-of place skip-links) [])))

;;; Gezeigter Stand: je Modell (model-key) und Material Dokument, Glied und Übersetzung, aus denen Bau und Werte
;;; stammen. F6 vergleicht immer damit, nie mit „zuletzt gelesen“. Die Übersetzung ist festgehalten: compiled-of
;;; ersetzt sie nach einer geänderten Knotengruppe am selben Dokument.

(local EMPTY (mt.read-text "material 1\n" "leer"))

(fn shown-of [model]
  "Je Modellplatz die zuletzt übernommenen Stände seiner Materialien."
  (let [key (model-key model)]
    (when (not state.shown) (set state.shown {}))
    (when (not (. state.shown key)) (tset state.shown key {:by {}}))
    (values (. state.shown key) key)))

(fn drop-timed []
  "Nimmt aus state.timed, was niemand mehr braucht: kein gezeigter Stand, kein gebautes Programm eines geladenen
  Modells (ganz vorgeladen fehlt ihm der Stand), kein Decal und keine gelesene Datei hält die Übersetzung (Ende von F6, reapply und Freigeben); sonst wüchse die Liste mit jedem F6."
  (when (next state.timed)
    (let [held {}]
      (each [_ shown (pairs (or state.shown {}))]
        (each [_ stand (pairs shown.by)] (when stand.compiled (tset held stand.compiled true))))
      (each [_ look (pairs (or (?. (rawget _G :__engine-decal-materials) :looks) {}))]
        (when look (tset held look.compiled true)))
      (each [key list (pairs (or state.programs {}))]
        (when (state.engine.model-valid? key)
          (each [name record (pairs list)]
            ;; Nennt der Stand dieselben Uhren, genügt er.
            (let [clocks (fn [compiled] (table.concat (or (?. compiled :clocks) []) " "))]
              (when (and record.compiled
                         (not= (clocks record.compiled) (clocks (?. state.shown key :by name :compiled))))
                (tset held record.compiled true))))))
      (each [_ by (pairs state.reading.compiled)]
        (each [_ compiled (pairs by)] (tset held compiled true)))
      (for [index (length state.timed) 1 -1]
        (when (not (. held (. state.timed index))) (tset (table.remove state.timed index) :clock-released true))))))

(fn load-round []
  (when (and _G.engine_dev_cleared state.engine.step-number
             (or state.freed (not= state.round-step (state.engine.step-number))) (not (state.engine.workspace-directory)))
    (let [(ok cause) (with-memo refresh-reading true)]
      (when (not ok) (error cause 0)))
    (drop-timed)
    (set state.rounds (+ (or state.rounds 0) 1))))

(fn forget-shown [model]
  (when state.shown
    (let [key (model-key model)
          previous (. state.shown key)]
      (tset state.shown key nil)
      previous)))

(fn stand-of [document link entry snapshot]
  "Der Stand aus einem Dokument (nil: keine Datei); was nicht wirkt (Oberfläche gelöst, Decal), zeigt die Modelldatei."
  (let [live (if (active-material? document) document EMPTY)]
    {:document (or document false) : live : link :chain (?. entry :chain) :path (?. entry :path)
     :compiled (when (graph-compiler.has-graph? live)
                 (if snapshot (reuse-compiled (?. snapshot.compiled live (. (chain-lib.mixing live link) :blend)))
                     (compiled-of live link)))}))

(fn faulty? [entry]
  "Kaputt heißt auch: mit Meldung gelesen (etwa eine halb gespeicherte Zeile), in der Datei oder ihrer Kette."
  (or entry.broken
      (and entry.chain
           (or (> (length entry.document.problems) 0)
               (accumulate [bad false _ document (ipairs entry.chain.documents) &until bad]
                 (> (length document.problems) 0))))))

;; Die Zeilen, die apply-rules als Regel vor dem Laden setzt: Wer dort eine ergänzt, ergänzt sie hier.
(local RULE-LINES {:derived true :parallax true :height true :sampler true})

(fn structure-of [stand derived]
  "Die Bauangaben eines Stands als Text: alles, was nur ein Bau zeigt (apply-rules). derived: Der Teil
  trägt abgeleitete Karten, gleich woher die Regel kommt."
  (let [{:live document : compiled} stand
        rules (icollect [_ line (ipairs document.lines)] (when (. RULE-LINES line.name) (line-signature line)))]
    (table.sort rules)
    (table.concat
     [(graph-compiler.signature {:maps (or (map-set document compiled) false) :sided (tostring (two-sided-of document))})
      (tostring (mt.value-at document "maps" "height"))
      (if compiled (.. (program-signature compiled) "\0" (tostring compiled.blend-rule) "\0"
                       (if (> (length compiled.errors) 0) "Fehler" "")) "")
      ;; Abgeleitete Karten setzen Rauheit und Metall beim Bau: Den Wert ohne Zeile kennt nur er, nicht der Setzer.
      (if (or derived (derived-rule document))
          (.. (type (mt.value-at document "surface" "rough")) "," (type (mt.value-at document "surface" "metal"))) "")
      (table.concat rules "\0")]
     "\0")))

(fn same-structure? [model name a b]
  (or (and (= a.document b.document) (= a.compiled b.compiled))
      (let [derived (state.engine.model-part-derived? model name)]
        (= (structure-of a derived) (structure-of b derived)))))

(fn hold [model shown entry link]
  "Vor den Werten beim Laden: Steht für das Material schon ein Stand (zweiter Name, vorgeladen und F6 danach), gilt er,
  wenn die Bauangaben der Datei von ihm abweichen oder sie kaputt ist; entry bekommt sein Dokument. Liefert das Glied und die
  Übersetzung, nach der die Werte gehen; lässt sich die Datei nicht übersetzen, false und den Grund."
  (let [held (. shown.by entry.material)
        (ok new) (if (and held shown.renewed) (values true held) (pcall stand-of entry.document link entry))]
    (if (not ok) (values link false new)
        (and held (or shown.renewed (faulty? entry) (not (same-structure? model entry.material held new))))
        (do (set entry.document (or held.document nil)) (values held.link held.compiled))
        (do (tset shown.by entry.material new) (values link new.compiled)))))

(fn note-shown [model shown record]
  "Der zuerst gebaute Stand, auch wenn ein zweiter Name das vorgeladene Modell zuerst aufstellt."
  (let [snapshot (?. record :reading)
        place (place-of model)]
    (each [_ entry (ipairs (if place (part-entries-of place false snapshot) []))]
      (when (not (. shown.by entry.material))
        (tset shown.by entry.material
              (if (?. record :bare) (stand-of nil)
                  (stand-of entry.document (or (?. record :applied-links entry.material) entry.link) entry snapshot)))))))

(fn after-load [given cached known-place]
  "Einmal je Laden eines Modells; Freigeben und neu Laden wendet wieder an. Die Uhren der time-Knoten prüft jeder Aufruf:
  Weltleeren setzt sie zurück und hält sie an. Der Ort des Modells kommt wie in before-load aus place-of; Setzer
  und Schlüssel nehmen den Namen, wie die Engine ihn kennt. Der Zwischenspeicher steht vor place-of."
  (each [_ compiled (ipairs state.timed)]
    (graph-apply.clocks state.engine compiled))
  (let [known (or cached (rules-of given))]
    (when (and (not (?. known :values)) (state.engine.model-valid? given))
      (let [record (or known {})
            place (or known-place (place-of given))
            applied {}]
        (set record.values true)
        (set record.loaded true)
        (tset state.rules given record)
        (when place
          (let [model place.name
                entries (part-entries-of place)
                ;; Vor dem ersten F6 braucht ein Modell ohne Materialdatei keinen Stand: note-shown holt ihn nach.
                bare (and (not state.reloaded)
                          (accumulate [none true _ entry (ipairs entries) &until (not none)] (= nil entry.document))
                          (not (and state.shown (next state.shown) (. state.shown (model-key given)))))
                (shown key) (when (not bare) (shown-of given))
                seen {}]
            (set record.bare bare)
            (each [_ entry (ipairs (if bare [] entries))]
              (when (not (. seen entry.material))
                (let [ruled (?. record :applied-links entry.material)
                      old-scroll (?. shown :by entry.material :scroll)]
                  ;; Auch bei abgelehnten Regeln kommen Glied und gezeigter Stand vom gebauten Modell.
                  (tset seen entry.material true)
                  (when ruled (tset applied entry.material ruled))
                  (let [(link compiled cause) (hold model shown entry (or ruled entry.link))]
                    ;; Nicht zu übersetzen: Es bleiben die Eigenschaften ohne Graph und die Meldung.
                    (when (and cause entry.document)
                      (safely entry.path apply-properties state.engine model entry.material entry.document)
                      (tell (.. entry.path ": " (tostring cause))))
                    (when (and entry.document (not= compiled false)
                               (safely entry.path apply-values model entry.material entry.document entry.path compiled key)
                               link (active-material? entry.document))
                      (tset applied entry.material link))
                    (when (not= compiled false)
                      (let [stand (. shown.by entry.material)
                            scroll (scroll-of entry.document)]
                        ;; Ein nur aufgeschriebener Stand (Vorladen) hat noch keinen angewandten UV-Wert.
                        (set stand.scroll old-scroll)
                        (when (and (or scroll old-scroll)
                                   (or (not= (?. scroll 1) (?. old-scroll 1))
                                       (not= (?. scroll 2) (?. old-scroll 2)))
                                   (safely (or entry.path model) apply-scroll state.engine model entry.material scroll))
                          (set stand.scroll scroll))))))))))
        (set record.reading nil)
        (set record.applied-links (when (next applied) applied))))))

(fn release-rules [model]
  "Mit dem Regeleintrag enden auch die angewandten Werte und glb-Glieder."
  (let [record (rules-of model)]
    (when record
      (let [key (model-key model)]
        (tset state.ordered key nil)
        (when (. state.books key) (book-lib.drop-initial (. state.books key)))
        (tset state.rules model :released)
        (tset state.released key true))
      (params.forget-layouts model)
      (forget-shown model)
      (when state.local (tset state.local model nil)))))

(fn decal-module []
  "decal_materials, wenn es Decals aus make gibt; auch wenn kein Skript es (nach F5) wieder geladen hat: Der Stand
  steht in _G."
  (or (. package.loaded :decal_materials)
      (let [known (rawget _G :__engine-decal-materials)]
        (when (and known known.live (next known.live)) (require :decal_materials)))))

(fn users-host []
  {:engine state.engine :key-of model-key :layers state.layers :links state.details
   :decal-path (fn [id] (let [decals (decal-module)] (and decals (decals.path-of id))))})

(fn values-of [model name stand]
  "Vergleicht die Wirkung der Wertsetzer, einschließlich UV-Versatz und Bauwerten abgeleiteter Karten."
  (let [calls []
        engine state.engine
        derived (engine.model-part-derived? model name)
        recorder (setmetatable {} {:__index
          (fn [_ key]
            (if (key:find "^set%-model%-")
                (fn [_ _ ...]
                  (when (not (and derived (or (= key :set-model-roughness) (= key :set-model-metal))
                                  (= nil (pick-values 1 ...))))
                    (table.insert calls (.. key (graph-compiler.signature [...])))))
                (. engine key)))})]
    (apply-properties recorder model name stand.live true)
    (apply-surface recorder model name stand.live stand.compiled true nil stand.compiled)
    (apply-scroll recorder model name (scroll-of stand.live))
    (table.concat calls "\0")))

(fn untranslated? [stand]
  "Ein Graph mit Übersetzungsfehler, auch aus einer kaputten oder fehlenden Knotengruppe, gilt wie eine mit Meldung
  gelesene Datei. Kein solcher Fehler ist ein Kabel, das allein wegen der wirksamen Mischart fällt
  (:context, depth-fade an einer deckenden glb): Die Datei ist heil, ein frisches Laden zeigt dieselbe Übersetzung
  (scene_depth, Fall reapply)."
  (and stand.compiled
       (accumulate [bad false _ problem (ipairs stand.compiled.errors) &until bad] (not problem.context))))

(fn spoiled? [chain compiled]
  "Ob ein Decal-Kandidat abgelehnt wird, nach der Regel der Modelle (faulty?, untranslated?). Das
  Dokument ist wie bei Modellen das zusammengelegte: Es trägt die Widersprüche über die Kette (orm-notes)."
  (or (faulty? {: chain :document chain.merged}) (untranslated? {: compiled})))

(fn target-stands [place shown due]
  (let [targets {}]
    (var changed false)
    (each [_ entry (ipairs (if place (part-entries-of place true) []))]
      (let [name entry.material]
        (when (not (. targets name))
          (let [old (or (. shown.by name) (stand-of nil))
                link (and (active-material? entry.document)
                          (if (and (not due) (active-material? old.document)) old.link (link-at place.name name place)))
                stand (when (not (faulty? entry)) (stand-of entry.document link entry))
                new (if (or (not stand) (untranslated? stand)) old stand)]
            (set new.scroll old.scroll)
            (tset targets name new)
            (when (and (not changed)
                       (or (not= old.document new.document) (not= old.compiled new.compiled)
                           (not= (link-print old.link) (link-print new.link))))
              (set changed (or (not (same-structure? place.name name old new))
                               (not= (values-of place.name name old) (values-of place.name name new))
                               (not= (graph-compiler.signature (?. old.compiled :param-list))
                                     (graph-compiler.signature (?. new.compiled :param-list))))))))))
    (values targets changed)))

(fn same-input? [before after]
  (and before
       (accumulate [same true name stand (pairs after) &until (not same)]
         (let [old (. before name)]
           (and old (= old.document stand.document) (= old.compiled stand.compiled)
                (= (link-print old.link) (link-print stand.link)))))
       (accumulate [same true name (pairs before) &until (not same)] (not= (. after name) nil))))

(fn affected? [key due changed]
  (or (. state.ordered key) due changed))

(fn apply-targets [model key targets]
  (each [name stand (pairs targets)]
    (when stand.document
      (apply-values model name stand.document (or stand.path model) stand.compiled key)
      (let [scroll (scroll-of stand.live)]
        (when scroll (apply-scroll state.engine model name scroll))
        (set stand.scroll scroll)))))

(fn renew [run group]
  "Schließt genau einen Modellplatz ab. Alle Schreibweisen teilen Bau, Rücknahme und Bestellung."
  (let [{: key : model : names : due} group
        engine state.engine
        shown (shown-of model)
        place (place-of model)
        (targets changed) (target-stands place shown due)
        height-due (and (rawget engine :material-file-height)
                        (accumulate [different false name stand (pairs targets) &until different]
                     (let [path (and stand.document (mt.value-at stand.document "maps" "height"))]
                       (and (= (type path) :string)
                            (let [(id held) (material-height model name path)] (and id (not= id held)))))))
        ;; Die Umgebung der Datei zeigt einen anderen angenommenen Inhalt als gebaut.
        environment-due (and (rawget engine :model-environment-due?)
                             (accumulate [different false name stand (pairs targets) &until different]
                               (let [path (and stand.live (usable stand.live "environment")
                                               (field stand.live "environment" "path"))]
                                 (and (= (type path) :string) (engine.model-environment-due? model name path)))))
        image-due (or height-due environment-due)]

    (if (not (affected? key (or due image-due) changed))
        (do (set shown.failure nil) (set shown.failed-input nil) (set shown.by targets))
        (let [book (book-lib.book-of model)
              old-programs (. state.programs key)
              out {:owner (or book.owner model) :calls [] :programs {} :links {}}
              old-layout (if (next (or old-programs {})) (params.layout-map model) {})
              undo []
              reject (fn [reason] (error reason 0))]
          (engine.model-decide model)
          (book-lib.take-initial book)
          (set book.owner out.owner)
          (var reported false)
          (var opened false)
          (var live false)
          (var required nil)
          (var revised targets)
          (var new-layout {})
          (fn close-rules []
            (when live (engine.set-model-rules-live model false) (set live false)))
          (fn attempt []
            (gather place out targets)
            (when out.failed (reject out.failed))
            (set required (book-lib.overlay book book.initial out.calls))
            (let [(diff quads) (book-lib.differences book required out.calls)
                  build (or due image-due (next diff) (not (engine.model-can-reset? model)))
                  ;; Ein Bau übernimmt die Vierer aus dem Register: Auch ein später gesetzter Vierer einer frühen Regel
                  ;; geht dorthin zurück. Ohne Bau stellt model-open die gebauten Vierer selbst zurück.
                  changes (icollect [_ id (ipairs diff)] id)]
              (when build (each [_ id (ipairs quads)] (table.insert changes id)))
              (when (next changes)
                (set live (engine.set-model-rules-live model true))
                (when (not live) (reject "geänderte Materialdatei braucht ein anderes Programm"))
                (each [_ id (ipairs changes)]
                  (let [old (. book.native id)
                        (ok cause) (book-lib.set-rule book model id (. required id))]
                    (when (not ok) (reject (or cause "Regel abgewiesen")))
                    (table.insert undo {: id : old})))
                (close-rules))
              (let [(accepted diagnosed) (engine.model-open model (if build true false))]
                (when (not accepted)
                  (set reported diagnosed)
                  (reject "Neuaufbau nach geänderter Materialdatei gescheitert")))
              (set opened true)
              ;; Ein neuer Bau kann neue Teile enthalten.
              (when due (set revised (target-stands place shown true)))
              (tset state.programs key out.programs)
              (book-lib.silently apply-targets model key revised)
              (when (next out.programs) (set new-layout (params.layout-map model)))
              (when (not (engine.model-close model true)) (reject "Kandidat wurde geschlossen"))
              (set opened false)))
          (let [(ok cause) (pcall attempt)]
            (if (not ok)
                (do
                  (when opened (engine.model-close model false))
                  (tset state.programs key old-programs)
                  (when (next undo)
                    (when (not live) (set live (engine.set-model-rules-live model true)))
                    (for [i (length undo) 1 -1]
                      (let [step (. undo i)] (book-lib.set-rule book model step.id step.old))))
                  (close-rules)
                  (free-programs out.programs old-programs)
                  (let [message (tostring cause)]
                    (when (or (not= shown.failure message) (not (same-input? shown.failed-input targets)))
                      (when (not reported) (tell (.. model ": " message "; es gilt der alte Stand") true)))
                    (set shown.failed-input targets)
                    (set shown.failure message)))
                (do
                  (set shown.by revised)
                  (set shown.renewed true)
                  (set shown.failure nil)
                  (set shown.failed-input nil)
                  (set book.native (book-lib.copy required))
                  (book-lib.back-to-initial book)
                  (free-programs old-programs out.programs)
                  (tset state.ordered key nil)
                  (when (not= (params.layout-text old-layout) (params.layout-text new-layout))
                    (tset run.moved key [old-layout new-layout]))
                  ;; Wie after-load beim frischen Laden: ein Glied je aktivem Material mit angewandten Werten, auch ohne
                  ;; Regelzeile (out.links kennt nur Dateien mit Regeln).
                  (let [links (collect [name stand (pairs revised)]
                                (when (and stand.document stand.link (active-material? stand.document))
                                  (values name stand.link)))]
                    (set out.applied (when (next links) links)))
                  (each [_ alias (ipairs names)]
                    (let [record (rules-of alias)]
                      (set record.loaded true)
                      (set record.values true)
                      (set record.reading nil)
                      (set record.bare nil)
                      (set record.applied-links out.applied)
                      (tset run.settled alias true))))))))))

(fn read-round [run given]
  (let [engine state.engine
        by {}
        groups []
        pending []]
    (when (and given (engine.model-valid? given) (not (rules-of given)))
      (tset state.rules given {:prepared true}))
    (when (and given (engine.model-valid? given)) (tset state.ordered (model-key given) true))
    (each [model record (pairs state.rules)]
      (when (= (type record) :table)
        (let [key (model-key model)
              group (. by key)]
          (if group
              (do (table.insert group.names model)
                  (when (and record.values (not (?. (rules-of group.model) :values))) (set group.model model)))
              (let [due (engine.model-due? model)]
                (if (or due (engine.model-valid? model))
                    (let [one {: key : model :names [model] : due}]
                      (tset by key one)
                      (table.insert groups one))
                    record.loaded (release-rules model)
                    record.prepared (table.insert pending model)))))))
    ;; Native Lader können Modelle ohne Eintrag in der Materialschicht aufstellen.
    (when (and (not given) (rawget engine :model-round-path))
      (var slot 1)
      (var model (engine.model-round-path slot))
      (while model
        (when (not= model "")
          (let [key (model-key model)]
            (when (and (not (. by key)) (engine.model-due? model))
              (tset state.rules model {:prepared true})
              (let [one {: key : model :names [model] :due true}]
                (tset by key one)
                (table.insert groups one)))))
        (set slot (+ slot 1))
        (set model (engine.model-round-path slot))))
    (when (and given (not (engine.model-valid? given)))
      (let [key (model-key given)] (when (. by key) (tset state.ordered key true))))
    (table.sort groups (fn [a b] (< a.key b.key)))
    (each [_ group (ipairs groups)]
      (let [shown (shown-of group.model)
            book (. state.books group.key)
            record (rules-of group.model)]
        ;; Ohne vorige Materialdatei ist der Vergleichsstand jedes Teils bereits bekannt:
        ;; target-stands nimmt dafür den leeren Stand und liest die aktuellen Namen und Dateien einmal.
        (when (and (not (next shown.by)) (not (?. record :bare))) (note-shown group.model shown record))
        (when book (book-lib.take-initial book))))
    (refresh-reading false)
    (set run.read true)
    (each [_ model (ipairs pending)] (safely model prepare-load model))
    (each [_ group (ipairs groups)]
      (let [(ok cause) (pcall renew run group)]
        (when (not ok)
          (engine.model-decide group.model)
          (tell (.. group.model ": " (tostring cause))))))))

(fn decal-round [run]
  "Lebende Decals folgen ihrer Datei (nach den Modellplätzen, vor allen Rückrufen; drop-timed sieht danach die neuen
  Fassungen). Eigene Runde: Wirft read-round vorher, folgen sie trotzdem; kam read-round nicht bis
  zur neuen Sicht auf die Dateien, holt sie diese nach."
  (let [decals (decal-module)]
    (when decals
      (when (not run.read) (refresh-reading false))
      (let [(ok changed) (pcall decals.refresh)]
        (if ok (set run.decals changed) (tell (.. "Decals: " (tostring changed))))))))

(fn begin-round [given]
  (let [run {:settled {} :moved {}}
        engine state.engine]
    (engine.model-round-begin)
    (set state.reloaded true)
    (let [(ok cause) (with-memo read-round run given)]
      (when (not ok)
        (each [name record (pairs state.rules)] (when (= (type record) :table) (engine.model-decide name)))
        (set run.error cause)))
    (let [(ok cause) (with-memo decal-round run)]
      (when (not ok) (tell (.. "Decals: " (tostring cause)) true)))
    run))

(fn finish-round [run]
  (let [(ok cause) (pcall (fn []
                            (set previous.documents {})
                            (set previous.chains {})
                            (set previous.compiled nil)
                            (params.forget-layouts)
                            (when (next run.moved) (params.move-all-own-params run.moved))
                            (let [scenes (. package.loaded :scenes)]
                              (when (and scenes (next run.settled)) (scenes.settle-all-params run.settled)))
                            (drop-timed)))]
    (state.engine.model-round-end)
    (users.note-models run.settled)
    (users.note-models (or run.decals {}))
    (when (not ok) (error cause 0))))

(var pending-round nil)
(var finish-call nil)
(fn reload-begin []
  "Vorhaken von F6 und --watch-assets: öffnet die Warteschlange der Träger und baut je Modellplatz ab, was sich
  geändert hat; reload-end schließt die Runde und ruft die Träger. Ein offener Arbeitsbereich überspringt beides."
  (when (not (state.engine.workspace-directory))
    (set finish-call (users.open-call (users-host)))
    (set pending-round (begin-round nil))))

(fn reload-end []
  (let [finish (or finish-call (users.open-call (users-host)))]
    (set finish-call nil)
    (finish (fn []
      (when pending-round
        (let [run pending-round]
          (set pending-round nil)
          (finish-round run)
          (when run.error (tell (.. "Neuladen abgebrochen: " (tostring run.error))))))
      (let [scenes (. package.loaded :scenes)] (when scenes (scenes.refresh users.note-renewed)))))))

(fn reapply [given]
  "Liest Materialdateien neu und baut jedes geänderte Modell ganz wie frisch geladen, given (ein Modellpfad) auch
  ohne Änderung; die Träger bekommen danach on-reload. Nur im Entwicklungsmodus und ohne offenen Arbeitsbereich."
  (if (not (state.engine.material-reload-allowed?))
      (tell "materials.reapply gibt es nur im Entwicklungsmodus.")
      (not (state.engine.workspace-directory))
    (users.outer (users-host)
      (fn []
        (let [run (begin-round given)]
          (finish-round run)
          (when run.error (error run.error 0)))))))

;;; Abfrage

(fn report [model]
  "Je Teil des Modells: {:part :material :file (Fundstelle) :why (:model, :shared) :shadows
  [verdeckte Dateien] :parent (Elternmaterial aus der Zeile parent)}; ohne Fund nur Teil und Material."
  (icollect [_ entry (ipairs (part-entries model))]
    {:part entry.part :material entry.material :file entry.file :why entry.why
     :shadows (or entry.shadows []) :parent entry.parent :broken entry.broken}))

(fn report-text [model]
  "report als Zeilen zum Lesen."
  (table.concat
   (icollect [_ row (ipairs (report model))]
     (.. row.part " " row.material ": "
         (if row.file
             (.. row.file (if (= row.why :model) " (Ordner des Modells)" " (gemeinsamer Ordner)")
                 (if row.parent (.. ", erbt von " row.parent) "")
                 (if row.broken ", Kette abgelehnt, es gilt die glb" "")
                 (if (> (length row.shadows) 0) (.. ", verdeckt " (table.concat row.shadows " ")) ""))
             "aus der glb (keine Datei dieses Namens)")))
   "\n"))

;;; Einhängen

(fn pack-results [...]
  "Die Rückgabewerte eines Aufrufs samt ihrer Zahl; ein Wrapper gibt sie unverändert weiter (auch null Werte)."
  (doto [...] (tset :n (select :# ...))))

(fn unpack-results [results]
  (unpack results 1 results.n))

(fn sync-root []
  "Bei einem Projektwechsel gelten ab dem Öffnen die neuen Materialdateien und Modellnamen."
  (let [root (project-root)]
    (when (not= root state.root)
      (set state.root root)
      (params.forget-layouts)
      (set state.freed nil)
      (set state.round-step (and state.engine.step-number (state.engine.step-number)))
      (forget-links)
      (set state.rules {})
      (do
        (each [key book (pairs state.books)]
          (if (not (state.engine.model-valid? key)) (forget-book key key)
              (do
                (when (next book.script)
                  (state.engine.set-model-rules-live key true)
                  (each [id (pairs book.script)]
                    (when (= (?. book.native id :from) :script) (book-lib.set-rule book key id nil)))
                  (state.engine.set-model-rules-live key false))
                (each [_ call (pairs book.script)] (book-lib.unhold call))
                (book-lib.drop-initial book)
                (set book.script {})
                (set book.refused {})
                (when (not (next book.native)) (tset state.books key nil))))))
      (set state.ordered {})
      (set state.released {})
      (set stamps {})
      (set previous.documents {})
      (set previous.chains {})
      (set previous.compiled nil)
      (set state.shown {})
      (set state.local {})
      (set state.documents {})
      (set state.chains {})
      (set group-read nil)
      (set state.reading (reading))
      (read-shared)
      true)))

(fn load-rules [path known]
  (when (not (?. known :values))
    (let [record (when (= :table (type known)) known)
          valid (state.engine.model-valid? path)]
      (if valid
          (let [known-slot
                (when (or (and (not record) (next state.rules)) (and (?. record :reading) (not= record.reading state.reading)))
                  (let [key (model-key path)
                        shown (?. state.shown key)]
                    (or (and shown (next shown.by))
                        (let [owner (if record path
                                        (accumulate [found nil name other (pairs state.rules) &until found]
                                          (when (and (= :table (type other)) (= key (model-key name))) name)))]
                          (when owner (note-shown owner (shown-of path) (rules-of owner)))
                          owner))))]
            ;; Nur ein zweiter Name übernimmt den bekannten Bau. Ein eigener Platz bekommt seine Regeln.
            (when (not record)
              (if known-slot (remember-rules path {} true) (prepare-load path true))))
          (do
            (load-round)
            (when (and (or state.freed (= known :released))
                       (or (not _G.engine_dev_cleared) (state.engine.workspace-directory)))
              (read-shared)
              (set state.freed nil))
            (if (or (= known :released) (and (next state.released) (. state.released (model-key path)))
                    (and record record.reading (not= record.reading state.reading)))
                (prepare-load path)
                (not (?. record :prepared)) (prepare-load path)))))))

(fn finish-load [path known place ...]
  (after-load path (and (= :table (type known)) known) place)
  ...)

(fn wrap-load [exports name after?]
  (let [original (. exports name)]
    (tset exports name
          (fn [path ...]
            (if (= (type path) :string)
                (let [known (. state.rules path)
                      place (load-rules path known)]
                  (if after? (finish-load path known place (original path ...)) (original path ...)))
                (original path ...))))))

(fn follow-carriers [exports]
  "Merkt Streuschichten und Fernfassungen, die die Engine nicht nennt. Je Tabelle engine einmal: Ein neu geladenes
  materials.fnl an derselben wickelt nicht doppelt. Verbindungen leben wie die der Engine über das Weltleeren hinaus."
  (when (not= state.followed exports)
    (set state.followed exports)
    (let [{: scatter-layer : remove-scatter : set-model-detail} exports]
      (when scatter-layer
        (set exports.scatter-layer (fn [path ...]
                                     (let [layer (scatter-layer path ...)]
                                       (when (not= layer nil) (tset state.layers layer path))
                                       layer))))
      (when remove-scatter
        (set exports.remove-scatter (fn [layer ...]
                                      (when (not= layer nil) (tset state.layers layer nil))
                                      (remove-scatter layer ...))))
      (when set-model-detail
        (set exports.set-model-detail
             (fn [near far distance ...]
               (let [results (pack-results (set-model-detail near far distance ...))
                     name (if (= (type far) :string) (far:match "^(.-) *$") "")]
                 (tset state.details (model-key near)
                       (when (and (not= name "") (> (or (tonumber distance) 0) 0)) (model-key name)))
                 (unpack-results results))))))))

(fn move-to-slots []
  "Einmal nach F5 von einem älteren Stand: Die Tabellen je Modell trugen dort die physische Datei als Schlüssel (ohne sie,
  etwa #mesh<N>, den Namen), jetzt den Platz (model-key). Jede wird aus den bekannten Namen neu gebaut, je Platz mit
  eigener Kopie; was schon unter dem Platz steht, gilt, und was kein Name beansprucht (Projektwechsel), bleibt, wo es ist."
  (when (not state.slots)
    (set state.slots true)
    (each [_ field (ipairs [:programs :map-rules :blend-rules])]
      (when (. state field)
        (let [old (. state field)
              new {}
              claimed {}]
          (each [name (pairs state.rules)]
            (let [physical (state.engine.asset-canonical name)
                  key (model-key name)
                  before (if (and (= (type physical) :string) (not= physical "")) physical name)
                  list (or (. old key) (. old before))]
              (tset claimed before true)
              (when (and list (not (. new key)))
                (tset new key (collect [part record (pairs list)]
                                part (if (= (type record) :table) (collect [k v (pairs record)] k v) record))))))
          (each [key list (pairs old)]
            (when (not (or (. claimed key) (. new key))) (tset new key list)))
          (tset state field new))))))

(fn adopt-file-rules []
  "Übernimmt nach F5 die Karten- und Mischregeln älterer Fassungen einmal in das Buch ihres Modellplatzes."
  (let [remember (fn [key name setter value]
                   (when (not= value nil)
                     (let [book (or (. state.books key) {:native {} :script {} :refused {}})
                           call (book-lib.call-of setter name nil value)]
                       (set call.from :file)
                       (when (not (. book.native call.key)) (tset book.native call.key call))
                       (tset state.books key book))))]
    (each [key parts (pairs (or state.map-rules {}))]
      (each [name part (pairs parts)]
        (when part.maps (remember key name :set-model-maps part.maps))
        (remember key name :set-model-two-sided part.sided)))
    (each [key parts (pairs (or state.blend-rules {}))]
      (each [name mode (pairs parts)] (remember key name :set-model-blend-rule mode)))
    (set state.map-rules nil)
    (set state.blend-rules nil)))

(fn install [exports]
  "Hängt die Schicht ein; der Bestand der gemeinsamen Ordner wird beim ersten Einhängen gelesen (F5 kommt hier wieder
  an, der Bestand bleibt wie der lokale bis reapply)."
  (set state.engine exports)
  (move-to-slots)
  (adopt-file-rules)
  (book-lib.install exports state.books model-key)
  (set _G.engine-assets-reloaded reload-end)
  ;; Ältere F5-Stände können schon Modellregeln tragen, ohne sich die Projektwurzel gemerkt zu haben.
  (when (and (not state.root) (next state.rules))
    (set state.root (project-root)))
  (when exports.on-clear
    (exports.on-clear :material-links
      (fn []
        (each [layer (pairs state.layers)] (tset state.layers layer nil))
        (when (not (sync-root))
          (forget-links)
          ;; Geladene Modelle bleiben beim Weltleeren erhalten. Ein Vorladen kann noch in der Warteschlange sein.
          (each [model record (pairs state.rules)]
            (when (= :table (type record))
              (if (exports.model-valid? model) (set record.loaded true)
                  record.loaded (do (release-rules model) (set state.freed true)))))))))
  (let [open-workspace exports.open-workspace]
    (when open-workspace
      (set exports.open-workspace
           (fn [...]
             (let [results (pack-results (open-workspace ...))]
               (when (. results 1) (sync-root))
               (unpack-results results))))))
  (when (not state.on)
    (set state.on true)
    (read-shared))
  (when (and (= state.round-step nil) exports.step-number) (set state.round-step (exports.step-number)))
  (when exports.text-model-release (exports.text-model-release (fn [] (exports.release-unused-models))))
  (wrap-load exports :spawn true)
  (wrap-load exports :preload false)
  (wrap-load exports :scatter-layer true)
  (follow-carriers exports)
  (let [set-model exports.set-model]
    (set exports.set-model (fn [entity path ...]
                             (let [known (and (= (type path) :string) (. state.rules path))
                                   place (when (= (type path) :string) (load-rules path known))
                                   result (set-model entity path ...)]
                               (when (= (type path) :string) (after-load path (and (= :table (type known)) known) place))
                               result))))
  (let [release exports.release-unused-models]
    (set exports.release-unused-models
         (fn [...]
           (let [loaded (icollect [model record (pairs state.rules)]
                          (when (and (= :table (type record)) (exports.model-valid? model)) model))
                 count (release ...)]
             (when (> count 0)
               (each [_ model (ipairs loaded)]
                 (when (not (exports.model-valid? model)) (release-rules model)))
               ;; Wie der lokale Bestand: Was freigegeben ist, liest den gemeinsamen Ordner beim nächsten Laden neu.
               (set state.freed true)
               (drop-timed))
             count))))
  exports)

(params.link {: state : tell : place-of : part-entries-of : program-signature : compiled-of : model-key})

{: install : reload-begin : report : report-text : reapply : project-text : outside-project? : apply-additions : apply-properties
 : apply-surface : apply-values : chain-of : compiled-of : tell : map-set
 :params-of params.params-of :set-entity-params params.set-entity-params :param-quad params.param-quad
 :set-param params.set-param :clear-param params.clear-param :set-model-param params.set-model-param
 : two-sided-of : file-blend : group-reader : compile-graph : surface-domain : link-of : forget-links : spoiled?}
