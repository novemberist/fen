;; Decals mit Material: Eine .material mit `surface domain=decal` bestimmt das Aussehen eines Decals, wie ein
;; Decal-Material in Unreal. Grundfarbe, Deckkraft und Eigenleuchten malen über die Fläche; Rauheit, Metall und Normale
;; ändern die Fläche darunter vor dem Licht (Pfützen, nasse Flecken, Kratzer). Die Komponente decal (areas.fnl) und decals.fnl (:material) gehen hierüber.
;;
;;   (local decal-materials (require :decal_materials))
;;   (decal-materials.look "assets/decals/puddle.material")   ; übersetzt, einmal je Lauf; nil mit Meldung
;;   (decal-materials.make look {:tint [r g b a] :far :angle})  ; neues Decal der Engine (Nummer) oder nil
;;   (decal-materials.refresh)                                  ; F6 und reapply (materials.fnl): lebende Decals folgen
;; Neu laden: refresh führt jede geänderte Datei an allen lebenden Decals nach, die make angelegt hat; ein Fehler der Datei lässt alle beim angenommenen Stand (Regel der Modelle, spoiled?).
(local mt (require :material_text))
(local mg (require :material_graph))
(local materials (require :materials))
(local graph-apply (require :material_apply))

;; Je Datei die übersetzte Fassung (über F5 hinweg, wie die Programme in material_apply). looks: Pfad → Fassung oder
;; false. Bildknoten (Rauschen, Muster, Rampe, Holz im Decal) sind Programmkarten mit Bildnamen, kein Satz.
;; live: Nummer → {:serial (Entstehung) :path :tint (Tönung des Aufrufers) :behind (fehlt ein Setzer)}.
(local state (or (rawget _G :__engine-decal-materials)
                 (let [fresh {:looks {}}]
                   (rawset _G :__engine-decal-materials fresh)
                   fresh)))
(when (not state.live) (set state.live {}))
;; refused: Pfad → {:chain :compiled :effect} der Fassung, die die Engine abwies (set-decal-material false, kein
;; Wurf): Dieselbe Kette oder dieselbe Wirkung wird nicht erneut gesetzt und nicht erneut gemeldet.
(when (not state.refused) (set state.refused {}))

(fn engine [] (require :engine))

(fn wired? [compiled port]
  "Ob an diesem Eingang der Oberfläche ein Kabel wirkt (out.surface-wires der Übersetzung, nicht die Zeilen)."
  (= true (. (or compiled.surface-wires {}) port)))

(fn number-at [document field fallback]
  (let [value (mt.value-at document "surface" field)]
    (if (= (type value) :number) value fallback)))

(fn color-at [document field fallback]
  (let [value (mt.value-at document "surface" field)]
    (if (and (= (type value) :table) (= (length value) 3)) value fallback)))

(fn translate [path strict]
  "Die Fassung einer Datei: {:program :maps :base :rough :metal :emission :writes :multiply :params :compiled :chain
  :path :incomplete}. strict (Kandidat bei F6): eine Datei mit Meldung oder Übersetzungsfehler (materials.spoiled?) und
  ein voller Programmvorrat liefern nil; sonst (look) trägt eine Fassung ohne ihr Programm :incomplete, das nächste F6
  holt es nach. Den Programmbesitz nimmt sie als Letztes, davor darf alles werfen."
  (let [chain (materials.chain-of path)
        document (and chain chain.merged)]
    (if (not document) nil
        (mt.output-off? document) (do (materials.tell (.. path ": Oberfläche nicht angeschlossen, das Decal wirkt nicht"))
                                      nil)
        ;; Eine ungültige Zeile surface wirkt nicht, auch ihre Domäne nicht (wie materials.decal-domain?).
        (not= (materials.surface-domain document) "decal")
        (do (materials.tell (.. path ": kein Decal-Material (surface domain=decal)")) nil)
        (let [compiled (materials.compiled-of document)
              blend (mt.value-at document "surface" "blend")
              maps []
              base-wired (wired? compiled "base")
              rough-metal (or (wired? compiled "rough") (wired? compiled "metal")
                              (not= nil (mt.value-at document "surface" "rough"))
                              (not= nil (mt.value-at document "surface" "metal")))
              normal (wired? compiled "normal")
              color (or base-wired (not= nil (mt.value-at document "surface" "base")) (not (or rough-metal normal)))
              emission (color-at document "emission" [0 0 0])
              glows (or (wired? compiled "emission") (> (+ (. emission 1) (. emission 2) (. emission 3)) 0))
              base (if base-wired [1 1 1] (color-at document "base" [1 1 1]))
              ;; Deckkraft 1, wenn ein Kabel an ihr wirkt (out.alpha :live), sonst das Feld.
              opacity (if (= (?. compiled :alpha :kind) :live) 1 (number-at document "opacity" 1))]
          ;; Je Platz ein Schichtbild; :path ist bei mehreren Dateien eine Liste.
          (each [_ map (ipairs (mg.program-maps compiled.maps))]
            (tset maps map.slot {:path map.image :numeric (= map.space :numeric)}))
          (when (and (= blend "multiply") (or rough-metal normal))
            (materials.tell (.. path ": multiply gilt nicht für Decals vor dem Licht (Rauheit, Metall, Normale); "
                                "die Farbe übermalt")))
          (when (and blend (not= blend "multiply") (not= blend "translucent"))
            (materials.tell (.. path ": Decals kennen nur blend=translucent oder multiply")))
          (if (and strict (materials.spoiled? chain compiled)) nil
              (let [entry (when compiled.program (graph-apply.program-of (engine) compiled.program))]
                (if (and strict compiled.program (not entry))
                    (do (materials.tell (.. path ": Programmvorrat voll, die Decals bleiben beim bisherigen Stand") true)
                        nil)
                    (do (when entry (tset entry.owners (.. "decal|" path) true))
                        {:program (?. entry :id) : compiled :clocks compiled : maps : chain : path
                         :incomplete (when (and compiled.program (not entry)) true)
                         :base [(. base 1) (. base 2) (. base 3) opacity]
                         :rough (if (wired? compiled "rough") 1 (number-at document "rough" 1))
                         :metal (if (wired? compiled "metal") 0 (number-at document "metal" 0))
                         : emission :multiply (= blend "multiply")
                         :writes (+ (if color 1 0) (if rough-metal 2 0) (if normal 4 0) (if glows 8 0))
                         :params compiled.params}))))))))

(fn look [path]
  "Die übersetzte Fassung einer Decal-Materialdatei, einmal je Lauf und Datei; nil mit Meldung."
  (let [known (. state.looks path)]
    (if (not= known nil) (or known nil)
        (let [result (translate path)]
          (tset state.looks path (or result false))
          result))))

(fn material-of [given]
  {:program given.program :maps given.maps :rough given.rough :metal given.metal :emission given.emission
   :writes given.writes :params given.params})

(fn paint [e id given tint]
  "Farbe des Decals: Grundfarbe und Deckkraft der Datei mal Tönung des Aufrufers."
  (let [color (icollect [k value (ipairs given.base)] (* value (or (. tint k) 1)))]
    (e.set-decal-color id (. color 1) (. color 2) (. color 3) (or (. color 4) 1))))

(fn make [given options]
  "Legt ein Decal der Engine mit der Fassung given an (ohne eigenes Bild; Bilder sind Programmkarten), setzt Material,
  Farbe (Basis mal options.tint) und Mischart samt options.far und options.angle (0: Vorgabe der Engine); die Lage setzt
  der Aufrufer. Liefert die Nummer oder nil. refresh führt das Decal nach, solange seine Nummer dasselbe nennt."
  (let [e (engine)
        o (or options {})
        tint (or o.tint [1 1 1 1])
        id (e.decal "")]
    (when id
      ;; Uhren der time-Knoten laufen (das Weltleeren hält sie an; je Anlegen wieder an).
      (graph-apply.clocks e given.clocks)
      (e.set-decal-material id (material-of given))
      (paint e id given tint)
      (e.set-decal-look id given.multiply (or o.far 0) (or o.angle 0))
      (when given.path (tset state.live id {:serial (e.decal-serial id) :path given.path : tint}))
      id)))

(fn path-of [id]
  "Die Datei des lebenden Decals id, wenn make es angelegt hat (für die Träger in material_users.fnl)."
  (let [entry (. state.live id)]
    (when (and entry (= entry.serial ((. (engine) :decal-serial) id))) entry.path)))

(fn let-go [e one other]
  "Gibt den Besitz decal|<Pfad> der Fassung one frei, außer other nennt dasselbe Programm (derselbe Besitzschlüssel)."
  (when (and one one.program
             (not= (graph-apply.program-key one.compiled) (graph-apply.program-key (?. other :compiled))))
    (graph-apply.release e "decal" one.path one.compiled)))

(fn effect [given by-key]
  "Die Wirkung einer Fassung; by-key nennt das Programm über seinen Besitzschlüssel statt der Nummer (für die gemerkte
  Abweisung: deren Programm ist längst freigegeben, ein neues kann eine andere Nummer tragen)."
  (mg.signature {:program (if (and by-key given.program) (graph-apply.program-key given.compiled) given.program)
                 :maps given.maps :base given.base :rough given.rough :metal given.metal
                 :emission given.emission :writes given.writes :multiply given.multiply :params given.params}))

(fn finish [e id given old whole]
  "Nach angenommenem Material: Farbe nur bei anderer Grundfarbe (die Skriptfarbe bleibt sonst), Mischart nur bei
  anderem multiply; whole (Nachziehen) setzt beide."
  (when (or whole (not= (mg.signature given.base) (mg.signature old.base)))
    (paint e id given (. state.live id :tint)))
  (when (or whole (not= given.multiply old.multiply)) (e.set-decal-look id given.multiply 0 0)))

(fn follow-one [e id given old whole]
  "Setzt given an einem Decal. Liefert, ob das Material angenommen ist, den Fehler danach (dann :behind) und, ob die
  Engine es abwies (set-decal-material false, kein Wurf)."
  (let [(ok taken) (pcall #(e.set-decal-material id (material-of given)))]
    (if (not (and ok taken)) (values false (if ok "set-decal-material liefert false" taken) ok)
        (let [(done cause) (pcall finish e id given old whole)]
          (tset (. state.live id) :behind (when (not done) true))
          (values true (when (not done) cause))))))

(fn catch-up [e path ids given]
  "Decals mit :behind bekommen den geltenden Stand ganz, mit allen Setzern."
  (each [_ id (ipairs ids)]
    (when (and given (. state.live id :behind))
      (let [(taken trouble) (follow-one e id given given true)]
        (when (not taken) (tset (. state.live id) :behind true))
        (when trouble (materials.tell (.. path ": ein Decal folgt noch nicht (" (tostring trouble) ")") true))))))

(fn follow [e path ids changed]
  "Eine Datei bei F6: gleiche Kette nichts; Kandidat abgelehnt alles alt; gleiche Wirkung stumm; sonst alle Decals,
  absteigend. Nach dem ersten angenommenen Material gilt der Kandidat, ein späterer Fehler macht das Decal :behind.
  Übersetzt wird vor translate nur bei gleicher Kette (dann ist sie schon als Decal-Material geprüft), eine Fassung
  ohne ihr Programm (:incomplete) gilt nie als gleich."
  (let [old (. state.looks path)
        chain (materials.chain-of path)
        refused-before (?. state.refused path)
        same-chain (or (and old (not old.incomplete) chain (= chain old.chain)
                            (= (materials.compiled-of chain.merged) old.compiled))
                       (and refused-before chain (= chain refused-before.chain)
                            (= (materials.compiled-of chain.merged) refused-before.compiled)))
        candidate (when (not same-chain) (translate path true))]
    (if (not candidate) (catch-up e path ids old)
        ;; Dieselbe Wirkung wie die abgewiesene Fassung (etwa neu übersetzt, weil Fehler des Umfelds, :context, jede
        ;; Übersetzung erneuern): nicht erneut setzen, nicht erneut melden.
        (and refused-before (= (effect candidate true) refused-before.effect))
        (do (let-go e candidate old) (catch-up e path ids old))
        (and old (= (effect old) (effect candidate)))
        (do (tset state.looks path candidate) (tset state.refused path nil) (let-go e old candidate)
            (catch-up e path ids candidate))
        (do
          (var taken false)
          (var refused false)
          (var by-engine false)
          (var trouble nil)
          (each [_ id (ipairs ids) &until refused]
            (let [(material cause engine-no) (follow-one e id candidate (or old candidate)
                                                         (or (not old) (. state.live id :behind)))]
              (if material (set taken true)
                  taken (tset (. state.live id) :behind true)
                  (do (set refused true) (set by-engine engine-no)))
              (set trouble (or trouble cause))))
          (if taken
              (do (tset state.looks path candidate)
                  (tset state.refused path nil)
                  (graph-apply.clocks e candidate.clocks)
                  (let-go e old candidate)
                  (tset changed path true)
                  (when trouble
                    (materials.tell (.. path ": nicht jedes Decal folgt (" (tostring trouble) "); das nächste F6 holt es nach") true)))
              (do (let-go e candidate old)
                  ;; Nur eine Abweisung der Engine wird gemerkt; ein Wurf versucht es beim nächsten F6 wieder.
                  (if by-engine
                      (do (tset state.refused path {: chain :compiled candidate.compiled :effect (effect candidate true)})
                          (materials.tell (.. path ": die Engine weist die neue Fassung ab (" (tostring trouble)
                                              "), die Decals bleiben beim bisherigen Stand") true))
                      (materials.tell (.. path ": die neue Fassung ließ sich nicht setzen (" (tostring trouble)
                                          "), die Decals bleiben beim bisherigen Stand; das nächste F6 versucht es wieder") true))
                  (catch-up e path ids old)))))))

(fn refresh []
  "F6 und reapply (aus materials.read-round): Lebende Decals aus make folgen ihrer Datei. Einträge, deren Nummer
  inzwischen ein anderes Decal trägt, entfallen; eine Datei ohne lebendes Decal gibt ihren Besitz frei und liest beim
  nächsten Aufstellen neu. Liefert die Pfade, deren neue Fassung gilt (Menge für on-reload)."
  (let [e (engine)
        by {}
        changed {}]
    (each [id entry (pairs state.live)]
      (if (= (e.decal-serial id) entry.serial)
          (let [ids (or (. by entry.path) [])] (tset by entry.path ids) (table.insert ids id))
          (tset state.live id nil)))
    (each [path given (pairs state.looks)]
      (when (not (. by path))
        (let-go e given nil)
        (tset state.looks path nil)
        (tset state.refused path nil)))
    (let [paths (icollect [path (pairs by)] path)]
      (table.sort paths)
      (each [_ path (ipairs paths)]
        (let [ids (. by path)]
          (table.sort ids (fn [a b] (> a b)))
          (let [(ok cause) (pcall follow e path ids changed)]
            (when (not ok) (materials.tell (.. path ": " (tostring cause)) true))))))
    changed))

{: look : make : refresh : path-of}
