;; Filter und Volumenabfragen (api_queries.f90), feste Ergebnisadressen ohne Tabellen/Closures je Schritt.
(local c (require :engine_c))
(local fixed-result (require :engine_buffers))
(local read-filter (fixed-result :body_filter "void (*)(int)" c.engine_body_filter))
(local hit-values (c.engine_query_values))
(local ids (c.engine_query_ids))
(local info (c.engine_query_info))
;; -2 heißt in der Engine „die zuletzt gesetzte Ausschlussliste“ (engine.set-query-exclusions); Kennungen sind nie negativ.
(local listed -2)

(fn volume-query [mode ax ay az bx by bz radius dx dy dz reach membership mask ignore static-only]
  "Kapsel um die Strecke a-b; 0 Überlappung, 1 Abstand bis reach, 2 Translation um delta.
  Liefert gespeicherte Anzahl oder nil und Fehlercode. Filtervorgabe 1/-1, ignore eine Entitykennung oder :listed
  für die Ausschlussliste (engine.set-query-exclusions)."
  (let [count (c.engine_volume_query mode ax ay az bx by bz radius (or dx 0) (or dy 0) (or dz 0)
                                   (or reach 0) (or membership 1) (or mask -1)
                                   (if (= ignore :listed) listed (or ignore -1))
                                   (and (not= static-only nil) (not= static-only false)))]
    (if (>= count 0) count (values nil count))))

(fn overlap-sphere [x y z radius membership mask ignore static-only]
  "Überlappung einer Kugel; danach query-hit und query-info lesen."
  (volume-query 0 x y z x y z radius 0 0 0 0 membership mask ignore static-only))
(fn overlap-capsule [ax ay az bx by bz radius membership mask ignore static-only]
  "Überlappung einer Kapsel mit beliebiger fester Richtung."
  (volume-query 0 ax ay az bx by bz radius 0 0 0 0 membership mask ignore static-only))
(fn distance-sphere [x y z radius reach membership mask ignore static-only]
  "Oberflächenabstände bis reach; Überlappungen liefern Abstand null und eigene Tiefe."
  (volume-query 1 x y z x y z radius 0 0 0 reach membership mask ignore static-only))
(fn distance-capsule [ax ay az bx by bz radius reach membership mask ignore static-only]
  "Oberflächenabstände einer Kapsel bis reach."
  (volume-query 1 ax ay az bx by bz radius 0 0 0 reach membership mask ignore static-only))
;; blocking wahr liefert den ersten sperrenden Treffer (Modus 3 der Engine).
(fn cast-mode [blocking] (if blocking 3 2))
(fn cast-sphere [x y z radius dx dy dz membership mask ignore static-only blocking]
  "Kugel linear um den vollen Weg delta bewegen; keine Änderung der Welt. blocking wie bei cast-box."
  (volume-query (cast-mode blocking) x y z x y z radius dx dy dz 0 membership mask ignore static-only))
(fn cast-capsule [ax ay az bx by bz radius dx dy dz membership mask ignore static-only blocking]
  "Kapsel linear bewegen, ohne ihre Richtung zu drehen. blocking wie bei cast-box."
  (volume-query (cast-mode blocking) ax ay az bx by bz radius dx dy dz 0 membership mask ignore static-only))
;; Achsenparalleler Kasten um c mit halben Ausdehnungen h (endlich, >= 0; null bleibt null), feste Ausrichtung.
(fn volume-box [mode cx cy cz hx hy hz dx dy dz reach membership mask ignore static-only]
  (let [count (c.engine_volume_query_box mode cx cy cz hx hy hz (or dx 0) (or dy 0) (or dz 0)
                                       (or reach 0) (or membership 1) (or mask -1)
                                       (if (= ignore :listed) listed (or ignore -1))
                                       (and (not= static-only nil) (not= static-only false)))]
    (if (>= count 0) count (values nil count))))
(fn overlap-box [cx cy cz hx hy hz membership mask ignore static-only]
  "Überlappung eines achsenparallelen Kastens (halbe Ausdehnungen h >= 0); danach query-hit und query-info lesen."
  (volume-box 0 cx cy cz hx hy hz 0 0 0 0 membership mask ignore static-only))
(fn distance-box [cx cy cz hx hy hz reach membership mask ignore static-only]
  "Oberflächenabstände eines achsenparallelen Kastens bis reach; Überlappungen liefern Abstand null und eigene Tiefe."
  (volume-box 1 cx cy cz hx hy hz 0 0 0 reach membership mask ignore static-only))
(fn cast-box [cx cy cz hx hy hz dx dy dz membership mask ignore static-only blocking]
  "Achsenparallelen Kasten linear um den vollen Weg delta bewegen, ohne ihn zu drehen; keine Änderung der Welt.
  blocking wahr: der erste sperrende Treffer je Körper. Ein Treffer, nach dem der Weg nicht tiefer ins Ziel führt
  (wegbewegen, gleiten, streifen, aus einer Überlappung heraus), zählt nicht, auch nicht die Anfangsberührung; ein
  späterer Treffer im selben Netz bleibt sichtbar. Aus freier oder leicht eingesunkener Lage darf der Weg bis zur
  Duldung eintauchen (1e-7 m, fern vom Ursprung vier float32-Schritte), sonst sperrt er wie ohne die Angabe."
  (volume-box (cast-mode blocking) cx cy cz hx hy hz dx dy dz 0 membership mask ignore static-only))
(fn set-body-solid [entity solid]
  "Netzkörper (body-mesh) als Festkörper: overlap-box, overlap-sphere und overlap-capsule zählen den Raum hinter seinen
  Flächen als belegt (Status 2), auch die Punktprüfung mit halben Ausdehnungen 0. Normalen zeigen ins Freie: Bei einem
  Fels nach außen (innen belegt), bei einer Levelhülle um Räume nach innen (außen belegt). Nur geschlossene, einheitlich
  ausgerichtete Netze; sonst Meldung und false. solid false oder nil nimmt es zurück. Kontakte, Strahlen, Abstand und
  Cast sehen weiter die Fläche."
  (c.engine_body_set_solid entity (= solid true)))
(fn query-info []
  "Gespeicherte Anzahl, Gesamtzahl, Überlauf, Fehlercode, Körper-, Knoten- und Dreiecktests."
  (values (. info 0) (. info 1) (. info 2) (. info 3) (. info 4) (. info 5) (. info 6)))
(fn query-hit [index]
  "Treffer ab 1: Kennung, Status, Fraction, Weg, Abstand, Tiefe, Punkt xyz, Normale xyz, Teil,
  Untergrund, Dreiecknummer, Rückseite. nil bei ungültigem Index. Bis zur nächsten Abfrage gültig."
  (when (and (>= index 1) (<= index (. info 0)) (= index (math.floor index)))
    (let [v (* (- index 1) 10) i (* (- index 1) 6)]
      (values (. ids i) (. ids (+ i 1)) (. hit-values v) (. hit-values (+ v 1)) (. hit-values (+ v 2)) (. hit-values (+ v 3))
              (. hit-values (+ v 4)) (. hit-values (+ v 5)) (. hit-values (+ v 6))
              (. hit-values (+ v 7)) (. hit-values (+ v 8)) (. hit-values (+ v 9))
              (. ids (+ i 2)) (. ids (+ i 3)) (. ids (+ i 4)) (not= (. ids (+ i 5)) 0)))))
(fn set-body-filter [entity membership mask visible solver]
  "Filter 32 Bit und unabhängige Flags; ohne Flags beide an. visible=false gilt auch für raycast, raycast-zones und
  raycast-all (samt Zonen der Figur); raycast-body und Radstrahlen bleiben ungefiltert."
  (c.engine_body_set_filter entity (or membership 1) (or mask -1) (not= visible false) (not= solver false)))
(fn body-filter [entity]
  "Mitgliedschaft, Maske, Abfragesichtbarkeit und Löserbeteiligung."
  (let [f (read-filter entity)]
    (values (. f 0) (. f 1) (not= (. f 2) 0) (not= (. f 3) 0))))

{: volume-query : overlap-sphere : overlap-capsule : distance-sphere : distance-capsule
 : cast-sphere : cast-capsule : overlap-box : distance-box : cast-box
 : query-info : query-hit : set-body-filter : body-filter : set-body-solid
 :body-solid c.engine_body_solid
 :max-query-hits 64}
