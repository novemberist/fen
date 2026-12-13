;; Was alle Teile des Moduls engine brauchen (scripts/engine.fnl führt die Teile engine_*.fnl zusammen): der Platz zu
;; einer Kennung und die kleinen Helfer für „was nicht da ist, ist nil“. Dieses Modul ist kein Teil der Tabelle, die
;; Skripte sehen; engine_entities.fnl reicht slot weiter. Skripte binden engine ein, nicht diese Datei.
(local c (require :engine_c))
(local ffi (require :ffi))

(local slot-mask (- (c.engine_entity_capacity) 1))

;; Fennels eigenes band würde beim Vorab-Übersetzen zum Operator & neuerer Lua-Versionen, den LuaJIT nicht kennt.
(local bit-and (. (require :bit) :band))
(local bit (require :bit))

;; Je Platz die Kennung der Entity, die dort gerade lebt.
(local handles (c.engine_entity_handles))

(fn slot [entity]
  "Platz der Entity in den Arrays der Engine; nil, wenn es sie nicht oder nicht mehr gibt. Die Kennung trägt über
  dem Platz ihre Generation, und nur die Kennung, die gerade an ihrem Platz eingetragen ist, gilt."
  (when (and (not= entity nil) (>= entity 0))
    (let [place (bit-and entity slot-mask)]
      (when (= (. handles place) entity) place))))

(fn whole? [v low high]
  "Prüft eine Ganzzahl zwischen low und high einschließlich, bevor die FFI sie übernimmt."
  (and (= (type v) :number) (= v (math.floor v)) (>= v low) (<= v high)))

;; Was nicht da ist, ist nil: Die Engine meldet ein misslungenes Anlegen mit einer negativen Nummer und eine fehlende
;; Höhe mit einem sehr kleinen Wert; Skripte sollen beides mit when und or abfragen können wie alles andere.
(fn made [id]
  "Die Nummer von etwas Angelegtem, oder nil, wenn es nicht angelegt wurde."
  (when (>= id 0) id))

(fn height-or-nil [value]
  "Eine Höhe, oder nil, wo die Engine keine kennt."
  (when (> value -1e8) value))

(fn text [pointer]
  "Der Text an der Adresse als Zeichenkette, oder nil ohne Adresse. Die Engine überschreibt ihn beim nächsten Aufruf,
  der Text liefert: sofort kopieren (das geschieht hier)."
  (when (not= pointer nil) (ffi.string pointer)))

(fn layer-mask [layers what]
  "Lichtebenen als Maske: layers ist eine Folge von Ebenen 1 bis 8 ([1 3]); leer: keine Ebene. Anderes ist ein
  Fehler mit what im Text."
  (when (or (not= (type layers) :table)
            (accumulate [odd false key (pairs layers) &until odd]
              (not (and (= (type key) :number) (>= key 1) (<= key (length layers))))))
    (error (.. what ": Lichtebenen als Folge von Zahlen 1 bis 8, nicht " (tostring layers)) 3))
  (var mask 0)
  (each [_ layer (ipairs layers)]
    (when (not (and (= (type layer) :number) (= layer (math.floor layer)) (>= layer 1) (<= layer 8)))
      (error (.. what ": Lichtebene " (tostring layer) " gibt es nicht (1 bis 8)") 3))
    (set mask (bit.bor mask (bit.lshift 1 (- layer 1)))))
  mask)

(fn layer-list [mask]
  "Die Ebenen einer Maske als aufsteigende Folge; nil bei negativer Maske (kein solches Ding)."
  (when (>= mask 0)
    (icollect [_ layer (ipairs [1 2 3 4 5 6 7 8])]
      (when (not= 0 (bit.band mask (bit.lshift 1 (- layer 1)))) layer))))

(fn code-of [names name what]
  (let [code (. names name)]
    (when (= code nil)
      (error (.. "unbekannte " what ": " (tostring name)) 3))
    code))

;; Zählt ausdrückliche Fokuswünsche aus `focus-element` (Leser: `ui_text`); gehört nicht zur Skript-API.
(local focus-wishes {:count 0})

{: slot : whole? : made : height-or-nil : text : code-of : focus-wishes : layer-mask : layer-list}
