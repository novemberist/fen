;; Den übersetzten Materialgraphen anwenden, über die Skript-API: Regel des Materialprogramms samt Programmkarten (auch
;; Bildnamen recipe:… der Bildknoten) vor dem Laden, Uhren nach dem Laden. Spiel (materials.fnl) und Editor
;; (editor_material.fnl) gehen denselben Weg.
;;
;;   (apply.program-rule engine "kiste.glb" "Holz" compiled)   ; vor dem Laden; liefert die Programmkennung oder nil
;;   (apply.release engine "kiste.glb" "Holz" compiled)        ; gibt die Fassung dieses Besitzers frei
;; Mit einer wirksamen Maske (masked) trägt die Regel dazu das Schattenprogramm (:shadow).
;;   (apply.clocks engine compiled)                           ; nach dem Laden: Uhren der time-Knoten
(local mg (require :material_graph))

;; Je Programmstand eine Kennung und seine Besitzer („Modell|Materialname“). Über F5 hinweg. Gibt der letzte Besitzer frei,
;; fällt das Programm aus dem Vorrat: Ein Wert eines color-Knotens erzeugte sonst je Fassung ein Programm, das nie
;; freigegeben wurde, und nach 256 (MAX_UV_PROGRAMS) fiele die Regel weg.
(local programs (or (rawget _G :__engine-material-graph-program-store)
                    (let [fresh {}] (rawset _G :__engine-material-graph-program-store fresh) fresh)))

(fn owner-of [model name]
  (.. (tostring model) "|" (tostring name)))

(fn signature-of [spec shadow]
  "Schlüssel eines Programmstands: Bild- und Schattenprogramm zusammen. Dasselbe Bildprogramm kommt mit und
  ohne Maske vor (blend und masked lesen dasselbe Kabel); sonst hinge der Schatten an der Ladefolge."
  (if shadow (.. (mg.signature spec) "|shadow|" (mg.signature shadow)) (mg.signature spec)))

(fn program-of [engine spec shadow]
  "Der Eintrag {:id id :owners {} :shadow id-oder-nil} zu einem Programmstand; angelegt beim ersten Mal. shadow: das
  Programm der Maske im Schatten (compiled.shadow-program); es folgt dem Bildprogramm, aus dessen Graph es stammt,
  und fällt mit ihm. Scheitert sein Anlegen, bleibt der Schatten voll (die Engine meldet den Grund)."
  (let [key (signature-of spec shadow)
        known (. programs key)]
    (or known
        (let [id (engine.material-program spec)]
          (when id
            (let [entry {:id id :owners {} :shadow (and shadow (engine.material-program shadow))}]
              (tset programs key entry)
              entry))))))

(fn program-key [compiled]
  "Der Schlüssel einer Fassung: der Programmstand, sonst nil."
  (if (= (type compiled) :string) compiled
      (and compiled compiled.program (signature-of compiled.program compiled.shadow-program))))

(fn release [engine model name compiled]
  "Gibt die Fassung dieses Besitzers frei; ohne Besitzer verschwindet das Programm aus dem Vorrat. compiled ist der
  übersetzte Stand (oder sein Schlüssel, siehe program-key). Andere Besitzer derselben Fassung behalten sie."
  (let [key (program-key compiled)
        entry (and key (. programs key))]
    (when entry
      (tset entry.owners (owner-of model name) nil)
      (when (not (next entry.owners))
        (tset programs key nil)
        (engine.remove-material-program entry.id)
        (when entry.shadow (engine.remove-material-program entry.shadow))))
    true))

(fn program-rule [engine model name compiled params]
  "Regel des Materialprogramms samt Programmkarten; ohne Programm keine Regel (die Modellregel bleibt). Liefert die
  Programmkennung; lehnt die Engine die Regel ab (false, Modell schon geladen), nil und keinen neuen Besitzer: Was sie
  nicht annahm, ist nicht gebaut. Wer das Programm schon besaß, behält es. Beim Zurückrollen enthält params die
  zuvor wirksamen Vierer der Regel."
  (if compiled.program
      (let [entry (program-of engine compiled.program compiled.shadow-program)
            owner (owner-of model name)
            owned (and entry (. entry.owners owner))]
        (if (not entry) nil
            (do
              (tset entry.owners owner true)
              ;; Je Platz ein Schichtbild (mehrere Dateien: :image als Liste).
              (each [_ map (ipairs (mg.program-maps compiled.maps))]
                (engine.set-model-program-map model name map.slot {:image map.image :color-space (or map.space :color)
                                                                   :wrap :repeat :filter :linear :mips true}))
              ;; Die Werte der Parameter (Vorgabe der Knoten, Zeile param) als Vierer der Regel. depth-fade liest
              ;; scene-distance; die Regel braucht dann die Tiefenkopie (:scene-depth true). Die wirksame Maske stanzt
              ;; auch den Schatten aus (Programm am selben Teil).
              (let [options {:color entry.id :shadow entry.shadow}]
                (set options.params (or params compiled.params))
                (when compiled.scene-depth (set options.scene-depth true))
                (if (not= false (engine.set-model-material-program model name options)) entry.id
                    (do (when (not owned) (release engine model name compiled))
                        nil))))))
      nil))

(fn drop-maps [engine model name old new]
  "Entfernt nur Programmkarten der alten Fassung, deren Platz die neue nicht belegt."
  (when (?. old :maps)
    (let [kept (collect [_ map (ipairs (mg.program-maps (?. new :maps)))] map.slot true)]
      (each [_ map (ipairs (mg.program-maps old.maps))]
        (when (not (. kept map.slot)) (engine.set-model-program-map model name map.slot nil))))))

(fn clocks [engine compiled]
  "Die Uhren der time-Knoten laufen mit der Zeit; ein Wert des Spiels bleibt."
  (each [_ clock (ipairs compiled.clocks)]
    (when (= (engine.material-clock-rate clock) 0)
      (engine.set-material-clock clock (engine.material-clock clock) 1))))

{: program-rule : drop-maps : release : program-key : clocks : program-of}
