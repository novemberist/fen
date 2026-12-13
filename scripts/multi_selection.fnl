;; Mehrfachauswahl in Listen und Rastern wie im Dateimanager: Klick wählt, Strg+Klick schaltet um, Umschalt+Klick wählt
;; einen Bereich ab dem Anker; dazu Tastenschritte über die sichtbaren Zeilen. Ohne Darstellung, ohne Engine.
;; Tasten kommen als Namen (:up, :page-down …), Umschalten als Wahrheitswerte (`mods-ctrl?`, `mods-shift?` lesen die
;; SDL-Bits).
(import-macros {: mutable-struct} :types-macros)
(local bit (require :bit))

(mutable-struct MultiSelection [marks primary anchor])

(fn multi-selection []
  "Leere Auswahl (marks[i] ist wahr, wenn Zeile i gewählt ist; primary: zuletzt gewählte Zeile, 0: keine)."
  (MultiSelection [] 0 0))

(fn mods-ctrl? [mods]
  "Ob in den SDL-Tastenumschaltern Strg gehalten ist (links oder rechts)."
  (not= (bit.band (or mods 0) 0xc0) 0))

(fn mods-shift? [mods]
  (not= (bit.band (or mods 0) 3) 0))

(fn selection-clear [selection]
  (each [index _ (ipairs selection.marks)]
    (tset selection.marks index false))
  (set selection.primary 0))

(fn selection-pick [selection index ctrl shift]
  "Zeile index anklicken. Mit shift (und Anker): Bereich Anker..index, mit ctrl zusätzlich zum Bestehenden; mit
  ctrl allein: umschalten; sonst: nur diese Zeile. Liefert die Hauptzeile."
  (for [i 1 index]
    (when (= (. selection.marks i) nil) (tset selection.marks i false)))
  (if (and shift (> selection.anchor 0))
      (do (when (not ctrl) (selection-clear selection))
          (for [i (math.min selection.anchor index) (math.max selection.anchor index)]
            (tset selection.marks i true))
          (set selection.primary index))
      ctrl
      (do (tset selection.marks index (not (. selection.marks index)))
          (set selection.primary (if (. selection.marks index) index 0))
          (when (= selection.primary 0)
            (each [i selected (ipairs selection.marks)]
              (when selected (set selection.primary i))))
          (set selection.anchor index))
      (do (selection-clear selection)
          (tset selection.marks index true)
          (set selection.primary index)
          (set selection.anchor index)))
  selection.primary)

(fn selection-selected? [selection index]
  (= (. selection.marks index) true))

(fn selection-count [selection]
  (accumulate [count 0 _ selected (ipairs selection.marks)]
    (if selected (+ count 1) count)))

(fn selection-indices [selection]
  "Neue Liste der gewählten Zeilen in aufsteigender Folge."
  (icollect [index selected (ipairs selection.marks)]
    (when selected index)))

(fn selection-all [selection count]
  "Alle Zeilen 1 bis count wählen."
  (for [i 1 count]
    (tset selection.marks i true))
  (set selection.primary (if (> count 0) count 0))
  (set selection.anchor (if (> count 0) 1 0)))

(fn list-target [visible primary action page]
  "Zeile, die eine Taste ansteuert. visible: Liste der sichtbaren Zeilennummern, primary: die Hauptzeile, action
  :up :down :home :end :page-up :page-down, page: Zeilen je Seite. nil bei einer anderen Taste oder ohne Zeilen."
  (let [count (length visible)]
    (var position 0)
    (each [i index (ipairs visible)]
      (when (= index primary) (set position i)))
    (let [target (if (= action :up) (- position 1)
                     (= action :down) (+ position 1)
                     (= action :home) 1
                     (= action :end) count
                     (= action :page-up) (- position page)
                     (= action :page-down) (+ position page)
                     nil)]
      (when (and target (> count 0))
        (. visible (math.max 1 (math.min target count)))))))

(fn keep-visible [first position page]
  "Neue oberste Zeile (ab 0), damit die Zeile an der Stelle position (ab 1) in einem Fenster von page Zeilen
  steht."
  (var top (math.max 0 (math.min first (- position 1))))
  (when (> position (+ top page)) (set top (- position page)))
  top)

{: MultiSelection : multi-selection : mods-ctrl? : mods-shift? : selection-clear : selection-pick
 : selection-selected? : selection-count : selection-indices : selection-all : list-target : keep-visible}
