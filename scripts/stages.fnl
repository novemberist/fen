;; Bühnen je Entity: Namen statt Nummern. Die Engine kennt Bühnen als Nummern
;; 1 bis 15 (0 ist die Welt); Skripte und Dateien nennen sie mit einem Namen (:inventory). Eine Nummer wird beim ersten
;; Gebrauch eines Namens vergeben, die kleinste freie. Die Zuordnung übersteht F5 und das Weltleeren
;; (_G.__engine-stages); `forget` gibt eine Nummer frei.
;;
;; Öffentlich über engine.fnl und things.fnl: set-entity-stage, entity-stage, set-view-environment (Umgebung
;; aus Datei für eine Bühnenansicht: set-environment unten). Dieses Modul bindet weder engine noch einen Teil ein
;; (engine.fnl bindet es ein); es kennt nur den Leser der Dateien (environment_text.fnl, ohne Engine).
(local environment-text (require :environment_text))

(local most 15)

(local state (or (rawget _G :__engine-stages)
                 (let [fresh {:by-name {} :by-number {}}]
                   (rawset _G :__engine-stages fresh)
                   fresh)))

(fn world? [name]
  (or (= name nil) (= name :world)))

(fn known [name]
  "Die Nummer der Bühne name (0 für nil und :world), ohne eine neue zu vergeben; nil, wenn der Name keine hat."
  (if (world? name) 0 (. state.by-name name)))

(fn number [name]
  "Die Nummer der Bühne name (0 für nil und :world); ein neuer Name bekommt die kleinste freie Nummer. Liefert nil
  und den Grund, wenn name kein Text ist oder alle 15 Nummern vergeben sind."
  (if (world? name) 0
      (not= (type name) :string) (values nil (.. "Bühne: Der Name ist kein Text (" (tostring name) ")"))
      (. state.by-name name) (. state.by-name name)
      (do
        (var free nil)
        (for [n 1 most]
          (when (and (= free nil) (= (. state.by-number n) nil))
            (set free n)))
        (if free
            (do
              (tset state.by-name name free)
              (tset state.by-number free name)
              free)
            (values nil (.. "Bühne: Alle " most " Nummern sind vergeben (stages.forget gibt eine frei)"))))))

(fn name-of [n]
  "Der Name der Bühne mit der Nummer n; nil für die Welt und für Nummern ohne Namen."
  (. state.by-number n))

(fn forget [name]
  "Gibt die Nummer der Bühne name frei. Entities, die noch dort stehen, bleiben dort (unter der Nummer); wer die
  Nummer danach bekommt, teilt sie mit ihnen. Deshalb erst die Entities zurückstellen."
  (let [n (. state.by-name name)]
    (when n
      (tset state.by-name name nil)
      (tset state.by-number n nil))))

(fn names []
  "Alle vergebenen Namen, nach Nummer geordnet."
  (let [list []]
    (for [n 1 most]
      (when (. state.by-number n)
        (table.insert list (. state.by-number n))))
    list))

;; Was eine Bühne von einer .environment übernimmt (Eintrag, Feld). Alles Übrige, das die Datei nennt, wirkt auf einer
;; Bühne nicht (kein Nebel, Himmel, Wolken, Wetter, keine Schatten) oder gehört der Welt (Tonwertkurve, Look).
(local used {"sun" {"direction" true "color" true}
             "ambient" {"color" true}
             "sky" {"zenith" true "horizon" true "ground" true}
             "exposure" {"factor" true "compensation" true}})

(fn ignored-fields [named]
  "Die genannten Einträge und Felder, die eine Bühne nicht übernimmt, als Wörter: ganzer Eintrag („fog“) oder Feld
  („sun.shadows“), in Schemafolge."
  (let [words []]
    (each [_ entry (ipairs environment-text.entries)]
      (let [seen (. named entry.name)]
        (when seen
          (let [take (. used entry.name)
                rest []]
            (each [_ field (ipairs entry.fields)]
              (when (and (. seen field.name) (not (and take (. take field.name))))
                (table.insert rest field.name)))
            (if (not take)
                (when (> (length rest) 0) (table.insert words entry.name))
                (each [_ field (ipairs rest)] (table.insert words (.. entry.name "." field))))))))
    words))

(fn light-of-file [text source]
  "Die Werte für set-view-light aus dem Text einer .environment (nur die Felder, die die Datei nennt) und die Wörter der
  Einträge und Felder, die eine Bühne nicht übernimmt; nil und den Grund bei einer fehlerhaften Datei."
  (let [(all named) (environment-text.read-environment text source)]
    (if (not all)
        (values nil named)
        (let [light {}
              has (fn [entry field] (and (. named entry) (. named entry field)))]
          (when (has "sun" "direction") (set light.sun (. all "sun" "direction")))
          (when (has "sun" "color") (set light.sun-color (. all "sun" "color")))
          (when (has "ambient" "color") (set light.ambient (. all "ambient" "color")))
          (when (or (has "sky" "zenith") (has "sky" "horizon") (has "sky" "ground"))
            (set light.sky [(. all "sky" "zenith") (. all "sky" "horizon") (. all "sky" "ground")]))
          (when (or (has "exposure" "factor") (has "exposure" "compensation"))
            (set light.exposure (* (. all "exposure" "factor") (^ 2 (. all "exposure" "compensation")))))
          (values light (ignored-fields named))))))

(fn set-environment [view path set-light]
  "Übernimmt die Teilmenge einer .environment für die Bühnenansicht view: sun.direction, sun.color, ambient.color,
  sky.zenith/horizon/ground (nur als Licht, der Himmel wird nicht gezeichnet) und exposure.factor/compensation (Faktor mal
  2^EV) gehen an set-light (set-view-light); was die Datei sonst nennt, meldet eine einzige Zeile. Felder, die die Datei
  nicht nennt, behalten ihren Wert. Liefert true (und die Wörter des Nichtübernommenen) oder nil und den Grund."
  (let [file (io.open path :rb)]
    (if (not file)
        (values nil (.. path ": nicht lesbar"))
        (let [text (file:read (+ environment-text.max-bytes 1))]
          (file:close)
          (let [(light ignored) (light-of-file (or text "") path)]
            (if (not light)
                (values nil ignored)
                (do
                  (when (> (length ignored) 0)
                    (print (.. "Bühne: " path ": wirkt auf einer Bühne nicht: " (table.concat ignored ", "))))
                  (if (set-light view light)
                      (values true ignored)
                      (values nil (.. "set-view-environment: Ansicht " (tostring view) " zeigt keine Bühne"))))))))))

{: known : number : name-of : forget : names :most most : light-of-file : set-environment}
