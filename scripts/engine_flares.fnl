;; Gezielte Flares (api_flares.f90): Profile aus Datentabellen, Quellen an einem Ort, einer Lampe oder der Sonne.
;; Die Dauerblendung ist ein Umgebungswert (`lens glare`). Alle Setzer liefern bei ungültigen Werten false und ändern
;; nichts.
(local c (require :engine_c))
(local {: made} (require :engine_base))

(local kinds {:disc 0 :ring 1 :star 2 :star3 3 :star4 4})
(local profile-keys {:version true :space true :elements true})
(local element-keys {:kind true :axis true :size true :aspect true :color true :strength true})

(fn unknown-key [tbl known]
  "Der kleinste Schlüssel (als Text), der nicht in known steht, oder nil; in fester Folge, gleich in jedem Lauf."
  (var found nil)
  (each [key (pairs tbl)]
    (let [name (tostring key)]
      (when (and (not (. known key)) (or (= found nil) (< name found)))
        (set found name))))
  found)

(fn color? [v]
  (and (= (type v) :table) (= (type (. v 1)) :number) (= (type (. v 2)) :number) (= (type (. v 3)) :number)
       (= (unknown-key v {1 true 2 true 3 true}) nil)))

(fn element-problem [e i]
  (if (not= (type e) :table) (.. "Element " i " ist keine Tabelle")
      (unknown-key e element-keys) (.. "Element " i ": unbekannter Schlüssel " (unknown-key e element-keys))
      (= (. kinds e.kind) nil) (.. "Element " i ": unbekannte Art " (tostring e.kind))
      (not= (type e.axis) :number) (.. "Element " i ": axis fehlt")
      (not= (type e.size) :number) (.. "Element " i ": size fehlt")
      (and (not= e.aspect nil) (not= (type e.aspect) :number)) (.. "Element " i ": aspect ist keine Zahl")
      (and (not= e.strength nil) (not= (type e.strength) :number)) (.. "Element " i ": strength ist keine Zahl")
      (and (not= e.color nil) (not (color? e.color))) (.. "Element " i ": color braucht drei Zahlen")
      nil))

(fn profile-problem [data]
  (if (not= (type data) :table) "keine Tabelle"
      (unknown-key data profile-keys) (.. "unbekannter Schlüssel " (unknown-key data profile-keys))
      (not= data.version 1) (.. "Version " (tostring data.version) " unbekannt (erwartet 1)")
      (not= data.space :linear-rec709) "space muss \"linear-rec709\" sein"
      (not= (type data.elements) :table) "elements fehlt"
      (let [n (length data.elements)]
        (if (= n 0) "keine Elemente"
            (> n 8) (.. n " Elemente, höchstens 8")
            (unknown-key data.elements (collect [i (ipairs data.elements)] (values i true)))
            "elements ist keine dichte Folge"
            (accumulate [problem nil i e (ipairs data.elements) &until problem]
              (element-problem e i))))))

(fn flare-profile [data]
  "Profil aus einer Datentabelle (etwa (engine.load-data \"assets/flares/sun.lua\")): version 1, space \"linear-rec709\",
  elements als dichte Folge von höchstens acht {:kind :disc|:ring|:star|:star3|:star4 :axis :size [:aspect 1]
  [:color [1 1 1]] [:strength 1]}. Liefert die Kennung oder nil und den Grund; nur beim Laden rufen."
  (let [problem (profile-problem data)]
    (if problem
        (values nil (.. "Flare-Profil: " problem))
        (let [profile (made (c.engine_flare_profile_create))]
          (if (= profile nil)
              (values nil "Flare-Profil: alle 16 Plätze belegt")
              (let [bad (accumulate [bad nil i e (ipairs data.elements) &until bad]
                          (let [color (or e.color [1 1 1])]
                            (when (not (c.engine_flare_profile_add profile (. kinds e.kind) e.axis e.size (or e.aspect 1)
                                                                    (. color 1) (. color 2) (. color 3)
                                                                    (or e.strength 1)))
                              i)))]
                (if bad
                    (do (c.engine_remove_flare_profile profile)
                        (values nil (.. "Flare-Profil: Element " bad " außerhalb der Grenzen")))
                    profile)))))))

(fn flare [profile]
  "Quelle mit einem Profil: anfangs ohne Ort (aus), weiß, Stärke 1. Kennung oder nil."
  (when profile (made (c.engine_flare_create profile))))

(fn set-flare-position [flare x y z radius]
  "Ort in der Welt und Radius der Leuchtfläche (Vorgabe 0,1; bis dahin verdeckt das eigene Modell nicht)."
  (c.engine_flare_set_position flare x y z (or radius 0.1)))

(fn set-flare-light [flare light]
  "Bindet an eine Lampe; nil löst die Bindung."
  (c.engine_flare_set_light flare (or light -1)))

(fn set-flare-sun [flare on]
  "Die Sonne statt eines Orts; false nimmt sie zurück."
  (c.engine_flare_set_sun flare (not= on false)))

(fn set-flare-color [flare red green blue]
  (c.engine_flare_set_color flare red green blue))

(local places [:none :world :light :sun])
(fn flare-place [flare]
  ":none, :world, :light oder :sun; nil, wenn es die Quelle nicht gibt."
  (. places (+ (c.engine_flare_place flare) 1)))

(fn flare-count [what]
  "Belegte Quellen, mit :profiles die belegten Profile."
  (c.engine_flare_count (if (= what :profiles) 1 0)))

{: flare-profile
 :remove-flare-profile c.engine_remove_flare_profile
 :flare-profile-size c.engine_flare_profile_size
 : flare
 :remove-flare c.engine_remove_flare
 : set-flare-position
 :set-flare-radius c.engine_flare_set_radius
 : set-flare-light
 : set-flare-sun
 :set-flare-strength c.engine_flare_set_strength
 : set-flare-color
 : flare-place
 : flare-count}
