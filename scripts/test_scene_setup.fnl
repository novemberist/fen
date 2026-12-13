;; Drehbuch zu Szenen aus Szenendateien als Text: aufstellen (Spielkomponente, geschachtelte Szene, Marke), Abzug der
;; Szene über ein frisch aufgestelltes Exemplar legen (snapshots), die geänderte Datei nachführen (refresh: dieselben
;; Things, neue Lage aus der Datei, Neues kommt, Fehlendes geht) und freigeben. Die Dateien schreibt das Drehbuch nach
;; build/tmp/scene_setup/. Am Ende steht eine Zeile mit dem Ergebnis.
(import-macros {: mutable-struct} :types-macros)
(local engine (require :engine))
(local {: Thing : position : set-position : despawn : alive? : entity-count} (require :things))
(local scenes (require :scenes))
(local snapshots (require :snapshots))
(local saves (require :saves))

;; Die Spielkomponente, die die Szenendatei nennt.
(mutable-struct Crate Thing [entity name weight])

(local directory "build/tmp/scene_setup")
(local path (.. directory "/yard.scene"))
(local child-path (.. directory "/lamp.scene"))
(local state {})
(var passed 0)
(var failed 0)

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "scene_setup: FEHLER: " text)))))

(fn write [file text]
  (let [handle (assert (io.open file :wb))]
    (handle:write text)
    (handle:close)))

(fn near? [what x y z]
  (let [(px py pz) (position what)]
    (and px (< (math.abs (- px x)) 0.001) (< (math.abs (- py y)) 0.001) (< (math.abs (- pz z)) 0.001))))

(fn entity-block [id name x extra]
  (.. "entity " id " \"" name "\"\n  transform position=" x ",0.5,0\n  model path=assets/models/ball.obj\n" (or extra "")))

(fn yard-text [crate-x with-stone?]
  (.. "scene 1\n"
      (entity-block "0000000000a1" "Kiste" crate-x "  Crate weight=3\n")
      (entity-block "0000000000a2" "Kristall" 2)
      (if with-stone? (entity-block "0000000000a3" "Stein" 6) "")
      "entity 0000000000a4 \"Start\"\n  transform position=0,0,5\n"
      "entity 0000000000a5 \"Lampe\"\n  transform position=10,0,0\n  scene path=" child-path "\n"))

(fn _G.init []
  (os.execute (.. "mkdir -p " directory))
  (write child-path (.. "scene 1\n" (entity-block "0000000000b1" "Birne" 0)))
  (write path (yard-text 0 false))
  (set state.before (entity-count))
  (set state.yard (scenes.instantiate path {:camera false})))

(var tick 0)
(fn _G.update [_dt]
  (set tick (+ tick 1))
  (when (= tick 1)
    (let [yard state.yard
          crate (scenes.find yard "Kiste")
          lamp (scenes.find yard "Lampe")]
      (check "die Szene steht" (not= yard nil))
      (check "die Spielkomponente kommt als Struct mit Feld aus der Datei"
             (and crate (= crate.name "Kiste") (= (tonumber crate.weight) 3) (alive? crate.entity)))
      (check "by-id findet dasselbe wie find" (= (. yard.by-id "0000000000a1") crate))
      (check "eine leere Entity ist eine Marke mit Ort" (= (type (. (scenes.find yard "Start") :position)) :table))
      (check "die geschachtelte Szene steht an der Stelle ihrer Entity"
             (and lamp (= (length yard.children) 1) (near? (scenes.find lamp "Birne") 10 0.5 0)))
      (check "drei Modelle sind neu in der Welt" (= (- (entity-count) state.before) 3))
      ;; Abzug: die Kiste woanders, der Kristall eingesammelt; über saves als Text hin und zurück.
      (set-position crate 1 2 3)
      (despawn (scenes.find yard "Kristall"))
      (set state.saved (saves.decode (saves.encode (snapshots.capture yard) 1)))
      (scenes.release yard)
      (check "nach release ist nichts von der Szene übrig" (= (entity-count) state.before))
      (set state.yard (scenes.instantiate path {:camera false}))))
  (when (= tick 2)
    (let [yard state.yard]
      (check "frisch aufgestellt steht die Kiste wie in der Datei" (near? (scenes.find yard "Kiste") 0 0.5 0))
      (snapshots.restore yard state.saved)
      (check "der Abzug setzt die Kiste an ihren gespeicherten Ort" (near? (scenes.find yard "Kiste") 1 2 3))
      (check "der Abzug nimmt den eingesammelten Kristall wieder fort" (not (alive? (scenes.find yard "Kristall"))))
      (set state.crate (scenes.find yard "Kiste"))
      ;; Die Datei ändert sich: Die Kiste steht anders, ein Stein kommt dazu.
      (write path (yard-text 4 true))
      (scenes.refresh)))
  (when (= tick 3)
    (let [yard state.yard
          crate (scenes.find yard "Kiste")]
      (check "refresh behält das Struct der Kiste" (= crate state.crate))
      (check "die geänderte Lage kommt aus der Datei" (near? crate 4 0.5 0))
      (check "der neue Stein steht da" (near? (scenes.find yard "Stein") 6 0.5 0))
      (write path (yard-text 4 false))
      (scenes.refresh)))
  (when (= tick 4)
    (check "was die Datei nicht mehr nennt, ist fort" (= nil (scenes.find state.yard "Stein")))
    (scenes.release state.yard)
    (check "release räumt auch die geschachtelte Szene ab" (= (entity-count) state.before))
    (print (if (= failed 0) (.. "scene_setup: alle " passed " Prüfungen bestanden")
               (.. "scene_setup: " failed " Fehler")))
    (engine.quit)))
