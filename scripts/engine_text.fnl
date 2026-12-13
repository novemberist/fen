;; 3D-Text als Modell: aus Text und einer TrueType-Schrift ein geschlossenes Netz mit Tiefe,
;; triangulierten Vorder-/Rückseiten, Seitenwänden und optionaler Fase. Die Engine-Seite ist api_text3d.f90, der
;; Rechenkern text_mesh.f90. Keine eigenen FFI-Deklarationen.
;;
;; Der Modellpfad wird nach der vollständigen Beschreibung zwischengemerkt: Derselbe Text in derselben Schrift und
;; Größe liefert dasselbe Modell, solange es noch geladen ist (mehrere Entities teilen es dann). Die Modelle sind
;; über hold/drop freigebbar; wird eines freigegeben, baut der nächste Aufruf es neu. Der Vorrat hält höchstens 32
;; Beschreibungen.
(local c (require :engine_c))
(local base (require :engine_base))
(local ffi (require :ffi))
(local buffer (c.engine_text3d_buffer))
(local scalar (ffi.new "float[1]"))
(local MAX_TEXT3D_CACHE 32)
(local aligns {:left 0 :center 1 :right 2})
(local registry (or (rawget _G :__engine-text3d)
                   (let [fresh {:serial 0 :cache []}]
                     (rawset _G :__engine-text3d fresh)
                     fresh)))

(var release-unused c.engine_release_unused_models)
(fn text-model-release [action]
  "Hängt die gemeinsame Freigabe der Modellschichten für Textvorrat und Weltleeren ein."
  (set release-unused action))

(fn finite? [value]
  (and (= (type value) :number) (= value value) (< (math.abs value) math.huge)))
(fn f32 [value]
  (tset scalar 0 value)
  (let [rounded (tonumber (. scalar 0))] (if (= rounded 0) 0 rounded)))
(fn number! [value least most label]
  (assert (and (finite? value) (>= value least) (<= value most))
          (.. "text-model: " label " außerhalb " least ".." most))
  (f32 value))

;; Prüft die Optionen und liefert sie Float32-kanonisiert (so, wie die Engine sie sieht) samt Schlüssel.
(fn normalize [options]
  (var opts options)
  (when (= opts nil) (set opts {}))
  (assert (= (type opts) :table) "text-model: Optionen müssen eine Tabelle sein")
  (each [key _ (pairs opts)]
    (assert (or (= key :size) (= key :depth) (= key :bevel) (= key :bevel-steps)
                (= key :align) (= key :smooth-angle))
            (.. "text-model: unbekanntes Feld " (tostring key))))
  (local size (number! (or opts.size 1) 0.001 100 "size"))
  (local depth (number! (or opts.depth 0.2) 0.001 100 "depth"))
  (local bevel (number! (or opts.bevel 0) 0 100 "bevel"))
  (local steps (or opts.bevel-steps 1))
  (local align (or opts.align :left))
  (local angle (number! (or opts.smooth-angle 30) 0 180 "smooth-angle"))
  (assert (and (= (type steps) :number) (= steps (math.floor steps)) (>= steps 1) (<= steps 32))
          "text-model: bevel-steps muss ganzzahlig 1..32 sein")
  (assert (and (< (* 2 bevel) depth) (<= bevel (* 0.25 size)))
          "text-model: Fase muss kleiner als die halbe Tiefe und höchstens ein Viertel der Größe sein")
  (local align-code (or (. aligns align)
                        (error (.. "text-model: unbekannte Ausrichtung " (tostring align)))))
  {:size size :depth depth :bevel bevel :steps steps :align align-code :angle angle})

(fn key-of [font content p]
  (string.format "text3d-v1|%q|%q|%.9g|%.9g|%.9g|%d|%d|%.9g"
                 font content p.size p.depth p.bevel p.steps p.align p.angle))

(fn fill-buffer [p]
  (tset buffer 0 p.size)
  (tset buffer 1 p.depth)
  (tset buffer 2 p.bevel)
  (tset buffer 3 p.steps)
  (tset buffer 4 p.align)
  (tset buffer 5 p.angle))

;; Sucht die Beschreibung im Vorrat und räumt dabei Modelle ab, die inzwischen freigegeben wurden.
(fn find-entry [key]
  (var found nil)
  (for [i (# registry.cache) 1 -1]
    (local entry (. registry.cache i))
    (if (c.engine_model_ready entry.model)
        (when (= entry.key key) (set found entry))
        (table.remove registry.cache i)))
  found)

(fn text-model [font content options]
  "Erzeugt aus content in der TrueType-Schrift font ein Modell (Pfad für spawn) oder nil und den Grund; Optionen
  :size, :depth, :bevel, :bevel-steps, :align und :smooth-angle. :size Gevierthöhe in Welteinheiten (Vorgabe 1),
  :depth Tiefe (0,2), :bevel Fasenbreite (0),
  :bevel-steps Stufen der Fase (1, gerade Schräge; mehr gleicht einem Viertelkreis), :align :left/:center/:right,
  :smooth-angle Grad, bis zu dem Seitenwände an flachen Bögen geglättet werden (30). Der Modellursprung liegt auf
  der Grundlinie der ersten Zeile, links beziehungsweise mittig/rechts nach :align; die Vorderseite zeigt nach +z."
  (assert (and (= (type font) :string) (> (# font) 0)) "text-model: Schriftpfad fehlt")
  (assert (and (= (type content) :string) (> (# content) 0)) "text-model: Text fehlt")
  (local p (normalize options))
  (local key (key-of font content p))
  (local found (find-entry key))
  (if found
      found.model
      (do
        (when (>= (# registry.cache) MAX_TEXT3D_CACHE)
          (table.remove registry.cache 1)
          (release-unused))
        (set registry.serial (+ registry.serial 1))
        (local model (.. "engine/text3d/" registry.serial))
        (fill-buffer p)
        (local volume (c.engine_text3d_model model font content))
        (if (> volume 0)
            (do
              (c.engine_model_hold model)
              (c.engine_model_drop model)
              (table.insert registry.cache {: key : model : volume})
              model)
            (values nil (base.text (c.engine_text3d_error)))))))

(fn text-model-clear []
  "Vergisst die zwischengemerkten Textmodelle und gibt frei, was niemand mehr zeigt (beim Weltleeren angemeldet)."
  (for [i (# registry.cache) 1 -1] (table.remove registry.cache i))
  (release-unused))

{: text-model : text-model-clear : text-model-release}
