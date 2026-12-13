;; Gemeinsame Rechteckquelle je Schritt.
;;
;; Viele Panels lesen im selben Schritt dieselbe Fläche (Bereich, Leiste, Statuszeile, Rollziel): einmal für die
;; eigene Lage, einmal für eine Leiste, einmal für einen Text. Jede Abfrage von engine.element-rect kann ein
;; Layout über den ganzen Baum erzwingen. Deshalb merkt sich dieses Modul die gelesenen Rechtecke je Schritt und
;; Kennung; erst ein neuer Schritt leert den Vorrat wieder.
;;
;;   (local rect (require :ui_widgets_rect))
;;   (let [(x y w h) (rect.rect element)] …)
;;   (rect.forget)                 ; nach einem Layoutlauf oder wenn Rechtecke mitten im Schritt wechseln
;;   (rect.forget-element element) ; nur dieses Element (etwa nach set-element-rect im selben Schritt)
;;
;; Der Vorrat gehört zu keinem Widget und hält keine Kennungen über den Schritt hinaus. Wer ein Element innerhalb
;; eines Schritts verschiebt, ruft forget-element; wer ein ganzes Layout anstößt, forget.
(local engine (require :engine))

(var cache {})
(var cache-step -1)
;; Zähler der Layoutläufe: apply-layout leert den Vorrat und erhöht ihn. Panels, die ihre Fläche selbst setzen,
;; merken sich den Stand; solange er gleich bleibt, hat sich an ihrer Fläche nichts geändert.
(var layout-epoch 0)

(fn forget []
  (set cache {})
  (set cache-step -1)
  (set layout-epoch (+ layout-epoch 1))
  nil)

(fn current-layout-epoch [] layout-epoch)

(fn forget-element [element]
  (tset cache element nil)
  nil)

(fn rect [element]
  "Vier Werte x y w h des Elements; im selben Schritt nur einmal gelesen. Ohne gültige Kennung wie element-rect."
  (let [step (engine.step-number)]
    (when (not= step cache-step)
      (set cache {})
      (set cache-step step))
    (let [entry (. cache element)]
      (if entry
          (values (. entry 1) (. entry 2) (. entry 3) (. entry 4))
          (let [(x y w h) (engine.element-rect element)]
            ;; Ohne Rechteck (Element fort) nichts merken: Sonst gäbe derselbe Schritt für eine neu angelegte Kennung
            ;; ein altes nil zurück, und eine Leiste rechnete mit nil.
            (when (= (type x) :number) (tset cache element [x y w h]))
            (values x y w h))))))

{:rect rect :forget forget :forget-element forget-element :layout-epoch current-layout-epoch}
