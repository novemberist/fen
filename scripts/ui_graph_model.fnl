;; Reines Modell der Knotenfläche, ohne Engine. Es kennt weder Materialien noch Zustände: Ein Graph sind Knoten mit
;; benannten Anschlüssen und Kanten dazwischen, geliefert vom Aufrufer aus seiner Textquelle. Das Modell rechnet
;; Geometrie, Ansicht, Treffer, Auswahl, Züge, Prüfung einer Verbindung und die feste Anordnung. Es ändert nie Knoten
;; oder Kanten; nur Lagen und Ansicht gehören ihm.
;;
;;   (local model (require :ui_graph_model))
;;   (local m (model.new {:acyclic true :typed true}))
;;   (model.set-graph m {:nodes [{:id "a" :title "uv" :outputs [{:id "out" :kind :vec4}]}
;;                               {:id "b" :title "mul" :inputs [{:id "x" :label "x" :kind :vec4}] :sink true}]
;;                       :edges [{:from "a" :from-port "out" :to "b" :to-port "x"}]}
;;                    measure)                 ; measure: Text → Breite bei Zoom 100 %
;;   (model.hit m wx wy 6)                     ; → :port Knoten Seite Index, :node Knoten oder nil
;;   (model.check-connection m ende-a ende-b)  ; → true von nach, oder false Grund
;;
;; Knoten: :id :title :detail (Zeile unter dem Titel) :inputs :outputs (je {:id :label :kind :multi :error :value}) :error (Grund;
;; Fehlerknoten ohne Anschlüsse) :sink (Ausgang: letzte Spalte) :preview (Daten für die Zeichnung, belegt eine Zeile von
;; 32) :group (Name einer Gruppe) :handle (Knoten ohne benannte Anschlüsse: ein Griff rechts, der ganze Kasten nimmt Kabel
;; an, Kanten laufen als Pfeile von Rand zu Rand).
;; Kanten: :from :from-port :to :to-port (Anschluss nil: Griff) :label :count :id.
;; :value an einem Eingang: Wert in der Zeile des Anschlusses, solange kein Kabel daran hängt, {:kind :number :value
;; :min :max :step}, {:kind :color :value [r g b]} oder {:kind :word :value "name"} (ein Wort statt einer Zahl, etwa der
;; Parameter, an den der Eingang gebunden ist; ein Klick meldet :on-value-pick wie beim Farbfeld, ein Zug verschiebt den
;; Knoten). Die Fläche ändert ihn nur für die Anzeige eines Zugs, geschrieben wird über den Rückruf des Aufrufers.
;; :window {:w :h} am Knoten: ein freies Fenster unter den Anschlüssen (Breite des Knotens, Höhe des Bilds); die Fläche zeichnet
;; dort nichts, der Aufrufer legt sein Bild hinein und bekommt Zug und Rad gemeldet; die Ecke rechts unten ändert die Größe.
;; :strip [{:id :label :on}] am Knoten: eine Zeile mit Schaltern über dem Fenster.
;; Option :curves: Pfeile als Kurven statt gerader Linien.
;; :special am Knoten: Titel in der Akzentfarbe abgesetzt (Eintritt, „Jeder Zustand“). :hint an einer Kante: Text, der
;; beim Überfahren neben dem Zeiger erscheint.
;; :fixed am Eingang: eine Wertzeile ohne Anschluss (Feld des Knotens, nimmt kein Kabel). :badge am Knoten: leises Wort
;; rechts im Titel. :error an einer Kante: rote Kante mit ihrer :label. :note an einer Kante: Hinweis, ihre :label
;; gedämpft an der Kante, die Kante bleibt in ihrem Ton (etwa: Kamera an der Maske). :window {:fixed true}: ohne Griff
;; in der Ecke.
;; :state am Eingang (Erbe): :inherited zeichnet Name und Wert gedämpft (der Wert kommt aus der Quelle des Erbes),
;; :overridden setzt eine Marke in der Akzentfarbe an den Rand der Zeile (das Dokument nennt ihn selbst).
;; :mark am Knoten: ein kleines Abzeichen links am Titel, außerhalb des Kastens; es steht für die Kanten mit :latent,
;; die in den Knoten führen (Zustandsmaschine: Übergänge aus „Jeder Zustand“). :latent an einer Kante: Sie wird nur
;; gezeichnet und getroffen, solange einer ihrer Knoten im Fokus (überfahren, gewählt, Abzeichen überfahren) oder sie
;; selbst gewählt ist (`edge-shown?` der Fläche).
;; Raster: m.raster ist die Schrittweite, auf die gezogene Knoten einrasten, solange das Raster der Fläche an ist
;; (RASTER, 16); aus gilt das feine Raster m.grid (8). `snap-all` setzt alle Knoten auf das Raster.
;; :unused am Eingang: Der Knoten liest ihn gerade nicht (Materialgraph: Shading-Modell, wie Unreals ausgegraute Pins);
;; Name und Anschluss stark gedämpft, kein Wert in der Zeile. Ob ein Kabel ihn erreichen darf, sagt der Aufrufer.
;; :rows [{:text :symbol}] am Knoten: Zeilen unter der Angabe, je ein Symbol (Name aus assets/icons) und ein gekürzter
;; Text, etwa die Befehle eines Dialogknotens; `row-at` nennt die Zeile unter einem Ort, Wahl (:on-select) und
;; Doppelklick (:on-activate) melden sie als :row. Ohne :rows ändert sich nichts. :image (Pfad eines Bilds, etwa im
;; Knoten „Karten“) steht statt des Symbols als Kleinbild in Zeilenhöhe. :hint an einer Zeile (Materialreiter): Text,
;; der beim Überfahren der Zeile neben dem Zeiger erscheint wie :hint einer Kante.
;; :strip mit Symbolen: Eine Zelle mit :symbol (Name aus assets/icons) ist ein Symbolknopf von STRIP-SYMBOL-ROW im
;; Quadrat; :hint erscheint beim Überfahren, Zellen derselben :group stehen ohne Abstand, zwischen Gruppen
;; STRIP-GROUP-GAP, eine Zelle mit :end und alle nach ihr stehen rechtsbündig. Trägt keine Zelle :symbol, bleibt die
;; Zeile Text, gleich verteilt.
;; :fault am Knoten: Grund, warum der Knoten falsch ist; anders als :error behält er Anschlüsse, Werte und Kabel. Titel
;; und Rand in der Fehlerfarbe, darunter eine Zeile (FAULT-ROW: Symbol und erste Zeile des Grunds, gekürzt); die Zeile
;; macht den Knoten nicht breiter. `hint-at` nennt den vollen Text auf der Fehlerzeile, `title-hint-at` auf dem Titel
;; (die Fläche fragt das auch unter :detail-zoom). :preview {:hint} bzw. `set-node-preview … hint`: Hinweis einer (auch
;; leeren) Bildzeile; :error bekommt seinen Grund als Hinweis auf der Grundzeile. Ohne die Angaben bleibt alles gleich.
;; Lagen liegen getrennt von der Quelle in m.positions (Name → [x y]); was fehlt, kommt aus der gerechneten Anordnung.

;; Maße bei Zoom 100 %: kompakt, 16 je Zeile.
(local ROW 16)
(local TITLE 18)
(local PAD 4)
(local LABEL-INSET 9)
(local LABEL-GAP 12)
(local MIN-WIDTH 72)
;; Mindestbreite eines Knotens mit Werten in den Zeilen: Name und Zahl müssen beide lesbar sein.
(local VALUE-WIDTH 168)
(local WINDOW-INSET 2)
(local WINDOW-MIN-W 200)
(local WINDOW-MIN-H 80)
;; Schalter der Zeile über dem Fenster: Abstand links und rechts je Zelle. Passen sie nicht in eine Zeile, bricht die
;; Zeile um, statt über den Rand des Knotens zu laufen.
(local STRIP-PAD 8)
;; Symbolknöpfe der Schalterzeile (nach Godots Vorschauknöpfen): Zeilenhöhe und Breite 20, Symbol 16, zwischen zwei
;; Gruppen 6 Luft.
(local STRIP-SYMBOL-ROW 20)
(local STRIP-SYMBOL 16)
(local STRIP-GROUP-GAP 6)
(local CORNER 12)
(local MAX-WIDTH 240)
(local PREVIEW 32)
(local COLUMN-GAP 48)
(local ROW-GAP 12)
(local LABEL-ROOM 40)
(local LOOP-ROOM 32)
(local GROUP-GAP 28)
(local GROUP-PAD 8)
(local GROUP-TITLE 16)
(local GRID 8)
;; Raster der Zustandsansicht ohne gespeicherte Lage (Weltmaß bei 100 %): Spalten- und Zeilenabstand, mit Luft für die
;; Pfeile (der Dialogreiter nimmt dieselben Werte).
(local GRID-X 230)
(local GRID-Y 96)
;; Raster der Fläche, wenn es eingeschaltet ist: Schritt der Linien und des Einrastens; jede MAJOR-te Linie kräftiger.
(local RASTER 16)
(local MAJOR 8)
;; Abzeichen am Knoten (:mark): Höhe, Innenabstand, Abstand zum Kasten.
(local MARK-PAD 4)
(local MARK-GAP 3)
;; Umwege der Kurven (Option :curves): Luft um fremde Knoten und die versuchten Biegungen (Weltmaß, abwechselnd links
;; und rechts der Richtung, links zuerst).
(local ROUTE-MARGIN 6)
(local ROUTE-BENDS [40 70 100 140 190 250])
;; Stufen des Zooms für Rad, `+`/`-` und die Tasten (ein Schritt je Stufe). Das Einpassen setzt daneben einen
;; stufenlosen Faktor (`m.zoom`); die Schrift lädt `font-of` in dessen Pixelgröße.
;; Feine und kleine Stufen, damit ein großes Netz mit Fehlerkabeln ganz ins Bild passt und ein kleines nicht viel leer
;; lässt. 100 % ist Stufe 8.
(local ZOOMS [0.2 0.25 0.33 0.4 0.5 0.67 0.75 1 1.25 1.5 2])
(local HOME-ZOOM 8)
;; Rand um die Kabelbeschriftung im Einpassen (Weltmaß; Höhe einer Zeile, Breite je Seite).
(local LABEL-BOX-PAD 4)
(local LABEL-BOX-HEIGHT 10)
;; Abstand der Beschriftung einer Gegenkante (Weltmaß bei 100 %): Hin und zurück liegen auf eigenen Seiten. Zeichnung
;; und Hülle nehmen denselben Wert (siehe `edge-label-center`).
(local LABEL-SIDE 9.6)
;; Stücke einer Kurve. Dieselbe Zahl gilt für Zeichnung und Treffer.
(local CURVE-SEGMENTS 24)
(local CURVE-POINTS (+ CURVE-SEGMENTS 1))
(local EDGE-SLOP 5)
(local REVERSE-OFFSET 5)
;; Der Rollbereich der Fläche kann nur 0 bis zur Inhaltsgröße; die Mitte entspricht der Lage beim letzten Aufnehmen.
(local SCROLL-SLACK 16000)
;; Untere Grenze: Der Rollbereich zieht davon noch die Lage der Ansicht im Fenster ab und darf nicht unter 0 fallen.
(local SCROLL-MARGIN 8192)

(fn round [value]
  (math.floor (+ value 0.5)))

(fn clamp [value low high]
  (math.max low (math.min high value)))

;; --- Text ---

(fn utf8-boundaries [text]
  "Stellen, an denen ein Zeichen beginnt (Bytes), damit nie mitten im Zeichen gekürzt wird."
  (let [result []]
    (for [index 1 (length text)]
      (let [byte (string.byte text index)]
        (when (or (< byte 128) (>= byte 192)) (table.insert result index))))
    result))

(fn elide [text max-width measure]
  "Kürzt Text mit „…“ auf die Breite."
  (if (<= (measure text) max-width)
      text
      (let [stops (utf8-boundaries text)]
        (var low 1)
        (var high (length stops))
        (var best "…")
        (while (< low high)
          (let [middle (math.floor (/ (+ low high) 2))
                cut (. stops (+ middle 1))
                candidate (.. (string.sub text 1 (- cut 1)) "…")]
            (if (<= (measure candidate) max-width)
                (do (set best candidate) (set low (+ middle 1)))
                (set high middle))))
        best)))

(fn wrap-words [text limit measure]
  "Zeilen eines Hinweises an Zeilen, Schaltern und Kanten: an Leerzeichen umbrochen (ein Zeilenende zählt als
  Leerzeichen), so dass keine (außer einem einzelnen langen Wort) breiter als limit ist."
  (if (<= (measure text) limit)
      [text]
      (let [lines []]
        (var current nil)
        (each [word (text:gmatch "%S+")]
          (let [joined (if current (.. current " " word) word)]
            (if (and current (> (measure joined) limit))
                (do (table.insert lines current) (set current word))
                (set current joined))))
        (when current (table.insert lines current))
        lines)))

(fn split-word [word limit measure lines]
  "Ein Wort breiter als limit (Pfad ohne Leerzeichen) an Zeichengrenzen in Stücke; das letzte bleibt offen."
  (let [stops (utf8-boundaries word)]
    (var start 1)
    (var piece "")
    (each [index stop (ipairs stops)]
      (let [stop-end (- (or (. stops (+ index 1)) (+ (length word) 1)) 1)
            candidate (string.sub word start stop-end)]
        (if (and (> (length piece) 0) (> (measure candidate) limit))
            (do (table.insert lines piece)
                (set start stop)
                (set piece (string.sub word stop stop-end)))
            (set piece candidate))))
    piece))

(fn wrap-line [text limit measure lines]
  (if (<= (measure text) limit)
      (table.insert lines text)
      (do
        (var current nil)
        (each [word (text:gmatch "%S+")]
          (let [joined (if current (.. current " " word) word)]
            (if (and current (<= (measure joined) limit))
                (set current joined)
                (do (when current (table.insert lines current))
                    (set current (if (> (measure word) limit) (split-word word limit measure lines) word))))))
        (when current (table.insert lines current)))))

(fn wrap-text [text limit measure]
  "Zeilen eines Grunds (:fault, Grundzeile, Bildzeile): an Zeilenenden getrennt (mehrere Gründe), jede an Leerzeichen
  umbrochen; ein Wort breiter als limit (Pfad) bricht an Zeichengrenzen. measure: Text → Breite."
  (let [lines []]
    (each [part (string.gmatch (.. text "\n") "([^\n]*)\n")]
      (wrap-line part limit measure lines))
    lines))

;; --- Anlegen und Daten ---

(fn new [options]
  (let [opts (or options {})]
    {:acyclic (not= opts.acyclic false)
     :typed (not= opts.typed false)
     :allow-self (= opts.allow-self true)
     ;; Pfeile als Kurven (Übergänge einer Zustandsmaschine wie in Unity und Unreal), hin und zurück getrennt.
     :curves (= opts.curves true)
     :grid (or opts.grid GRID)
     ;; Zoomstufen je Fläche (der Dialogreiter zoomt für 40 Knoten weiter hinaus); ohne Angabe ZOOMS.
     :zooms (or opts.zooms ZOOMS) :home-zoom (or opts.home-zoom HOME-ZOOM)
     :raster nil :layout-rev 0
     :nodes [] :by-id {} :order [] :edges [] :out-edges {} :in-edges {} :by-key {}
     :positions {} :auto {} :dangling 0 :widths {}
     :selected {} :selected-edges {}
     :zoom-index (or opts.home-zoom HOME-ZOOM) :zoom nil
     :pan-x 0 :pan-y 0 :base-x 0 :base-y 0 :based false
     :moving nil :hidden-edge nil}))

(fn width-of [m text measure]
  (let [known (. m.widths text)]
    (or known
        (let [width (measure text)]
          (tset m.widths text width)
          width))))

(fn edge-text [edge]
  "Der Text, den die Fläche an einer Kante zeichnet: ihr Label und, bei zusammengefassten Übergängen, „×n“. Zeichnung
  und Hülle nehmen denselben Text (sonst stünde das „×2“ eines Selbstübergangs ohne Label nach dem Einpassen
  außerhalb)."
  (let [label (or edge.label "")]
    (if (and edge.count (> edge.count 1)) (.. label " ×" edge.count) label)))

(fn copy-value [value]
  "Eigene Kopie des Werts eines Anschlusses: Ein Zug ändert nur sie, nie die Daten des Aufrufers."
  (when value
    (let [copy {}]
      (each [key item (pairs value)] (tset copy key item))
      copy)))

(fn copy-port [port side index]
  {:id port.id :label (or port.label port.id "") :kind port.kind :multi port.multi :error port.error :fixed port.fixed
   :unused port.unused :state port.state :value (copy-value port.value) :side side :index index})

;; Schalterzeile mit Symbolen: Zellen von links nach rechts, in einer :group ohne Abstand, zwischen Gruppen (und Zellen
;; ohne Gruppe) STRIP-GROUP-GAP; ab einer Zelle mit :end rechtsbündig. Bricht um, wo eine Zelle nicht mehr passt.
;; Liefert die Zahl der Zeilen.
(fn pack-strip [cells inner]
  (var line 1)
  (var x 0)
  (var previous nil)
  (var line-start 1)
  (var tail nil)
  ;; Ab der ersten Zelle mit :end steht alles Weitere rechtsbündig, auch nach einem Umbruch.
  (var ending false)
  (let [finish (fn [last]
                 ;; Rechtsbündig ab der Zelle mit :end: um den Rest der Zeile verschieben.
                 (when tail
                   (let [shift (math.max 0 (- inner x))]
                     (for [index tail last]
                       (let [cell (. cells index)] (set cell.x (+ cell.x shift)))))))]
    (each [index cell (ipairs cells)]
      (let [width (if cell.symbol STRIP-SYMBOL-ROW (+ cell.width STRIP-PAD))
            joined (and previous cell.group (= cell.group previous.group) (not cell.end))
            gap (if (or (= index line-start) joined) 0 STRIP-GROUP-GAP)]
        (when (and (> index line-start) (> (+ x gap width) inner))
          (finish (- index 1))
          (set line (+ line 1))
          (set x 0)
          (set line-start index)
          (set tail nil))
        (let [gap (if (= index line-start) 0 gap)]
          (when cell.end (set ending true))
          (when (and ending (not tail)) (set tail index))
          (set cell.row line)
          (set cell.x (+ WINDOW-INSET x gap))
          (set cell.w width)
          (set x (+ x gap width))
          (set previous cell))))
    (finish (length cells))
    line))

(fn measure-node [m node measure]
  "Breite und Höhe bei Zoom 100 %; Titel und Beschriftungen gekürzt."
  (let [measured (fn [text] (width-of m text measure))
        offset node.input-row-offset
        rows (math.max (+ offset (length node.inputs)) (length node.outputs))
        title-width (+ (measured node.title) (* 2 LABEL-INSET) (if node.badge (+ (measured node.badge) LABEL-GAP) 0)
                       (if node.title-symbol (+ ROW LABEL-GAP) 0))
        detail-width (if node.detail (+ (measured node.detail) (* 2 LABEL-INSET)) 0)
        error-width (if node.error (+ (measured node.error) (* 2 LABEL-INSET)) 0)
        ;; :fault zählt nicht zur Breite: Kabel und Lagen bleiben, die Zeile wird gekürzt.
        row-width (accumulate [widest 0 _ row (ipairs (or node.rows []))]
                    (math.max widest (+ (measured row.text) (* 2 LABEL-INSET) (if (or row.symbol row.image) (+ ROW 2) 0))))]
    (var port-width 0)
    (each [_ port (ipairs node.inputs)]
      (when port.value (set port-width VALUE-WIDTH)))
    (for [row 1 rows]
      (let [left (. node.inputs (- row offset))
            right (. node.outputs row)
            a (if (and left (> (length left.label) 0)) (+ (measured left.label) LABEL-INSET) 0)
            b (if (and right (> (length right.label) 0)) (+ (measured right.label) LABEL-INSET) 0)]
        (set port-width (math.max port-width (+ a b LABEL-GAP)))))
    (let [width (math.ceil (clamp (math.max title-width detail-width error-width row-width port-width) MIN-WIDTH MAX-WIDTH))
          inner (- width (* 2 LABEL-INSET))
          ;; Ein Zeichen rechts im Titel nimmt seinen Platz samt Abstand; der Titel endet davor (kein Überlauf).
          title-room (- inner (if node.badge (+ (measured node.badge) LABEL-GAP) 0)
                        (if node.title-symbol (+ ROW LABEL-GAP) 0))
          half (- width LABEL-INSET LABEL-GAP)]
      (set node.w (* 2 (math.ceil (/ width 2))))
      (set node.title-shown (elide node.title title-room measured))
      (set node.detail-shown (and node.detail (elide node.detail inner measured)))
      (set node.error-shown (and node.error (elide node.error inner measured)))
      (each [_ row (ipairs (or node.rows []))]
        (set row.shown (elide row.text (- inner (if (or row.symbol row.image) (+ ROW 2) 0)) measured)))
      (each [_ list (ipairs [node.inputs node.outputs])]
        (each [_ port (ipairs list)]
          (set port.shown (elide port.label half measured))
          (set port.shown-width (measured port.shown))))
      (when node.mark
        (set node.mark-width (+ (measured node.mark) (* 2 MARK-PAD))))
      (set node.badge-width (if node.badge (measured node.badge) 0))
      ;; Folge unter dem Titel: Grund eines Fehlerknotens, Fehlerzeile (:fault), Angabe, Zeilen.
      (set node.fault-top (+ TITLE (if node.error ROW 0)))
      (set node.rows-top (+ TITLE (if node.detail ROW 0) (if node.error ROW 0) (if node.fault ROW 0)))
      (set node.row-top (+ node.rows-top (* ROW (length (or node.rows [])))))
      (set node.port-rows rows)
      (set node.h (+ node.row-top (* rows ROW) (if node.preview (+ PREVIEW PAD) 0) PAD))
      (when node.window
        (set node.w (* 2 (math.ceil (/ (math.max node.w node.window.w) 2))))
        ;; Der Knoten ist mindestens so breit wie sein breitester Schalter samt Abstand.
        (set node.strip-symbols (accumulate [any false _ cell (ipairs (or node.strip [])) &until any] (not= nil cell.symbol)))
        (set node.strip-row (if node.strip-symbols STRIP-SYMBOL-ROW ROW))
        (each [_ cell (ipairs (or node.strip []))]
          (set cell.width (if cell.symbol STRIP-SYMBOL (measured (or cell.label ""))))
          (set node.w (math.max node.w (+ (if cell.symbol STRIP-SYMBOL-ROW (+ cell.width STRIP-PAD)) (* 2 WINDOW-INSET)))))
        (set node.strip-top (+ node.row-top (* rows ROW)))
        ;; Die Schalter nach ihrem Text; der Rest jeder Zeile wird gleich verteilt. Was nicht in eine Zeile passt,
        ;; bricht in die nächste um, statt über den Rand des Knotens zu laufen.
        (var strip-lines 1)
        (when node.strip-symbols
          (set strip-lines (pack-strip node.strip (- node.w (* 2 WINDOW-INSET)))))
        (when (and node.strip (not node.strip-symbols))
          (let [inner (- node.w (* 2 WINDOW-INSET))
                lines []]
            (var current [])
            (var used 0)
            (each [_ cell (ipairs node.strip)]
              (let [width (+ cell.width STRIP-PAD)]
                (when (and (> (length current) 0) (> (+ used width) inner))
                  (table.insert lines current)
                  (set current [])
                  (set used 0))
                (table.insert current {:cell cell :pad width})
                (set used (+ used width))))
            (when (> (length current) 0) (table.insert lines current))
            (each [index line (ipairs lines)]
              (let [total (accumulate [sum 0 _ item (ipairs line)] (+ sum item.pad))
                    extra (/ (math.max 0 (- inner total)) (length line))]
                (var x WINDOW-INSET)
                (each [_ item (ipairs line)]
                  (let [cell item.cell]
                    (set cell.row index)
                    (set cell.x x)
                    (set cell.w (+ item.pad extra))
                    (set x (+ x cell.w))))))
            (set strip-lines (math.max 1 (length lines)))))
        (set node.strip-rows strip-lines)
        (set node.window-top (+ node.strip-top (if node.strip (* strip-lines node.strip-row) 0)))
        (set node.h (+ node.window-top node.window.h WINDOW-INSET))))
      ;; Die Fehlerzeile wird mit der endgültigen Breite gekürzt (ein Fenster macht den Knoten breiter).
      (set node.fault-shown (and node.fault (elide (string.match node.fault "^[^\n]*")
                                                   (- node.w (* 2 LABEL-INSET) ROW 2) measured)))))

(fn edge-key [edge]
  (.. (tostring edge.from) "\0" (tostring edge.from-port) "\0" (tostring edge.to) "\0" (tostring edge.to-port)
      "\0" (tostring edge.id)))

(fn port-of [node side id]
  "Anschluss eines Knotens nach Kennung; nil als Kennung ist der Griff."
  (if (= id nil)
      (and node.handle (if (= side :out) node.handle-out node.handle-in))
      (let [ports (if (= side :out) node.outputs node.inputs)]
        (var found nil)
        (each [_ port (ipairs ports) &until found]
          (when (= port.id id) (set found port)))
        found)))

(fn normalize-node [source]
  (let [fault (or (and (= (type source.fault) :string) (> (length source.fault) 0) source.fault) nil)
        node {:id source.id :title (or source.title source.id) :detail source.detail :error source.error
              :fault fault
              ;; Hinweise als feste Tabellen: Die Fläche vergleicht den überfahrenen Hinweis nach Identität.
              :fault-tip (and fault {:hint fault :lines true})
              :error-tip (and source.error {:hint (tostring source.error) :lines true})
              :preview-tip (and source.preview source.preview.hint {:hint source.preview.hint :lines true})
              :sink source.sink :preview source.preview :group source.group :handle source.handle :source source
              :badge source.badge :special source.special :mark source.mark
              ;; Symbol rechts im Titel vor dem Abzeichen (Knotengruppe öffnen, wie Godots Stift).
              :title-symbol (and source.title-symbol {:symbol source.title-symbol.symbol :hint source.title-symbol.hint})
              :rows (and source.rows (icollect [_ row (ipairs source.rows)]
                                      {:text (tostring (or row.text "")) :symbol row.symbol :hint row.hint
                                       :image row.image}))
              :window (and source.window {:w source.window.w :h source.window.h :fixed source.window.fixed})
              :strip (and source.strip (icollect [_ cell (ipairs source.strip)]
                                        {:id cell.id :label cell.label :on cell.on :symbol cell.symbol :hint cell.hint
                                         :group cell.group :end cell.end}))
              :inputs [] :outputs [] :input-row-offset 0}]
    ;; Ein Fehlerknoten hat keine Anschlüsse.
    (when (not source.error)
      (each [index port (ipairs (or source.outputs []))]
        (table.insert node.outputs (copy-port port :out index)))
      (when source.outputs-first (set node.input-row-offset (length node.outputs)))
      (each [index port (ipairs (or source.inputs []))]
        (table.insert node.inputs (copy-port port :in (+ index node.input-row-offset)))))
    (when node.handle
      (set node.handle-out {:label "" :side :out :index 0 :handle true})
      (set node.handle-in {:label "" :side :in :index 0 :handle true}))
    node))

;; --- Anordnung: Spalte = längster Weg von den Quellen, Zeile = Textfolge in der Spalte, Ausgänge rechts ---

(fn ranks-of [m]
  "Spalte je Knoten. Kreise (Zustandsgraphen) bricht die Textfolge: Eine Kante, die im Tiefenlauf zu einem offenen Knoten
  zurückführt, zählt nicht."
  (let [ranks {}
        color {}
        forward {}
        incoming {}]
    (fn visit [id]
      (tset color id 1)
      (each [_ edge (ipairs (or (. m.out-edges id) []))]
        (when (not= edge.to id)
          (let [state (. color edge.to)]
            (when (not= state 1)
              (when (not (. forward id)) (tset forward id []))
              (table.insert (. forward id) edge.to)
              (tset incoming edge.to (+ 1 (or (. incoming edge.to) 0)))
              (when (= state nil) (visit edge.to))))))
      (tset color id 2))
    (each [_ node (ipairs m.nodes)]
      (when (= (. color node.id) nil) (visit node.id)))
    ;; Längster Weg in Textfolge der freien Knoten (Kahn).
    (let [queue []]
      (each [_ node (ipairs m.nodes)]
        (tset ranks node.id 0)
        (when (= 0 (or (. incoming node.id) 0)) (table.insert queue node.id)))
      (var head 1)
      (while (<= head (length queue))
        (let [id (. queue head)]
          (set head (+ head 1))
          (each [_ target (ipairs (or (. forward id) []))]
            (tset ranks target (math.max (. ranks target) (+ 1 (. ranks id))))
            (tset incoming target (- (. incoming target) 1))
            (when (= 0 (. incoming target)) (table.insert queue target))))))
    ;; Ausgänge stehen rechts außen.
    (var last 0)
    (each [_ node (ipairs m.nodes)]
      (set last (math.max last (. ranks node.id))))
    (var sinks false)
    (each [_ node (ipairs m.nodes)]
      (when node.sink (set sinks true)))
    (when sinks
      (each [_ node (ipairs m.nodes)]
        (when node.sink (tset ranks node.id last))))
    ranks))

(fn arrange [m]
  "Rechnet die feste Anordnung nach m.auto. Gruppen stehen untereinander, jede für sich in Spalten; ohne Gruppe oben."
  (let [ranks (ranks-of m)
        widths {}
        gaps {}
        looped {}
        groups []
        seen {}]
    ;; Beschriftete Pfeile brauchen Platz zwischen den Spalten, eine Schleife Platz über dem Kasten.
    (each [_ edge (ipairs m.edges)]
      (if (= edge.from edge.to)
          (tset looped edge.from true)
          edge.label
          (let [rank (math.min (. ranks edge.from) (. ranks edge.to))]
            (tset gaps rank (math.max (or (. gaps rank) COLUMN-GAP) (+ edge.label-width LABEL-ROOM))))))
    (each [_ node (ipairs m.nodes)]
      (let [rank (. ranks node.id)]
        (tset widths rank (math.max (or (. widths rank) 0) node.w)))
      (let [name (or node.group "")]
        (when (not (. seen name))
          (tset seen name true)
          (table.insert groups name))))
    (table.sort groups (fn [a b] (and (= a "") (not= b ""))))
    (let [columns {}]
      (var x 0)
      (var last 0)
      (each [rank _ (pairs widths)] (set last (math.max last rank)))
      (for [rank 0 last]
        (tset columns rank x)
        (set x (+ x (or (. widths rank) 0) (or (. gaps rank) COLUMN-GAP))))
      (var top 0)
      (each [_ name (ipairs groups)]
        (let [heights {}
              named? (not= name "")
              start (if named? (+ top GROUP-TITLE GROUP-PAD) top)]
          (var bottom start)
          (each [_ node (ipairs m.nodes)]
            (when (= (or node.group "") name)
              (let [rank (. ranks node.id)
                    y (+ start (or (. heights rank) 0) (if (. looped node.id) LOOP-ROOM 0))]
                (tset m.auto node.id [(. columns rank) y])
                (tset heights rank (+ (- y start) node.h ROW-GAP))
                (set bottom (math.max bottom (+ y node.h))))))
          (set top (+ bottom (if named? GROUP-PAD 0) GROUP-GAP)))))
    m.auto))

(fn place-nodes [m]
  (set m.layout-rev (+ m.layout-rev 1))
  (each [_ node (ipairs m.nodes)]
    (let [spot (or (. m.positions node.id) (. m.auto node.id))]
      (set node.x (. spot 1))
      (set node.y (. spot 2)))))

(fn reverse-of? [m edge]
  (var found false)
  (each [_ other (ipairs (or (. m.out-edges edge.to) [])) &until found]
    (when (= other.to edge.from) (set found true)))
  found)

(fn measured-node [m source measure]
  "Bereitet einen einzelnen Knoten mit den Schriftmaßen der Fläche auf und liefert seine Geometrie."
  (let [node (normalize-node source)]
    (measure-node m node measure)
    node))

(fn set-graph [m graph measure positions]
  "Übernimmt einen neuen Stand des Graphen. Lagen, Auswahl und Ansicht bleiben über die Namen; was es nicht mehr gibt,
  fällt heraus. positions (Name → [x y]) ersetzt die Lagen, nil behält sie."
  (let [old-order m.order
        nodes []
        by-id {}]
    (when positions
      (set m.positions {})
      (each [id spot (pairs positions)]
        (tset m.positions id [(. spot 1) (. spot 2)])))
    (each [_ source (ipairs (or graph.nodes []))]
      (assert source.id "ui_graph_model: Knoten ohne :id")
      (assert (not (. by-id source.id)) (.. "ui_graph_model: Knoten doppelt: " (tostring source.id)))
      (let [node (measured-node m source measure)]
        (table.insert nodes node)
        (tset by-id node.id node)))
    (set m.nodes nodes)
    (set m.by-id by-id)
    (set m.edges [])
    (set m.out-edges {})
    (set m.in-edges {})
    (set m.by-key {})
    (set m.dangling 0)
    (each [_ source (ipairs (or graph.edges []))]
      (let [a (. by-id source.from)
            b (. by-id source.to)
            from-port (and a (port-of a :out source.from-port))
            to-port (and b (port-of b :in source.to-port))]
        (if (and from-port to-port)
            (let [edge {:from source.from :from-port source.from-port :to source.to :to-port source.to-port
                        :label source.label :count source.count :id source.id :source source :error source.error
                        :note source.note :latent source.latent
                        :a a :b b :pa from-port :pb to-port
                        :arrow (or (= source.from-port nil) (= source.to-port nil))}]
              (set edge.key (edge-key edge))
              ;; Die Breite gilt dem gezeichneten Text samt „×n“; die Anordnung weitet ihre Spalte danach.
              (set edge.label-width (let [text (edge-text edge)]
                                      (if (> (length text) 0) (width-of m text measure) 0)))
              (table.insert m.edges edge)
              (tset m.by-key edge.key edge)
              (when (not (. m.out-edges edge.from)) (tset m.out-edges edge.from []))
              (table.insert (. m.out-edges edge.from) edge)
              (when (not (. m.in-edges edge.to)) (tset m.in-edges edge.to []))
              (table.insert (. m.in-edges edge.to) edge))
            ;; Eine Kante ohne Ziel zeichnet die Fläche nicht; der Aufrufer zeigt das als roten Eingang.
            (set m.dangling (+ m.dangling 1)))))
    (each [_ edge (ipairs m.edges)]
      (set edge.reverse (and edge.arrow (not= edge.a edge.b) (reverse-of? m edge))))
    ;; Stapelfolge: alte Folge bleibt, Neues oben in Textfolge.
    (let [order []
          used {}]
      (each [_ id (ipairs old-order)]
        (when (. by-id id)
          (table.insert order id)
          (tset used id true)))
      (each [_ node (ipairs nodes)]
        (when (not (. used node.id)) (table.insert order node.id)))
      (set m.order order))
    (each [id _ (pairs m.selected)]
      (when (not (. by-id id)) (tset m.selected id nil)))
    (each [key _ (pairs m.selected-edges)]
      (when (not (. m.by-key key)) (tset m.selected-edges key nil)))
    (set m.moving nil)
    (set m.hidden-edge nil)
    (arrange m)
    (place-nodes m)
    m))

(fn reset-layout [m]
  "Verwirft alle Lagen („Neu anordnen“); danach gilt die gerechnete Anordnung."
  (set m.positions {})
  (arrange m)
  (place-nodes m)
  m)

(fn drop-positions-except [m keep]
  "Vergisst Lagen, deren Namen keep nicht nennt (Aufräumen vor dem Speichern)."
  (each [id _ (pairs m.positions)]
    (when (not (. keep id)) (tset m.positions id nil)))
  m)

;; --- Ansicht ---

(fn zoom-of [m]
  "Der Zoomfaktor. `m.zoom` ist der stufenlose Stand des Einpassens; sonst gilt die Stufe der Leiter. Die Schrift lädt
  `font-of` in der Pixelgröße des Faktors, deshalb darf das Einpassen zwischen den Stufen landen."
  (or m.zoom (. (or m.zooms ZOOMS) m.zoom-index)))

(fn to-screen [m wx wy]
  "Fläche → Bildschirm, relativ zur linken oberen Ecke der Ansicht."
  (let [z (zoom-of m)]
    (values (+ (* wx z) m.pan-x) (+ (* wy z) m.pan-y))))

(fn to-world [m sx sy]
  (let [z (zoom-of m)]
    (values (/ (- sx m.pan-x) z) (/ (- sy m.pan-y) z))))

(fn set-pan [m x y]
  "Verschiebung auf ganze Einheiten, damit Schrift und Kanten beim Bildlauf nicht verwischen."
  (set m.pan-x (round x))
  (set m.pan-y (round y))
  m)

(fn pan-by [m dx dy]
  (set-pan m (+ m.pan-x dx) (+ m.pan-y dy)))

(fn zoom-to [m index sx sy]
  "Zoomstufe setzen; der Punkt unter (sx, sy) bleibt. Liefert, ob sich etwas geändert hat. Eine Stufe der Leiter
  ersetzt den stufenlosen Stand des Einpassens."
  (let [wanted (clamp index 1 (length (or m.zooms ZOOMS)))]
    (if (and (= wanted m.zoom-index) (= m.zoom nil))
        false
        (let [(wx wy) (to-world m sx sy)
              z (. (or m.zooms ZOOMS) wanted)]
          (set m.zoom-index wanted)
          (set m.zoom nil)
          ;; Erst die Zeichnung rundet. Aufeinanderfolgende Rastungen behalten denselben Weltpunkt.
          (set m.pan-x (- sx (* wx z)))
          (set m.pan-y (- sy (* wy z)))
          true))))

(fn zoom-step [m direction sx sy]
  (zoom-to m (+ m.zoom-index direction) sx sy))

(fn view-scroll [m]
  "Bildlauf der Zeichnungen für die Verschiebung. Die Formen liegen bei Fläche mal Zoom plus Basis, der Rollbereich
  verschiebt sie nur (Uniform). Läuft der Bildlauf aus seinem Bereich, wandert die Basis: zweiter Wert true heißt neu
  aufnehmen. Liefert auch beim ersten Mal true."
  (var moved false)
  (when (or (not m.based)
            (< (- m.base-x m.pan-x) SCROLL-MARGIN) (> (- m.base-x m.pan-x) (* 2 SCROLL-SLACK))
            (< (- m.base-y m.pan-y) SCROLL-MARGIN) (> (- m.base-y m.pan-y) (* 2 SCROLL-SLACK)))
    (set m.base-x (+ (round m.pan-x) SCROLL-SLACK))
    (set m.base-y (+ (round m.pan-y) SCROLL-SLACK))
    (set m.based true)
    (set moved true))
  (values (- m.base-x m.pan-x) (- m.base-y m.pan-y) moved))

;; --- Geometrie ---

(fn port-position [node port]
  "Mitte eines Anschlusses in der Fläche."
  (if port.handle
      (values (if (= port.side :out) (+ node.x node.w) node.x) (+ node.y (/ TITLE 2)))
      (values (if (= port.side :out) (+ node.x node.w) node.x)
              (+ node.y node.row-top (* (- port.index 1) ROW) (/ ROW 2)))))

(fn border-point [node tx ty]
  "Punkt am Rand eines Kastens in Richtung auf (tx, ty)."
  (let [cx (+ node.x (/ node.w 2))
        cy (+ node.y (/ node.h 2))
        dx (- tx cx)
        dy (- ty cy)
        sx (if (= dx 0) math.huge (/ (/ node.w 2) (math.abs dx)))
        sy (if (= dy 0) math.huge (/ (/ node.h 2) (math.abs dy)))
        scale (math.min sx sy 1)]
    (values (+ cx (* dx scale)) (+ cy (* dy scale)))))

(fn cubic [out x0 y0 c0x c0y c1x c1y x1 y1]
  (for [i 0 CURVE-SEGMENTS]
    (let [t (/ i CURVE-SEGMENTS)
          u (- 1 t)
          a (* u u u)
          b (* 3 u u t)
          c (* 3 u t t)
          d (* t t t)
          slot (+ 1 (* 2 i))]
      (tset out slot (+ (* a x0) (* b c0x) (* c c1x) (* d x1)))
      (tset out (+ slot 1) (+ (* a y0) (* b c0y) (* c c1y) (* d y1)))))
  CURVE-POINTS)

(fn wire-path [out x0 y0 x1 y1]
  "Kabel von einem Ausgang zu einem Eingang: waagerecht aus dem Anschluss hinaus, kubisch."
  (let [reach (math.max 24 (* 0.5 (math.abs (- x1 x0))))]
    (cubic out x0 y0 (+ x0 reach) y0 (- x1 reach) y1 x1 y1)))

(fn curve-path [a b bend out]
  "Kubische Kurve von Rand zu Rand zwischen den Kästen a und b, um bend links der Richtung gebogen (negativ: rechts)."
  (let [ax (+ a.x (/ a.w 2))
        ay (+ a.y (/ a.h 2))
        bx (+ b.x (/ b.w 2))
        by (+ b.y (/ b.h 2))
        dx (- bx ax)
        dy (- by ay)
        len (math.max 1 (math.sqrt (+ (* dx dx) (* dy dy))))
        nx (* (/ (- dy) len) bend)
        ny (* (/ dx len) bend)
        (x0 y0) (border-point a (+ ax (/ dx 3) nx) (+ ay (/ dy 3) ny))
        (x1 y1) (border-point b (+ ax (* 2 (/ dx 3)) nx) (+ ay (* 2 (/ dy 3)) ny))
        ex (- x1 x0)
        ey (- y1 y0)]
    (cubic out x0 y0 (+ x0 (/ ex 3) nx) (+ y0 (/ ey 3) ny) (+ x0 (* 2 (/ ex 3)) nx) (+ y0 (* 2 (/ ey 3)) ny) x1 y1)))

(fn clip-step [p q t0 t1]
  "Ein Schritt von Liang-Barsky: liefert, ob die Strecke noch im Rechteck liegen kann, und die neuen Grenzen."
  (if (= p 0)
      (values (>= q 0) t0 t1)
      (let [r (/ q p)]
        (if (< p 0)
            (if (> r t1) (values false t0 t1) (values true (math.max t0 r) t1))
            (if (< r t0) (values false t0 t1) (values true t0 (math.min t1 r)))))))

(fn segment-crosses? [x0 y0 x1 y1 left top right bottom]
  "Ob die Strecke das Rechteck berührt (Liang-Barsky, ohne Tabellen und ohne Closure)."
  (let [dx (- x1 x0)
        dy (- y1 y0)
        (ok1 a1 b1) (clip-step (- dx) (- x0 left) 0 1)]
    (and ok1
         (let [(ok2 a2 b2) (clip-step dx (- right x0) a1 b1)]
           (and ok2
                (let [(ok3 a3 b3) (clip-step (- dy) (- y0 top) a2 b2)]
                  (and ok3
                       (let [(ok4) (clip-step dy (- bottom y0) a3 b3)] ok4))))))))

(local route-path [])

(fn blockers [m a b count limit]
  "Wie viele fremde Knoten (mit Luft ROUTE-MARGIN) die Punkte in route-path schneiden. Vorab fallen Knoten heraus, deren
  Kasten die Hülle der Kurve nicht berührt (sonst Knoten × Kanten × Biegungen × 24 Strecken). m.route-tests zählt die
  Streckentests (Prüfung der Kosten ohne Uhr); m.route-prefilter false schaltet Hülle und Abbruch ab (Gegenprobe).
  limit: ab so vielen Schnitten zählt nichts mehr (die Biegung ist dann nicht besser als die beste)."
  (var hits 0)
  (var x0 math.huge)
  (var y0 math.huge)
  (var x1 (- math.huge))
  (var y1 (- math.huge))
  (for [i 1 count]
    (let [k (- (* 2 i) 1)
          x (. route-path k)
          y (. route-path (+ k 1))]
      (set x0 (math.min x0 x)) (set x1 (math.max x1 x))
      (set y0 (math.min y0 y)) (set y1 (math.max y1 y))))
  (let [hull (not= m.route-prefilter false)]
    (each [_ node (ipairs m.nodes) &until (and hull limit (>= hits limit))]
      (when (and (not= node a) (not= node b))
        (let [left (- node.x ROUTE-MARGIN) top (- node.y ROUTE-MARGIN)
              right (+ node.x node.w ROUTE-MARGIN) bottom (+ node.y node.h ROUTE-MARGIN)]
          (when (or (not hull) (and (<= left x1) (>= right x0) (<= top y1) (>= bottom y0)))
            (var hit false)
            (for [i 1 (- count 1) &until hit]
              (let [k (+ 1 (* 2 (- i 1)))
                    sx0 (. route-path k) sy0 (. route-path (+ k 1))
                    sx1 (. route-path (+ k 2)) sy1 (. route-path (+ k 3))]
                ;; Die Hülle der Strecke zuerst (vier Vergleiche); nur wer sie berührt, kommt in den Streckentest.
                (when (or (not hull)
                          (and (<= left (math.max sx0 sx1)) (>= right (math.min sx0 sx1))
                               (<= top (math.max sy0 sy1)) (>= bottom (math.min sy0 sy1))))
                  (set m.route-tests (+ (or m.route-tests 0) 1))
                  (when (segment-crosses? sx0 sy0 sx1 sy1 left top right bottom)
                    (set hit true)))))
            (when hit (set hits (+ hits 1))))))))
  hits)

(fn route-of [m edge]
  "Biegung einer Kurve: die gewohnte (0,18 der Länge, höchstens 48, links), wenn sie keinen fremden Knoten schneidet,
  sonst die erste aus ROUTE-BENDS, abwechselnd links und rechts, die frei ist; findet sich keine, die mit den wenigsten
  Schnitten. Hat die Kante eine Gegenkante (hin und zurück), weicht sie nur auf ihre eigene Seite aus: Die Gegenkante
  liegt auf der anderen, beide bleiben getrennt. Gemerkt an der Kante, bis sich eine Lage ändert (m.layout-rev)."
  (if (= edge.route-rev m.layout-rev)
      edge.bend
      (let [a edge.a b edge.b
            dx (- (+ b.x (/ b.w 2)) (+ a.x (/ a.w 2)))
            dy (- (+ b.y (/ b.h 2)) (+ a.y (/ a.h 2)))
            len (math.max 1 (math.sqrt (+ (* dx dx) (* dy dy))))
            base (math.min 48 (* 0.18 len))
            sides (if edge.reverse 1 2)]
        (var best base)
        (var fewest (blockers m a b (curve-path a b base route-path)))
        (each [_ bend (ipairs ROUTE-BENDS) &until (= fewest 0)]
          (when (> bend base)
            (for [k 1 sides &until (= fewest 0)]
              (let [signed (if (= k 1) bend (- bend))
                    hits (blockers m a b (curve-path a b signed route-path) fewest)]
                (when (< hits fewest)
                  (set fewest hits)
                  (set best signed))))))
        (set edge.bend best)
        (set edge.route-rev m.layout-rev)
        best)))

(fn edge-path [m edge out]
  "Punkte einer Kante in der Fläche nach out (x, y, x, y, …); liefert die Zahl der Punkte. Dieselben Punkte zeichnet die
  Fläche und trifft der Zeiger. out wird wiederverwendet (keine Tabelle je Kante)."
  (let [a edge.a b edge.b]
    (if (not edge.arrow)
        (let [(x0 y0) (port-position a edge.pa)
              (x1 y1) (port-position b edge.pb)]
          (wire-path out x0 y0 x1 y1))
        (= a b)
        ;; Kante auf sich selbst: Schleife über dem Kasten.
        (let [x (+ a.x (* 0.65 a.w))
              y a.y]
          (cubic out x y (+ x 22) (- y 34) (- x 44) (- y 34) (- x 22) y))
        m.curves
        ;; Kurve, links der Richtung gebogen (hin und zurück liegen so auf verschiedenen Seiten); liegt ein fremder Knoten
        ;; im Weg, nimmt sie die erste Biegung, die um alle herumführt (`route-of`, gemerkt bis zur nächsten Lage).
        (curve-path a b (route-of m edge) out)
        (let [ax (+ a.x (/ a.w 2))
              ay (+ a.y (/ a.h 2))
              bx (+ b.x (/ b.w 2))
              by (+ b.y (/ b.h 2))
              dx (- bx ax)
              dy (- by ay)
              len (math.max 1 (math.sqrt (+ (* dx dx) (* dy dy))))
              ;; Hin und zurück laufen nebeneinander.
              shift (if edge.reverse REVERSE-OFFSET 0)
              ox (* (/ (- dy) len) shift)
              oy (* (/ dx len) shift)
              (x0 y0) (border-point a (+ bx ox) (+ by oy))
              (x1 y1) (border-point b (+ ax ox) (+ ay oy))]
          (tset out 1 (+ x0 ox))
          (tset out 2 (+ y0 oy))
          (tset out 3 (+ x1 ox))
          (tset out 4 (+ y1 oy))
          2))))

(fn group-frames [m]
  "Rahmen der benannten Gruppen: {:name :x :y :w :h} in der Fläche, in der Folge ihres ersten Auftretens."
  (let [frames [] by-name {}]
    (each [_ node (ipairs m.nodes)]
      (when node.group
        (var frame (. by-name node.group))
        (when (not frame)
          (set frame {:name node.group :x0 node.x :y0 node.y :x1 (+ node.x node.w) :y1 (+ node.y node.h)})
          (tset by-name node.group frame)
          (table.insert frames frame))
        (set frame.x0 (math.min frame.x0 node.x))
        (set frame.y0 (math.min frame.y0 node.y))
        (set frame.x1 (math.max frame.x1 (+ node.x node.w)))
        (set frame.y1 (math.max frame.y1 (+ node.y node.h)))))
    (each [_ frame (ipairs frames)]
      (set frame.x (- frame.x0 GROUP-PAD))
      (set frame.y (- frame.y0 GROUP-PAD GROUP-TITLE))
      (set frame.w (+ (- frame.x1 frame.x0) (* 2 GROUP-PAD)))
      (set frame.h (+ (- frame.y1 frame.y0) (* 2 GROUP-PAD) GROUP-TITLE)))
    frames))

;; --- Treffer ---

(fn near-port? [node port wx wy slop]
  (let [(px py) (port-position node port)
        dx (- wx px)
        dy (- wy py)]
    (and (not port.fixed) (<= (+ (* dx dx) (* dy dy)) (* slop slop)))))

(fn inside? [node wx wy]
  (and (>= wx node.x) (< wx (+ node.x node.w)) (>= wy node.y) (< wy (+ node.y node.h))))

(fn port-near [node wx wy slop]
  "Der Anschluss eines Knotens nahe am Punkt oder nil; liegen mehrere im Fangradius (kleine Ansicht, dicht stehende
  Eingänge), der nächste (sonst träfe ein Zug an den zweiten Eingang eines Bildknotens bei 36 % den ersten)."
  (var found nil)
  (var best nil)
  (fn consider [port]
    (when (near-port? node port wx wy slop)
      (let [(px py) (port-position node port)
            d (+ (* (- wx px) (- wx px)) (* (- wy py) (- wy py)))]
        (when (or (= best nil) (< d best))
          (set best d)
          (set found port)))))
  (each [_ port (ipairs node.inputs)] (consider port))
  (each [_ port (ipairs node.outputs)] (consider port))
  (when (and (not found) node.handle (near-port? node node.handle-out wx wy slop))
    (set found node.handle-out))
  found)

(fn mark-rect [node]
  "Rechteck des Abzeichens (:mark) links am Titel, außerhalb des Kastens (Weltmaß): x y w h."
  (values (- node.x MARK-GAP node.mark-width) (+ node.y 2) node.mark-width (- TITLE 4)))

(fn title-symbol-rect [node]
  "Rechteck des Symbols rechts im Titel (:title-symbol), vor dem Abzeichen (Weltmaß): x y w h."
  (values (- (+ node.x node.w) LABEL-INSET (if node.badge (+ (or node.badge-width 0) LABEL-GAP) 0) ROW)
          (+ node.y (/ (- TITLE ROW) 2)) ROW ROW))

(fn title-symbol-at? [node wx wy]
  (and node.title-symbol
       (let [(x y w h) (title-symbol-rect node)]
         (and (>= wx x) (< wx (+ x w)) (>= wy y) (< wy (+ y h))))))

(fn mark-at? [node wx wy]
  (and node.mark
       (let [(x y w h) (mark-rect node)]
         (and (>= wx x) (< wx (+ x w)) (>= wy y) (< wy (+ y h))))))

;; --- Hülle und Einpassen ---

(fn edge-label-center [m edge out]
  "Mitte der gezeichneten Beschriftung einer Kante in der Fläche (Weltmaß): cx cy, nil ohne Text. Zeichnung und Hülle
  nehmen dieselbe Lage (`draw-edge-label` und `bounds`); out ist der Puffer für den Weg."
  (let [text (edge-text edge)]
    (when (> (length text) 0)
      (let [count (edge-path m edge out)
            middle (+ 1 (* 2 (math.floor (/ (- count 1) 2))))
            next-slot (if (> count 2) middle (+ middle 2))
            dx (- (. out next-slot) (. out middle))
            dy (- (. out (+ next-slot 1)) (. out (+ middle 1)))
            len (math.max 0.001 (math.sqrt (+ (* dx dx) (* dy dy))))
            ;; Hin und zurück: Jede Beschriftung liegt auf ihrer Seite des Paars.
            side (if edge.reverse LABEL-SIDE 0)]
        (values (+ (/ (+ (. out middle) (. out next-slot)) 2) (* side (/ (- dy) len)))
                (+ (/ (+ (. out (+ middle 1)) (. out (+ next-slot 1))) 2) (* side (/ dx len))))))))

(fn bounds [m]
  "Hülle des Inhalts im Weltmaß: aller Knoten samt Vorschaukasten und Abzeichen, dazu die gezeichneten
  Kabelbeschriftungen (Fehlerkabel, Pfeile mit Text samt „×n“ zusammengefasster Übergänge). x0 y0 x1 y1, nil ohne
  Knoten. Das Einpassen nimmt diese Hülle, damit nichts abgeschnitten wird, was die Fläche zeichnet."
  (var (x0 y0 x1 y1) (values nil nil nil nil))
  (let [extend (fn [ax ay bx by]
                  (set x0 (if x0 (math.min x0 ax) ax))
                  (set y0 (if y0 (math.min y0 ay) ay))
                  (set x1 (if x1 (math.max x1 bx) bx))
                  (set y1 (if y1 (math.max y1 by) by)))]
    (each [_ node (ipairs m.nodes)]
      (extend node.x node.y (+ node.x node.w) (+ node.y node.h))
      (when node.mark
        (let [(mx my mw mh) (mark-rect node)]
          (extend mx my (+ mx mw) (+ my mh)))))
    ;; Die Beschriftung einer Kante sitzt in der Mitte ihres Wegs; Text und Lage kommen aus `edge-text` und
    ;; `edge-label-center`, dieselbe Rechnung wie die Zeichnung.
    (let [out []]
      (each [_ edge (ipairs m.edges)]
        (when (or edge.arrow edge.error edge.note)
          (let [(cx cy) (edge-label-center m edge out)]
            (when cx
              (let [half (+ (* 0.5 (or edge.label-width 0)) LABEL-BOX-PAD)]
                (extend (- cx half) (- cy LABEL-BOX-HEIGHT) (+ cx half) (+ cy LABEL-BOX-HEIGHT))))))))
    (values x0 y0 x1 y1)))

(fn fit [m width height]
  "Alles ins Bild, stufenlos wie „Frame All“ in Godot/Blender: der größte Faktor bis 100 %, bei dem die Hülle aus
  `bounds` samt 16 Einheiten Rand passt, aber nicht unter die kleinste Stufe der Leiter; mittig. Der Faktor steht in
  `m.zoom`, `m.zoom-index` bleibt die nächste Stufe der Leiter, damit Rad und `+`/`-` von dort weitergehen. Inhalt sind
  Knoten, Vorschaukasten, Abzeichen und Kabelbeschriftungen."
  (let [(x0 y0 x1 y1) (bounds m)
        zooms (or m.zooms ZOOMS)
        margin 16
        home-z (. zooms (or m.home-zoom HOME-ZOOM))
        min-z (. zooms 1)]
    (if (not x0)
        (do (set m.zoom-index (or m.home-zoom HOME-ZOOM)) (set m.zoom nil) (set-pan m 0 0))
        (let [cw (- x1 x0)
              ch (- y1 y0)
              avail-w (math.max 1 (- width (* 2 margin)))
              avail-h (math.max 1 (- height (* 2 margin)))
              required (if (and (> cw 0) (> ch 0))
                           (math.min (/ avail-w cw) (/ avail-h ch))
                           home-z)
              z (clamp required min-z home-z)]
          ;; Die nächste Stufe fürs Weiterschalten; der genaue Faktor gilt bis zum nächsten Rad.
          (var index 1)
          (var best 1e18)
          (for [candidate 1 (or m.home-zoom HOME-ZOOM)]
            (let [d (math.abs (- (. zooms candidate) z))]
              (when (< d best) (set best d) (set index candidate))))
          (set m.zoom-index index)
          (set m.zoom z)
          (set-pan m (- (/ (- width (* cw z)) 2) (* x0 z))
                   (- (/ (- height (* ch z)) 2) (* y0 z)))))
    m))

(fn hit [m wx wy slop]
  "Was unter dem Punkt liegt, von oben nach unten: :port Knoten Anschluss, :node Knoten, :mark Knoten (Abzeichen) oder nil."
  (var (kind found-node found-port) (values nil nil nil))
  (for [index (length m.order) 1 -1 &until kind]
    (let [node (. m.by-id (. m.order index))]
      (when (mark-at? node wx wy)
        (set (kind found-node) (values :mark node)))
      (when (and (not kind) (>= wx (- node.x slop)) (< wx (+ node.x node.w slop))
                 (>= wy (- node.y slop)) (< wy (+ node.y node.h slop)))
        (let [port (port-near node wx wy slop)]
          (if port
              (set (kind found-node found-port) (values :port node port))
              (title-symbol-at? node wx wy)
              (set (kind found-node) (values :title-symbol node))
              (inside? node wx wy)
              (set (kind found-node) (values :node node)))))))
  (values kind found-node found-port))

(fn segment-distance-squared [px py x0 y0 x1 y1]
  (let [dx (- x1 x0)
        dy (- y1 y0)
        len (+ (* dx dx) (* dy dy))
        t (if (= len 0) 0 (clamp (/ (+ (* (- px x0) dx) (* (- py y0) dy)) len) 0 1))
        qx (- px (+ x0 (* t dx)))
        qy (- py (+ y0 (* t dy)))]
    (+ (* qx qx) (* qy qy))))

(local hit-path [])

(fn hit-edge [m wx wy slop shown?]
  "Die oberste (zuletzt gezeichnete) Kante nahe am Punkt oder nil. shown? (Kante → wahr) lässt nur gezeichnete Kanten
  zu (Kanten mit :latent sind ohne Fokus unsichtbar)."
  (let [reach (* (or slop EDGE-SLOP) (or slop EDGE-SLOP))]
    (var found nil)
    (for [index (length m.edges) 1 -1 &until found]
      (let [edge (. m.edges index)
            count (if (or (not shown?) (shown? edge)) (edge-path m edge hit-path) 0)]
        (for [i 1 (- count 1) &until found]
          (let [slot (+ 1 (* 2 (- i 1)))]
            (when (<= (segment-distance-squared wx wy (. hit-path slot) (. hit-path (+ slot 1))
                                                (. hit-path (+ slot 2)) (. hit-path (+ slot 3)))
                      reach)
              (set found edge))))))
    found))

(fn nodes-in-rect [m x0 y0 x1 y1]
  "Knoten, die ein Rechteck (Ecken in beliebiger Folge) berühren, in Textfolge."
  (let [left (math.min x0 x1) right (math.max x0 x1)
        top (math.min y0 y1) bottom (math.max y0 y1)
        result []]
    (each [_ node (ipairs m.nodes)]
      (when (and (< node.x right) (> (+ node.x node.w) left) (< node.y bottom) (> (+ node.y node.h) top))
        (table.insert result node)))
    result))

;; --- Auswahl und Stapelfolge ---

(fn clear-selection [m]
  (set m.selected {})
  (set m.selected-edges {})
  m)

(fn select-only [m id]
  (clear-selection m)
  (tset m.selected id true)
  m)

(fn toggle-node [m id]
  (tset m.selected id (if (. m.selected id) nil true))
  m)

(fn select-edge-only [m edge]
  (clear-selection m)
  (tset m.selected-edges edge.key true)
  m)

(fn toggle-edge [m edge]
  (tset m.selected-edges edge.key (if (. m.selected-edges edge.key) nil true))
  m)

(fn select-all [m]
  (each [_ node (ipairs m.nodes)] (tset m.selected node.id true))
  m)

(fn select-rect [m x0 y0 x1 y1 add?]
  (when (not add?) (clear-selection m))
  (each [_ node (ipairs (nodes-in-rect m x0 y0 x1 y1))]
    (tset m.selected node.id true))
  m)

(fn selected-nodes [m]
  "Kennungen der gewählten Knoten in Textfolge."
  (let [result []]
    (each [_ node (ipairs m.nodes)]
      (when (. m.selected node.id) (table.insert result node.id)))
    result))

(fn selected-edges [m]
  "Quelldaten der gewählten Kanten in Textfolge."
  (let [result []]
    (each [_ edge (ipairs m.edges)]
      (when (. m.selected-edges edge.key) (table.insert result edge.source)))
    result))

(fn raise-selected [m]
  "Holt die gewählten Knoten nach oben, ihre Folge untereinander bleibt. Liefert, ob sich die Folge geändert hat."
  (let [order m.order
        rest []
        top []]
    (each [_ id (ipairs order)]
      (table.insert (if (. m.selected id) top rest) id))
    (each [_ id (ipairs top)] (table.insert rest id))
    (var changed false)
    (for [index 1 (length order)]
      (when (not= (. order index) (. rest index)) (set changed true)))
    (set m.order rest)
    changed))

;; --- Knoten ziehen ---

(fn begin-move [m]
  "Merkt die Lagen der Gewählten; Züge rechnen immer vom Anfang aus (kein Aufsummieren von Rundungen)."
  (let [moving []]
    (each [_ id (ipairs m.order)]
      (when (. m.selected id)
        (let [node (. m.by-id id)]
          (table.insert moving {:node node :x node.x :y node.y}))))
    (set m.moving moving)
    moving))

(fn raster [value grid]
  (if (> grid 0) (* grid (round (/ value grid))) value))

(fn move-to [m dx dy]
  "Versetzt die Gezogenen um (dx, dy) in der Fläche; die erste Lage rastet, die anderen behalten ihren Abstand."
  (when m.moving
    (let [lead (. m.moving 1)]
      (when lead
        (let [step (or m.raster m.grid)
              shift-x (- (raster (+ lead.x dx) step) lead.x)
              shift-y (- (raster (+ lead.y dy) step) lead.y)]
          (set m.layout-rev (+ m.layout-rev 1))
          (each [_ entry (ipairs m.moving)]
            (set entry.node.x (+ entry.x shift-x))
            (set entry.node.y (+ entry.y shift-y))))))))

(fn set-raster [m on]
  "Raster der Fläche ein (Einrasten auf RASTER) oder aus (feines Raster m.grid)."
  (set m.raster (if on RASTER nil))
  m)

(fn snap-all [m]
  "„Am Raster ausrichten“: setzt jeden Knoten auf den nächsten Punkt des Rasters (RASTER, auch wenn es aus ist). Lagen
  stehen danach in m.positions; liefert die Liste {:id :x :y} der versetzten Knoten in Textfolge."
  (let [changed []]
    (each [_ node (ipairs m.nodes)]
      (let [x (raster node.x RASTER)
            y (raster node.y RASTER)]
        (when (or (not= x node.x) (not= y node.y))
          (set node.x x)
          (set node.y y)
          (tset m.positions node.id [x y])
          (table.insert changed {:id node.id : x : y}))))
    (set m.layout-rev (+ m.layout-rev 1))
    changed))

(fn end-move [m]
  "Schließt einen Zug ab: Lagen stehen danach in m.positions; liefert die Liste {:id :x :y} der wirklich versetzten."
  (let [changed []]
    (each [_ entry (ipairs (or m.moving []))]
      (let [node entry.node]
        (when (or (not= node.x entry.x) (not= node.y entry.y))
          (tset m.positions node.id [node.x node.y])
          (table.insert changed {:id node.id :x node.x :y node.y}))))
    (set m.moving nil)
    changed))

(fn cancel-move [m]
  (set m.layout-rev (+ m.layout-rev 1))
  (each [_ entry (ipairs (or m.moving []))]
    (set entry.node.x entry.x)
    (set entry.node.y entry.y))
  (set m.moving nil)
  m)

;; --- Verbindungen ---

(fn endpoint [node port]
  {:node node.id :port port.id :side port.side :kind port.kind :multi port.multi :handle port.handle})

(fn edge-into [m node-id port-id]
  "Die Kante, die in diesen Eingang führt (die zuletzt genannte), oder nil."
  (var found nil)
  (each [_ edge (ipairs (or (. m.in-edges node-id) []))]
    (when (= edge.to-port port-id) (set found edge)))
  found)

(fn reaches? [m start target ignore]
  "Ob von start aus über Kanten target erreichbar ist (ohne die Kante ignore)."
  (let [seen {}
        stack [start]]
    (var found false)
    (while (and (not found) (> (length stack) 0))
      (let [id (table.remove stack)]
        (if (= id target)
            (set found true)
            (when (not (. seen id))
              (tset seen id true)
              (each [_ edge (ipairs (or (. m.out-edges id) []))]
                (when (not= edge ignore) (table.insert stack edge.to)))))))
    found))

(fn check-connection [m first second ignore]
  "Prüft eine Verbindung zwischen zwei Enden in beliebiger Zugrichtung. Liefert true von nach (von ist der Ausgang) oder
  false und einen Grund: :same-side :self :kind :cycle :exists. ignore: eine Kante, die gerade gelöst wird."
  (let [from (if (= first.side :out) first second)
        to (if (= first.side :out) second first)]
    (if (or (= first.side second.side) (not= from.side :out))
        (values false :same-side)
        (and (= from.node to.node) (not m.allow-self))
        (values false :self)
        (and m.typed from.kind to.kind (not= from.kind to.kind))
        (values false :kind)
        (and m.acyclic (reaches? m to.node from.node ignore))
        (values false :cycle)
        (do
          (var exists false)
          (each [_ edge (ipairs (or (. m.out-edges from.node) [])) &until exists]
            (when (and (not= edge ignore) (= edge.to to.node) (= edge.to-port to.port) (= edge.from-port from.port))
              (set exists true)))
          (if exists
              (values false :exists)
              (values true from to))))))

(fn value-rect [node port]
  "Fläche des Werts in der Zeile eines Eingangs (Weltmaß): x y w h."
  (values (+ node.x LABEL-INSET)
          (+ node.y node.row-top (* (- port.index 1) ROW) 1)
          (- node.w (* 2 LABEL-INSET))
          (- ROW 2)))

(fn value-shown? [m node port]
  "Ob die Zeile den Wert trägt: Ein verbundener Eingang zeigt nur seinen Namen."
  (and port.value (not port.unused) (not (edge-into m node.id port.id)) true))

(fn value-at [m node wx wy]
  "Der Eingang, dessen Wert unter dem Ort liegt, oder nil."
  (var found nil)
  (each [_ port (ipairs node.inputs) &until found]
    (when (value-shown? m node port)
      (let [(x y w h) (value-rect node port)]
        (when (and (>= wx x) (< wx (+ x w)) (>= wy y) (< wy (+ y h)))
          (set found port)))))
  found)

(fn input-at [node wx wy]
  "Der Eingang, dessen ganze Zeile (Kastenbreite, mit oder ohne Kabel und Wert) unter dem Ort liegt, oder nil (Ziel beim
  Ablegen auf eine Eingangszeile)."
  (var found nil)
  (when (and (>= wx node.x) (< wx (+ node.x node.w)))
    (each [_ port (ipairs (or node.inputs [])) &until found]
      (when port.index
        (let [top (+ node.y node.row-top (* (- port.index 1) ROW))]
          (when (and (>= wy top) (< wy (+ top ROW)))
            (set found port))))))
  found)

(fn value-dragged [value start dx width]
  "Der Wert nach einem Zug um dx (Weltmaß) über die Zeilenbreite width: Die ganze Breite ist der ganze Bereich, gerastet
  auf :step und geklemmt auf :min und :max."
  (let [low (or value.min 0)
        high (or value.max 1)
        raw (+ start (* (/ dx (math.max 1 width)) (- high low)))
        step value.step
        snapped (if (and step (> step 0)) (* step (round (/ raw step))) raw)]
    (clamp snapped low high)))

(fn window-rect [node]
  "Das freie Fenster eines Knotens (Weltmaß): x y w h."
  (values (+ node.x WINDOW-INSET) (+ node.y node.window-top) (- node.w (* 2 WINDOW-INSET)) node.window.h))

(fn window-at? [node wx wy]
  (and node.window
       (let [(x y w h) (window-rect node)]
         (and (>= wx x) (< wx (+ x w)) (>= wy y) (< wy (+ y h))))))

(fn corner-at? [node wx wy]
  "Ob der Ort auf dem Griff rechts unten liegt."
  (and node.window (not node.window.fixed) (>= wx (- (+ node.x node.w) CORNER)) (< wx (+ node.x node.w))
       (>= wy (- (+ node.y node.h) CORNER)) (< wy (+ node.y node.h))))

(fn strip-at [node wx wy]
  "Der Schalter der Zeile(n) unter dem Ort oder nil."
  (let [rows (or node.strip-rows 1)
        step (or node.strip-row ROW)]
    (when (and node.strip (>= wy (+ node.y node.strip-top)) (< wy (+ node.y node.strip-top (* rows step))))
      (let [row (+ 1 (math.floor (/ (- wy (+ node.y node.strip-top)) step)))]
        (var found nil)
        (each [_ cell (ipairs node.strip) &until found]
          (when (and (= cell.row row) (>= wx (+ node.x cell.x)) (< wx (+ node.x cell.x cell.w))) (set found cell)))
        found))))

(fn row-at [node wx wy]
  "Nummer der Zeile aus :rows unter dem Ort (ab 1) oder nil."
  (let [rows (length (or node.rows []))
        top (+ node.y (or node.rows-top 0))]
    (when (and (> rows 0) (>= wx node.x) (< wx (+ node.x node.w)) (>= wy top) (< wy (+ top (* rows ROW))))
      (+ 1 (math.floor (/ (- wy top) ROW))))))

(fn band-at? [node wx wy top height]
  "Ob der Ort im Band der ganzen Knotenbreite von top (relativ zum Knoten) mit der Höhe height liegt."
  (and (>= wx node.x) (< wx (+ node.x node.w)) (>= wy (+ node.y top)) (< wy (+ node.y top height))))

(fn preview-top [node]
  (+ node.row-top (* (or node.port-rows 0) ROW)))

(fn hint-at [node wx wy]
  "Zeile aus :rows, Schalter, Titelsymbol, Fehlerzeile (:fault), Grundzeile (:error) oder Bildzeile mit Hinweis unter
  dem Ort (die Tabelle selbst, ihr Feld :hint ist der Text) oder nil."
  (let [row (row-at node wx wy)
        item (or (and row (. node.rows row)) (strip-at node wx wy)
                 (and (title-symbol-at? node wx wy) node.title-symbol)
                 (and node.fault-tip (band-at? node wx wy node.fault-top ROW) node.fault-tip)
                 (and node.error-tip (band-at? node wx wy TITLE ROW) node.error-tip)
                 (and node.preview node.preview-tip (band-at? node wx wy (preview-top node) PREVIEW)
                      node.preview-tip))]
    (when (and item item.hint) item)))

(fn title-hint-at [node wx wy]
  "Der Grund (:fault) auf dem Titel unter dem Ort oder nil; auch unter :detail-zoom, wo der Kasten nur den Titel zeigt."
  (and node.fault-tip (not (title-symbol-at? node wx wy)) (band-at? node wx wy 0 TITLE) node.fault-tip))

(fn resize-window [m node w h measure]
  "Neue Größe des Fensters: auf das Raster, nicht unter die Mindestmaße."
  (set node.window.w (math.max WINDOW-MIN-W (raster w m.grid)))
  (set node.window.h (math.max WINDOW-MIN-H (raster h m.grid)))
  (set node.w 0)
  (measure-node m node measure)
  (set m.layout-rev (+ m.layout-rev 1))
  node)

(fn drop-target [m wx wy slop side]
  "Das Ende, an dem ein Kabel abgelegt würde, das auf der Seite side (:in oder :out) noch frei ist. Knoten mit Griff
  nehmen es am ganzen Kasten."
  (let [(kind node port) (hit m wx wy slop)]
    (if (and (= kind :port) (= port.side side))
        (endpoint node port)
        (and node node.handle)
        (endpoint node (if (= side :out) node.handle-out node.handle-in))
        nil)))

(fn describe [m]
  "Kurzer Text für den Befehlskanal: je Knoten eine Zeile mit Lage."
  (let [lines []]
    (each [_ node (ipairs m.nodes)]
      (table.insert lines (string.format "%s %d %d %d %d%s" node.id node.x node.y node.w node.h
                                         (if (. m.selected node.id) " gewählt" ""))))
    (table.concat lines "\n")))

{: new : set-graph : arrange : reset-layout : drop-positions-except : ranks-of : elide : wrap-text : wrap-words
 : measured-node : zoom-of : to-screen : to-world : set-pan : pan-by : zoom-to : zoom-step : bounds : fit : view-scroll
 : port-position : port-of : border-point : wire-path : edge-path : edge-text : edge-label-center
 : group-frames : edge-key
 : hit : hit-edge : nodes-in-rect
 : clear-selection : select-only : toggle-node : select-edge-only : toggle-edge : select-all : select-rect
 : selected-nodes : selected-edges : raise-selected
 : begin-move : move-to : end-move : cancel-move : set-raster : snap-all : mark-rect : mark-at? : title-symbol-rect : title-symbol-at? : route-of : curve-path
 : endpoint : edge-into : reaches? : check-connection : drop-target : describe
 : value-rect : value-shown? : value-at : input-at : value-dragged
 : window-rect : window-at? : corner-at? : strip-at : row-at : hint-at : title-hint-at : resize-window
 :WINDOW-INSET WINDOW-INSET :CORNER CORNER :STRIP-SYMBOL STRIP-SYMBOL :STRIP-SYMBOL-ROW STRIP-SYMBOL-ROW
 :STRIP-GROUP-GAP STRIP-GROUP-GAP
 :ZOOMS ZOOMS :HOME-ZOOM HOME-ZOOM :ROW ROW :TITLE TITLE :LABEL-INSET LABEL-INSET :PAD PAD :PREVIEW PREVIEW
 :RASTER RASTER :MAJOR MAJOR :CURVE-POINTS CURVE-POINTS :SCROLL-SLACK SCROLL-SLACK :EDGE-SLOP EDGE-SLOP :GROUP-TITLE GROUP-TITLE
 :GRID-X GRID-X :GRID-Y GRID-Y}
