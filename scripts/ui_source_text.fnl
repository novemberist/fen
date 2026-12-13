;; Oberflächen als Textdatei (.ui): lesen, schreiben und in eine ui-Beschreibung übersetzen, ohne Engine.
;;
;;   (local source (require :ui_source_text))
;;   (let [(document cause) (source.read text "example.ui")]
;;     (if document
;;         (let [description (source.description document)]
;;           ;; (ui.build description) baut denselben Baum wie aus Fennel-Daten
;;           ...)
;;         (print cause)))                         ; „example.ui:12: Grund“
;;
;; Format (Dialekt der Szenendatei):
;;
;;   # Kommentar
;;   ui 1
;;   free #root owner=window units=dp layer=4 rect=0,0,800,600 style=window shortcut.speichern=gespeichert
;;     line #kopf padding=6 gap=4 dir=row style=toolbar
;;       text #titel text="Szene: Hof" size=20 style=heading
;;       box #spielen symbol=play symbol-size=24 pointer.hit=true pointer.cursor=pointer on-event=spielen
;;     include teile/status.ui
;;     text #feld text="" focusable=true takes-arrows=true text-edit.multiline=true text-edit.max-length=200
;;
;; Regeln:
;; - Erste Zeile außer Kommentaren `ui 1`; genau eine Wurzel auf Einrückung 0. Einrückung in Schritten von zwei
;;   Leerzeichen; Tabulatoren sind ein Fehler. Die Einrückung ist die Verschachtelung, die Zeilenfolge die Vorordnung.
;; - Jede Elementzeile: Art, optional `#name` (eindeutig im ganzen Baum, Schlüssel zum Neuladen), dann `feld=wert`.
;;   `#` mit Leerraum dahinter beginnt einen Kommentar; `#name` ist ein Wort.
;; - Werte wie in `.scene`: Zahl, true/false, Wort, "Text" mit \" \\ \n; Listen mit Komma (rect=0,0,800,600).
;;   Verschachtelte Angaben tragen einen Punkt: pointer.hit=true, pointer.cursor=pointer, text-edit.multiline=true,
;;   text-edit.max-length=200, shortcut.<aktionsname>=<rückrufname>. Spalten: columns=100,auto,grow,grow:2.
;;   Alle ui-Eigenschaften stehen zur Verfügung; Rückrufe sind Namen.
;; - `include <pfad>` setzt die Wurzel einer anderen .ui an dieser Stelle als Kind ein; der Pfad gilt relativ zur
;;   einschließenden Datei. Kreise und mehr als `limits.depth` Ebenen sind Fehler.
;; - Fehler (Lesen scheitert, nil und „datei:zeile: Grund“): Bau der Zeile, unbekannte Art oder Eigenschaft, falscher
;;   Wert, doppelter Name, Verweis auf einen fehlenden Fokusnachbarn, jede Grenze. Nichts bricht ab.
;; - Eine Zeile darf auch eine **Widgetart** aus ui_widgets_catalog.fnl sein (label, push-button, text-field,
;;   window, list, menu-bar, …). Ihre Eigenschaften stehen im Schema der Art, dazu gelten die gemeinsamen Element-
;;   eigenschaften (rect, width, style, …) für den Wurzelteil. `expand` macht daraus vor ui.build die Elemente; der
;;   Text der Datei behält die Widgetzeile (write-description schreibt sie, nicht die expandierten Elemente).
;;
;; Schreiben: `write` gibt die gelesenen Zeilen unverändert aus (auch Kommentare, CRLF, BOM, fehlender Zeilenwechsel
;; am Ende). `write-description` schreibt eine Beschreibung in der festen Schreibweise dieser Datei (Widgetzeilen als
;; Widgetzeilen, Elemente als Elemente); Lesen und Schreiben derselben Beschreibung ergibt denselben Text (Rundreise).
;; Setzt text_lines, keys und ui_widgets_schema voraus und läuft unter LuaJIT allein.
(local lines (require :text_lines))
(local {: sorted-keys} (require :keys))
(local schema (require :ui_widgets_schema))
(local lang (require :lang))
(local {: finite? : format-number : space? : skip-space : read-word : control? : encode} lines)
(local byte string.byte)
(local sub string.sub)
(local find string.find)

;; Fassung des Formats, die dieser Leser kennt.
(local ui-version 1)
;; Grenzen: Bytes je Datei, Bytes je Zeile, Elemente im Baum, Eigenschaften je Element, Ebenen von includes, Dateien
;; im Baum (Hauptdatei und includes), Tiefe der Einrückung.
(local limits {:bytes (* 4 1024 1024) :line 4096 :elements 65536 :props 128 :depth 8 :files 64 :indent 64})
;; Arten, die ui annimmt (die Kurzformen werden beim Bau zu free mit layout).
(local kinds {:free true :box true :text true :drawing true :viewport true :cells true
              :line true :row true :column true :screen true :stack true :grid true :anchor true :scroll true
              :spacer true})
(local layout-words {:free true :stack true :line true :grid true :anchor true :scroll true})
(local direction-words {:row true :column true})
(local align-words {:start true :center true :end true :fill true})
(local justify-words {:start true :center true :end true :between true})
(local anchor-words {:top-left true :top true :top-right true :left true :center true :right true
                     :bottom-left true :bottom true :bottom-right true})
(local units-words {:canvas true :dp true :pixels true})
(local rotation-words {:none true :ccw true :cw true})
(local owner-words {:world true :window true})
(local cursor-words {:default true :text true :pointer true :ew-resize true :ns-resize true :nwse-resize true
                     :nesw-resize true :move true})
(local pointer-flags {:hit true :ignore true :disabled true :drag true :drop true :modal true :wheel true
                      :capture true})
(local text-edit-words {:multiline true :max-length true :on-change true :on-submit true})

(local boolean-props {:hidden true :wrap true :clip true :focusable true :focus-scope true :takes-arrows true :selected true})
(local nonnegative-props {:width true :height true :min-width true :min-height true :max-width true :max-height true
                          :grow true})
(local word-props {:layout layout-words :dir direction-words :align-x align-words :align-y align-words
                   :align align-words :justify justify-words :anchor anchor-words :units units-words
                   :rotation rotation-words :owner owner-words})
(local string-props {:text true :style true :on-event true :symbol true :focus-left true :focus-right true
                     :focus-up true :focus-down true})
;; Eigenschaften, die nur an der Wurzel stehen (owner/layer/units) oder nur an einem Fokusbereich (shortcuts).
(local root-props {:owner true :units true :layer true})
;; Aussehensangaben einer Widgetzeile; sie gehen an den Aussehensteil des Schemas, wenn dessen Wurzel keine Fläche trägt.
(local appearance-props {:style true :selected true :color true :radius true :font true :size true
                         :symbol true :symbol-size true})
;; Alle Feldnamen, die der Schreiber kennt (layout ist in der Art, id im #name).
(local known-props
  (let [found {:id true :layout true :columns true :text-edit true :pointer true :shortcuts true
               :rect true :radius true :offset-x true :offset-y true :size true :font true :symbol-size true
               :color true :caret-color true :selection-color true :scroll true :gap true :margin true :padding true
               :layer true
               ;; Quellen eines Kastens ohne Dateibild (Laufzeitkennungen von Video und Nebenansicht).
               :video true :view true
               ;; Zellraster (Konsole, Log).
               :cell-columns true :cell-rows true :column-chars true :column-gap true :row-height true
               :hidden-columns true :background true}]
    (each [name _ (pairs boolean-props)] (tset found name true))
    (each [name _ (pairs nonnegative-props)] (tset found name true))
    (each [name _ (pairs word-props)] (tset found name true))
    (each [name _ (pairs string-props)] (tset found name true))
    (each [name _ (pairs root-props)] (tset found name true))
    found))
;; Feste Folge beim Schreiben (layout ist in der Art enthalten, id im #name).
(local prop-order [:owner :units :layer :rect :width :height :min-width :min-height :max-width :max-height :grow
                   :margin :padding :gap :dir :wrap :align-x :align-y :align :justify :anchor :offset-x :offset-y
                   :hidden :clip :layout :columns :cell-columns :cell-rows :column-chars :column-gap :row-height :hidden-columns
                   :background :scroll :style :selected :color :radius :font :size :rotation :symbol :symbol-size :video :view :text
                   :text-edit :caret-color :selection-color :pointer :on-event :focusable :focus-scope
                   :takes-arrows :focus-left :focus-right :focus-up :focus-down :shortcuts])
(local list-lengths {:rect 4 :color 4 :caret-color 4 :selection-color 4 :scroll 2})

;;; Fehler und kleine Leser

(fn ui-error [reading number reason]
  (error {:ui-error (.. reading.name ":" number ": " reason)}))

(fn element-error [element reason]
  (error {:ui-error (.. element.file ":" element.number ": " reason)}))

(fn number-text? [value]
  (or (not= nil (find value "^[-+]?%d+$"))
      (not= nil (find value "^[-+]?%d*%.%d+$"))
      (not= nil (find value "^[-+]?%d+%.?%d*[eE][-+]?%d+$"))))

(fn read-number [reading number key value]
  (let [number-value (and (number-text? value) (tonumber value))]
    (if (and number-value (finite? number-value)) number-value
        (ui-error reading number (.. key ": " value " ist keine Zahl")))))

(fn read-integer [reading number key value]
  (let [number-value (read-number reading number key value)]
    (if (= number-value (math.floor number-value)) number-value
        (ui-error reading number (.. key ": " value " ist keine ganze Zahl")))))

(fn read-boolean [reading number key value]
  (if (= value "true") true
      (= value "false") false
      (ui-error reading number (.. key ": true oder false erwartet, nicht " value))))

(fn read-word-in [reading number key value allowed]
  (if (. allowed value) value
      (ui-error reading number (.. key ": " value " ist nicht erlaubt"))))

(fn split-list [value]
  "Die Glieder einer Kommaliste; leere Glieder sind nil."
  (let [parts []]
    (var start 1)
    (var fine true)
    (while (and fine (<= start (+ (length value) 1)))
      (let [comma (find value "," start true)
            stop (if comma (- comma 1) (length value))
            part (sub value start stop)]
        (when (= part "") (set fine false))
        (when fine (table.insert parts part))
        (if comma (set start (+ comma 1)) (set start (+ (length value) 2)))))
    (if fine parts nil)))

(fn read-list [reading number key value count low high]
  "Zahlenliste mit count Gliedern (oder zwischen low und high), alle endlich."
  (let [parts (or (split-list value)
                  (ui-error reading number (.. key ": leeres Glied in der Liste")))]
    (when (not (or (and count (= (length parts) count))
                   (and low (>= (length parts) low) (<= (length parts) high))))
      (ui-error reading number (.. key ": " (length parts) " Zahlen, erwartet "
                                   (if count (tostring count) (.. low " bis " high)))))
    (let [numbers []]
      (each [_ part (ipairs parts)]
        (table.insert numbers (read-number reading number key part)))
      numbers)))

(fn read-edges [reading number key value]
  "Ränder: eine Zahl oder eine Liste aus zwei oder vier Zahlen (wie ui)."
  (if (not (find value "," 1 true))
      (read-number reading number key value)
      (read-list reading number key value nil 2 4)))

(fn read-number-or-list [reading number key value]
  "Eine Zahl oder eine Kommaliste von Zahlen (Spaltenbreiten, Zeilenhöhen)."
  (if (find value "," 1 true)
      (read-list reading number key value nil 1 1024)
      (read-number reading number key value)))

(fn read-integer-list [reading number key value]
  "Eine Kommaliste ganzer Zahlen ab 1 (ausgeblendete Spalten)."
  (let [numbers (read-list reading number key value nil 1 1024)]
    (each [_ number-value (ipairs numbers)]
      (when (or (< number-value 1) (not= number-value (math.floor number-value)))
        (ui-error reading number (.. key ": " value " braucht ganze Zahlen ab 1"))))
    numbers))

(fn read-columns [reading number key value]
  "Spalten wie in ui: Zahl, auto, grow oder grow:Anteil."
  (let [parts (or (split-list value) (ui-error reading number (.. key ": leeres Glied in der Liste")))
        columns []]
    (each [_ part (ipairs parts)]
      (if (= part "auto") (table.insert columns :auto)
          (= part "grow") (table.insert columns :grow)
          (not= nil (find part "^grow:"))
          (let [amount (read-number reading number key (sub part 6))]
            (when (<= amount 0) (ui-error reading number (.. key ": grow: braucht einen Anteil über 0")))
            (table.insert columns {:grow amount}))
          (table.insert columns (read-number reading number key part))))
    columns))

;;; Zeilen zerlegen

(fn scan-line [reading text number]
  "Zerlegt eine Zeile in Einrückung (Tiefe), Wörter und Rest. Wörter wie in text_lines; `#` mit Leerraum dahinter
  beginnt den Kommentar, `#name` ist ein Wort."
  (when (find text "\t" 1 true)
    (ui-error reading number "Tabulator in der Zeile (Einrückung sind Leerzeichen)"))
  (let [first (skip-space text 1)
        indent (sub text 1 (- first 1))
        tokens []]
    (when (> (length indent) reading.limits.indent)
      (ui-error reading number (.. "Einrückung tiefer als " reading.limits.indent " Zeichen")))
    (when (not= 0 (% (length indent) 2))
      (ui-error reading number "Einrückung in Schritten von zwei Leerzeichen"))
    (var pos first)
    (var tail nil)
    (var problem nil)
    (while (and (not tail) (not problem))
      (let [start (skip-space text pos)
            b (byte text start)]
        (if (= b nil) (set tail "")
            (and (= b 35) (or (= start (length text)) (space? (byte text (+ start 1)))))
            (set tail (sub text start))
            (let [(raw prefix quoted after) (read-word text start)]
              (if (not raw) (set problem prefix)
                  (do (table.insert tokens {:raw raw :prefix prefix :quoted quoted})
                      (set pos after)))))))
    (if problem
        (ui-error reading number problem)
        (values indent (/ (length indent) 2) tokens tail))))

;;; Eigenschaften einer Zeile

(fn field-of-raw [reading number token]
  "Feld und Wert eines Worts key=wert."
  (let [prefix token.prefix
        equals (find prefix "=" 1 true)
        key (and equals (sub prefix 1 (- equals 1)))]
    (if (or (not key) (= key ""))
        (ui-error reading number (.. token.raw " ist nicht feld=wert"))
        (if token.quoted
            (if (= equals (length prefix))
                (values key token.quoted)
                (ui-error reading number (.. "Anführungszeichen nach " prefix " gehören hinter =")))
            (values key (sub prefix (+ equals 1)))))))

(fn field-of [reading number token]
  "Wie field-of-raw; ein Feld `<name>-key=schlüssel` (text-key, title-key, placeholder-key …) setzt `<name>` auf den
  Text des Schlüssels in der gewählten Sprache (assets/lang). Der Text gilt beim Lesen; wer die Sprache wechselt, liest
  die Datei neu."
  (let [(key value) (field-of-raw reading number token)]
    (if (and (> (length key) 4) (= (sub key -4) "-key"))
        (values (sub key 1 -5) (lang.t value))
        (values key value))))

(fn key-part? [part]
  (and (= (type part) :string) (> (length part) 0) (not= nil (find part "^[%a_][%w_%-]*$"))))

(fn property-path [reading number key]
  "Ein Eigenschaftsname: ohne Punkt eine bekannte Eigenschaft, sonst pointer/text-edit/shortcut und ein Name."
  (let [dot (find key "." 1 true)]
    (if (not dot)
        (if (. known-props key)
            (values key nil)
            (ui-error reading number (.. "unbekannte Eigenschaft " key)))
        (let [head (sub key 1 (- dot 1))
              rest (sub key (+ dot 1))]
          (when (or (not= nil (find rest "." 1 true)) (not (key-part? rest)))
            (ui-error reading number (.. "unbekannter Eigenschaftsname " key)))
          (if (or (= head "pointer") (= head "text-edit") (= head "shortcut"))
              (values head rest)
              (ui-error reading number (.. "unbekannte Eigenschaft " key)))))))

(fn put-pointer [reading element number rest value]
  (when (= rest "")
    (ui-error reading number "pointer braucht pointer.<eigenschaft>=wert"))
  (when (not element.props.pointer) (set element.props.pointer {}))
  (if (= rest "cursor")
      (let [cursor (read-word-in reading number "pointer.cursor" value cursor-words)]
        (tset element.props.pointer "cursor" cursor))
      (if (. pointer-flags rest)
          (let [flag (read-boolean reading number (.. "pointer." rest) value)]
            (tset element.props.pointer rest flag))
          (ui-error reading number (.. "unbekannte Zeigereigenschaft " rest)))))

(fn put-text-edit [reading element number rest value]
  (if (= rest "")
      (do
        (when (not= nil element.props.text-edit)
          (ui-error reading number "text-edit steht zweimal"))
        (let [flag (read-boolean reading number "text-edit" value)]
          (when flag (set element.props.text-edit true))))
      (do
        (when (= element.props.text-edit true)
          (ui-error reading number "text-edit=true schließt text-edit.<eigenschaft> aus"))
        (when (not element.props.text-edit) (set element.props.text-edit {}))
        (when (not (. text-edit-words rest))
          (ui-error reading number (.. "unbekannte Textangabe " rest)))
        (when (not= nil (. element.props.text-edit rest))
          (ui-error reading number (.. "text-edit." rest " steht zweimal")))
        (if (= rest "multiline")
            (tset element.props.text-edit rest (read-boolean reading number "text-edit.multiline" value))
            (= rest "max-length")
            (let [amount (read-integer reading number "text-edit.max-length" value)]
              (when (<= amount 0) (ui-error reading number "text-edit.max-length muss positiv sein"))
              (tset element.props.text-edit rest amount))
            (do
              (when (control? value)
                (ui-error reading number "Steuerzeichen im Rückrufnamen"))
              (tset element.props.text-edit rest value))))))

(fn put-shortcut [reading element number rest value]
  (when (not (key-part? rest))
    (ui-error reading number (.. "unbekannter Aktionsname " rest)))
  (when (control? value)
    (ui-error reading number "Steuerzeichen im Rückrufnamen"))
  (when (not element.props.shortcuts) (set element.props.shortcuts {}))
  (when (not= nil (. element.props.shortcuts rest))
    (ui-error reading number (.. "shortcut." rest " steht zweimal")))
  (tset element.props.shortcuts rest value))

(fn put-prop [reading element number token]
  (let [(key value) (field-of reading number token)
        (head rest) (property-path reading number key)]
    (when (. element.seen-text key)
      (ui-error reading number (.. "Feld " key " steht zweimal")))
    (tset element.seen-text key true)
    (if (and (= head "pointer") (not rest))
        (ui-error reading number "pointer braucht pointer.<eigenschaft>=wert")
        (= head "pointer") (put-pointer reading element number rest value)
        (= head "text-edit") (put-text-edit reading element number (or rest "") value)
        (= head "shortcut") (put-shortcut reading element number rest value)
        (. boolean-props key) (tset element.props key (read-boolean reading number key value))
        (. nonnegative-props key)
        (let [amount (read-number reading number key value)]
          (when (< amount 0) (ui-error reading number (.. key ": " value " ist negativ")))
          (tset element.props key amount))
        (= key "layer")
        (let [amount (read-integer reading number key value)]
          (when (or (< amount 0) (> amount 7)) (ui-error reading number "layer muss 0 bis 7 sein"))
          (tset element.props key amount))
        (= key "radius")
        (let [amount (read-number reading number key value)]
          (when (< amount 0) (ui-error reading number "radius muss nicht negativ sein"))
          (tset element.props key amount))
        (= key "font")
        (let [amount (read-integer reading number key value)]
          (when (< amount 0) (ui-error reading number "font muss eine Kennung sein"))
          (tset element.props key amount))
        (= key "size")
        (let [amount (read-number reading number key value)]
          (when (<= amount 0) (ui-error reading number "size muss positiv sein"))
          (tset element.props key amount))
        (= key "symbol-size")
        (let [amount (read-integer reading number key value)]
          (when (or (< amount 8) (> amount 256)) (ui-error reading number "symbol-size muss 8 bis 256 sein"))
          (tset element.props key amount))
        ;; Video und Nebenansicht als Kennungen der Laufzeit (wie font).
        (or (= key "video") (= key "view"))
        (let [amount (read-integer reading number key value)]
          (when (< amount 0) (ui-error reading number (.. key " muss eine Kennung ab 0 sein")))
          (tset element.props key amount))
        (or (= key "offset-x") (= key "offset-y"))
        (tset element.props key (read-number reading number key value))
        (or (= key "margin") (= key "padding") (= key "gap"))
        (if (= key "gap")
            (if (find value "," 1 true)
                (tset element.props key (read-list reading number key value 2 nil nil))
                (tset element.props key (read-number reading number key value)))
            (tset element.props key (read-edges reading number key value)))
        (or (= key "cell-columns") (= key "cell-rows"))
        (let [amount (read-integer reading number key value)
              high (if (= key "cell-columns") 1024 65536)]
          (when (or (< amount 1) (> amount high))
            (ui-error reading number (.. key " muss 1 bis " high " sein")))
          (tset element.props key amount))
        (or (= key "column-chars") (= key "column-gap") (= key "row-height"))
        (tset element.props key (read-number-or-list reading number key value))
        (= key "hidden-columns")
        (tset element.props key (read-integer-list reading number key value))
        (= key "background")
        (tset element.props key (read-boolean reading number key value))
        (. list-lengths key)
        (tset element.props key (read-list reading number key value (. list-lengths key) nil nil))
        (= key "columns") (tset element.props key (read-columns reading number key value))
        (. word-props key) (tset element.props key (read-word-in reading number key value (. word-props key)))
        (. string-props key)
        (do
          (when (control? value) (ui-error reading number (.. "Steuerzeichen in " key)))
          (tset element.props key value))
        (= key "text-edit") (put-text-edit reading element number "" value)
        (= key "pointer") (ui-error reading number "pointer braucht pointer.<eigenschaft>=wert")
        (= key "shortcuts") (ui-error reading number "Kürzel stehen als shortcut.<aktion>=<rückruf>")
        (ui-error reading number (.. "unbekannte Eigenschaft " key)))))

;;; Elemente

(fn name-token? [token]
  (and (not token.quoted) (> (length token.prefix) 1) (= (sub token.prefix 1 1) "#")))

(fn name-ok? [name]
  (and (= (type name) :string) (<= (length name) 64) (not= nil (find name "^[%a_][%w_%.%-]*$"))))

(fn read-name [reading number token]
  (let [name (sub token.prefix 2)]
    (when (not (name-ok? name))
      (ui-error reading number (.. token.raw " ist kein Name (Buchstabe oder _, dann Buchstaben, Ziffern, _ . -)")))
    name))

(fn validate-element [element partial?]
  "Was von der Art abhängt; Eigenschaftswerte prüfte put-prop schon. partial? lässt die Pflichtangaben eines
  Zellrasters aus (für die gemeinsamen Eigenschaften einer Widgetzeile, deren Zellgröße aus dem Schema kommt)."
  (let [kind element.kind
        props element.props
        painted (or (= kind :text) (= kind :box) (= kind :cells))
        cell-props [:cell-columns :cell-rows :column-chars :column-gap :row-height :hidden-columns :background]
        has-cells (let [found [false]]
                    (each [_ key (ipairs cell-props) &until (. found 1)]
                      (when (not= (. props key) nil) (set (. found 1) true)))
                    (. found 1))]
    (when (and props.text (not= kind :text))
      (element-error element "text gehört an ein Textelement"))
    (when (and (or props.color props.radius props.font props.size) (not painted))
      (element-error element "color, radius, font und size gehören an box oder text"))
    (when (and (or props.symbol props.symbol-size) (not= kind :box))
      (element-error element "symbol gehört an einen Kasten (box)"))
    (when (and (or props.text-edit props.caret-color props.selection-color) (not= kind :text))
      (element-error element "text-edit und Textfarben gehören an ein Textelement"))
    (when (and props.rotation (not= kind :text))
      (element-error element "rotation gehört an ein Textelement"))
    (when (and props.rotation (not= props.rotation :none) (or props.wrap props.text-edit))
      (element-error element "rotation schließt wrap und text-edit aus"))
    (when (and has-cells (not= kind :cells))
      (element-error element "Zellangaben gehören an ein cells-Element"))
    (when (and (= kind :cells) (not partial?))
      (when (not props.cell-columns) (element-error element "cells braucht cell-columns"))
      (when (not props.cell-rows) (element-error element "cells braucht cell-rows"))
      (when (> (* props.cell-columns props.cell-rows) 1048576)
        (element-error element "höchstens 1.048.576 Zellen"))
      (when (and (= (type props.column-chars) :table)
                 (not= (length props.column-chars) props.cell-columns))
        (element-error element "column-chars braucht eine Zahl je Spalte"))
      (when (and (= (type props.column-gap) :table)
                 (not= (length props.column-gap) props.cell-columns))
        (element-error element "column-gap braucht eine Zahl je Spalte"))
      (when (and (= (type props.row-height) :table)
                 (not= (length props.row-height) props.cell-rows))
        (element-error element "row-height braucht eine Zahl je Zeile"))
      (each [_ column (ipairs (or props.hidden-columns []))]
        (when (> column props.cell-columns)
          (element-error element "hidden-columns nennt eine Spalte über cell-columns"))))
    (when (and props.symbol-size (not props.symbol))
      (element-error element "symbol-size gehört zu symbol"))
    (when (and props.symbol (not props.symbol-size) (not props.rect))
      (element-error element "symbol braucht symbol-size oder ein rect für die Vorgabe"))))

(fn widget-root-kind [spec]
  "Die Elementart des Wurzelteils eines Schemas."
  (var kind nil)
  (each [_ entry (ipairs spec.parts) &until kind]
    (let [p (. entry 2)]
      (when (= p.parent nil) (set kind (or p.element :free)))))
  (or kind :free))

(fn widget-part-kind [spec part]
  "Die Elementart eines benannten Teils oder nil."
  (var kind nil)
  (each [_ entry (ipairs spec.parts) &until kind]
    (when (= (tostring (. entry 1)) part)
      (set kind (or (. entry 2 :element) :free))))
  kind)

(fn read-widget-value [reading number key spec value]
  "Ein Wert einer Widgeteigenschaft nach ihrem Typ im Schema."
  (case (or spec.type :any)
    :string (do (when (control? value) (ui-error reading number (.. "Steuerzeichen in " key))) value)
    :keyword (do (when (control? value) (ui-error reading number (.. "Steuerzeichen in " key))) value)
    :number (read-number reading number key value)
    :boolean (read-boolean reading number key value)
    :color (let [numbers (read-list reading number key value 4 nil nil)]
             (each [_ part (ipairs numbers)]
               (when (or (< part 0) (> part 1))
                 (ui-error reading number (.. key ": " value " braucht vier Zahlen von 0 bis 1"))))
             numbers)
    _ (ui-error reading number (.. key ": unbekannter Typ im Schema"))))

(fn new-element [reading tokens number indent-depth line parent]
  (let [kind-token (. tokens 1)
        kind (and (not kind-token.quoted) kind-token.prefix)
        widget (and kind (schema.catalog? kind) kind)]
    (when (not (and kind (or (. kinds kind) widget)))
      (ui-error reading number (.. (tostring kind-token.raw)
                                   " ist keine Art (free, box, text, drawing, viewport, cells, line, row, column, screen, stack, grid, anchor, scroll, spacer)"
                                   " und keine Widgetart")))
    (var at 2)
    (var name nil)
    (when (and (. tokens at) (name-token? (. tokens at)))
      (set name (read-name reading number (. tokens at)))
      (set at (+ at 1)))
    (when (> (- (length tokens) at -1) reading.limits.props)
      (ui-error reading number (.. "mehr als " reading.limits.props " Eigenschaften in einer Zeile")))
    (if widget
        (let [(spec meta) (schema.catalog-entry widget)
              element {:kind widget :name name :file reading.name :number number :depth indent-depth
                       :parent parent :props {} :children [] :line line :seen-text {}
                       :widget spec :widget-meta meta :root-kind (widget-root-kind spec)
                       :prefix nil :expanded nil :expanded-tree nil}
              props element.props]
          (when name (tset props :id name))
          (for [index at (length tokens)]
            (let [(key value) (field-of reading number (. tokens index))]
              (if (. (or spec.props {}) key)
                  (do
                    (when (. element.seen-text key)
                      (ui-error reading number (.. "Feld " key " steht zweimal")))
                    (tset element.seen-text key true)
                    (tset props key (read-widget-value reading number key (. spec.props key) value)))
                  ;; Gemeinsame Elementeigenschaft der Wurzel (rect, width, style, …); put-prop prüft Doppelte.
                  (put-prop reading element number (. tokens index)))))
          (each [key entry (pairs (or spec.props {}))]
            (when (and entry.required (= (. props key) nil))
              (ui-error reading number (.. "Widget " widget " braucht die Eigenschaft " (tostring key)))))
          ;; Gemeinsame Eigenschaften gegen die Wurzelart prüfen (Aussehen gegen den Aussehensteil); Pflichtangaben
          ;; eines Zellrasters kommen aus dem Schema, deshalb partial?.
          (let [common {}
                style-common {}
                style-part (and meta meta.style-part)]
            (each [key value (pairs props)]
              (when (and (not= key :id) (not (. (or spec.props {}) key)))
                (if (and style-part (. appearance-props key))
                    (tset style-common key value)
                    (tset common key value))))
            (validate-element {:kind element.root-kind :props common :file reading.name :number number} true)
            (when (> (length (sorted-keys style-common)) 0)
              (validate-element {:kind (or (and style-part (widget-part-kind spec style-part))
                                           element.root-kind)
                                 :props style-common :file reading.name :number number} true)))
          element)
        (let [element {: kind :name name :file reading.name :number number :depth indent-depth :parent parent
                       :props {} :children [] :line line :seen-text {}}]
          (when name (tset element.props :id name))
          (for [index at (length tokens)]
            (put-prop reading element number (. tokens index)))
          (validate-element element)
          element))))

(fn depth-shift [element depth]
  "Setzt die Tiefe eines eingeschlossenen Teilbaums ab depth (die Wurzel selbst steht auf depth)."
  (set element.depth depth)
  (each [_ child (ipairs element.children)] (depth-shift child (+ depth 1))))

;;; Includes

(fn dirname [path]
  (var last nil)
  (var at 1)
  (var slash (find path "/" at true))
  (while slash
    (set last slash)
    (set at (+ slash 1))
    (set slash (find path "/" at true)))
  (if last (sub path 1 (- last 1)) ""))

(fn join-path [base path]
  (if (= base "") path (.. base "/" path)))

(fn norm-path [base path]
  "Ein Pfad relativ zu base, ohne . und ..; nil, wenn er absolut ist oder über die Wurzel hinausgeht."
  (if (or (= path "") (= (sub path 1 1) "/") (control? path))
      nil
      (let [full (join-path base path)
            parts []]
        (var ok true)
        (each [part (full:gmatch "[^/]+") &until (not ok)]
          (if (= part ".") nil
              (= part "..") (if (and (> (length parts) 0) (not= (. parts (length parts)) ".."))
                                (table.remove parts)
                                (table.insert parts ".."))
              (table.insert parts part)))
        (when ok (table.concat parts "/")))))

(fn default-read [path]
  (let [file (io.open path "rb")]
    (if (not file) (values nil (.. path ": lässt sich nicht öffnen"))
        (let [content (file:read "*a")]
          (file:close)
          content))))

;;; Lesen

(var parse-lines nil)

(fn read-included [reading resolved]
  "Liest eine eingeschlossene Datei; nil und der Grund statt eines Abbruchs."
  (if (not reading.read-file)
      (values nil "include braucht einen Leser (:read-file)")
      (let [state reading.state]
        (if (>= (or state.files 0) reading.limits.files)
            (values nil (.. "mehr als " reading.limits.files " Dateien im Baum"))
            (>= (or reading.include-depth 0) reading.limits.depth)
            (values nil (.. "includes tiefer als " reading.limits.depth " Ebenen"))
            (do
              (var circle nil)
              (each [_ other (ipairs reading.stack)]
                (when (= other resolved) (set circle true)))
              (if circle
                  (values nil (.. "include-Kreis: " (table.concat reading.stack " -> ") " -> " resolved))
                  (do
                    (set state.files (+ (or state.files 0) 1))
                    (let [(ok content cause) (pcall reading.read-file resolved)]
                      (if (not ok)
                          (values nil (.. resolved ": " (tostring content)))
                          (= content nil)
                          (values nil (or cause (.. resolved ": lässt sich nicht lesen")))
                          (let [stack []]
                            (each [_ path (ipairs reading.stack)] (table.insert stack path))
                            (table.insert stack resolved)
                            (let [(ok inner) (pcall parse-lines content resolved
                                                    {:base (dirname resolved) :stack stack
                                                     :include-depth (+ (or reading.include-depth 0) 1)
                                                     :state state :read-file reading.read-file
                                                     :limits reading.limits})]
                              (if (not ok)
                                  (values nil (or (and (= (type inner) :table) inner.ui-error)
                                                  (tostring inner)))
                                  (if (not inner.version)
                                      (values nil (.. resolved ": keine Zeile ui <Fassung>"))
                                      (if (not inner.root)
                                          (values nil (.. resolved ": keine Wurzel"))
                                          (values inner.root inner)))))))))))))))

(set parse-lines
  (fn [text name settings]
    "Liest Text als eine .ui-Datei. settings: base, stack, include-depth, state (Dateizähler), read-file."
    (let [document {: name :version nil :bom "" :lines [] :root nil :elements [] :by-name {} :includes []
                    :ending "\n" :indent "  " :limits settings.limits}
          reading {: name :limits settings.limits :number 0 :base settings.base :stack settings.stack
                   :include-depth settings.include-depth :state settings.state :read-file settings.read-file}
          size (length text)]
      (when (> size settings.limits.bytes)
        (error {:ui-error (.. name ": größer als " settings.limits.bytes " Bytes")}))
      (var pos 1)
      (when (= (sub text 1 3) "\239\187\191")
        (set document.bom "\239\187\191")
        (set pos 4))
      (var last-depth -1)
      (var stack [])
      (while (<= pos size)
        (let [newline (find text "\n" pos true)
              stop (if newline (- newline 1) size)
              crlf (and newline (> stop (- pos 1)) (= (byte text stop) 13))
              content-end (if crlf (- stop 1) stop)
              ending (if crlf "\r\n" newline "\n" "")
              content (sub text pos content-end)]
          (set reading.number (+ reading.number 1))
          (when (> (length content) settings.limits.line)
            (ui-error reading reading.number (.. "Zeile länger als " settings.limits.line " Bytes")))
          (when (control? content) (ui-error reading reading.number "Steuerzeichen in der Zeile"))
          (let [line {:text content :ending ending :number reading.number :kind :blank}
                blank-first (skip-space content 1)]
            (table.insert document.lines line)
            (if (>= blank-first (+ (length content) 1))
                (set line.kind :blank)
                (= (byte content blank-first) 35)
                (set line.kind :comment)
                (let [(indent depth tokens tail) (scan-line reading content reading.number)]
                  (set line.indent indent)
                  (set line.tail tail)
                  (set line.tokens tokens)
                  (when (= (length tokens) 0) (ui-error reading reading.number "leere Zeile mit Leerraum"))
                  (let [word (and (not (. tokens 1 :quoted)) (. tokens 1 :prefix))]
                    (if (= word "ui")
                        (do
                          (when (not= depth 0) (ui-error reading reading.number "ui steht auf Einrückung 0"))
                          (when document.version
                            (ui-error reading reading.number (.. "zweite Zeile ui (die erste steht in Zeile "
                                                                 reading.version-line ")")))
                          (when (not= (length tokens) 2)
                            (ui-error reading reading.number "erwartet ui <Fassung>, etwa ui 1"))
                          (let [version-token (. tokens 2)
                                version (and (not version-token.quoted) version-token.prefix
                                             (find version-token.prefix "^%d+$")
                                             (tonumber version-token.prefix))]
                            (when (not version)
                              (ui-error reading reading.number "erwartet ui <Fassung>, etwa ui 1"))
                            (when (or (< version 1) (> version ui-version))
                              (ui-error reading reading.number (.. "Fassung " version-token.prefix
                                                                   " kennt dieser Leser nicht (bis " ui-version ")")))
                            (set document.version version)
                            (set reading.version-line reading.number)
                            (set line.kind :version)))
                        (= word "include")
                        (do
                          (when (not document.version)
                            (ui-error reading reading.number "die erste Zeile außer Kommentaren muss ui <Fassung> sein"))
                          (when (= depth 0) (ui-error reading reading.number "include steht nur innerhalb eines Elements"))
                          (when (not= (length tokens) 2)
                            (ui-error reading reading.number "erwartet include <Pfad>"))
                          (let [path-token (. tokens 2)
                                path (or (and (not path-token.quoted) path-token.prefix) path-token.quoted)]
                            (when (or (not path) (= path ""))
                              (ui-error reading reading.number "include braucht einen Pfad"))
                            (let [resolved (norm-path reading.base path)
                                  parent (. stack (- depth 1))]
                              (when (not resolved)
                                (ui-error reading reading.number (.. "include " path " ist kein Pfad im Projekt")))
                              (when (not parent)
                                (ui-error reading reading.number "include ohne Element davor"))
                              (let [(included included-document) (read-included reading resolved)]
                                (when (not included) (ui-error reading reading.number included-document))
                                (table.insert parent.children included)
                                (set included.parent parent)
                                (depth-shift included depth)
                                (set line.kind :include)
                                (set line.path resolved)
                                (table.insert document.includes resolved)
                                (each [_ other (ipairs included-document.elements)] (table.insert document.elements other))
                                ;; Nach include ist die Stelle des Baums wieder beim Eltern.
                                (set last-depth (- depth 1))
                                (for [index depth (length stack)] (tset stack index nil))))))
                        (if (not document.version)
                            (ui-error reading reading.number "die erste Zeile außer Kommentaren muss ui <Fassung> sein")
                            (if (= depth 0)
                                (if document.root
                                    (ui-error reading reading.number "zweite Wurzel (eine je Datei)")
                                    (let [element (new-element reading tokens reading.number depth line nil)]
                                      (set document.root element)
                                      (table.insert document.elements element)
                                      (set stack [])
                                      (tset stack 0 element)
                                      (set last-depth 0)
                                      (set line.kind :element)
                                      (set line.element element)))
                                (do
                                  (when (not document.root)
                                    (ui-error reading reading.number "Kind ohne Wurzel davor"))
                                  (when (not= depth (+ last-depth 1))
                                    (if (> depth (+ last-depth 1))
                                        (ui-error reading reading.number
                                                  (.. "Einrückung springt von " (* 2 (+ last-depth 1))
                                                      " auf " (* 2 depth) " Zeichen"))
                                        (when (not (. stack (- depth 1)))
                                          (ui-error reading reading.number "Einrückung passt zu keinem Element"))))
                                  (let [parent (. stack (- depth 1))]
                                    (when (not parent)
                                      (ui-error reading reading.number "Kind ohne Element davor"))
                                    (when (and parent.widget
                                               (not (and parent.widget-meta parent.widget-meta.children)))
                                      (ui-error reading reading.number
                                                (.. "Widget " (tostring parent.kind) " nimmt keine Kinder")))
                                    (let [element (new-element reading tokens reading.number depth line parent)]
                                      (table.insert parent.children element)
                                      (table.insert document.elements element)
                                      (when (> (length document.elements) settings.limits.elements)
                                        (ui-error reading reading.number
                                                  (.. "mehr als " settings.limits.elements " Elemente")))
                                      (for [index depth (length stack)] (tset stack index nil))
                                      (tset stack depth element)
                                      (set last-depth depth)
                                      (set line.kind :element)
                                      (set line.element element)))))))))))
          (set pos (+ stop 2))))
      document)))

(fn collect-names [document]
  (let [names {}]
    (each [_ element (ipairs document.elements)]
      (when element.name
        (when (. names element.name)
          (element-error element (.. "Name #" element.name " steht schon in " (. names element.name :file) ":"
                                    (. names element.name :number))))
        (tset names element.name element)))
    (each [_ element (ipairs document.elements)]
      (each [_ direction (ipairs [:focus-left :focus-right :focus-up :focus-down])]
        (let [target (. element.props direction)]
          (when (and target (not (. names target)))
            (element-error element (.. direction ": es gibt kein Element #" target))))))
    (let [root document.root]
      (each [_ element (ipairs document.elements)]
        (when (and (not= element root) (or element.props.owner element.props.layer element.props.units))
          (element-error element "owner, layer und units stehen nur an der Wurzel"))
        (when (and element.props.shortcuts
                   (not (or (= element root) element.props.focus-scope
                            (and element.props.pointer element.props.pointer.modal))))
          (element-error element "shortcuts stehen an der Wurzel, einem Fokusbereich oder einem Modalbereich"))))
    names))

(fn widget-part-ids [element]
  "Die Kennungen der benannten Teile einer Widgetzeile (die Wurzel trägt den Namen selbst)."
  (let [ids []]
    (each [_ entry (ipairs element.widget.parts)]
      (let [part (. entry 1)
            p (. entry 2)]
        (when p.parent (table.insert ids (.. element.prefix "." (tostring part))))))
    ids))

(fn assign-widget-ids [document]
  "Vergibt jeder Widgetzeile ihr Präfix und prüft die Teilkennungen: benannte Widgets tragen ihren Namen, unbenannte
  ein erzeugtes `_ui<n>`; keine Teilkennung darf mit einem Namen oder einer anderen Teilkennung zusammenfallen."
  (let [names {}
        parts {}]
    (each [_ element (ipairs document.elements)]
      (when element.name (tset names element.name element)))
    (each [_ element (ipairs document.elements)]
      (when (and element.widget element.name)
        (set element.prefix element.name)
        (each [_ id (ipairs (widget-part-ids element))]
          (when (. names id)
            (element-error element (.. "Teilkennung " id " steht schon als Name")))
          (when (. parts id)
            (element-error element (.. "Teilkennung " id " steht schon")))
          (tset parts id element))))
    (var counter 0)
    (each [_ element (ipairs document.elements)]
      (when (and element.widget (not element.name))
        (var chosen nil)
        (while (not chosen)
          (set counter (+ counter 1))
          (let [candidate (.. "_ui" counter)
                free (let [ok [true]]
                       (when (or (. names candidate) (. parts candidate)) (set (. ok 1) false))
                       (each [_ entry (ipairs element.widget.parts) &until (not (. ok 1))]
                         (let [p (. entry 2)]
                           (when p.parent
                             (let [id (.. candidate "." (tostring (. entry 1)))]
                               (when (or (. names id) (. parts id)) (set (. ok 1) false))))))
                       (. ok 1))]
            (when free (set chosen candidate))))
        (set element.prefix chosen)
        (each [_ id (ipairs (widget-part-ids element))]
          (tset parts id element)))))
  document)

(fn finish [reading]
  (let [document reading.document]
    (when (not document.version)
      (error {:ui-error (.. reading.name ": keine Zeile ui <Fassung>")}))
    (when (not document.root)
      (error {:ui-error (.. reading.name ": keine Wurzel")}))
    (set document.by-name (collect-names document))
    (assign-widget-ids document)
    (set document.ending (or (and (. document.lines 1) (not= (. document.lines 1 :ending) "")
                                  (. document.lines 1 :ending))
                             "\n"))
    document))

(fn merged-limits [given]
  (let [result {}]
    (each [key value (pairs limits)] (tset result key value))
    (each [key value (pairs (or given {}))] (tset result key value))
    result))

(fn finish-result [label result]
  (let [(ok finished) (pcall finish {:document result :name label})]
    (if ok
        finished
        (values nil (or (and (= (type finished) :table) finished.ui-error)
                        (.. label ": " (tostring finished)))))))

(fn read [text name options]
  "Liest den Text einer Oberfläche. name steht in Meldungen. options (freiwillig): :limits (Tabelle, ersetzt einzelne
  Grenzen), :base (Verzeichnis für include-Pfade), :read-file (Pfad -> Text oder nil, Ursache; Vorgabe io.open).
  Liefert das Dokument oder nil und die Ursache „name:zeile: Grund“."
  (let [label (or name "ui")
        settings (or options {})
        chosen (merged-limits settings.limits)
        resolved (norm-path (or settings.base ".") label)
        base (if resolved (dirname resolved) (or settings.base "."))
        stack (if resolved [resolved] [label])]
    (if (not= (type text) :string)
        (values nil (.. label ": kein Text"))
        ;; Wie scene_text: Die Speicherbereinigung ruht während des Lesens, auch wenn es scheitert.
        (let [running (collectgarbage :isrunning)
              _ (collectgarbage :stop)
              (ok result) (pcall parse-lines text label
                                 {:base base
                                  :stack stack
                                  :include-depth 0
                                  :state {:files 1}
                                  :read-file (or settings.read-file default-read)
                                  :limits chosen})]
          (when running (collectgarbage :restart))
          (if ok
              (let [(document cause) (finish-result label result)]
                (if document document (values nil cause)))
              (values nil (or (and (= (type result) :table) result.ui-error)
                              (.. label ": " (tostring result)))))))))

(fn read-file [path options]
  "Wie read für eine Datei; die Größe wird vor dem Lesen geprüft. options wie bei read, :read-file gilt auch für
  die Datei selbst."
  (let [settings (or options {})
        reader (or settings.read-file default-read)
        most (. (merged-limits settings.limits) :bytes)
        (ok content cause) (pcall reader path)]
    (if (not ok)
        (values nil (.. path ": " (tostring content)))
        (= content nil)
        (values nil (or cause (.. path ": lässt sich nicht lesen")))
        (> (length content) most)
        (values nil (.. path ": größer als " most " Bytes"))
        (read content path options))))

;;; Beschreibung für ui

;; Beschreibung → Element (für expand); expandierte Bäume werden je Element gemerkt.
(local source-of (setmetatable {} {:__mode :k}))
(local expanded-of (setmetatable {} {:__mode :k}))

(fn element-description [element]
  "Die Quellbeschreibung [art eigenschaften kinder …] dieses Elements, einmal angelegt. Eine Widgetzeile behält ihre
  Art (den Widgetnamen); `expand` macht daraus die Elemente."
  (or element.description
      (let [tree [element.kind element.props]]
        (set element.description tree)
        (tset source-of tree element)
        (each [_ child (ipairs element.children)]
          (table.insert tree (element-description child)))
        tree)))

(fn description [document]
  (element-description document.root))

;;; Expansion der Widgetzeilen vor ui.build

(local copy-table (fn [table]
                    (let [result {}]
                      (each [key value (pairs (or table {}))] (tset result key value))
                      result)))

(fn split-widget-props [element]
  "Teilt die Eigenschaften einer Widgetzeile in Widgeteigenschaften und gemeinsame Elementeigenschaften."
  (let [widget {}
        common {}]
    (each [key value (pairs element.props)]
      (if (. (or element.widget.props {}) key) (tset widget key value)
          (not= key :id) (tset common key value)))
    (values widget common)))

(fn check-expanded [element tree]
  "Prüft einen expandierten Teilbaum: doppelte Kennungen und Symbole ohne Größe. Meldungen nennen die Widgetzeile."
  (let [ids {}]
    (var walk nil)
    (set walk (fn [node]
                (let [props (. node 2)]
                  (when props.id
                    (when (. ids props.id)
                      (element-error element (.. "Teilkennung " props.id " steht doppelt")))
                    (tset ids props.id true))
                  (when (and props.symbol (not props.symbol-size) (not props.rect))
                    (element-error element "symbol braucht symbol-size oder ein rect für die Vorgabe"))
                  (for [index 3 (length node)] (walk (. node index))))))
    (walk tree)))

(var expand-element nil)

(fn expand-widget [element state]
  "Expandiert eine Widgetzeile: Schemaplan mit den Widgeteigenschaften, gemeinsamen Eigenschaften am Wurzelteil und den
  eingerückten Zeilen im Anker. Liefert den ui-Baum."
  (let [(widget all-common) (split-widget-props element)
        meta (or element.widget-meta {})
        style-part meta.style-part
        common {}
        style-common {}
        children []]
    (each [key value (pairs all-common)]
      (if (and style-part (. appearance-props key))
          (tset style-common key value)
          (tset common key value)))
    (each [_ child (ipairs element.children)]
      (table.insert children (expand-element child state)))
    (let [prefix (or element.prefix
                     element.name
                     (do (set state.counter (+ state.counter 1)) (.. "_ui" state.counter)))
          (ok tree) (pcall schema.plan element.widget widget prefix
                            {:ui true
                             :root-id (or element.name prefix)
                             :root-props common
                             :style-part style-part
                             :style-props style-common
                             :children children
                             :children-part meta.children
                             :nested (not= element.parent nil)})]
      (if ok
          (do (check-expanded element tree) tree)
          (element-error element (tostring tree))))))

(fn expand-raw [element state]
  (let [tree [element.kind (copy-table element.props)]]
    (each [_ child (ipairs element.children)]
      (table.insert tree (expand-element child state)))
    tree))

(set expand-element
     (fn [element state]
       (or element.expanded-tree
           (let [tree (if element.widget
                          (expand-widget element state)
                          (expand-raw element state))]
             (set element.expanded-tree tree)
             (set element.expanded tree)
             (tset source-of tree element)
             tree))))

(var expand-tree nil)

(set expand-tree
     (fn [source state]
       (or (. expanded-of source)
           (let [element (. source-of source)]
             (if element
                 (expand-element element state)
                 (let [kind (. source 1)]
                   (if (schema.catalog? kind)
                       (let [(spec meta) (schema.catalog-entry kind)
                             props (copy-table (. source 2))
                             style-part (and meta meta.style-part)
                             widget {}
                             common {}
                             style-common {}]
                         (each [key value (pairs props)]
                           (if (. (or spec.props {}) key) (tset widget key value)
                               (not= key :id)
                               (if (and style-part (. appearance-props key))
                                   (tset style-common key value)
                                   (tset common key value))))
                         (let [children []]
                           (for [index 3 (length source)]
                             (table.insert children (expand-tree (. source index) state)))
                           (set state.counter (+ state.counter 1))
                           (let [prefix (or (. props :id) (.. "_ui" state.counter))
                                 (ok tree) (pcall schema.plan spec widget prefix
                                                   {:ui true :root-id prefix :root-props common
                                                    :style-part style-part
                                                    :style-props style-common
                                                    :children children
                                                    :children-part (and meta meta.children)
                                                    :nested true})]
                             (if ok
                                 (do (tset expanded-of source tree) tree)
                                 (error (.. "ui: " (tostring tree)) 0)))))
                       (let [tree [kind (copy-table (. source 2))]]
                         (for [index 3 (length source)]
                           (table.insert tree (expand-tree (. source index) state)))
                         (tset expanded-of source tree)
                         tree))))))))

(fn expand [description]
  "Die ui-Beschreibung mit expandierten Widgetzeilen. Reine Rechnung ohne Engine; das Ergebnis ist für ui.build
  bestimmt und wird je Quellteilbaum gemerkt."
  (expand-tree description {:counter 0}))

(fn expand-document [document]
  "Wie expand für das Dokument; merkt zugleich je Element die expandierte Kennung (ui_source hängt die Handles an)."
  (expand (element-description document.root)))

;;; Schreiben

(fn canonical-kind [kind props]
  "Art und Eigenschaften in der Form, die ui normalisiert: Kurzformen werden free mit layout."
  (let [own {}]
    (each [key value (pairs props)] (tset own key value))
    (if (= kind :row) (do (when (not own.layout) (set own.layout :line))
                          (when (not own.dir) (set own.dir :row)))
        (= kind :column) (do (when (not own.layout) (set own.layout :line))
                             (when (not own.dir) (set own.dir :column)))
        (or (= kind :line) (= kind :stack) (= kind :grid) (= kind :anchor) (= kind :scroll))
        (when (not own.layout) (set own.layout kind))
        (= kind :screen) (when (not own.layout) (set own.layout :stack))
        (= kind :spacer) (when (not (or own.width own.height own.grow)) (set own.grow 1)))
    (values (if (or (= kind :row) (= kind :column) (= kind :line) (= kind :stack) (= kind :grid)
                    (= kind :anchor) (= kind :scroll) (= kind :screen) (= kind :spacer)) :free kind)
            own)))

(fn canonical [tree]
  "Kopie in der Schreibweise dieser Datei; Widgetzeilen bleiben Widgetzeilen."
  (let [kind (. tree 1)]
    (when (and (not (. kinds kind)) (not (schema.catalog? kind)))
      (error (.. (tostring kind) " ist keine Art") 0))
    (when (not= (type (. tree 2)) :table) (error "Eigenschaften als Tabelle erforderlich" 0))
    (let [(kind props) (if (schema.catalog? kind)
                           (values kind (copy-table (. tree 2)))
                           (canonical-kind kind (. tree 2)))
          result [kind props]]
      (for [index 3 (length tree)]
        (table.insert result (canonical (. tree index))))
      result)))

(fn prop-text [key value]
  "Ein Wert als Text der Datei; wirft einen Fehler, wenn er nicht passt."
  (if (. boolean-props key)
      (if (= (type value) :boolean) (if value "true" "false")
          (error (.. key " braucht einen Wahrheitswert") 0))
      (= key "layer")
      (if (and (= (type value) :number) (= value (math.floor value)) (>= value 0) (<= value 7))
          (format-number value) (error "layer braucht 0 bis 7" 0))
      (= key "font")
      (if (and (= (type value) :number) (= value (math.floor value)) (>= value 0))
          (format-number value) (error "font braucht eine ganze Zahl" 0))
      (= key "size")
      (if (and (= (type value) :number) (> value 0)) (format-number value)
          (error "size braucht eine positive Zahl" 0))
      (= key "symbol-size")
      (if (and (= (type value) :number) (= value (math.floor value)) (>= value 8) (<= value 256))
          (format-number value) (error "symbol-size braucht 8 bis 256" 0))
      (or (= key "video") (= key "view"))
      (if (and (= (type value) :number) (= value (math.floor value)) (>= value 0))
          (format-number value) (error (.. key " braucht eine ganze Kennung ab 0") 0))
      (= key "radius")
      (if (and (= (type value) :number) (>= value 0)) (format-number value)
          (error "radius braucht eine nicht negative Zahl" 0))
      (or (= key "offset-x") (= key "offset-y"))
      (if (= (type value) :number) (or (format-number value) (error (.. key " ist keine endliche Zahl") 0))
          (error (.. key " braucht eine Zahl") 0))
      (. nonnegative-props key)
      (if (and (= (type value) :number) (>= value 0)) (or (format-number value)
                                                          (error (.. key " ist keine endliche Zahl") 0))
          (error (.. key " braucht eine nicht negative Zahl") 0))
      (or (= key "owner") (= key "units"))
      (if (and (= (type value) :string) (. (if (= key "owner") owner-words units-words) value))
          value (error (.. key ": unbekannter Wert " (tostring value)) 0))
      (or (= key "cell-columns") (= key "cell-rows"))
      (if (and (= (type value) :number) (= value (math.floor value)) (>= value 1))
          (format-number value) (error (.. key " braucht eine ganze Zahl ab 1") 0))
      (or (= key "column-chars") (= key "column-gap") (= key "row-height"))
      (if (= (type value) :number)
          (or (format-number value) (error (.. key " ist keine endliche Zahl") 0))
          (if (= (type value) :table)
              (let [parts []]
                (each [_ number (ipairs value)]
                  (if (and (= (type number) :number) (format-number number))
                      (table.insert parts (format-number number))
                      (error (.. key " braucht endliche Zahlen") 0)))
                (table.concat parts ","))
              (error (.. key " braucht Zahl oder Liste") 0)))
      (= key "hidden-columns")
      (let [parts []]
        (when (not (= (type value) :table)) (error "hidden-columns braucht eine Liste" 0))
        (each [_ number (ipairs value)]
          (if (and (= (type number) :number) (= number (math.floor number)) (>= number 1))
              (table.insert parts (format-number number))
              (error "hidden-columns braucht ganze Zahlen ab 1" 0)))
        (table.concat parts ","))
      (= key "background")
      (if (= (type value) :boolean) (if value "true" "false")
          (error "background braucht einen Wahrheitswert" 0))
      (or (= key "rect") (= key "color") (= key "caret-color") (= key "selection-color") (= key "scroll"))
      (let [parts []]
        (when (not (and (= (type value) :table) (= (length value) (. list-lengths key))))
          (error (.. key " braucht " (. list-lengths key) " Zahlen") 0))
        (each [_ number (ipairs value)]
          (if (and (= (type number) :number) (format-number number))
              (table.insert parts (format-number number))
              (error (.. key " braucht endliche Zahlen") 0)))
        (table.concat parts ","))
      (or (= key "margin") (= key "padding") (= key "gap"))
      (if (= (type value) :number)
          (or (format-number value) (error (.. key " braucht eine endliche Zahl") 0))
          (if (= (type value) :table)
              (let [parts []]
                (each [_ number (ipairs value)]
                  (if (and (= (type number) :number) (format-number number))
                      (table.insert parts (format-number number))
                      (error (.. key " braucht endliche Zahlen") 0)))
                (table.concat parts ","))
              (error (.. key " braucht Zahl oder Liste") 0)))
      (= key "columns")
      (let [parts []]
        (when (not (= (type value) :table)) (error "columns braucht eine Liste" 0))
        (each [_ spec (ipairs value)]
          (if (= spec :auto) (table.insert parts "auto")
              (= spec :grow) (table.insert parts "grow")
              (= (type spec) :number) (if (format-number spec) (table.insert parts (format-number spec))
                                          (error "columns: endliche Zahl erwartet" 0))
              (= (type spec) :table) (if (and spec.grow (format-number spec.grow))
                                         (table.insert parts (.. "grow:" (format-number spec.grow)))
                                         (error "columns: grow mit Zahl erwartet" 0))
              (error "columns: ungültige Spalte" 0)))
        (table.concat parts ","))
      (= key "text") (if (= (type value) :string) (encode value) (error "text braucht einen Text" 0))
      (= key "style") (if (= (type value) :string) (encode value) (error "style braucht einen Namen" 0))
      (= key "on-event") (if (= (type value) :string) (encode value) (error "on-event braucht einen Namen" 0))
      (= key "symbol") (if (= (type value) :string) (encode value) (error "symbol braucht einen Namen" 0))
      (or (= key "focus-left") (= key "focus-right") (= key "focus-up") (= key "focus-down"))
      (if (= (type value) :string) (encode value) (error (.. key " braucht einen Namen") 0))
      (or (= key "layout") (= key "dir") (= key "align-x") (= key "align-y") (= key "align") (= key "justify")
          (= key "anchor") (= key "rotation"))
      (if (and (= (type value) :string) value) (encode value) (error (.. key " braucht ein Wort") 0))
      (error (.. "unbekannte Eigenschaft " (tostring key)) 0)))

(fn pointer-lines [pointer]
  (let [entries []]
    (each [_ key (ipairs (sorted-keys pointer))]
      (if (= key :cursor)
          (table.insert entries (.. "pointer.cursor=" (encode pointer.cursor)))
          (table.insert entries (.. "pointer." key "=" (if (. pointer key) "true" "false")))))
    entries))

(fn text-edit-lines [edit]
  (if (= edit true) ["text-edit=true"]
      (let [entries []]
        (each [_ key (ipairs (sorted-keys edit))]
          (let [value (. edit key)]
            (when (not (. text-edit-words key))
              (error (.. "text-edit: unbekannte Angabe " (tostring key)) 0))
            (table.insert entries (.. "text-edit." key "="
                                      (if (= (type value) :boolean) (if value "true" "false")
                                          (= (type value) :number) (or (format-number value)
                                                                       (error "text-edit: keine endliche Zahl" 0))
                                          (encode value))))))
        entries)))

(fn shortcut-lines [shortcuts]
  (let [entries []]
    (each [_ action (ipairs (sorted-keys shortcuts))]
      (table.insert entries (.. "shortcut." action "=" (encode (. shortcuts action)))))
    entries))

(fn kind-token [kind props]
  (if (not= kind :free) (tostring kind)
      (let [layout props.layout]
        (if (= layout :line) "line"
            (= layout :stack) "stack"
            (= layout :grid) "grid"
            (= layout :anchor) "anchor"
            (= layout :scroll) "scroll"
            "free"))))

(fn element-line [tree depth]
  "Eine Zeile ohne Kinder, mit fester Feldorder."
  (let [kind (. tree 1)
        props (. tree 2)
        parts [(.. (if (> depth 0) (string.rep "  " depth) "") (kind-token kind props))]]
    (when props.id
      (when (not (name-ok? props.id)) (error (.. "ui: Name " (tostring props.id) " taugt nicht") 0))
      (table.insert parts (.. " #" props.id)))
    (each [_ key (ipairs prop-order)]
      (let [value (. props key)]
        (when (and (not= value nil)
                   ;; Die Kurzformen tragen ihre Anordnung schon im Wort (line, stack, …).
                   (not (and (= key :layout)
                             (. {:free true :line true :stack true :grid true :anchor true :scroll true
                                 :screen true} kind))))
          (if (= key :pointer)
              (each [_ text (ipairs (pointer-lines value))] (table.insert parts (.. " " text)))
              (= key :text-edit)
              (each [_ text (ipairs (text-edit-lines value))] (table.insert parts (.. " " text)))
              (= key :shortcuts)
              (each [_ text (ipairs (shortcut-lines value))] (table.insert parts (.. " " text)))
              (table.insert parts (.. " " key "=" (prop-text key value)))))))
    (each [_ key (ipairs (sorted-keys props))]
      (when (not (. known-props key))
        (error (.. "ui: unbekannte Eigenschaft " (tostring key)) 0)))
    (table.concat parts)))

(fn widget-prop-text [key spec value]
  "Ein Wert einer Widgeteigenschaft in der Schreibweise der Datei."
  (case (or spec.type :any)
    :boolean (if (= (type value) :boolean) (if value "true" "false")
                (error (.. key " braucht einen Wahrheitswert") 0))
    :number (if (and (= (type value) :number) (format-number value)) (format-number value)
                (error (.. key " braucht eine endliche Zahl") 0))
    :color (let [parts []]
             (when (not (and (= (type value) :table) (= (length value) 4)))
               (error (.. key " braucht vier Zahlen von 0 bis 1") 0))
             (each [_ number (ipairs value)]
               (if (and (= (type number) :number) (format-number number))
                   (table.insert parts (format-number number))
                   (error (.. key " braucht vier Zahlen von 0 bis 1") 0)))
             (table.concat parts ","))
    :string (if (= (type value) :string) (encode value) (error (.. key " braucht einen Text") 0))
    :keyword (if (= (type value) :string) (encode value) (error (.. key " braucht ein Wort") 0))
    _ (error (.. key ": unbekannter Typ im Schema") 0)))

(fn widget-line [tree depth]
  "Eine Widgetzeile ohne Kinder: Widgeteigenschaften in Schemafolge, danach die gemeinsamen Elementeigenschaften."
  (let [kind (. tree 1)
        props (. tree 2)
        (spec _) (schema.catalog-entry kind)
        parts [(.. (if (> depth 0) (string.rep "  " depth) "") (tostring kind))]]
    (when props.id
      (when (not (name-ok? props.id)) (error (.. "ui: Name " (tostring props.id) " taugt nicht") 0))
      (table.insert parts (.. " #" props.id)))
    (each [_ key (ipairs (sorted-keys (or spec.props {})))]
      (let [value (. props key)]
        (when (not= value nil)
          (table.insert parts (.. " " key "=" (widget-prop-text key (. spec.props key) value))))))
    (each [_ key (ipairs prop-order)]
      (let [value (. props key)]
        (when (and (not= value nil) (not (. (or spec.props {}) key)))
          (if (= key :pointer)
              (each [_ text (ipairs (pointer-lines value))] (table.insert parts (.. " " text)))
              (= key :text-edit)
              (each [_ text (ipairs (text-edit-lines value))] (table.insert parts (.. " " text)))
              (= key :shortcuts)
              (each [_ text (ipairs (shortcut-lines value))] (table.insert parts (.. " " text)))
              (table.insert parts (.. " " key "=" (prop-text key value)))))))
    (each [_ key (ipairs (sorted-keys props))]
      (when (and (not (. known-props key)) (not (. (or spec.props {}) key)))
        (error (.. "ui: unbekannte Eigenschaft " (tostring key)) 0)))
    (table.concat parts)))

(fn write-tree [tree depth entries]
  (table.insert entries (if (schema.catalog? (. tree 1))
                            (widget-line tree depth)
                            (element-line tree depth)))
  (for [index 3 (length tree)]
    (write-tree (. tree index) (+ depth 1) entries)))

(fn write-description [description]
  "Schreibt eine ui-Beschreibung in der festen Schreibweise der .ui-Dateien. Liefert Text oder nil und den Grund."
  (let [(ok result) (pcall (fn []
                             (let [canonical-tree (canonical description)
                                   entries ["ui 1"]]
                               (write-tree canonical-tree 0 entries)
                               (table.concat entries "\n"))))]
    (if ok result
        (values nil (or (and (= (type result) :table) result.ui-error) (tostring result))))))

(fn write [document]
  "Der Text des Dokuments: jede Zeile in ihrer Folge, unverändert, wo nichts geändert wurde."
  (let [parts [document.bom]]
    (each [_ line (ipairs document.lines)]
      (table.insert parts line.text)
      (table.insert parts line.ending))
    (table.concat parts)))

;;; Zeile eines Elements für Vergleiche (Neuladen nach #name)
(fn signature [element]
  "Die kanonische Schreibweise dieses Teilbaums; zwei Elemente mit gleicher Zeichenkette sind für das Neuladen gleich."
  (or element.signature
      (let [(text cause) (write-description (element-description element))]
        (when (not text) (error (.. "ui: " (tostring cause)) 0))
        (set element.signature text)
        text)))

{: read : read-file : write : write-description : description : element-description : signature
 : expand : expand-document
 : canonical : limits : ui-version : kinds : prop-order : split-list : number-text?
 : name-ok? : default-read}
