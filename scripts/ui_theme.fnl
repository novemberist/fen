;; Vorgabethema: Farben nach Adwaita (GNOME), Maße nach einer kompakten Oberfläche. Übernommen ist die Gestaltung
;; (Palette, Fokusringe, helle und dunkle Fassung, kompakte Zeilen und Rundungen), nicht Code oder CSS von libadwaita;
;; die Werte stehen hier als Zahlen. Farben sind sRGB-Hexwerte und werden beim Laden linear umgerechnet (die
;; Zeichenliste mischt linear). Vorgabe ist die dunkle Fassung; hell bleibt wählbar.
;;
;; Rollen (Stilnamen): :window :headerbar :toolbar :panel :card :button :button-primary :entry :heading :body :dim
;; :selected-row :separator :symbol :menu-title. Zustände: 0 normal, 1 hover, 2 pressed, 3 focused, 4 disabled,
;; 5 selected. :menu-title ist der Titel einer Menüleiste; die Werte gleichen dem Knopf. :symbol ist die Tinte eines
;; Symbols: normal die Textfarbe, hover und focused der Akzent, disabled halb durchsichtig.
;;
;; Maße stehen als Daten in ui_metrics.fnl: Zeilen 22 bis 23 dp (Menü, Liste, Baum, Tabelle), Knopf und Feld 26 dp,
;; Fensterkopf 28 dp, Leisten und Reiter 28/23, Eckenradius 3 (große Flächen 4), Schrift 14 dp (Titel 16, Code 14).
;; Das Thema lädt sie in `use`; Widgets und Katalog lesen sie beim Bauen. Thema anwenden: (ui_theme.use) ist dunkel,
;; (ui_theme.use :adwaita-light) hell; die Schriften entstehen in der Pixelgröße der jetzigen Skalierung
;; (engine.ui-scale), also scharf bei Skalierung 1 und 2.
;;
;; Die Flächen sind in Stufen gefächert (Fenster, Bereich, Kopfleiste, Karte, Knopf,
;; Feld), Knöpfe und Leisten tragen eine Lichtkante oben und eine Schattenkante unten (Stileigenschaft 10, gedrückt
;; umgekehrt), Felder sind vertieft, schwebende Fenster haben einen weichen Schatten. Kein Glas, keine Verläufe.
(local engine (require :engine))
(local bit (require :bit))
(local metrics (require :ui_metrics))
(local widgets-theme (require :ui_widgets_theme))

(local STYLE-FILL 0)
(local STYLE-BORDER 1)
(local STYLE-BORDER-WIDTH 2)
(local STYLE-RADIUS 3)
(local STYLE-TEXT 4)
(local STYLE-PADDING 5)
(local STYLE-FONT 6)
(local STYLE-SIZE 7)
(local STYLE-SHADOW 8)
(local STYLE-SHADOW-COLOR 9)
(local STYLE-EDGE 10)
;; Verlauf, Fase, Eckwinkel, Farbe der Eckwinkel, Linie.
(local STYLE-GRADIENT 11)
(local STYLE-BEVEL 12)
(local STYLE-CORNERS 13)
(local STYLE-CORNER-COLOR 14)
(local STYLE-LINE 15)
;; Effekte des Texts (nur bei einer SDF-Schrift); Maße in Zeilenhöhen wie die Textgröße.
(local STYLE-TEXT-WEIGHT 16)
(local STYLE-TEXT-OUTLINE 17)
(local STYLE-TEXT-OUTLINE-COLOR 18)
(local STYLE-TEXT-SHADOW 19)
(local STYLE-TEXT-SHADOW-COLOR 20)
(local STYLE-TEXT-GLOW 21)
(local STYLE-TEXT-GLOW-COLOR 22)
;; Gestaltungssystem: Stufen eines einfarbigen Symbols (70 %, 40 %, dritter Wert 1: einfarbig für die Akzentfläche).
(local STYLE-SYMBOL-STAGES 23)

(local NORMAL 0)
(local HOVER 1)
(local PRESSED 2)
(local FOCUSED 3)
(local DISABLED 4)
(local SELECTED 5)

;; Adwaita-Palette der **installierten libadwaita** (Fedora 46: libadwaita 1.10.0-2.fc45, Akzentwahl „blue“;
;; Quelle: /usr/lib64/libadwaita-1.so.0, Ressource /org/gnome/Adwaita/styles/gtk.css, Abschnitte `:root` und
;; `@define-color`). Die Werte sind leicht kühl getönt (Blauanteil in allen Grautönen), wie GNOME 47+. Rollen:
;;   Fenster window_bg_color, Inhaltsfläche view_bg_color, Seitenbereich sidebar_bg_color,
;;   Kopfleiste headerbar_bg_color, Werkzeug-/Menüleiste wie die Kopfleiste (nahtlos zum Fensterdekorator),
;;   Statuszeile secondary_sidebar_bg_color, Karte card_bg_color, Dialog/Popup popover_bg_color (in :window/:menu/:popup),
;;   Rand 15 % der Textfarbe über der Fläche (GTK: `borders`), Akzent accent_bg_color, Text 80 % der Textfarbe.
;;   hell   Fenster fafafb, Ansicht ffffff, Seitenbereich ebebed, Kopfleiste ffffff, Status f3f3f5, Karte ffffff,
;;          Knopf f2f2f4, Feld ffffff (Ansicht), Innenfläche f4f4f6, Rand d7d7da
;;   dunkel Fenster 222226, Ansicht 1d1d20, Seitenbereich 2e2e32, Kopfleiste 2e2e32, Status 28282c, Karte 2f2f33,
;;          Knopf 3a3a3e, Feld 1d1d20 (Ansicht), Innenfläche 34343a, Rand 414146
;; Tiefe: Flächenstufen, Licht-/Schattenkante, vertiefte Felder (im hellen
;; Thema trägt die dunkle Oberkante die Vertiefung, im dunklen zusätzlich der dunklere Ton), Ränder und Schatten.
(local palettes
  {:adwaita-light {:window 0xfafafb :window-text 0x323237
                   :view 0xffffff :view-text 0x323237
                   :panel 0xebebed
                   ;; Innere Fläche in Seitenbereichen, nur eine kleine Tonstufe von der Seitenfläche abgesetzt.
                   :panel-view 0xf4f4f6
                   :headerbar 0xffffff :headerbar-text 0x323237
                   :toolbar 0xffffff
                   :statusbar 0xf3f3f5
                   :card 0xffffff :card-text 0x323237
                   ;; Popover/Dialog der libadwaita (Menü und Popup).
                   :popover 0xffffff
                   :button 0xf2f2f4
                   ;; Eingabefelder (Such- und Filterfelder, Inspektorfelder) behalten die Inhaltsfläche; Listen und
                   ;; Bäume in Seitenbereichen liegen auf :panel-view.
                   :entry 0xffffff
                   :accent 0x3584e4 :accent-text 0xffffff
                   :destructive 0xe01b24
                   :border 0xd7d7da
                   :dim 0x77767b
                   ;; Achsen der Vektorfelder, gedeckt aus der Adwaita-Palette (blau_1/rot_4/grün_5/violett_4).
                   :axis-x 0xc01c28 :axis-y 0x26a269 :axis-z 0x1c71d8 :axis-w 0x813d9c
                   ;; Leicht abgesetzter Rand der Zeilennummern im Skripteditor (der Code steht auf :view).
                   :code-gutter 0xf2f2f4
                   ;; Lichtkanten liegen auf hellen Flächen dicht an Weiß: derselbe Anteil bringt dort kaum Stufen.
                   ;; Die Zahl streckt positive Kantenanteile der hellen Fassung; dunkle Flächen brauchen fast keine.
                   :edge-lift 6.0
                   ;; Symbole (Gestaltungssystem): Ruhe-Tinte der einfarbigen Symbole und ihre Stufen 70 %/40 % der
                   ;; Datei im hellen Thema. Der Rasterer mischt linear: dieselbe Deckkraft wirkt auf hellem Grund
                   ;; schwächer, 0,92/0,8 geben denselben Kontrast wie 0,7/0,4 im dunklen (5,0:1 und 3,3:1 auf S3).
                   ;; Schattenton wie im dunklen Thema: Schatten (Kennungen shade-* im Satz) decken voll in der Tinte
                   ;; mal 0,53 bzw. 0,17, derselbe Helligkeitsabstand Tinte–Schatten wie im dunklen Thema.
                   :symbol-ink 0x5e5c64 :symbol-stages [0.92 0.8 0.53 0.17]
                   :shade 0x000000 :tint 0xffffff}
   :adwaita-dark {:window 0x222226 :window-text 0xffffff
                  :view 0x1d1d20 :view-text 0xffffff
                  :panel 0x2e2e32
                  ;; Innere Fläche in Seitenbereichen (Baum, Konsoleneingabe, Fokuskarte).
                  :panel-view 0x34343a
                  :headerbar 0x2e2e32 :headerbar-text 0xffffff
                  :toolbar 0x2e2e32
                  :statusbar 0x28282c
                  :card 0x2f2f33 :card-text 0xffffff
                  :popover 0x36363a
                  :button 0x3a3a3e
                  ;; Felder bleiben in der dunklen Inhaltsfläche; Listen liegen auf :panel-view.
                  :entry 0x1d1d20
                  :accent 0x3584e4 :accent-text 0xffffff
                  :destructive 0xe01b24
                  :border 0x414146
                  :dim 0x9a9996
                  :axis-x 0xed333b :axis-y 0x33d17a :axis-z 0x62a0ea :axis-w 0xc061cb
                  ;; Leicht dunklerer Rand der Zeilennummern (die Codefläche ist die dunkle Inhaltsfläche :view).
                  :code-gutter 0x18181b
                  :edge-lift 0.8
                  ;; Symbole: Ruhe-Tinte und Stufen der Datei, wie oben.
                  :symbol-ink 0xc0bfbc :symbol-stages [0.7 0.4]
                  :shade 0x000000 :tint 0xffffff}})

;; Codefarben für Skripteditor und Konsole. Die Zellenpalette hat 17 Plätze; jeder Platz hat genau eine Bedeutung,
;; damit die Anzeige (ui_widgets_code_cells) ihn über `cell-index` holt und nicht mit Zahlen hantiert. Schlüsselwort
;; und Sonderform teilen sich einen Ton. Hell: Werte aus dem Adwaita-Thema für Emacs
;; (`/usr/share/emacs/31.1/etc/themes/adwaita-theme.el`, GPL-3.0-oder-später; nur die Farbwerte als Vorlage, nichts
;; kopiert): Standardtext #2e3436, Kommentar #204a87, Zeichenkette #4e9a06, Konstante #f5666d, Schlüsselwort #a52a2a,
;; Eingebautes #a020f0, Funktionsname #0084c8, Fehler #b50000, Auswahl #c2d5e9; Zahl und Klammer sind Ableitungen der
;; Tango-Palette (#ce5c00, ein mittleres Grau), der Suchtreffer nimmt das helle Gelb #feffbf. Dunkel: nach dem
;; Adwaita-Dark-Theme (https://gitlab.com/jessieh/adwaita-dark-theme, GPL-2.0-oder-später; nur die Farbwerte): Text
;; #deddda, Kommentar #656565, Zeichenkette #5bc8af, Schlüsselwort/Sonderform #ffa348, Eingebautes/Konstante #7d8ac7,
;; Fehler #ff6c6b, Zeilennummer #656565, aktuelle Zeilennummer #a5a5a5 auf #242428 (die Vorgabe #242424, an die kühl
;; getönte libadwaita-Fläche angepasst), Auswahl #454545; Zahl, Makro, Name in Rufstellung und Klammer kommen aus den
;; weiteren genannten Tönen (Gelb #f8e45c, Magenta #dd80de, Blau #64a6f4, ein Grau). Der Suchtreffer ist ein
;; gedämpftes Gelb, damit der Text lesbar bleibt. Die Marke (Caret) trägt den Akzent. Codefläche ist `:view`, der Rand
;; der Zeilennummern `:code-gutter`.
;; `:warning` hat einen eigenen, 17. Platz: Warnzeilen der Konsole tragen die Bedeutungsfarbe „Warnung“ (`SIGNALS`,
;; hell Ocker), Zahlen im Skripteditor ihren eigenen Ton. Dunkel sind beide Töne gleich (0xe7d26c); die Adwaita-Themen
;; geben der Warnung den Ton ihrer Zahlen, ebenso eine eigene Codetabelle (`:code` an `use`), die :number setzt, aber
;; kein :warning (`code-table`).
(local CODE-SLOTS
  {:name 0 :comment 1 :string 2 :number 3 :keyword 4 :special 4 :macro 5 :constant 6 :call 7
   :bracket 8 :error 9 :selection 10 :match 11 :line 12 :gutter 13 :gutter-current 14 :caret 15 :warning 16})

;; Feste Folge der 17 Plätze (Index = Platz); gesetzt wird in dieser Folge, nicht in Paar-Folge.
(local CODE-ORDER [:name :comment :string :number :keyword :macro :constant :call :bracket :error
                   :selection :match :line :gutter :gutter-current :caret :warning])

(local code-colors
  {:adwaita-light
   {:name 0x2e3436 :comment 0x204a87 :string 0x4e9a06 :number 0xce5c00
    :keyword 0xa52a2a :special 0xa52a2a :macro 0xa020f0 :constant 0xf5666d
    :call 0x0084c8 :bracket 0x777777 :error 0xb50000
    :selection 0xc2d5e9 :match 0xfeffbf :line 0xf4f4f6
    :gutter 0x929292 :gutter-current 0x5c5c5c :caret 0x3584e4 :warning 0xce5c00}
   :adwaita-dark
   {:name 0xdeddda :comment 0x656565 :string 0x5bc8af :number 0xf8e45c
    :keyword 0xffa348 :special 0xffa348 :macro 0xdd80de :constant 0x7d8ac7
    :call 0x64a6f4 :bracket 0x7c7c7c :error 0xff6c6b
    :selection 0x454545 :match 0x5c5320 :line 0x242428
    :gutter 0x656565 :gutter-current 0xa5a5a5 :caret 0x3584e4 :warning 0xf8e45c}})

;; Grauleiter: je Thema (dunkel, hell) und Grauton (warm, neutral) sieben Stufen S1 bis S7
;; eines einzigen Tons statt vieler einzelner Grautöne; alle Werte frei entworfen (OKLCH, Schritt 0,025 bis 0,04 in
;; L), nichts von Adwaita übernommen. Dunkel steigt die Helligkeit mit der Stufe (L 0,215 bis 0,425), hell fällt sie
;; (0,992 bis 0,810); S1 ist jeweils die Ansichts- und Feldfläche. Der warme Grauton trägt in allen Stufen denselben
;; Stich (Farbton 70, Chroma 0,0075), der neutrale keinen. Rollen und Stufen:
;;   S1 Feld, Ansicht (Skripteditor, Code)          S5 Knopf, Kante (Rand, Trenner), Hover der flachen Knöpfe
;;   S2 Fenster, Statuszeile, innere Fläche (Listen)  S6 Umschalter „an“, Hover des Knopfs, Auswahl Graphit
;;   S3 Bereich (Seitenleisten)                     S7 gedrückt
;;   S4 Kopfzeilen (Menü, Werkzeug, Reiter, Tabelle, Abschnitt), Karte und Menü (hell: S1)
;; Ruhe-Tinte der Symbole (:symbol-ink) zwischen Text und gedimmtem Text: 6,7:1 auf S3 (dunkel), 7,2:1 (hell); sie nimmt
;; den Eindruck eines Themas hoher Kontraste. Text und gedimmter Text: dunkel L 0,92/0,72, hell 0,24/0,47 (Kontrast
;; Text 9,2 bis 16:1, gedimmt 4,7 bis 7,1:1 auf S1 bis S5). Kräftige Tinte (:symbol-ink-strong, nur hell): Hover,
;; gedrückt und gewählt der Symbole statt der Textfarbe, damit der Schattenton (×0,17) mindestens 1,5:1 gegen die
;; Deckfläche behält; in der Textfarbe verschmölze die Würfelseite (1,2:1). Hover und gedrückt sind Nachbarstufen
;; (`stepped`, `shade` in ui_widgets_theme), keine Mischung.
(local GRAU
  {:dark-warm {:ladder [0x1c1916 0x23201d 0x2a2724 0x322e2b 0x3a3734 0x45423e 0x514e4a]
               :text 0xe6e4e1 :dim 0xa6a4a2 :symbol-ink 0xb2aea9
               :comment 0x979592 :gutter 0x8b8986 :bracket 0x888683 :gutter-current 0xbfbdba :name 0xd9d7d4}
   :dark-neutral {:ladder [0x191919 0x202020 0x282828 0x2f2f2f 0x383838 0x424242 0x4e4e4e]
                  :text 0xe4e4e4 :dim 0xa4a4a4 :symbol-ink 0xaeaeae
                  :comment 0x959595 :gutter 0x898989 :bracket 0x868686 :gutter-current 0xbebebe :name 0xd7d7d7}
   :light-warm {:ladder [0xfffcf7 0xf8f4ef 0xefebe7 0xe6e2de 0xdcd8d4 0xd1cdc9 0xc4c0bc]
                :text 0x211f1c :dim 0x5d5a57 :symbol-ink 0x4f4c48 :symbol-ink-strong 0x363431 :comment 0x66635e
                :gutter 0x716e6b :bracket 0x716e6b :gutter-current 0x3f3d3a :name 0x302d2b}
   :light-neutral {:ladder [0xfcfcfc 0xf4f4f4 0xececec 0xe3e3e3 0xd9d9d9 0xcecece 0xc1c1c1]
                   :text 0x1f1f1f :dim 0x5b5b5b :symbol-ink 0x4c4c4c :symbol-ink-strong 0x343434 :comment 0x636363
                   :gutter 0x6f6f6f :bracket 0x6f6f6f :gutter-current 0x3d3d3d :name 0x2e2e2e}})

;; Codefarben des Grauleiter-Themas (Skripteditor und Konsole), tonunabhängig; die Grautöne (Name, Kommentar dunkel,
;; Klammer, Zeilennummern) stehen mit der Leiter in `GRAU`. Aus den Farben des Adwaita-Themas für Emacs (hell) und des
;; Adwaita-Dark-Themas (dunkel; Quellen oben bei `code-colors`) leicht angepasst, damit sie zum warmen
;; Grund und zu den Akzenten passen: Der Orange der Schlüsselwörter (Farbton 62 -> 52) und das grelle Gelb der Zahlen
;; (101 -> 98, Chroma 0,155 -> 0,125) rücken vom Bernstein-Akzent (78) ab, die kalten Blautöne von Konstante und Aufruf
;; sind gedämpft (Chroma 0,093 -> 0,075 und 0,133 -> 0,105), der Magenta der Makros ebenso; hell sind Zeichenkette,
;; Zahl, Konstante und Aufruf auf mindestens 4,5:1 zum Grund gedunkelt, die Farbe der Makros
;; weniger grell (Chroma 0,274 -> 0,20). Der Suchtreffer (`:accent-match` je Akzent) hat einen anderen Farbton als die
;; Auswahlfläche des Akzents.
(local CODE
  {:dark {:string 0x6ac9ad :number 0xe7d26c :keyword 0xfa995a :macro 0xd389d1 :constant 0x9392c5 :call 0x6fb2e9 :error 0xf96e79 :match 0x515019}
   :light {:string 0x448111 :number 0xae4f00 :keyword 0xa1302d :macro 0x863cc1 :constant 0xba4764 :call 0x1775ae :error 0xb2120d :match 0xfbf8ca}})

;; Bedeutungsfarben (Fehler rot, Warnung gelb, Erfolg grün): Fehler
;; und Warnung sind die Töne der Codefarben (`CODE` :error und :number), Erfolg ein Grün für „Spielen“. Gemessen (WCAG)
;; auf der Ansicht S1: dunkel Fehler 6,3:1, Warnung 11,5:1, Erfolg 8,8:1; hell 6,9:1, 5,2:1, 5,2:1; auf der Leiste S4
;; dunkel mindestens 4,8:1, hell mindestens 4,1:1 (Symbole brauchen 3:1).
;; Hell ist die Warnung Ocker 0x876d00 (Farbton 92, Abstand zum Fehler in OKLab 0,182; das Orangebraun der Zahlen
;; 0xae4f00 läge mit 0,092 zu nah am Fehler). Das färbt Umschalter und Punkt der Konsole (:symbol-kind-warning,
;; :badge-warning) und die Warnzeilen (eigener Platz :warning der Zellpalette, `grau-code`); Zahlen im Zellraster
;; bleiben 0xae4f00. Ocker gegen den Grund: S1 4,9:1, S2 (Konsole) 4,55:1, S3 4,2:1, S4 3,8:1.
(local SIGNALS
  {:dark {:error 0xf96e79 :warning 0xe7d26c :success 0x7ec97a}
   :light {:error 0xb2120d :warning 0x876d00 :success 0x2f7a1f}})

;; Akzente als Daten, je Akzent für dunkel und hell: :accent die starke Farbe (Hauptaktion, Füllung von Kästchen,
;; Schalter und Fortschritt, Tönung aktiver Symbole), :accent-text der Text darauf (Weiß oder Dunkelgrau, Kontrast
;; mindestens 4,5), :accent-soft die ruhige Auswahlfläche (gewählte Zeile, offenes Menü, Auswahl im Code; der Text
;; darauf ist der normale Text des Themas, Kontrast mindestens 5,9 dunkel und 11 hell), :accent-mark Fokusring, Marke
;; und kleine Markierungen (fehlt er, gilt :accent; Kontrast zu S3 mindestens 3). Gleicher OKLCH-Farbton in beiden
;; Themen (Bernstein 78, Schiefer 250, Petrol 205), nur Helligkeit und Buntheit unterscheiden sich. Der vierte Akzent,
;; Graphit, hat keinen Farbton und liest seine Werte aus der Leiter (`accent-of`). Ein aktives Symbol auf neutraler
;; Fläche trägt den starken Ton (`define` :symbol). Vorgabe: :bernstein. Auswahlfläche: dunkel OKLCH L 0,44 und
;; Buntheit 0,085/0,075/0,065, hell L 0,87 und Buntheit 0,085/0,06/0,055. Gemessen (WCAG, Text des warmen Graus):
;; dunkel 6,18/6,12/5,92:1, hell 11,0/11,1/11,3:1; gedimmter Text hell 4,6:1. Es bleibt eine Rolle und ein Ton
;; (`:accent-soft`). Dunkles Bernstein L 0,43, Buntheit 0,07, Farbton 65 statt 78 (bei geringer Helligkeit läse 78
;; senfig): `#6a4723`, Text darauf 6,5:1.
(local ACCENTS
  {:bernstein {:dark {:accent 0xd3a150 :accent-text 0x1f1f1f :accent-soft 0x6a4723 :accent-match 0x244f59}
               :light {:accent 0xbf8f3c :accent-text 0x1f1f1f :accent-soft 0xf3ce94 :accent-match 0xd6ecf9 :accent-mark 0xa06b01}}
   :schiefer {:dark {:accent 0x4c78a5 :accent-text 0xffffff :accent-soft 0x30557a :accent-match 0x515019 :accent-mark 0x6190c1}
              :light {:accent 0x3b6692 :accent-text 0xffffff :accent-soft 0xb7d8fb :accent-match 0xfbf8ca}}
   :petrol {:dark {:accent 0x2a7f88 :accent-text 0xffffff :accent-soft 0x1b5d64 :accent-match 0x65461e :accent-mark 0x429ba5}
            :light {:accent 0x157079 :accent-text 0xffffff :accent-soft 0xaadfe5 :accent-match 0xffecc1}}})

(local ACCENT-NAMES [:bernstein :schiefer :petrol :graphit])
(local TONE-NAMES [:warm :neutral])

(fn accent-of [mode tone accent]
  "Die vier Werte des Akzents (:accent :accent-text :accent-soft :accent-mark) für Thema und Grauton. Unbekannte
  Namen gelten als der Vorgabeakzent."
  (let [g (. GRAU (.. mode "-" tone))
        l g.ladder]
    (if (= accent :graphit)
        (if (= mode :dark)
            {:accent g.dim :accent-text (. l 1) :accent-soft (. l 6) :accent-mark g.dim :accent-match 0x515019}
            {:accent g.dim :accent-text 0xffffff :accent-soft (. l 6) :accent-mark g.dim :accent-match 0xfbf8ca})
        (let [a (or (. ACCENTS accent) ACCENTS.bernstein)
              v (. a mode)]
          {:accent v.accent :accent-text v.accent-text :accent-soft v.accent-soft
           :accent-match v.accent-match :accent-mark (or v.accent-mark v.accent)}))))

;; Eine Auswahlfarbe in beiden Themen: Vorgabe ist hell wie dunkel Bernstein.
(local DEFAULT-ACCENT {:dark :bernstein :light :bernstein})

;; Zustandssprache des Gestaltungssystems: die benannten Werte, die jede Rolle
;; der Grauleiter-Themen gleich nutzt. Hover und gedrückt sind eine und zwei Stufen der Leiter heller (`stepped`),
;; gewählt die ruhige Akzentfläche (`:accent-soft`) mit ihrem Text, „an“ die Stufe `:toggle` mit dem Akzent am Symbol,
;; Fokus ein Rand von `:focus-width` dp im Fokusring (`:accent-mark`), gesperrt `:disabled-alpha` ohne Hover und ohne
;; Akzent, der aktive Reiter die Akzentlinie (`:tab-mark`).
(local STATES {:focus-width 1 :disabled-alpha 0.4 :hover-steps 1 :pressed-steps 2 :selected-contrast 4.5
               ;; Gesperrter Text auf erhabenen Rollen (Knopf, Hauptaktion, Segment, Auswahlfeld) läge mit 40 % im
               ;; hellen Thema bei 1,6:1 zum Knopf (S5), zu blass. Dort gilt hell 72 % (2,95:1; normal 11,6:1),
               ;; Palettenschlüssel `:disabled-alpha-raised`. Flache Rollen (Symbole, Menüeinträge, Chips, Reiter)
               ;; bleiben bei 40 %: mit 72 % wären gesperrte Symbole hell kaum von freien zu unterscheiden.
               :disabled-alpha-raised-light 0.72})
;; Erhabene Rollen: Ihr gesperrter Text nimmt `:disabled-alpha-raised`.
(local RAISED-ROLES {:button true :button-primary true :segment true :slider-thumb true})
;; Tiefe der erhabenen Rollen: dasselbe Bild „Licht von oben“ in beiden Themen, jedes betont die auf seinem Grund
;; lesbare Seite. Dunkel eine Lichtkante oben (0,15) und ein dunkler Rand (Fläche 45 % Richtung Schwarz, sRGB); hell
;; ohne Rand, ein Sockel unten (Schattenkante -1,0). Kanten wie `edge` (mal `:edge-scale`, positive mal `:edge-lift`).
;; Hover eine Stufe heller, gedrückt eine Stufe dunkler (Schritte auf der Leiter; dunkel zeigt der höhere Index die
;; hellere Stufe, hell die dunklere). Gedrückt, „an“ und gesperrt tragen keine Kante (eingesunken bzw. flach).
(local DEPTH
  {:dark {:line 0.45 :edge [0.15 0] :hover 1 :pressed -1}
   :light {:line 0 :edge [0 -1.0] :hover -1 :pressed 1}})
;; Innenabstände im 8-dp-Raster: erlaubt sind 0, die Teilschritte 2 und 4 und jedes Vielfache von 4.
(fn on-grid? [n] (or (= n 0) (= n 2) (= 0 (% n 4))))
(var legacy-loaded false)
;; Das Standardthema: Grauleiter ohne eigene Formwerte einer Anwendung (`:skin`). Nur dort gelten die Vorgaben der
;; Menüs des Gestaltungssystems (Auswahlband in der Auswahlfarbe, Trenner im Popup-Rand).
(var standard-loaded false)
;; Schriften und Name des zuletzt geladenen Themas, für Messungen.
(var loaded-fonts nil)
(var loaded-name nil)
;; Deckkraft „gesperrt“ des zuletzt geladenen Themas (Grauleiter 40 %, Adwaita 50 %) und die der erhabenen Rollen
;; (hell 72 %).
(var loaded-disabled-alpha STATES.disabled-alpha)
(var loaded-disabled-alpha-raised STATES.disabled-alpha)

(fn pick [name list default]
  (var found default)
  (each [_ v (ipairs list)] (when (= v name) (set found v)))
  found)

(fn grau-palette [mode tone accent base]
  "Palette des Grauleiter-Themas aus Leiter und Akzent; `base` liefert die übrigen Schlüssel (Achsen, Symbolfläche)."
  (let [g (. GRAU (.. mode "-" tone))
        l g.ladder
        s (fn [n] (. l n))
        dark (= mode :dark)
        a (accent-of mode tone accent)
        p {}]
    (each [k v (pairs base)] (tset p k v))
    (each [k v (pairs {:ladder l
                       :window (s 2) :window-text g.text :view (s 1) :view-text g.text
                       :panel (s 3) :panel-view (s 2)
                       :headerbar (s 4) :headerbar-text g.text :toolbar (s 4)
                       :statusbar (s 2) :card (if dark (s 4) (s 1)) :card-text g.text
                       :popover (if dark (s 5) (s 1))
                       :button (s 5) :entry (s 1)
                       :border (s 5) :dim g.dim :symbol-ink g.symbol-ink :symbol-ink-strong g.symbol-ink-strong
                       :code-gutter (s 2)
                       :toggle (s 6) :tab-band (if dark (s 3) (s 5)) :tab-page-band (if dark (s 2) (s 4)) :edge-scale (if dark 0.55 0.4) :edge-lift (if dark 0.8 3.0)
                       :accent a.accent :accent-text a.accent-text :accent-soft a.accent-soft
                       ;; Fläche der Suchtreffer (wie :match der Codefarben, Rolle :search-hit).
                       :accent-match a.accent-match
                       :accent-mark a.accent-mark :accent-soft-text g.text
                       :error (. SIGNALS mode :error) :warning (. SIGNALS mode :warning)
                       :success (. SIGNALS mode :success)
                       ;; Gestaltungssystem: vier feste Flächentöne. Grund (Fenster, Statuszeile, Listen) S2, Fläche
                       ;; (Bereiche) S3, erhöht (Kopfzeilen, Leisten, Karten) S4, Popup (Menüs, Popups, Befehlspalette,
                       ;; Hinweise) dunkel S5, hell S1 — eine Stufe über allem, was darunter liegt, mit Rand eine Stufe
                       ;; weiter und Schatten; auf S4 verschmölze das Menü mit der Kopfzeile.
                       :base (s 2) :surface (s 3) :raised (s 4)
                       :overlay (if dark (s 5) (s 1)) :overlay-border (if dark (s 6) (s 6))
                       :graph-title (if dark (s 5) (s 3))
                       ;; Zustandssprache: Fokusrand 1 dp, gesperrt 40 % Deckkraft ohne Hover, Schatten der Ebenen.
                       :focus-width STATES.focus-width
                       :disabled-alpha STATES.disabled-alpha
                       :disabled-alpha-raised (if dark STATES.disabled-alpha STATES.disabled-alpha-raised-light)
                       :depth (. DEPTH mode)
                       :shadow-overlay [0 4 8 0 0.40] :shadow-window [0 8 16 0 0.40] :shadow-hint [0 2 6 0 0.32]})]
      (tset p k v))
    p))

(fn grau-code [mode tone accent base]
  "Codefarben: die Syntaxtöne des Basisthemas bleiben, Hintergründe, Zeilennummern, Auswahl und Marke folgen der Leiter."
  (let [g (. GRAU (.. mode "-" tone))
        l g.ladder
        a (accent-of mode tone accent)
        c {}]
    (each [k v (pairs base)] (tset c k v))
    (each [k v (pairs (. CODE mode))] (tset c k v))
    (tset c :special c.keyword)
    (tset c :selection a.accent-soft)
    (tset c :match a.accent-match)
    (tset c :line (. l 3))
    (tset c :gutter g.gutter)
    (tset c :gutter-current g.gutter-current)
    (tset c :bracket g.bracket)
    (tset c :name g.name)
    (when g.comment (tset c :comment g.comment))
    (tset c :caret a.accent-mark)
    ;; Warnzeilen in der Bedeutungsfarbe (hell Ocker statt des Orangebrauns der Zahlen, dunkel derselbe Ton).
    (tset c :warning (. SIGNALS mode :warning))
    c))

;; Maße der Adwaita-Themen: `ui_metrics.legacy` (Daten, Begründung dort).
(local LEGACY-METRICS metrics.legacy)
(local LEGACY-SKIN {:padding 7 :button-padding [3 7] :field-padding [3 7] :row-padding [1 7]})
(local NEW-SKIN {:padding 8 :button-padding [2 8] :field-padding [2 8] :row-padding [2 8]})

;; Maße des Themas: kompakt (`ui_metrics.fnl`). Knopf und Eintrag 3, Fenster und Karte 4; Abstände 5 bis 7 (mit der
;; Schrift auf 14 dp gewachsen, 14/12). button-padding ist [senkrecht waagerecht]; die nativen Stil- und
;; Layoutangaben nehmen vier Werte in der Reihenfolge links, oben, rechts, unten.
(local SKIN
  {:button-radius 3 :card-radius 4 :window-radius 4 :gap 4 :padding 8
   :button-padding [2 8] :field-padding [2 8] :row-padding [2 8] :switch-radius 11
   ;; Maße des Themas als Daten; ui_metrics hat dieselben Vorgaben.
   :metrics {:font-body 13 :font-heading 15 :font-mono 13 :font-section 13
             :darken-strength 0.25
             :row-height 18 :row-height-compact 17 :menu-row-height 21 :menu-row-compact 19
             :menu-separator-height 10 :table-header-height 21
             :button-height 20 :field-height 20 :dialog-button-height 26 :title-height 26
             :tab-height 26 :toolbar-height 26 :status-height 21 :disclosure-height 24
             :inspector-row-height 22
             :splitter-width 1 :splitter-hit 7 :scrollbar-width 10 :gap 4 :gap-small 2 :padding 8 :padding-small 4
             :field-inset 8 :menu-check-width 24 :search-button-width 28 :number-button-width 16
             :number-step-symbol 10 :number-spin-width 13 :fold-symbol 9
             :icon-size 16 :icon-size-small 16 :checkbox-size 16 :radio-dot 8 :tree-indent 12
             :tree-twisty-width 18 :slider-thumb 12 :slider-height 12 :slider-track 6 :slider-width 100 :slider-max-width 160 :scroll-thumb-height 32 :scroll-thumb-min 16
             :scroll-thumb-width 4 :scroll-thumb-active-width 8 :scroll-thumb-radius 2
             :scroll-thumb-radius-active 4
             :color-swatch 20 :color-field-inset 26 :color-text-inset 34 :curve-tool-width 56
             :curve-tool-step 60 :window-button 20 :overflow-width 28 :toolbar-button-width 18
             :disclosure-indent 22 :field-row 26 :section-header-height 22 :description-height 34 :focus-title 41
             :switch-width 40 :switch-height 22 :switch-thumb 18
             :inspector-label-width 108 :inspector-label-min 48
             :inspector-indicator-width 76 :inspector-indicator-min 44
             :inspector-reset-width 20 :inspector-field-min 68
             :inspector-unit-max 64
             :inspector-vector-label-width 72
             :vector-letter-width 10 :vector-letter-width-wide 14 :vector-inset 8 :axis-mark-width 3
             :tab-mark-height 2 :scrim-alpha 0.6
             :radius 3 :radius-large 4 :border-width 1 :edge-width 1
             :window-min-width 160 :window-min-height 100}})

;; Vorgaben von SKIN, wie sie beim Laden des Moduls stehen. `use` stellt SKIN bei jedem Aufruf daraus wieder her,
;; bevor es Ecken, Innenabstände und die Formwerte der Anwendung (`:skin`) setzt: Was ein früheres `use` gesetzt hat,
;; bleibt nicht stehen, und nichts hängt von der Reihenfolge der Aufrufe ab. SKIN bleibt dabei dieselbe Tabelle.
(fn copy-skin [source]
  (let [copy {}]
    (each [k v (pairs source)]
      (tset copy k (if (= (type v) :table) (let [inner {}] (each [k2 v2 (pairs v)] (tset inner k2 v2)) inner) v)))
    copy))

(local SKIN-DEFAULTS (copy-skin SKIN))

(fn reset-skin []
  (each [k _ (pairs SKIN)] (tset SKIN k nil))
  (each [k v (pairs (copy-skin SKIN-DEFAULTS))] (tset SKIN k v)))

(fn channel [value]
  (let [c (/ value 255)]
    (if (<= c 0.04045) (/ c 12.92) (^ (/ (+ c 0.055) 1.055) 2.4))))

;; sRGB-Hexzahl zu linearen Werten r, g, b und Deckkraft 1.
(fn linear [hex]
  (values (channel (bit.band (bit.rshift hex 16) 255))
          (channel (bit.band (bit.rshift hex 8) 255))
          (channel (bit.band hex 255))
          1))

(fn mix [a b t]
  (+ (* a (- 1 t)) (* b t)))

;; Eine Farbe (Hexzahl) um einen Anteil Richtung :tint oder :shade, linear gemischt.
(fn blended [palette hex amount toward]
  (let [(r g b) (linear hex) (vr vg vb) (linear (. palette toward))]
    (values (mix r vr amount) (mix g vg amount) (mix b vb amount))))

;; Eine Mitschrift der zuletzt gesetzten Stilwerte (`value-of`, der Editor liest sie). Das Thema ist die einzige Quelle
;; der Rollenfarben; die Engine gibt sie nicht zurück, und ein zweites `use` für eine Messung würde Schriften und Maße
;; neu laden. Die Mitschrift ändert kein Bild: Sie hängt sich nur an den Setzer.
;;
;; F5: Skripte werden neu geladen, die Rollen und ihre Werte in der Engine bleiben. Die Mitschrift muss deshalb
;; dieselbe bleiben; sonst läse `value-of` nach dem Neuladen nichts mehr, und die Ansichtsleiste zeichnete den Rahmen
;; ihrer Schalter (`mark-switch`) in der Vorgabefarbe statt in der Randfarbe des Themas.
(local role-names (or (. _G "__engine-ui-theme-role-names")
                      (do (tset _G "__engine-ui-theme-role-names" {}) (. _G "__engine-ui-theme-role-names"))))
(local style-values (or (. _G "__engine-ui-theme-values")
                        (do (tset _G "__engine-ui-theme-values" {}) (. _G "__engine-ui-theme-values"))))

(fn record-value [role state property a b c d]
  (let [name (. role-names role)]
    (when name
      (let [states (or (. style-values name) (do (tset style-values name {}) (. style-values name)))
            properties (or (. states state) (do (tset states state {}) (. states state)))]
        (tset properties property [a b c d])))))

(fn put [role state property a b c d]
  (engine.set-style-value role state property (or a 0) (or b 0) (or c 0) (or d 0))
  (record-value role state property (or a 0) (or b 0) (or c 0) (or d 0)))

;; Die Nummer einer Rolle, die `use` noch nicht angelegt hat (etwa `:display`), braucht später keinen Namen mehr.
(fn name-of [role] (. role-names role))

(fn value-of [name state property]
  "Der zuletzt gesetzte Wert `[a b c d]` einer Rolle, Zustands und Eigenschaft; nil ohne Angabe."
  (let [states (. style-values (tostring name))
        properties (and states (. states (or state NORMAL)))]
    (and properties (. properties property))))

(fn names []
  "Alle Rollennamen der Mitschrift in der Folge ihrer Nummern."
  (let [result []]
    (each [_ name (ipairs (let [order []]
                            (each [number role-name (pairs role-names)]
                              (tset order number role-name))
                            order))]
      (table.insert result name))
    result))

(fn role-of [name]
  (let [role (engine.style-role (tostring name))]
    (assert (> role 0) "ui_theme: keine Stilrolle mehr frei")
    (tset role-names role (tostring name))
    role))

;; Zustandssprache (Gestaltungssystem): wenige benannte Zustände, die jede Rolle gleich zeigt. Die Grauleiter-Paletten
;; nennen Fokusbreite (1 dp) und Deckkraft „gesperrt“ (40 %); die Adwaita-Paletten haben 2 dp und 50 %.
(fn focus-width [palette] (or (. palette :focus-width) 2))
(fn faded [palette] (or (. palette :disabled-alpha) 0.5))
(fn faded-raised [palette] (or (. palette :disabled-alpha-raised) (faded palette)))

;; Gesperrt ohne Hover: Der Zustand „gesperrt“ hat den höchsten Vorrang, erbt aber die Füllung von hover und gedrückt,
;; wenn er keine eigene nennt. In den Grauleiter-Themen nennt er deshalb die Ruhefläche (r g b a) ausdrücklich.
(fn disabled-fill [role palette r g b a]
  (when (. palette :ladder)
    (put role DISABLED STYLE-FILL r g b a)))

(fn focus-ring [role palette]
  (let [(r g b) (linear (or (. palette :accent-mark) (. palette :accent)))]
    (put role FOCUSED STYLE-BORDER r g b (if (. palette :accent-soft) 0.8 0.5))
    (put role FOCUSED STYLE-BORDER-WIDTH (focus-width palette))))

;; Kante eines Rechtecks: Anteil oben und unten (positiv Richtung Weiß, negativ Richtung Schwarz), Breite aus dem
;; Thema. Der Shader zeichnet die Bänder innerhalb der Füllung; ein gedrückter Knopf dreht die Vorzeichen um.
(fn edge [role palette state top bottom]
  (let [lift (. palette :edge-lift)
        scale (or (. palette :edge-scale) 1)
        top (* top scale)
        bottom (* bottom scale)]
    (put role state STYLE-EDGE
         (if (> top 0) (math.min 0.9 (* top lift)) top)
         (if (> bottom 0) (math.min 0.9 (* bottom lift)) bottom)
         (metrics.get :edge-width) 0)))

;; Grauleiter: Hover und gedrückt als Nachbarstufe der Leiter statt einer Mischung (n Stufen weiter; hell wie dunkel
;; zeigt höherer Index die kräftigere Stufe). nil, wenn die Palette keine Leiter hat oder die Farbe nicht darauf liegt.
(fn stepped [palette hex n]
  (let [l (. palette :ladder)]
    (when l
      (var found nil)
      (each [i v (ipairs l)] (when (= v hex) (set found i)))
      (when found
        (linear (. l (math.min (length l) (math.max 1 (+ found n)))))))))

(fn tone [palette hex amount toward n]
  (let [(r g b) (stepped palette hex n)]
    (if r (values r g b) (blended palette hex amount toward))))

;; Ein Knopf: Fläche, Text, Rand, Radius, Innenabstand und die Zustände hover/pressed/focused/disabled/selected.
;; edge-top und edge-bottom sind die Anteile der Licht- und Schattenkante im Normalzustand; gedrückt kehren sie sich
;; um (vertieft).
(fn surface [role palette base text border radius padding edge-top edge-bottom]
  (let [(r g b) (linear base) (tr tg tb) (linear text) (br bg bb) (linear border)
        toward (if (> r 0.5) :shade :tint)]
    (put role NORMAL STYLE-FILL r g b 1)
    (put role NORMAL STYLE-TEXT tr tg tb 1)
    (put role NORMAL STYLE-BORDER br bg bb 1)
    (put role NORMAL STYLE-BORDER-WIDTH 1)
    (put role NORMAL STYLE-RADIUS radius radius radius radius)
    (put role NORMAL STYLE-PADDING (. padding 2) (. padding 1) (. padding 2) (. padding 1))
    (edge role palette NORMAL edge-top edge-bottom)
    (let [(hr hg hb) (tone palette base 0.06 toward 1)]
      (put role HOVER STYLE-FILL hr hg hb 1))
    (let [(pr pg pb) (tone palette base 0.10 toward 2)]
      (put role PRESSED STYLE-FILL pr pg pb 1))
    ;; Gedrückt: oben dunkel, unten hell — der Knopf wirkt leicht vertieft statt erhaben.
    (edge role palette PRESSED (- (* edge-top 1.4)) (* (- edge-bottom) 0.25))
    (focus-ring role palette)
    (put role DISABLED STYLE-TEXT tr tg tb (faded palette))
    (disabled-fill role palette r g b 1)
    (edge role palette DISABLED (* edge-top 0.4) (* edge-bottom 0.4))
    (let [(sr sg sb) (linear (or (. palette :accent-soft) (. palette :accent)))
          (ar ag ab) (linear (or (. palette :accent-soft-text) (. palette :accent-text)))]
      (if (. palette :toggle)
          ;; Grauleiter: ein gewählter Segment- oder Umschaltknopf (HSV/RGB) ist eine Stufe heller als die Umgebung,
          ;; der Text bleibt normal; der Akzent gehört der Hauptaktion und dem Fokus.
          (let [(gr gg gb) (linear (. palette :toggle))]
            (put role SELECTED STYLE-FILL gr gg gb 1)
            (put role SELECTED STYLE-TEXT tr tg tb 1))
          (do (put role SELECTED STYLE-FILL sr sg sb 1)
              (put role SELECTED STYLE-TEXT ar ag ab 1)))
      (edge role palette SELECTED (* edge-top 0.7) (* edge-bottom 0.7)))))

;; Erhabene Rollen (nur Standardthema, `standard-loaded`): Standardknopf, Hauptaktion, Segment (`:segment`),
;; Auswahlfeld, Schrittknöpfe der Zahlenfelder und Griff des Schalters. Die Tiefe steht als Daten in der Palette
;; (`:depth`, aus `DEPTH`): dunkel Lichtkante oben und dunkler Rand, hell Sockel unten ohne Rand; ein Codeweg für beide
;; Themen. Fläche `:button` (S5), Rundung `SKIN.button-radius`; Hover eine Stufe heller mit Kante, gedrückt eine Stufe
;; dunkler ohne Kante (sinkt ein, wie Unity), „an“ die neutrale Stufe `:toggle` ohne Kante (eingesunken), Fokus 1 dp
;; nur über die Tastatur, gesperrt flach ohne Rand und Kante mit `:disabled-alpha-raised`. Gemessen (WCAG): Text auf
;; dem Knopf dunkel 9,3:1 (Hover S6 7,9:1, gedrückt S4 11:1), hell 11,6:1; Knopf zu Bereich S3 dunkel 1,26:1, hell
;; 1,20:1. Kanten und Randbreiten werden in jedem Zustand ausdrücklich gesetzt: Der Stilvorrat behält Werte eines
;; früher geladenen Themas.

(fn hex-channels [hex]
  (values (bit.band (bit.rshift hex 16) 255) (bit.band (bit.rshift hex 8) 255) (bit.band hex 255)))

(fn hex-of [r g b]
  (let [byte (fn [v] (math.max 0 (math.min 255 (math.floor (+ v 0.5)))))]
    (+ (* 65536 (byte r)) (* 256 (byte g)) (byte b))))

(fn srgb-of-linear [x]
  (* 255 (if (<= x 0.0031308) (* x 12.92) (- (* 1.055 (^ x (/ 1 2.4))) 0.055))))

(fn hex-mix-srgb [a b t]
  "Mischung zweier Hexfarben im sRGB-Raum (Rand der erhabenen Rollen: Fläche Richtung Schwarz)."
  (let [(ar ag ab) (hex-channels a) (br bg bb) (hex-channels b)]
    (hex-of (mix ar br t) (mix ag bg t) (mix ab bb t))))

(fn hex-mix-linear [a b t]
  "Mischung im linearen Raum (wie `blended`), als Hexfarbe."
  (let [(ar ag ab) (linear a) (br bg bb) (linear b)]
    (hex-of (srgb-of-linear (mix ar br t)) (srgb-of-linear (mix ag bg t)) (srgb-of-linear (mix ab bb t)))))

(fn ladder-step [palette hex n]
  "Die Stufe n Plätze weiter auf der Leiter (geklemmt) als Hexfarbe; liegt hex nicht darauf, hex selbst."
  (let [l (. palette :ladder)]
    (var found nil)
    (when l (each [i v (ipairs l)] (when (= v hex) (set found i))))
    (if found (. l (math.min (length l) (math.max 1 (+ found n)))) hex)))

(fn depth-frame [role palette state hex raised?]
  "Rand und Kante einer erhabenen Rolle im Zustand state über der Fläche hex; raised? false: ohne Kante (eingesunken,
  gesperrt)."
  (let [depth (or (. palette :depth) {})
        line (or depth.line 0)
        [top bottom] (or depth.edge [0 0])]
    (if (and raised? (> line 0))
        (let [(r g b) (linear (hex-mix-srgb hex 0x000000 line))]
          (put role state STYLE-BORDER r g b 1)
          (put role state STYLE-BORDER-WIDTH 1))
        (let [(r g b) (linear hex)]
          (put role state STYLE-BORDER r g b 1)
          (put role state STYLE-BORDER-WIDTH 0)))
    (if raised?
        (edge role palette state top bottom)
        (put role state STYLE-EDGE 0 0 0 0))))

(fn raised-surface [role palette fills text options]
  "Eine erhabene Rolle nach der Tiefe der Palette. fills: {:normal :hover :pressed :selected} als Hexfarben; text die
  Textfarbe. options: :selected false lässt „an“ wie die Ruhe (Griff des Schalters), :none setzt „an“ nicht (die
  Hauptaktion kennt kein „an“), :pressed-fill eigene lineare
  Füllung für gedrückt (Griff des Reglers: Akzent), :disabled-fill Hexfarbe gesperrt (Vorgabe die Ruhefläche),
  :disabled-text eigene Textfarbe gesperrt."
  (let [o (or options {})
        radius SKIN.button-radius
        padding SKIN.button-padding
        (tr tg tb) (linear text)
        fill (fn [state hex] (let [(r g b) (linear hex)] (put role state STYLE-FILL r g b 1)))]
    (fill NORMAL fills.normal)
    (put role NORMAL STYLE-TEXT tr tg tb 1)
    (put role NORMAL STYLE-RADIUS radius radius radius radius)
    (put role NORMAL STYLE-PADDING (. padding 2) (. padding 1) (. padding 2) (. padding 1))
    (depth-frame role palette NORMAL fills.normal true)
    (fill HOVER fills.hover)
    (depth-frame role palette HOVER fills.hover true)
    (if o.pressed-fill
        (let [[r g b] o.pressed-fill] (put role PRESSED STYLE-FILL r g b 1))
        (fill PRESSED fills.pressed))
    (depth-frame role palette PRESSED fills.pressed false)
    (focus-ring role palette)
    (let [hex (or o.disabled-fill fills.normal)
          (dr dg db) (linear (or o.disabled-text text))]
      (fill DISABLED hex)
      (depth-frame role palette DISABLED hex false)
      (put role DISABLED STYLE-TEXT dr dg db (faded-raised palette)))
    (case o.selected
      :none nil
      false (do (fill SELECTED fills.normal)
                (depth-frame role palette SELECTED fills.normal true)
                (put role SELECTED STYLE-TEXT tr tg tb 1))
      _ (do (fill SELECTED fills.selected)
            (depth-frame role palette SELECTED fills.selected false)
            (put role SELECTED STYLE-TEXT tr tg tb 1)))))

(fn button-fills [palette]
  "Flächen des Standardknopfs je Zustand: Ruhe `:button`, Hover und gedrückt nach `:depth`, „an“ `:toggle`. Fällt „an“
  auf die Stufe von „gedrückt“ (hell: beide S6), liegt es eine Stufe weiter in dieselbe Richtung (hell S7): Ein
  eingerasteter Umschalter ist von einem gerade gedrückten Knopf zu unterscheiden. Dunkel bleibt es S6."
  (let [base (. palette :button)
        depth (or (. palette :depth) {:hover 1 :pressed 2})
        pressed (ladder-step palette base depth.pressed)
        toggle (or (. palette :toggle) base)]
    {:normal base :hover (ladder-step palette base depth.hover) :pressed pressed
     :selected (if (= toggle pressed) (ladder-step palette pressed (if (< depth.pressed 0) -1 1)) toggle)}))

(fn raised-button [role palette pressed-on?]
  "Standardknopf und Segment. Ein Segment (Kacheln/Liste, Bühne/Szene) zeigt die gewählte Hälfte eingedrückt (Fläche
  wie gedrückt, ohne Kante) statt in der hellen Stufe „an“; „an“ eines Schalters bleibt `:toggle`."
  (let [fills (button-fills palette)]
    (when pressed-on? (set fills.selected fills.pressed))
    (raised-surface role palette fills (. palette :card-text))
    ;; Eingedrückt heißt: Rand der Tiefe bleibt (dunkel; im dunklen Thema läge die gedrückte Stufe S4 sonst
    ;; ununterscheidbar auf der Leiste S4) und oben eine Schattenkante wie bei eingelassenen Feldern; keine
    ;; Lichtkante.
    (when pressed-on?
      (let [line (or (. (or (. palette :depth) {}) :line) 0)]
        (when (> line 0)
          (let [(r g b) (linear (hex-mix-srgb fills.pressed 0x000000 line))]
            (put role SELECTED STYLE-BORDER r g b 1)
            (put role SELECTED STYLE-BORDER-WIDTH 1))))
      (edge role palette SELECTED -0.24 0))))

(fn define [name palette]
  (let [role (role-of name)
        (wr wg wb) (linear (. palette :window))
        (vr vg vb) (linear (. palette :view))
        (pr pg pb) (linear (. palette :panel))
        (iv ig ib) (linear (. palette :panel-view))
        (hr hg hb) (linear (. palette :headerbar))
        (trr trg trb) (linear (. palette :toolbar))
        (sbr sbg sbb) (linear (. palette :statusbar))
        (cr cg cb) (linear (. palette :card))
        (ubr ubg ubb) (linear (. palette :button))
        (er eg eb) (linear (. palette :entry))
        (dr dg db) (linear (. palette :dim))
        (ar ag ab) (linear (. palette :accent))
        (atr atg atb) (linear (. palette :accent-text))
        (sfr sfg sfb) (linear (or (. palette :accent-soft) (. palette :accent)))
        (sfr2 sfg2 sfb2) (linear (or (. palette :accent-soft-text) (. palette :accent-text)))
        (br bg bb) (linear (. palette :border))
        (wr2 wg2 wb2) (linear (. palette :window-text))
        (vr2 vg2 vb2) (linear (. palette :view-text))
        (hr2 hg2 hb2) (linear (. palette :headerbar-text))
        (cr2 cg2 cb2) (linear (. palette :card-text))
        ;; Ruhe-Tinte der Symbole (fehlt sie, der gedimmte Text) und die volle Textfarbe für Hover und gewählt.
        (sir sig sib) (linear (or (. palette :symbol-ink) (. palette :dim)))
        (tr2 tg2 tb2) (linear (. palette :window-text))
        ;; Hover, gedrückt und gewählt eines Symbols in neutraler Tönung: hell die kräftige Tinte (Schattenton bleibt
        ;; lesbar), sonst die Textfarbe.
        (skr skg skb) (linear (or (. palette :symbol-ink-strong) (. palette :window-text)))
        symbol (fn [role]
                 ;; Ein Symbol ist einfarbige Tinte in drei Stufen (assets/icons/, Gestaltungssystem): Ruhe in der
                 ;; gedämpften Tinte, Hover in der Textfarbe (hell der kräftigen Tinte), gesperrt mit 45 % Deckkraft.
                 ;; Der Kasten bleibt durchsichtig.
                 (put role NORMAL STYLE-FILL 0 0 0 0)
                 (put role NORMAL STYLE-TEXT sir sig sib 1)
                 (put role HOVER STYLE-TEXT skr skg skb 1)
                 (put role FOCUSED STYLE-TEXT sir sig sib 1)
                 ;; Gesperrt wie Text der Zustandssprache (Grauleiter: `faded`, 40 %), sonst 45 %.
                 (put role DISABLED STYLE-TEXT sir sig sib (if (. palette :ladder) (faded palette) 0.45)))
        solid (fn [role state]
                ;; Auf der vollen Akzentfläche tragen 70 % und 40 % nicht (2,5:1 und 1,5:1): einfarbig in der Schrift
                ;; auf dem Akzent, die Stufen durch die Aussparung getrennt (Atlas, Alpha).
                (put role state STYLE-TEXT atr atg atb 1)
                (put role state STYLE-SYMBOL-STAGES 1 1 1 0))]
    (case name
      :window
      (do
        (put role NORMAL STYLE-FILL wr wg wb 1)
        (put role NORMAL STYLE-TEXT wr2 wg2 wb2 1)
        (put role NORMAL STYLE-BORDER br bg bb 1)
        (put role NORMAL STYLE-BORDER-WIDTH 1)
        (put role NORMAL STYLE-RADIUS SKIN.window-radius SKIN.window-radius SKIN.window-radius SKIN.window-radius)
        (put role NORMAL STYLE-PADDING SKIN.padding SKIN.padding SKIN.padding SKIN.padding)
        (edge role palette NORMAL 0.03 -0.12)
        ;; Schwebende Fenster und Dialoge: schwacher, weicher Schatten (kein Glas, keine Spiegelung).
        (let [shadow (or (. palette :shadow-window) [0 6 18 1 0.30])]
          (put role NORMAL STYLE-SHADOW (. shadow 1) (. shadow 2) (. shadow 3) (. shadow 4))
          (put role NORMAL STYLE-SHADOW-COLOR 0 0 0 (. shadow 5))))
      :headerbar
      (do
        (put role NORMAL STYLE-FILL hr hg hb 1)
        (put role NORMAL STYLE-TEXT hr2 hg2 hb2 1)
        (put role NORMAL STYLE-RADIUS SKIN.window-radius SKIN.window-radius 0 0)
        (put role NORMAL STYLE-PADDING SKIN.padding (. SKIN.button-padding 1)
             SKIN.padding (. SKIN.button-padding 1))
        ;; Unterkante als Trenner zum Inhalt, Oberkante als Licht.
        (edge role palette NORMAL 0.04 -0.30))
      :toolbar
      (do
        (put role NORMAL STYLE-FILL trr trg trb 1)
        (put role NORMAL STYLE-TEXT hr2 hg2 hb2 1)
        (put role NORMAL STYLE-PADDING SKIN.padding (. SKIN.button-padding 1)
             SKIN.padding (. SKIN.button-padding 1))
        ;; Menü- und Werkzeugleiste sind eine Fläche; keine Lichtkante nach oben (keine Linie zur Kopfleiste und
        ;; zwischen den beiden Leisten). Die dunkle Unterkante trennt zum Inhalt.
        (edge role palette NORMAL 0 -0.25))
      :panel
      (do
        ;; Seitenbereiche (Szene/Projekt, Inspektor, Fokus, Konsole) in der Seitenleistenfarbe der libadwaita.
        (put role NORMAL STYLE-FILL pr pg pb 1)
        (put role NORMAL STYLE-TEXT vr2 vg2 vb2 1)
        (put role NORMAL STYLE-BORDER br bg bb 1)
        (put role NORMAL STYLE-BORDER-WIDTH 1))
      :tile
      (do
        ;; Kachel eines Rasters: Fläche und Rand wie :panel, damit ein Raster ohne Wahl wie eine Fläche aussieht;
        ;; überfahren und gedrückt als Nachbarstufe der Fläche (Grauleiter) bzw. leichte Mischung (Adwaita-Palette),
        ;; gewählt die ruhige Akzentfläche der Listenzeile (`:selected-row`).
        (put role NORMAL STYLE-FILL pr pg pb 1)
        (put role NORMAL STYLE-TEXT vr2 vg2 vb2 1)
        (put role NORMAL STYLE-BORDER br bg bb 1)
        (put role NORMAL STYLE-BORDER-WIDTH 1)
        (let [toward (if (> pr 0.5) :shade :tint)
              (r g b) (tone palette (. palette :panel) 0.06 toward 1)]
          (put role HOVER STYLE-FILL r g b 1))
        (let [toward (if (> pr 0.5) :shade :tint)
              (r g b) (tone palette (. palette :panel) 0.10 toward 2)]
          (put role PRESSED STYLE-FILL r g b 1))
        (put role SELECTED STYLE-FILL sfr sfg sfb 1)
        (put role SELECTED STYLE-TEXT sfr2 sfg2 sfb2 1))
      :view
      (do
        ;; Inhaltsfläche (Skripteditor, Fokusansicht): die Ansichtsfarbe der libadwaita, wie der Inhalt in GNOME.
        (put role NORMAL STYLE-FILL vr vg vb 1)
        (put role NORMAL STYLE-TEXT vr2 vg2 vb2 1))
      ;; Innere Fläche eines Seitenbereichs — nur eine kleine Tonstufe von :panel entfernt, nicht die volle
      ;; Inhaltsfläche. Trägt Baumzeilen, Konsoleneingabe und die Fokuskarte; ganze Inhaltsbereiche (3D-Ansicht,
      ;; Editoren) behalten :view.
      :panel-view
      (do
        (put role NORMAL STYLE-FILL iv ig ib 1)
        (put role NORMAL STYLE-TEXT vr2 vg2 vb2 1)
        (put role NORMAL STYLE-SIZE (metrics.get :font-body)))
      :panel-entry
      (do
        (put role NORMAL STYLE-FILL iv ig ib 1)
        (put role NORMAL STYLE-TEXT vr2 vg2 vb2 1)
        (put role NORMAL STYLE-BORDER br bg bb 1)
        (put role NORMAL STYLE-BORDER-WIDTH 1)
        (put role NORMAL STYLE-RADIUS SKIN.button-radius SKIN.button-radius SKIN.button-radius SKIN.button-radius)
        (put role NORMAL STYLE-PADDING (. SKIN.field-padding 2) (. SKIN.field-padding 1)
             (. SKIN.field-padding 2) (. SKIN.field-padding 1))
        (edge role palette NORMAL -0.24 0)
        (focus-ring role palette)
        (put role FOCUSED STYLE-BORDER-WIDTH (focus-width palette))
        (edge role palette FOCUSED -0.16 0)
        (put role DISABLED STYLE-TEXT vr2 vg2 vb2 (faded palette))
        (edge role palette DISABLED -0.08 0))
      :card
      (do
        (put role NORMAL STYLE-FILL cr cg cb 1)
        (put role NORMAL STYLE-TEXT cr2 cg2 cb2 1)
        (put role NORMAL STYLE-BORDER br bg bb 1)
        (put role NORMAL STYLE-BORDER-WIDTH 1)
        (put role NORMAL STYLE-RADIUS SKIN.card-radius SKIN.card-radius SKIN.card-radius SKIN.card-radius)
        (put role NORMAL STYLE-PADDING SKIN.padding SKIN.padding SKIN.padding SKIN.padding)
        (edge role palette NORMAL 0.03 -0.12))
      (where (or :button :segment))
      (if standard-loaded
          (raised-button role palette (= name :segment))
          (surface role palette (. palette :button) (. palette :card-text) (. palette :border) SKIN.button-radius
                   SKIN.button-padding 0.06 -0.30))
      ;; Titel der Menüleiste: im Ruhezustand **flach** — keine Fläche, kein Rand, keine Kante. Hover legt
      ;; eine Fläche der Kopfleiste unter, das offene Menü trägt den Akzent (SELECTED; die Leiste wählt Kasten und
      ;; Beschriftung gemeinsam, `mark-open`). Der Fokusrahmen erscheint nur über die Tastatur (`:focus-visible`,
      ;; UI_FOCUS_VISIBLE); nach einem Mausklick bleibt der Titel ohne Rahmen.
      :menu-title
      (do
        (put role NORMAL STYLE-FILL 0 0 0 0)
        (put role NORMAL STYLE-TEXT hr2 hg2 hb2 1)
        (put role NORMAL STYLE-PADDING (. SKIN.button-padding 2) (. SKIN.button-padding 1)
             (. SKIN.button-padding 2) (. SKIN.button-padding 1))
        (put role NORMAL STYLE-RADIUS SKIN.button-radius SKIN.button-radius SKIN.button-radius SKIN.button-radius)
        (let [toward (if (> hr 0.5) :shade :tint)
              (r g b) (tone palette (. palette :headerbar) 0.10 toward 1)]
          (put role HOVER STYLE-FILL r g b 1))
        (let [toward (if (> hr 0.5) :shade :tint)
              (r g b) (tone palette (. palette :headerbar) 0.16 toward 2)]
          (put role PRESSED STYLE-FILL r g b 1))
        (focus-ring role palette)
        (put role DISABLED STYLE-TEXT hr2 hg2 hb2 (faded palette))
        (disabled-fill role palette 0 0 0 0)
        (put role SELECTED STYLE-FILL sfr sfg sfb 1)
        (put role SELECTED STYLE-TEXT sfr2 sfg2 sfb2 1))
      :button-primary
      (if standard-loaded
          ;; Standardthema: erhaben wie der Standardknopf, die Fläche trägt den Akzent, Rand und Kante aus ihrer
          ;; eigenen Fläche; Hover 10 %, gedrückt 20 % Richtung Schwarz (linear). Gesperrt die neutrale Knopffläche,
          ;; flach, gedämpfte Schrift.
          (let [accent (. palette :accent)]
            (raised-surface role palette
                            {:normal accent :hover (hex-mix-linear accent 0x000000 0.10)
                             :pressed (hex-mix-linear accent 0x000000 0.20)}
                            (. palette :accent-text)
                            {:disabled-fill (. palette :button) :disabled-text (. palette :dim) :selected :none}))
          (do
            (put role NORMAL STYLE-FILL ar ag ab 1)
            (put role NORMAL STYLE-TEXT atr atg atb 1)
            (put role NORMAL STYLE-BORDER ar ag ab 1)
            (put role NORMAL STYLE-BORDER-WIDTH 1)
            (put role NORMAL STYLE-RADIUS SKIN.button-radius SKIN.button-radius SKIN.button-radius SKIN.button-radius)
            (put role NORMAL STYLE-PADDING (. SKIN.button-padding 2) (. SKIN.button-padding 1)
                 (. SKIN.button-padding 2) (. SKIN.button-padding 1))
            (edge role palette NORMAL 0.08 -0.24)
            (let [(r g b) (blended palette (. palette :accent) 0.10 :shade)]
              (put role HOVER STYLE-FILL r g b 1))
            (let [(r g b) (blended palette (. palette :accent) 0.20 :shade)]
              (put role PRESSED STYLE-FILL r g b 1))
            (edge role palette PRESSED -0.12 0.06)
            (focus-ring role palette)
            ;; Gesperrt ist die Hauptaktion klar als gesperrt zu erkennen (hellgraue Schrift auf halbdeckendem Orange
            ;; wirkte wie ein aktiver Knopf). Gesperrt trägt sie die neutrale Knopffläche mit gedämpfter Schrift, erst
            ;; aktiv den Akzent; so zeigt auch der Dialog „Neue Szene“ seinen leeren Namen an.
            (put role DISABLED STYLE-FILL ubr ubg ubb 1)
            ;; „gesperrt“ heißt auch hier die Textdeckkraft des Themas; die neutrale Knopffläche trägt die
            ;; Unterscheidung zum aktiven Knopf.
            (put role DISABLED STYLE-TEXT dr dg db (faded palette))
            (put role DISABLED STYLE-BORDER br bg bb 1)
            (edge role palette DISABLED 0.03 -0.12)))
      :entry
      (do
        (put role NORMAL STYLE-FILL er eg eb 1)
        (put role NORMAL STYLE-TEXT vr2 vg2 vb2 1)
        (put role NORMAL STYLE-BORDER br bg bb 1)
        (put role NORMAL STYLE-BORDER-WIDTH 1)
        (put role NORMAL STYLE-RADIUS SKIN.button-radius SKIN.button-radius SKIN.button-radius SKIN.button-radius)
        (put role NORMAL STYLE-PADDING (. SKIN.field-padding 2) (. SKIN.field-padding 1)
             (. SKIN.field-padding 2) (. SKIN.field-padding 1))
        ;; Feld leicht vertieft: die Fläche ist dunkler als die Umgebung, die Oberkante zusätzlich dunkel.
        (edge role palette NORMAL -0.30 0)
        (focus-ring role palette)
        (put role FOCUSED STYLE-BORDER-WIDTH (focus-width palette))
        (edge role palette FOCUSED -0.20 0)
        (put role DISABLED STYLE-TEXT vr2 vg2 vb2 (faded palette))
        (edge role palette DISABLED -0.10 0))
      :heading
      (do
        (put role NORMAL STYLE-TEXT wr2 wg2 wb2 1)
        (put role NORMAL STYLE-SIZE (metrics.get :font-heading)))
      ;; Kopf eines Abschnitts (Inspektor, Einstellungen), Farbe wie :heading.
      :section-title
      (do
        (put role NORMAL STYLE-TEXT wr2 wg2 wb2 1)
        (put role NORMAL STYLE-SIZE (metrics.get :font-section)))
      :body
      (do
        (put role NORMAL STYLE-TEXT wr2 wg2 wb2 1)
        (put role NORMAL STYLE-SIZE (metrics.get :font-body)))
      :dim
      (do
        (put role NORMAL STYLE-TEXT dr dg db 1)
        (put role NORMAL STYLE-SIZE (metrics.get :font-body))
        (put role DISABLED STYLE-TEXT dr dg db (faded palette)))
      :selected-row
      (do
        (put role NORMAL STYLE-FILL vr vg vb 1)
        (put role NORMAL STYLE-TEXT vr2 vg2 vb2 1)
        (put role NORMAL STYLE-SIZE (metrics.get :font-body))
        (put role SELECTED STYLE-FILL sfr sfg sfb 1)
        (put role SELECTED STYLE-TEXT sfr2 sfg2 sfb2 1))
      :separator
      (put role NORMAL STYLE-FILL br bg bb 1)
      :symbol
      (do
        ;; Ein Symbol auf neutraler Fläche (Leiste, Zeile, Knopf ohne eigenen Zustand): gewählt und gedrückt trägt es
        ;; den Akzent, wie Blender und Godot ein aktives Werkzeug zeigen.
        (symbol role)
        (put role PRESSED STYLE-TEXT ar ag ab 1)
        (put role SELECTED STYLE-TEXT ar ag ab 1))
      :symbol-on-fill
      (do
        ;; Für Symbole auf einer Fläche, die selbst den Zustand trägt (Knopf, Zeile, Reiter). Gewählt liegt das Symbol
        ;; auf der ruhigen Auswahlfläche (:accent-soft) und nimmt die Textfarbe; ohne sie (Adwaita) auf dem starken
        ;; Akzent und wird dort einfarbig.
        (symbol role)
        (put role PRESSED STYLE-TEXT skr skg skb 1)
        (if (. palette :accent-soft)
            (put role SELECTED STYLE-TEXT skr skg skb 1)
            (solid role SELECTED)))
      :symbol-on-toggle
      (do
        ;; Grauleiter: Symbol eines Umschalters der Werkzeugleiste. Gewählt liegt es auf einer neutralen helleren
        ;; Fläche (Palette :toggle); „an“ zeigt der Akzent am Symbol (Zustandssprache), wie das aktive Symbol der Rolle
        ;; :symbol. Ohne :toggle liegt es auf dem Akzent und wird einfarbig.
        (symbol role)
        (put role PRESSED STYLE-TEXT skr skg skb 1)
        (if (. palette :toggle)
            (put role SELECTED STYLE-TEXT ar ag ab 1)
            (solid role SELECTED)))
      :symbol-on-accent
      (do
        ;; Symbol auf dem starken Akzent (Standardknopf, laufendes Spiel): in jedem Zustand einfarbig in der Schrift
        ;; auf dem Akzent; gesperrt mit halber Deckkraft.
        (put role NORMAL STYLE-FILL 0 0 0 0)
        (solid role NORMAL)
        (put role DISABLED STYLE-TEXT atr atg atb 0.5))
      (where (or :symbol-go :symbol-stop))
      (do
        ;; Symbole von Spielen und Stoppen mit Farbsignal wie in Unreal (grünes Dreieck, rotes
        ;; Quadrat) und Godot/Unity (laufendes Spiel erkennbar): Ruhe und Hover in der Bedeutungsfarbe Erfolg bzw.
        ;; Fehler, gesperrt wie jedes Symbol die gedämpfte Tinte mit 40 % (kein buntes Grau).
        (symbol role)
        (let [(r g b) (linear (or (. palette (if (= name :symbol-go) :success :error))
                                  (if (= name :symbol-go) 0x33d17a 0xe01b24)))]
          (put role NORMAL STYLE-TEXT r g b 1)
          (put role HOVER STYLE-TEXT r g b 1)
          (put role FOCUSED STYLE-TEXT r g b 1)
          (put role PRESSED STYLE-TEXT r g b 1)))
      (where (or :symbol-kind-error :symbol-kind-warning :symbol-kind-message))
      (do
        ;; Symbole der Umschalter je Art in der Konsole, in der Bedeutungsfarbe (Fehler, Warnung)
        ;; bzw. der Textfarbe (Meldung), wie Godot, Unity und Unreal sie färben. Eingeschaltet (gewählt, gedrückt)
        ;; voll, ausgeschaltet mit 45 % Deckkraft (überfahren 75 %): Die Fläche des Knopfs zeigt den Zustand, das
        ;; blasse Symbol bestätigt ihn. Gesperrt wie jedes Symbol.
        (symbol role)
        (let [(r g b) (case name
                        :symbol-kind-error (linear (or (. palette :error) 0xe01b24))
                        :symbol-kind-warning (linear (or (. palette :warning) 0xe5a50a))
                        _ (values tr2 tg2 tb2))]
          (put role NORMAL STYLE-TEXT r g b 0.45)
          (put role FOCUSED STYLE-TEXT r g b 0.45)
          (put role HOVER STYLE-TEXT r g b 0.75)
          (put role PRESSED STYLE-TEXT r g b 1)
          (put role SELECTED STYLE-TEXT r g b 1)))
      (where (or :badge-error :badge-warning))
      (do
        ;; Punkt am Reiter „Konsole“ (ungesehene Fehler bzw. Warnungen), ein runder Kasten in der
        ;; Bedeutungsfarbe ohne Rand; die Rundung (halbe Kante des 6-dp-Punkts) macht ihn zum Kreis.
        (let [(r g b) (linear (or (. palette (if (= name :badge-error) :error :warning))
                                  (if (= name :badge-error) 0xe01b24 0xe5a50a)))]
          (put role NORMAL STYLE-FILL r g b 1)
          (put role NORMAL STYLE-RADIUS 3 3 3 3)))
      (where (or :scroll-mark-match :scroll-mark-error))
      (do
        ;; Marken im Rollbalken des Skripteditors (Suchtreffer, Fehlerzeile; ui_widgets_code_marks): Striche in der
        ;; Warn- bzw. Fehlerfarbe wie VS Code im Lineal am Rand (Treffer orange, Fehler rot). Die Fläche :match der
        ;; Codefarben ist auf der Bahn zu blass (hell 0xfeffbf auf der Grauleiter).
        (let [(r g b) (linear (or (. palette (if (= name :scroll-mark-error) :error :warning))
                                  (if (= name :scroll-mark-error) 0xe01b24 0xe5a50a)))]
          (each [_ state (ipairs [NORMAL HOVER PRESSED FOCUSED SELECTED DISABLED])]
            (put role state STYLE-FILL r g b 1))))
      :search-hit
      (do
        ;; Fläche hinter einem Treffer in der Liste „In Dateien suchen“, dieselbe Farbe wie der
        ;; Suchtreffer im Skripteditor (:match der Codefarben, je Akzent); ohne sie (Adwaita) dessen Vorgabe. Auch auf
        ;; einer gewählten Zeile bleibt sie stehen; der Text darüber trägt die Rolle der Zeile.
        (let [(r g b) (linear (or (. palette :accent-match) (if (> pr 0.5) 0xfeffbf 0x5c5320)))]
          (each [_ state (ipairs [NORMAL HOVER PRESSED FOCUSED SELECTED DISABLED])]
            (put role state STYLE-FILL r g b 1))
          (put role NORMAL STYLE-RADIUS 2 2 2 2)))
      :crumb
      (do
        ;; Brotkrume des Projektbrowsers: ein flacher Pfadtext, kein Knopf. Ruhend ohne Fläche und in gedämpfter
        ;; Schrift, überfahren eine dezente Fläche der Leiste, das letzte Glied (SELECTED) in der vollen Textfarbe
        ;; ohne Fläche. So liest sich der Pfad nicht als Reiter.
        (put role NORMAL STYLE-FILL 0 0 0 0)
        (put role NORMAL STYLE-TEXT dr dg db 1)
        (put role NORMAL STYLE-PADDING (. SKIN.button-padding 2) (. SKIN.button-padding 1)
             (. SKIN.button-padding 2) (. SKIN.button-padding 1))
        (put role NORMAL STYLE-RADIUS SKIN.button-radius SKIN.button-radius SKIN.button-radius SKIN.button-radius)
        (let [(r g b) (tone palette (. palette :panel) 0.06 (if (> pr 0.5) :shade :tint) 1)]
          (put role HOVER STYLE-FILL r g b 1))
        (let [(r g b) (tone palette (. palette :panel) 0.10 (if (> pr 0.5) :shade :tint) 2)]
          (put role PRESSED STYLE-FILL r g b 1))
        (focus-ring role palette)
        (put role DISABLED STYLE-TEXT dr dg db (faded palette))
        (disabled-fill role palette 0 0 0 0)
        (put role SELECTED STYLE-FILL 0 0 0 0)
        (put role SELECTED STYLE-TEXT wr2 wg2 wb2 1)))
    role))

;; Rollen in fester Folge, damit die Nummern in jedem Lauf dieselben sind. Eine neue Rolle kommt **hinten** an die
;; Folge; `:tile` legt `use` erst nach den Widget-Rollen an, damit auch deren Nummern bleiben.
(local roles [:window :headerbar :toolbar :panel :view :card :button :button-primary :entry :heading :body :dim
              :selected-row :separator :symbol :menu-title :symbol-on-fill :panel-view :panel-entry :symbol-on-toggle
              ;; Flacher Pfadtext der Brotkrume; hinten angehängt, damit sich keine Rollennummer davor verschiebt.
              :crumb])

(fn pixel-size [dp scale]
  (math.max 8 (math.floor (+ 0.5 (* dp scale)))))

;; Palette des Stils für Zellraster: die Plätze kommen aus den Codefarben des Themas. Die Zeichenliste mischt linear.
;; Reihenfolge und Bedeutung: CODE-ORDER/CODE-SLOTS oben.
(fn palette-use [code]
  (each [index role (ipairs CODE-ORDER)]
    (let [hex (. code role)
          (r g b) (linear hex)]
      (engine.set-cell-palette (- index 1) r g b 1))))

(fn cell-index [role]
  "Palettenplatz einer Coderolle (`:name`, `:comment`, `:string`, `:number`, `:keyword`, `:special`, `:macro`,
  `:constant`, `:call`, `:bracket`, `:error`, `:selection`, `:match`, `:line`, `:gutter`, `:gutter-current`,
  `:caret`, `:warning`). `:plain` und unbekannte Rollen tragen die Farbe der Namen."
  (or (. CODE-SLOTS role) (. CODE-SLOTS :name)))

;; Rundung der Ecken: die Vorgabe ist fein (3/4 dp aus SKIN), `:corners :round` setzt die rundere Abstufung. SKIN ist
;; die einzige Quelle der Radien; der Aufruf von `use` setzt sie jedes Mal neu.
(fn apply-corners [round]
  (set SKIN.button-radius (if round 4 3))
  (set SKIN.card-radius (if round 6 4))
  (set SKIN.window-radius (if round 6 4))
  (set SKIN.menu-radius (if round 6 nil))
  (set SKIN.row-radius (if round 3 nil))
  (tset SKIN.metrics :radius (if round 4 3))
  (tset SKIN.metrics :radius-large (if round 6 4))
  round)

;; Zustände und Eigenschaften eines Themas der Anwendung (`:roles` an `use`): Namen der Zustände wie im
;; Stilvorrat, Eigenschaften als Schlüssel. Farben sind sRGB-Hexzahlen (`0xd3a150`), mit Deckkraft `[0xd3a150 0.5]`,
;; oder linear als `{:linear [r g b a]}`; Anteile und Maße sind Zahlen in dp, Listen tragen die Zahlen der Eigenschaft.
(local STATE-NAMES {:normal NORMAL :hover HOVER :pressed PRESSED :focused FOCUSED :disabled DISABLED :selected SELECTED})

(fn color-of [value what]
  (case (type value)
    :number (linear value)
    :table (if value.linear
               (values (. value.linear 1) (. value.linear 2) (. value.linear 3) (or (. value.linear 4) 1))
               (let [(r g b) (linear (. value 1))]
                 (values r g b (or (. value 2) 1))))
    _ (error (.. "ui_theme: " what " braucht eine Farbe (Hexzahl, [Hexzahl Deckkraft] oder {:linear [r g b a]})"))))

(fn numbers-of [value count what]
  (if (= (type value) :number)
      (values value value value value)
      (do
        (assert (and (= (type value) :table) (<= (length value) count)) (.. "ui_theme: " what " braucht eine Zahl oder eine Liste"))
        (values (or (. value 1) 0) (or (. value 2) 0) (or (. value 3) 0) (or (. value 4) 0)))))

(fn put-property [role state key value]
  (let [what (.. "roles/" (tostring key))]
    (case key
      :fill (let [(r g b a) (color-of value what)] (put role state STYLE-FILL r g b a))
      :text (let [(r g b a) (color-of value what)] (put role state STYLE-TEXT r g b a))
      :border (let [(r g b a) (color-of value what)] (put role state STYLE-BORDER r g b a))
      :border-width (put role state STYLE-BORDER-WIDTH value)
      :radius (let [(a b c d) (numbers-of value 4 what)] (put role state STYLE-RADIUS a b c d))
      :padding (let [(a b c d) (numbers-of value 4 what)] (put role state STYLE-PADDING a b c d))
      :size (put role state STYLE-SIZE value)
      :font (put role state STYLE-FONT value)
      :shadow (let [(a b c d) (numbers-of value 4 what)] (put role state STYLE-SHADOW a b c d))
      :shadow-color (let [(r g b a) (color-of value what)] (put role state STYLE-SHADOW-COLOR r g b a))
      :edge (let [(a b c) (numbers-of value 3 what)] (put role state STYLE-EDGE a b (if (= c 0) (metrics.get :edge-width) c) 0))
      :gradient (let [(a b c) (numbers-of value 3 what)] (put role state STYLE-GRADIENT a b c 0))
      :bevel (let [(a b c) (numbers-of value 3 what)] (put role state STYLE-BEVEL a b (if (= c 0) (metrics.get :edge-width) c) 0))
      :corners (let [(a b) (numbers-of value 2 what)] (put role state STYLE-CORNERS a b 0 0))
      :corner-color (let [(r g b a) (color-of value what)] (put role state STYLE-CORNER-COLOR r g b a))
      :line (put role state STYLE-LINE value 0 0 0)
      ;; Effekte des Texts (nur bei einer SDF-Schrift). :text-outline nimmt [Breite Farbe] oder nur die
      ;; Breite, :text-glow [Reichweite Farbe] oder nur die Reichweite, :text-shadow [dx dy Weichheit Farbe]; die
      ;; Farben sind wie überall Hexzahlen, [Hexzahl Deckkraft] oder {:linear [r g b a]}.
      :text-weight (put role state STYLE-TEXT-WEIGHT value 0 0 0)
      :text-outline (do (put role state STYLE-TEXT-OUTLINE (if (= (type value) :table) (. value 1) value) 0 0 0)
                        (when (and (= (type value) :table) (. value 2))
                          (let [(r g b a) (color-of (. value 2) what)]
                            (put role state STYLE-TEXT-OUTLINE-COLOR r g b a))))
      :text-outline-color (let [(r g b a) (color-of value what)]
                            (put role state STYLE-TEXT-OUTLINE-COLOR r g b a))
      :text-shadow (do (assert (= (type value) :table) (.. "ui_theme: " what " braucht [dx dy Weichheit Farbe]"))
                       (put role state STYLE-TEXT-SHADOW (. value 1) (. value 2) (or (. value 3) 0) 0)
                       (when (. value 4)
                         (let [(r g b a) (color-of (. value 4) what)]
                           (put role state STYLE-TEXT-SHADOW-COLOR r g b a))))
      :text-shadow-color (let [(r g b a) (color-of value what)]
                           (put role state STYLE-TEXT-SHADOW-COLOR r g b a))
      :text-glow (do (put role state STYLE-TEXT-GLOW (if (= (type value) :table) (. value 1) value) 0 0 0)
                     (when (and (= (type value) :table) (. value 2))
                       (let [(r g b a) (color-of (. value 2) what)]
                         (put role state STYLE-TEXT-GLOW-COLOR r g b a))))
      :text-glow-color (let [(r g b a) (color-of value what)]
                         (put role state STYLE-TEXT-GLOW-COLOR r g b a))
      :symbol-stages (let [[mid low solid] value]
                       (put role state STYLE-SYMBOL-STAGES mid low (if solid 1 0) 0))
      _ (error (.. "ui_theme: unbekannte Eigenschaft in roles: " (tostring key))))))

(fn apply-roles [spec]
  "Setzt die Werte der Anwendung je Rolle und Zustand (`:roles` an `use`). Jede Angabe schreibt genau einen Wert
  (Rolle, Zustand, Eigenschaft); die Folge der Tabellen ist deshalb ohne Bedeutung. Eine Rolle, die es noch nicht gibt,
  legt der Aufruf an."
  (each [name states (pairs spec)]
    (let [role (role-of name)]
      (each [state-name properties (pairs states)]
        (let [state (. STATE-NAMES state-name)]
          (assert state (.. "ui_theme: unbekannter Zustand in roles: " (tostring state-name)))
          (each [key value (pairs properties)]
            (put-property role state key value)))))))

(fn merged [base overrides]
  "Eine neue Tabelle aus base und den Einträgen von overrides."
  (let [copy {}]
    (each [k v (pairs base)] (tset copy k v))
    (when overrides (each [k v (pairs overrides)] (tset copy k v)))
    copy))

(fn code-table [legacy base-name mode tone accent given]
  "Codefarben eines Themas: die des Basisthemas (Adwaita-Fassung, sonst Grauleiter) mit den Einträgen von given (`:code`
  an `use`). Setzt given :number, aber kein :warning, nimmt die Warnung den Ton dieser Zahl; sonst bliebe die
  Warnfarbe des Themas neben einer fremden Zahlfarbe stehen."
  (let [code (merged (if legacy (. code-colors base-name) (grau-code mode tone accent (. code-colors base-name))) given)]
    (when (and given given.number (= nil given.warning))
      (tset code :warning given.number))
    code))

(fn use [name options]
  "Lädt das Thema in den Stilvorrat: Maße, Rollen und Schriften. `name` ist :dark (Vorgabe) oder :light, das
  Grauleiter-Thema, oder :adwaita-dark/:adwaita-light, die Palette von libadwaita (ohne Tone und Akzent). options:
    :tone  Grauton des Grauleiter-Themas, :warm (Vorgabe) oder :neutral
    :accent  Akzent, :bernstein, :schiefer, :petrol oder :graphit; ohne Angabe die Vorgabe des Themas (Bernstein, dunkel
             und hell Bernstein). Ein Aufruf mit neuem Akzent färbt die Oberfläche sofort um.
    :scale  Skalierung statt der jetzigen (engine.ui-scale), etwa 1 oder 2 für Prüfungen
    :sans :mono  Pfade der Schriften (Vorgabe assets/fonts/AdwaitaSans-Regular.ttf und AdwaitaMono-Regular.ttf)
    :darken  Stem-Darkening der kleinen Schriften (Vorgabe an, `false` schaltet ab; Stärke nach der
             Helligkeit der Textfarbe, dunkle Tinte voll, helle ein Drittel)
    :darken-strength  Dosis des Darkenings für helle Tinte, 0 bis 1 (Vorgabe aus :darken-strength der Maße, 0,25;
             dunkle Tinte bleibt voll; Titel und Code nehmen 0,8 davon). 1 ist ein Drittel, 0,5 die Hälfte, 0,25 ein
             Viertel davon
    :corners  Rundung der Ecken: :small (Vorgabe: Felder und Knöpfe 3 dp, Fenster und Karten 4) oder :round (Felder, Knöpfe
             und Reiter 4 dp, Fenster, Menüs und Popups 6, Zeilen in Listen und Bäumen 3). Ein erneuter Aufruf wirkt sofort.
    :metrics  Maße, die nach den Vorgaben des Themas gesetzt werden (etwa `{:font-body 14 :icon-size 20}`);
             ein unbekannter Name ist ein Fehler.
    :linear  Deckung im linearen Licht (Vorgabe aus, `true` schaltet ein)
    :heading-weight  Gewicht der Überschriften (Rolle :heading) als Instanz der variablen Schrift, etwa 700 für
             fett (Adwaita Sans 100 bis 900); ohne Angabe die Vorgabeinstanz (400).
    :bold-weight  lädt dazu fette Schriften als `:bold` (Größe des Textes) und `:heading-bold` (Größe der
             Überschriften) in diesem Gewicht, etwa 700 für Titel von Karten; ohne Angabe fehlen beide.
    :display  legt die Rolle :display als große Überschrift in einer SDF-Schrift an (das Vorgabethema tut
             es nicht): `{:size 48}` mit Zeilenhöhe in dp (Vorgabe die Überschriftsgröße), `:font` (Vorgabe die Sans
             des Themas), `:atlas` und `:range` wie engine.font-sdf, dazu `:weight`, `:outline [breite farbe]`,
             `:shadow [dx dy weichheit farbe]` und `:glow [reichweite farbe]` wie in :roles.
  Das Thema einer Anwendung als Ganzes: Alles steht in diesem einen Aufruf und hängt von keinem anderen ab.
    :palette  Farben (sRGB-Hexzahlen) nach den Vorgaben des Themas, mit den Schlüsseln der Paletten (`:window :view :panel
              :panel-view :headerbar :toolbar :statusbar :card :popover :button :entry :border :accent :accent-text
              :accent-soft :accent-mark :dim :window-text …`, siehe `grau-palette` und `palettes`); die Rollen werden
              daraus gebaut, Hover und gedrückt als Nachbarstufe oder Mischung der neuen Farbe.
    :code  Codefarben des Skripteditors nach den Vorgaben (Schlüssel wie `code-colors`).
    :skin  Formwerte nach den Vorgaben (`SKIN`: `:button-radius :card-radius :window-radius :menu-radius :row-radius
           :padding :button-padding :field-padding :row-padding :gap :switch-radius`); `SKIN` wird bei jedem Aufruf aus
           seinen Vorgaben neu aufgebaut.
    :roles  Werte je Rolle, Zustand und Eigenschaft zuletzt, also vor allen anderen Angaben des Themas:
            {:button {:normal {:fill 0x3a3a3e :border 0x1c1916 :radius 3 :gradient [0.06 -0.03 16]}
                      :hover {:fill 0x4a4a4e} :pressed {:fill 0x2a2a2e :bevel [-0.05 0.05 1]}}
             :entry {:focused {:corners [9 2] :corner-color 0xd3a150}}}
            Zustände :normal :hover :pressed :focused :disabled :selected. Eigenschaften: :fill :text :border (Hexzahl,
            [Hexzahl Deckkraft] oder {:linear [r g b a]}), :border-width, :radius und :padding (Zahl oder vier Zahlen),
            :size, :font, :shadow [dx dy Weichheit Ausdehnung], :shadow-color, :edge [oben unten Breite], :gradient [oben
            unten Zeilen], :bevel [links rechts Breite], :corners [Länge Stärke], :corner-color, :line (Breite des
            Teilers), :text-weight, :text-outline [Breite Farbe], :text-shadow [dx dy Weichheit Farbe] und :text-glow
            [Reichweite Farbe] (nur bei einer SDF-Schrift), :symbol-stages [Stufe-70 Stufe-40 einfarbig?].
            Unbekannte Zustände und Eigenschaften sind Fehler;
            eine Rolle, die es nicht gibt, wird angelegt.
  Liefert Tabelle der geladenen Schriften {:body :heading :mono :section}, mit :bold-weight dazu :bold und :heading-bold,
  mit :display dazu :display."
  (let [legacy (or (= name :adwaita-dark) (= name :adwaita-light))
        mode (if (or (= name :light) (= name :adwaita-light)) :light :dark)
        base-name (if (= mode :light) :adwaita-light :adwaita-dark)
        tone (pick (and options options.tone) TONE-NAMES :warm)
        accent (pick (and options options.accent) ACCENT-NAMES (. DEFAULT-ACCENT mode))
        _ (assert (or (= name nil) (= name :dark) (= name :light) legacy)
                  (.. "ui_theme: unbekanntes Thema " (tostring name)))
        round (and (not legacy) options (= options.corners :round))
        _s (reset-skin)
        _r (apply-corners round)
        _l (set legacy-loaded legacy)
        _st (set standard-loaded (and (not legacy) (not (and options options.skin))))
        palette (merged (if legacy (. palettes base-name) (grau-palette mode tone accent (. palettes base-name)))
                        (and options options.palette))
        code (code-table legacy base-name mode tone accent (and options options.code))]
    ;; Symbole: eine Datei je Symbol für jedes Thema; das Thema setzt die Stufen 70 %/40 % der Datei (hell stärker,
    ;; weil der Rasterer linear mischt). Bereits gesetzte Symbole nehmen sie sofort.
    ;; Schattenton: hell zwei Faktoren dazu (Schatten dunkeln ab), dunkel keine (Schatten wie Nebenteil).
    (let [[mid low shade-mid shade-low] (or (. palette :symbol-stages) [0.7 0.4])]
      (engine.set-symbol-stages mid low shade-mid shade-low))
    ;; Die Maße des Themas sind Daten (ui_metrics): erst setzen, dann Rollen und Schriften daraus bauen.
    ;; Die Adwaita-Themen haben eigene Innenabstände und Maße (`LEGACY-SKIN`, `ui_metrics.legacy`).
    (let [skin (if legacy LEGACY-SKIN NEW-SKIN)]
      (set SKIN.padding skin.padding)
      (set SKIN.button-padding skin.button-padding)
      (set SKIN.field-padding skin.field-padding)
      (set SKIN.row-padding skin.row-padding))
    ;; Formwerte der Anwendung nach den Vorgaben des Themas.
    (when (and options options.skin)
      (each [k v (pairs options.skin)] (tset SKIN k v)))
    (metrics.load (if legacy LEGACY-METRICS SKIN.metrics))
    ;; Eigene Maße des Aufrufers (Schriftgröße, Symbolgröße) gelten nach den Vorgaben; sie bestimmen auch die
    ;; geladenen Schriftseiten, deshalb steht das Laden hier und nicht nach dem Bau der Rollen.
    (when (and options options.metrics) (metrics.load options.metrics))
    (let [scale (or (and options options.scale) (engine.ui-scale))
          ;; Vorgabe an, aber dosiert (dunkle Tinte voll, helle nur etwa ein Viertel, Titel und Code etwas weniger).
          ;; `:darken false` schaltet ab.
          use-darken (not (and options (= options.darken false)))
          dose (math.min 1 (math.max 0 (or (and options options.darken-strength)
                                          (metrics.get :darken-strength))))
          ;; Titel und Code wirken schon durch ihre Größe kräftiger; ihre helle Tinte bekommt weniger Zusatz.
          light-dose (* 0.8 dose)
          ;; Deckung im linearen Licht ist aus: Sie höbe auch den hellen Text an, den das Darkening ohnehin schwächer
          ;; trifft, und machte 10-dp-Text im dunklen Thema zu schwer. `:linear true` schaltet sie ein.
          use-linear (and options (= options.linear true))
          ;; Mono ist Adwaita Mono in der Größenstufe des Textes, mit Stem-Darkening wie der übrige Text.
          sans-path (or (and options options.sans) "assets/fonts/AdwaitaSans-Regular.ttf")
          mono-path (or (and options options.mono) "assets/fonts/AdwaitaMono-Regular.ttf")
          mono-size (pixel-size (metrics.get :font-mono) scale)
          body (engine.font-size sans-path (pixel-size (metrics.get :font-body) scale) use-darken
                                use-linear (and use-darken dose))
          heading-weight (and options options.heading-weight)
          bold-weight (and options options.bold-weight)
          ;; Fette Schnitte als Instanz der variablen Schrift, nur auf ausdrückliche Wahl.
          weighted (fn [size weight the-dose]
                     (engine.font-size sans-path (pixel-size size scale)
                                       {:darken use-darken :linear use-linear
                                        :dose (and use-darken the-dose) :weight weight}))
          heading (if heading-weight
                      (weighted (metrics.get :font-heading) heading-weight light-dose)
                      (engine.font-size sans-path (pixel-size (metrics.get :font-heading) scale) use-darken
                                        use-linear (and use-darken light-dose)))
          mono (engine.font-size mono-path mono-size use-darken use-linear (and use-darken light-dose))
          fonts {:body body :heading heading :mono mono
                 :bold (and bold-weight (weighted (metrics.get :font-body) bold-weight dose))
                 :heading-bold (and bold-weight (weighted (metrics.get :font-heading) bold-weight light-dose))}]
      ;; Stufe „Abschnitt“ (`ui_metrics.FONT-STAGES`) für die Köpfe der Abschnitte, nach den übrigen Schriften geladen
      ;; (deren Reihenfolge bleibt fest). In Titelgröße ist sie die Titelschrift (Adwaita-Themen), in Textgröße ohne
      ;; Gewicht die Textschrift (keine neue Seite), sonst im Gewicht der Titel. Nennt der Aufrufer :font-body ohne
      ;; :font-section (eigene Schriftmaße einer Anwendung), ist der Abschnitt die Textschrift in Textgröße: keine
      ;; eigene Größe, nichts zusätzlich geladen.
      (let [given (and options options.metrics)
            plain (and given (not= nil given.font-body) (= nil given.font-section))
            _ (when plain (metrics.set :font-section (metrics.get :font-body)))
            section-size (metrics.get :font-section)]
        (tset fonts :section
              (if plain body
                  (= section-size (metrics.get :font-heading)) heading
                  heading-weight (weighted section-size heading-weight light-dose)
                  (= section-size (metrics.get :font-body)) body
                  (engine.font-size sans-path (pixel-size section-size scale) use-darken use-linear
                                    (and use-darken light-dose)))))
      ;; Wie die Schrift des Textes geladen wurde, damit ein Widget die kursive Schnittvariante in derselben Größe und
      ;; mit denselben Einstellungen nachladen kann (ui_widgets_form.italic-font). Nur ein Merkzettel.
      (set engine.state.ui-font-params {:size (pixel-size (metrics.get :font-body) scale)
                                         :darken use-darken :linear use-linear :dose (and use-darken dose)
                                         :sans sans-path :italic (string.gsub sans-path "Regular" "Italic")})
      (each [_ role-name (ipairs roles)]
        (define role-name palette))
      (palette-use code)
      ;; Grauleiter: Overlays der Entwicklung (Pause, Konsole, Inspektor, Merkzettel; dev_bootstrap.lua) in den Farben
      ;; des Themas statt des festen Blaus. Mit den Adwaita-Themen bleibt `engine_dev_theme` nil.
      (if legacy
          (tset _G :engine_dev_theme nil)
          (let [(pr pg pb) (linear (. palette :popover))
                (cr cg cb) (linear (. palette :view))
                (tr tg tb) (linear (. palette :window-text))]
            (tset _G :engine_dev_theme {:panel [pr pg pb 0.94] :console [cr cg cb 0.95] :text [tr tg tb 1]})))
      ;; Die Rollen der Widgets additiv am Ende der festen Folge, samt Schatten und Markenfarben. Ohne Widgets trägt
      ;; kein Element diese Rollen.
      (set loaded-disabled-alpha (faded palette))
      (set loaded-disabled-alpha-raised (if standard-loaded (faded-raised palette) (faded palette)))
      (widgets-theme.install palette {:linear linear :put put :skin SKIN :role role-of :font body
                                      :standard standard-loaded
                                      ;; Griff des Schalters (und des Reglers) erhaben wie der Standardknopf; „an“
                                      ;; bleibt die Ruhe, gezogen der Akzent.
                                      :raised-thumb (fn [role]
                                                      (let [(r g b) (linear (or (. palette :accent-mark)
                                                                                (. palette :accent)))]
                                                        (raised-surface role palette (button-fills palette)
                                                                        (. palette :card-text)
                                                                        {:selected false :pressed-fill [r g b]})))})
      ;; Die Rolle :tile der Rasterkachel kommt **nach** der festen Folge oben und nach den Widget-Rollen. Vorher
      ;; angelegt nähme sie die Nummer von :button-flat, und alle Widget-Rollen rückten um eins.
      (define :tile palette)
      ;; Gestaltungssystem: Rollen der Zustandssprache (:choice, :tab-mark) nach :tile, aus demselben Grund.
      (widgets-theme.install-states palette {:linear linear :put put :skin SKIN :role role-of :font body
                                             :standard standard-loaded})
      ;; Gestaltungssystem: Symbol auf dem starken Akzent, hinten an der Folge (keine Rollennummer davor rückt).
      (define :symbol-on-accent palette)
      ;; Farbsignal für Spielen und Stoppen, ebenfalls hinten an der Folge.
      (define :symbol-go palette)
      (define :symbol-stop palette)
      ;; Segmentknopf (Kacheln/Liste, Bühne/Szene, Schrittknöpfe der Zahlenfelder), erhaben wie der Standardknopf;
      ;; hinten an der Folge, damit keine Rollennummer davor rückt.
      (define :segment palette)
      ;; Grund eines Vektorwerts unter dem Zeiger (Hinweis „ziehbar“), hinten an der Folge.
      (widgets-theme.install-vector-hover palette {:linear linear :put put :role role-of})
      ;; Text der Abschnittsköpfe (Stufe „Abschnitt“), hinten an der Folge.
      (let [role (define :section-title palette)]
        (when fonts.section
          (put role NORMAL STYLE-FONT fonts.section)
          (put role NORMAL STYLE-SIZE (metrics.get :font-section))))
      ;; Zahlenfelder wie Godot: Pfeiltinte unter dem Zeiger, Spur und Füllstand der Leiste, hinten an der Folge.
      (widgets-theme.install-number-roles palette {:linear linear :put put :role role-of})
      ;; Symbole der Arten in der Konsole und Punkt am Reiter, hinten an der Folge.
      (each [_ name (ipairs [:symbol-kind-error :symbol-kind-warning :symbol-kind-message :badge-error :badge-warning])]
        (define name palette))
      ;; Fläche der Suchtreffer in „In Dateien suchen“, hinten an der Folge.
      (define :search-hit palette)
      ;; Marken im Rollbalken des Skripteditors, hinten an der Folge (bestehende Rollen behalten ihre Nummern).
      (define :scroll-mark-match palette)
      (define :scroll-mark-error palette)
      (let [body-role (role-of :body) dim-role (role-of :dim) button-role (role-of :button)
            primary-role (role-of :button-primary) entry-role (role-of :entry) heading-role (role-of :heading)
            row-role (role-of :selected-row) tooltip-role (role-of :tooltip)
            title-role (role-of :menu-title) tile-role (role-of :tile)]
        (when body
          (put body-role NORMAL STYLE-FONT body)
          (put body-role NORMAL STYLE-SIZE (metrics.get :font-body))
          (put dim-role NORMAL STYLE-FONT body)
          (put dim-role NORMAL STYLE-SIZE (metrics.get :font-body))
          (put button-role NORMAL STYLE-FONT body)
          ;; Eine Beschriftung mit der Rolle :button (Text eines Knopfs) ist so hoch wie der Text.
          (put button-role NORMAL STYLE-SIZE (metrics.get :font-body))
          (let [segment-role (role-of :segment)]
            (put segment-role NORMAL STYLE-FONT body)
            (put segment-role NORMAL STYLE-SIZE (metrics.get :font-body)))
          (put primary-role NORMAL STYLE-FONT body)
          ;; Der Standardknopf des Dialogs trägt Text in derselben Höhe wie der gewöhnliche Knopf.
          (put primary-role NORMAL STYLE-SIZE (metrics.get :font-body))
          (put row-role NORMAL STYLE-FONT body)
          (put row-role NORMAL STYLE-SIZE (metrics.get :font-body))
          ;; Titel der Menüleiste in derselben Schrift und Höhe wie die Knöpfe.
          (put title-role NORMAL STYLE-FONT body)
          (put title-role NORMAL STYLE-SIZE (metrics.get :font-body))
          ;; Die Kachel eines Rasters trägt ihre Beschriftung selbst (Rolle :tile), damit eine
          ;; gewählte Kachel wie eine gewählte Listenzeile auch die Textfarbe der Auswahl bekommt.
          (put tile-role NORMAL STYLE-FONT body)
          (put tile-role NORMAL STYLE-SIZE (metrics.get :font-body))
          ;; Text im Hinweis (Rolle :tooltip) in derselben Schrift; die Farbe der Rolle ist hell auf dunkel.
          (put tooltip-role NORMAL STYLE-FONT body)
          (put tooltip-role NORMAL STYLE-SIZE (metrics.get :font-body)))
        ;; Die Feldrolle :entry trägt die Textschrift des Themas, nicht die Mono-Schrift. Ein Feld ohne eigene :font
        ;; nimmt damit die Schrift, in der auch Beschriftungen stehen; die „…“ der Beschriftungen erscheint darin.
        ;; Code-Felder (Konsole,
        ;; Skripteditor, Zellraster) geben `fonts.mono` ausdrücklich an und bleiben mono.
        (when (or body mono) (put entry-role NORMAL STYLE-FONT (or body mono)))
        (when heading
          (put heading-role NORMAL STYLE-FONT heading)
          (put heading-role NORMAL STYLE-SIZE (metrics.get :font-heading))))
      ;; Rolle :display als Wahl: eine große Überschrift in einer SDF-Schrift (engine.font-sdf). Das
      ;; Vorgabethema legt sie nicht an; erst dieser Eintrag tut es. Angaben: :size (Zeilenhöhe in dp, Vorgabe die
      ;; Überschriftsgröße), :font (Pfad, Vorgabe die Sans des Themas), :atlas und :range (wie font-sdf), dazu
      ;; :weight, :outline, :shadow und :glow wie in :roles. Liefert die Schriftnummer als fonts.display.
      (when (and options options.display)
        (let [spec options.display
              display-font (engine.font-sdf (or spec.font sans-path) (or spec.atlas 64) (or spec.range 6))]
          (when display-font
            (let [role (role-of :display)
                  (tr tg tb) (linear (. palette :window-text))]
              (put role NORMAL STYLE-FONT display-font)
              (put role NORMAL STYLE-SIZE (or spec.size (metrics.get :font-heading)))
              (put role NORMAL STYLE-TEXT tr tg tb 1)
              (when spec.weight (put-property role NORMAL :text-weight spec.weight))
              (when spec.outline (put-property role NORMAL :text-outline spec.outline))
              (when spec.shadow (put-property role NORMAL :text-shadow spec.shadow))
              (when spec.glow (put-property role NORMAL :text-glow spec.glow))
              (tset fonts :display display-font)))))
      ;; Werte je Rolle und Zustand der Anwendung zuletzt; sie schlagen alles, was das Thema selbst gesetzt hat.
      (when (and options options.roles) (apply-roles options.roles))
      (set loaded-fonts fonts)
      (set loaded-name (or name :dark))
      fonts)))

{: use : pixel-size : SKIN : LEGACY-METRICS : linear : cell-index : code-colors : code-table : GRAU : ACCENTS : ACCENT-NAMES : TONE-NAMES : SIGNALS
 : DEFAULT-ACCENT : accent-of
 ;; Mitschrift der Stilwerte (der Editor liest sie); sie ändert kein Bild.
 : value-of : name-of : names
 ;; Zustandssprache und Raster; `role-of` und `put` für Gegenproben.
 : STATES : on-grid? :legacy? (fn [] legacy-loaded) :standard? (fn [] standard-loaded) : role-of : put
 :loaded-fonts (fn [] loaded-fonts) :loaded-name (fn [] loaded-name)
 :disabled-alpha (fn [role]
                   "Deckkraft „gesperrt“ für die Rolle (Name) im zuletzt geladenen Thema."
                   (if (and role (. RAISED-ROLES (tostring role))) loaded-disabled-alpha-raised loaded-disabled-alpha))}
