;; Reiner Katalog der Widgetarten für `.ui`-Dateien. Ein Eintrag ist ein Schema aus ui_widgets_schema
;; (Teile, Eigenschaften, Anfangszustand) und trägt dazu Angaben für den Textleser:
;;
;;   :ui {:children :content}  Teil, der eingerückte Zeilen aufnimmt (fehlt: das Widget nimmt keine Kinder)
;;
;; Die Grundelemente (label, icon, separator, progress, push-button, check, radio, switch, hint, window, dialog) sind
;; vollständige Schemata; die übrigen Arten des Katalogs beschreiben ihren **Rahmen**: Wurzel, Rollen und benannte Teile
;; wie in ihrem Modul, aber ohne datengetriebene Zeilen, Einträge und Knöpfe. Inhalt setzt das Skript oder eingerückte
;; Zeilen im Anker; die Zeile ist lesbar, sie ist keine zweite Datenhaltung. Reine Daten ohne Engine; der Plan steht in
;; ui_widgets_schema.fnl.
;;
;; Die Namen sind die der Module, wo es sie gibt (push-button, text-field, number, ...). Der Rollbereich heißt
;; `scroll-area`, weil `scroll` schon eine Elementart der `.ui`-Datei ist; das Etikett heißt `label`, weil `text` eine
;; Elementart ist.
(local types {})

(fn add [name spec]
  (tset types name spec))

;;; Grundelemente

(add :label
     {:parts [[:root {:element :free :props {:layout :stack}}]
              [:text {:element :text :parent :root :role :body
                      :props {:align-y :center :wrap false} :bind :text}]]
      :props {:text {:type :string :default ""}}})

(add :icon
     {:parts [[:root {:element :box :role :symbol :props {:pointer {:hit true}}
                      :props-from [["symbol" "symbol"]]}]]
      :props {:symbol {:type :string :default ""}}})

(add :separator
     {:parts [[:root {:element :box :role :separator :props {:pointer {:ignore true}}}]]})

(add :progress
     {:parts [[:root {:element :free :props {} :props-ui {:layout :stack}}]
              [:track {:element :box :parent :root :role :slider-track}]
              [:fill {:element :box :parent :root :role :progress}]
              ;; Der Text steht im Stapel senkrecht mittig; im freien Rechteck begänne seine Zeile am oberen Rand.
              [:label-area {:element :free :parent :root :props {:layout :stack}}]
              [:label {:element :text :parent :label-area :role :body
                       :props {:align-y :center :padding 0} :bind :text}]]
      :props {:text {:type :string :default ""}
              :value {:type :number}}
      :state {:value 0}})

;; Balken einer Spielanzeige (Leben, Zeit). Der Wert 0 bis 1 teilt die Zeile in Füllung und Rest (grow), also
;; rechnet das native Layout den Balken bei jeder Größe selbst; `color` färbt die Füllung (Aussehensteil :fill). Die
;; Rollen :bar und :bar-fill legt das Spielthema an (ui_game_theme.fnl); `ui_game.set-value` setzt den Wert.
(add :bar
     {:parts [[:root {:element :box :role :bar :props {:layout :line :dir :row :padding 2}}]
              [:fill {:element :box :parent :root :role :bar-fill :props-from [["grow" "value"]]}]
              [:rest {:element :free :parent :root :props-from [["grow" "value" :rest]]}]]
      :props {:value {:type :number :default 1}}})

(add :push-button
     {:parts [[:root {:element :box :role :button
                      :props {:layout :stack :pointer {:hit true} :focusable true}
                      :event :on-click
                      :props-from [["selected" "selected"] ["pointer.disabled" "enabled" true]]}]
              [:row {:element :free :parent :root :props {:layout :line :gap [:metric :gap] :align :center
                                                          :align-x :center :align-y :center}}]
              [:icon {:element :box :parent :row :role :symbol-on-fill :props {:padding 0}
                      :props-ui {:style :symbol-on-fill :width [:metric :icon-size] :height [:metric :icon-size] :rect [0 0 [:metric :icon-size] [:metric :icon-size]]
                                  :align-x :center :align-y :center}
                      :props-from [["symbol" "symbol"]]}]
              [:label {:element :text :parent :row :role :button :props {:padding 0} :bind :text}]]
      :props {:text {:type :string :default ""}
              :symbol {:type :string :default ""}
              :on-click {:type :string}
              :selected {:type :boolean :default false}
              :enabled {:type :boolean :default true}}
      :state {:selected false}})

(add :toggle
     {:parts [[:root {:element :box :role :button
                      :props {:layout :stack :pointer {:hit true} :focusable true}
                      :event :on-change
                      :props-from [["selected" "selected"] ["pointer.disabled" "enabled" true]]}]
              [:row {:element :free :parent :root :props {:layout :line :gap [:metric :gap] :align :center
                                                          :align-x :center :align-y :center}}]
              [:icon {:element :box :parent :row :role :symbol-on-fill :props {:padding 0}
                      :props-ui {:style :symbol-on-fill :width [:metric :icon-size] :height [:metric :icon-size] :rect [0 0 [:metric :icon-size] [:metric :icon-size]]
                                  :align-x :center :align-y :center}
                      :props-from [["symbol" "symbol"]]}]
              [:label {:element :text :parent :row :role :button :props {:padding 0} :bind :text}]]
      :props {:text {:type :string :default ""}
              :symbol {:type :string :default ""}
              :on-change {:type :string}
              :selected {:type :boolean :default false}
              :enabled {:type :boolean :default true}}
      :state {:selected false}})

(add :check
     {:parts [[:root {:element :free :props {:layout :stack :pointer {:hit true}}
                      :event :on-change}]
              [:line {:element :free :parent :root :props {:layout :line :gap [:metric :gap] :align :center}}]
              [:box {:element :box :parent :line :role :check
                     :props {:layout :stack :align :center :padding 0 :pointer {:hit true} :focusable true}
                     :props-ui {:width [:metric :checkbox-size] :height [:metric :checkbox-size]}
                     :props-from [["selected" "checked"]]}]
              [:mark {:element :box :parent :box :role :check :props {:pointer {:ignore true}}
                      :props-ui {:width [:metric :checkbox-size] :height [:metric :checkbox-size] :symbol "checkmark" :symbol-size [:metric :checkbox-size]}
                      :props-from [["hidden" "checked" true]]}]
              [:label {:element :text :parent :line :role :body :props {:padding 0 :align-y :center} :bind :text}]]
      :props {:text {:type :string :default ""}
              :on-change {:type :string}
              :checked {:type :boolean :default false}}
      :state {:selected false}})

(add :radio
     {:parts [[:root {:element :free :props {:layout :stack :pointer {:hit true}}
                      :event :on-change}]
              [:line {:element :free :parent :root :props {:layout :line :gap [:metric :gap] :align :center}}]
              [:circle {:element :box :parent :line :role :radio
                        :props {:layout :stack :align :center :pointer {:hit true}
                                :focusable true :takes-arrows true}
                        :props-ui {:width [:metric :checkbox-size] :height [:metric :checkbox-size]}
                        :props-from [["selected" "selected"]]}]
              [:dot {:element :box :parent :circle :role :progress
                     :props-ui {:width [:metric :radio-dot] :height [:metric :radio-dot]}
                     :props-from [["selected" "selected"] ["hidden" "selected" true]]}]
              [:label {:element :text :parent :line :role :body :props {:padding 0 :align-y :center} :bind :text}]]
      :props {:text {:type :string :default ""}
              :on-change {:type :string}
              :selected {:type :boolean :default false}}
      :state {:selected false}})

(add :switch
     {:parts [[:root {:element :free :props {}}]
              [:track {:element :box :parent :root :role :switch
                       :props {:pointer {:hit true} :focusable true}
                       :props-ui {:width [:metric :switch-width] :height [:metric :switch-height] :align-x :start :align-y :center}
                       :props-from [["selected" "on"]]}]
              [:thumb {:element :box :parent :root :role :slider-thumb
                       :props-ui {:width [:metric :switch-thumb] :height [:metric :switch-thumb] :align-x :start :align-y :center :margin [:metric :gap-small]}
                       :props-from [["selected" "on"]]}]]
      :props {:on {:type :boolean :default false}
              :on-change {:type :string}}
      :state {:selected false}})

(add :hint
     {:parts [[:root {:element :free :props {:owner :window :layer 7}}]
              [:panel {:element :box :parent :root :role :tooltip
                       :props {:layout :line :dir :column :gap [:metric :gap]}}]
              [:header {:element :text :parent :panel :role :tooltip
                        :props {:padding 0 :align-x :start :align-y :start} :bind :header}]
              [:rule {:element :box :parent :panel :role :separator :props {:align-y :start}}]
              [:body {:element :text :parent :panel :role :tooltip
                      :props {:padding 0 :wrap true :align-x :start :align-y :start} :bind :text}]]
      :props {:text {:type :string :default ""}
              :header {:type :string :default ""}}})

;;; Formulare

(add :text-field
     {:parts [[:root {:element :free :props {} :props-ui {:layout :stack}}]
              [:background {:element :box :parent :root :role :entry :props {:pointer {:hit true}}}]
              [:text {:element :text :parent :root :role :body
                      :props {:focusable true :takes-arrows true :align-y :center
                              :pointer {:hit true}}
                      :props-ui {:margin [8 0 8 0]}
                      :bind :text
                      :text-edit-from {:on-change :on-change :on-submit :on-submit :max-length :max-length}}]
              [:placeholder {:element :text :parent :root :role :dim
                             :props {:align-y :center :pointer {:ignore true}}
                             :props-ui {:margin [10 0 10 0]}
                             :bind :placeholder}]
              [:frame {:element :box :parent :root :role :entry
                       :props {:hidden true :pointer {:ignore true}}}]]
      :props {:text {:type :string :default ""}
              :placeholder {:type :string :default ""}
              :on-change {:type :string}
              :on-submit {:type :string}
              :max-length {:type :number}
              :read-only {:type :boolean}
              :enabled {:type :boolean}}})

(add :text-area
     {:parts [[:root {:element :free :props {} :props-ui {:layout :stack}}]
              [:viewport {:element :box :parent :root :layout :scroll :role :entry
                          :props {:padding [:metric :field-inset] :pointer {:hit true :wheel true}}}]
              [:text {:element :text :parent :viewport :role :body
                      :props {:wrap true :focusable true :takes-arrows true :pointer {:hit true}}
                      :bind :text
                      :text-edit-from {:on-change :on-change :on-submit :on-submit :max-length :max-length}}]
              [:track {:element :box :parent :root :role :scrollbar-track
                       :props {:pointer {:ignore true}} :props-ui {:width [:metric :scrollbar-width] :align-x :end}}]
              [:thumb {:element :box :parent :root :role :scrollbar-thumb
                       :props {:pointer {:hit true :drag true}}
                       :props-ui {:width [:metric :scrollbar-width] :height [:metric :scroll-thumb-height] :align-x :end :align-y :start}}]
              [:frame {:element :box :parent :root :role :entry
                       :props {:hidden true :pointer {:ignore true}}}]]
      :props {:text {:type :string :default ""}
              :on-change {:type :string}
              :on-submit {:type :string}
              :max-length {:type :number}
              :read-only {:type :boolean}
              :enabled {:type :boolean}}})

(add :number
     {:parts [[:root {:element :free :props {} :props-ui {:layout :stack}}]
              [:background {:element :box :parent :root :role :entry :props {:pointer {:hit true}}
                            :props-ui {:margin [0 0 44 0]}}]
              [:text {:element :text :parent :root :role :body
                      :props {:focusable true :takes-arrows true :align-y :center
                              :pointer {:hit true}}
                      :props-ui {:margin [8 0 44 0]}
                      :bind :text
                      :text-edit-from {:on-change :on-change :on-submit :on-submit :max-length :max-length}}]
              [:frame {:element :box :parent :root :role :entry
                       :props {:hidden true :pointer {:ignore true}}
                       :props-ui {:margin [0 0 44 0]}}]
              [:minus {:element :box :parent :root :role :button
                       :props {:pointer {:hit true} :symbol "minus" :symbol-size [:metric :icon-size-small]}
                       :props-ui {:width [:metric :number-button-width] :align-x :end :margin [0 0 [:metric :number-button-width] 0]}}]
              [:plus {:element :box :parent :root :role :button
                      :props {:pointer {:hit true} :symbol "plus" :symbol-size [:metric :icon-size-small]}
                      :props-ui {:width [:metric :number-button-width] :align-x :end}}]]
      :props {:text {:type :string :default ""}
              :on-change {:type :string}
              :on-submit {:type :string}
              :max-length {:type :number}
              :value {:type :number}
              :min {:type :number}
              :max {:type :number}
              :step {:type :number}
              :enabled {:type :boolean}}})

(add :choice
     {:parts [[:root {:element :box :role :entry
                      :props {:layout :line :dir :row :align :center :gap [:metric :gap]
                              :padding [[:metric :field-inset] 0 [:metric :field-inset] 0] :pointer {:hit true}
                              :focusable true :takes-arrows true}
                      :event :on-change}]
              [:label {:element :text :parent :root :role :body :props {:padding 0} :bind :text}]
              [:spacer {:element :spacer :parent :root :props {:grow 1}}]
              [:arrow {:element :text :parent :root :role :body
                       :props {:padding 0 :text "v"}}]]
      :props {:text {:type :string :default ""}
              :on-change {:type :string}
              :enabled {:type :boolean}}})

(add :slider
     {:parts [[:root {:element :free :props {} :props-ui {:layout :stack}}]
              [:track {:element :box :parent :root :role :slider-track
                       :props {:pointer {:hit true :capture true}}}]
              [:fill {:element :box :parent :root :role :slider-fill
                      :props {:pointer {:ignore true}}}]
              [:thumb {:element :box :parent :root :role :slider-thumb
                       :props {:pointer {:hit true :capture true}
                               :focusable true :takes-arrows true}
                       :props-ui {:width [:metric :slider-thumb] :height [:metric :slider-thumb] :align-x :start :align-y :center}}]
              [:label {:element :text :parent :root :role :body
                       :props {:pointer {:ignore true}}
                       :props-ui {:align-x :end :align-y :center} :bind :text}]]
      :props {:text {:type :string :default ""}
              :on-change {:type :string}
              :value {:type :number}
              :min {:type :number}
              :max {:type :number}
              :step {:type :number}
              :enabled {:type :boolean}}})

;; Drehregler. Der Rahmen nennt Gestalt und Teile (Fokusrahmen, Körper, Zeichnung für Bahn, Bogen und Zeiger);
;; bedienbar wird er mit `ui_widgets_form_knob.adopt` (Kennungen <name>, <name>.frame, <name>.body, <name>.arc).
(add :knob
     {:parts [[:root {:element :free
                      :props {:pointer {:hit true :drag true :capture true :wheel true}
                              :focusable true :takes-arrows true}
                      :props-ui {:layout :stack :width 20 :height 20}}]
              [:frame {:element :box :parent :root :role :entry
                       :props {:hidden true :pointer {:ignore true}}}]
              [:body {:element :box :parent :root :role :button
                      :props {:pointer {:hit true :drag true :capture true :wheel true}}
                      :props-ui {:width 14 :height 14 :align-x :center :align-y :center}}]
              [:arc {:element :drawing :parent :root :props {:pointer {:ignore true}}}]]
      :props {:value {:type :number}
              :min {:type :number}
              :max {:type :number}
              :step {:type :number}
              :default {:type :number}
              :center {:type :number}
              :enabled {:type :boolean}}})

(add :color
     {:parts [[:root {:element :free :props {} :props-ui {:layout :stack}}]
              [:swatch {:element :box :parent :root :role :card :props {:pointer {:hit true}}
                        :props-ui {:width [:metric :color-swatch] :height [:metric :color-swatch] :align-x :start :align-y :center}}]
              [:background {:element :box :parent :root :role :entry :props {:pointer {:hit true}}
                            :props-ui {:margin [[:metric :color-field-inset] 0 0 0]}}]
              [:text {:element :text :parent :root :role :body
                      :props {:focusable true :takes-arrows true :align-y :center
                              :pointer {:hit true}}
                      :props-ui {:margin [[:metric :color-text-inset] 0 0 0]}
                      :bind :text
                      :text-edit-from {:on-change :on-change :on-submit :on-submit :max-length :max-length}}]
              [:frame {:element :box :parent :root :role :entry
                       :props {:hidden true :pointer {:ignore true}}
                       :props-ui {:margin [[:metric :color-field-inset] 0 0 0]}}]]
      :props {:text {:type :string :default ""}
              :on-change {:type :string}
              :on-submit {:type :string}
              :max-length {:type :number}
              :value {:type :color}
              :enabled {:type :boolean}}})

(add :search
     {:parts [[:root {:element :free :props {} :props-ui {:layout :stack}}]
              [:background {:element :box :parent :root :role :entry :props {:pointer {:hit true}}
                            :props-ui {:margin [0 0 [:metric :search-button-width] 4]}}]
              [:text {:element :text :parent :root :role :body
                      :props {:focusable true :takes-arrows true :align-y :center
                              :pointer {:hit true}}
                      :props-ui {:margin [[:metric :field-inset] 0 [:metric :search-button-width] 0]}
                      :bind :text
                      :text-edit-from {:on-change :on-change}}]
              [:clear {:element :box :parent :root :role :button
                       :props {:pointer {:hit true} :symbol "window-close" :symbol-size [:metric :icon-size-small]}
                       :props-ui {:width [:metric :search-button-width] :align-x :end :margin [0 0 [:metric :search-button-width] 3]}}]
              [:previous {:element :box :parent :root :role :button
                          :props {:pointer {:hit true} :symbol "arrow-left" :symbol-size [:metric :icon-size-small]}
                          :props-ui {:width [:metric :search-button-width] :align-x :end :margin [0 0 [:metric :search-button-width] 2]}}]
              [:next {:element :box :parent :root :role :button
                      :props {:pointer {:hit true} :symbol "arrow-right" :symbol-size [:metric :icon-size-small]}
                      :props-ui {:width [:metric :search-button-width] :align-x :end :margin [0 0 [:metric :search-button-width] 1]}}]
              [:replace {:element :box :parent :root :role :button
                         :props {:pointer {:hit true} :symbol "swap" :symbol-size [:metric :icon-size-small]}
                         :props-ui {:width [:metric :search-button-width] :align-x :end}}]
              ;; Text-Umschalter als Kasten mit Textkind: Der Stapel zentriert den Text; die Auswahlfarbe der
              ;; Rolle gilt für beide Teile.
              [:case {:element :box :parent :root :role :check
                      :props {:layout :stack :pointer {:hit true}}
                      :props-ui {:width [:metric :search-button-width] :height [:metric :field-height] :align-x :start :align-y :end}}
               [:case-label {:element :text :parent :case :role :check
                             :props {:text "Aa" :padding 0 :align-x :center :align-y :center}}]]
              [:word {:element :box :parent :root :role :check
                      :props {:layout :stack :pointer {:hit true}}
                      :props-ui {:width [:metric :search-button-width] :height [:metric :field-height] :align-x :start :align-y :end :margin [[:metric :search-button-width] 0 0 0]}}
               [:word-label {:element :text :parent :word :role :check
                             :props {:text "W" :padding 0 :align-x :center :align-y :center}}]]
              [:status {:element :text :parent :root :role :dim
                        :props {:pointer {:ignore true}}
                        :props-ui {:align-x :end :align-y :end :margin [70 0 0 0]}}]
              [:frame {:element :box :parent :root :role :entry
                       :props {:hidden true :pointer {:ignore true}}}]]
      :props {:text {:type :string :default ""}
              :on-change {:type :string}
              :enabled {:type :boolean}}})

(add :xy
     {:parts [[:root {:element :box :role :panel
                      :props {:pointer {:hit true} :focusable true :takes-arrows true}
                      :event :on-change}]
              [:grid {:element :box :parent :root :role :dim
                      :props {:symbol "xy-grid" :symbol-size 128 :pointer {:ignore true}}}]
              [:point {:element :box :parent :root :role :symbol
                       :props {:symbol "xy-point" :symbol-size [:metric :icon-size] :pointer {:ignore true}}}]
              [:frame {:element :box :parent :root :role :entry
                       :props {:hidden true :pointer {:ignore true}}}]]
      :props {:on-change {:type :string}
              :enabled {:type :boolean}}})

(add :curve
     {:parts [[:root {:element :free :props {} :props-ui {:layout :stack}}]
              [:panel {:element :box :parent :root :role :panel
                       :props {:pointer {:hit true} :focusable true :takes-arrows true}}]
              [:canvas {:element :drawing :parent :root :props {:pointer {:hit true}}}]
              [:frame {:element :box :parent :root :role :entry
                       :props {:hidden true :pointer {:ignore true}}}]
              ;; Werkzeugtexte als Kasten mit Textkind: Der Stapel zentriert den Text.
              [:linear {:element :box :parent :root :role :button
                        :props {:layout :stack :pointer {:hit true}}
                        :props-ui {:width [:metric :curve-tool-width] :height [:metric :button-height] :align-x :start :align-y :end}}
               [:linear-label {:element :text :parent :linear :role :button
                               :props {:text [:t "w.catalog.curve_linear"] :padding 0 :align-x :center :align-y :center}}]]
              [:exponential {:element :box :parent :root :role :button
                             :props {:layout :stack :pointer {:hit true}}
                             :props-ui {:width [:metric :curve-tool-width] :height [:metric :button-height] :align-x :start :align-y :end
                                        :margin [[:metric :curve-tool-step] 0 0 0]}}
               [:exponential-label {:element :text :parent :exponential :role :button
                                    :props {:text [:t "w.catalog.curve_exp"] :padding 0 :align-x :center :align-y :center}}]]
              [:sine {:element :box :parent :root :role :button
                      :props {:layout :stack :pointer {:hit true}}
                      :props-ui {:width [:metric :curve-tool-width] :height [:metric :button-height] :align-x :start :align-y :end
                                 :margin [[:metric :curve-tool-step] 2 0 0]}}
               [:sine-label {:element :text :parent :sine :role :button
                             :props {:text [:t "w.catalog.curve_sine"] :padding 0 :align-x :center :align-y :center}}]]
              [:grid {:element :box :parent :root :role :button
                      :props {:layout :stack :pointer {:hit true}}
                      :props-ui {:width [:metric :curve-tool-width] :height [:metric :button-height] :align-x :start :align-y :end
                                 :margin [[:metric :curve-tool-step] 3 0 0]}}
               [:grid-label {:element :text :parent :grid :role :button
                             :props {:text [:t "w.catalog.curve_grid"] :padding 0 :align-x :center :align-y :center}}]]]
      :props {:on-change {:type :string}
              :enabled {:type :boolean}}})

;;; Fenster und Behälter

(add :window
     ;; Der Rahmen nimmt den Zeiger selbst: Sonst fiele ein Druck auf die Fläche zwischen Kopf, Inhalt und Rand durch
     ;; an das, was darunter liegt (etwa die 3D-Ansicht, die den Zeiger dann fänge). Das
     ;; oberste Element bekommt so immer den Zeiger, und ein Druck holt das Fenster nach vorn (window-handler).
     ;;
     ;; Die Fläche ist ein eigenes Kind: Ein gelöstes Szenenfenster trägt die 3D-Ansicht im Inhalt; die zeichnet die
     ;; Engine unter die Oberfläche, deshalb darf die Fensterfläche dort nicht decken. Mit `set-see-through` deckt sie
     ;; nur noch den Kopf.
     {:parts [[:root {:element :box :props {:owner :window :layer 5 :pointer {:hit true} :color [0 0 0 0]}
                      :props-ui {:layout :stack}}]
              [:background {:element :box :parent :root :role :window :props {:pointer {:ignore true}}}]
              [:header {:element :box :parent :root :role :headerbar
                        :props {:pointer {:hit true :drag true :cursor :move}}
                        :props-ui {:height [:metric :title-height] :align-y :start :layout :stack :padding [[:metric :padding] 0 [:metric :padding] 0]}}]
              [:title {:element :text :parent :header :role :heading
                       :props {:align-x :start :align-y :center} :bind :title}]
              [:close {:element :box :parent :root :role :button-flat
                       :props {:pointer {:hit true} :focusable true}
                       :props-ui {:width [:metric :window-button] :height [:metric :window-button] :align-x :end :align-y :start
                                  :margin [0 [:metric :gap] [:metric :gap] 0]}}]
              [:close-icon {:element :box :parent :close :role :symbol :props {:pointer {:ignore true}}}]
              [:content {:element :free :parent :root
                         :props-ui {:margin [[:metric :padding] [:metric :title-height] [:metric :padding] [:metric :padding]]}}]
              [:resize {:element :box :parent :root :role :splitter
                        :props {:pointer {:hit true :drag true :cursor :nwse-resize}}
                        :props-ui {:width [:metric :icon-size] :height [:metric :icon-size] :align-x :end :align-y :end}}]]
      :props {:title {:type :string :default ""}}
      :state {:closed false}
      :ui {:children :content}})

(add :dialog
     {:parts [[:root {:element :free :props {:owner :window :layer 7}
                      :props-ui {:layout :stack}}]
              [:backdrop {:element :box :parent :root
                          :props {:color [0 0 0 0.35] :pointer {:modal true :hit true}}
                          :props-ui {:layout :stack}}]
              [:panel {:element :box :parent :backdrop :role :window
                       :props {:focusable true :focus-scope true}
                       :props-ui {:width 400 :height 220 :align-x :center :align-y :center
                                  :layout :line :dir :column}}]
              [:header {:element :box :parent :panel :role :headerbar
                        :props-ui {:height [:metric :title-height] :layout :stack :padding [[:metric :padding] 0 [:metric :padding] 0]}}]
              [:title {:element :text :parent :header :role :heading
                       :props {:align-x :start :align-y :center} :bind :title}]
              [:body {:element :free :parent :panel :props-ui {:grow 1}}]
              [:accept {:element :box :parent :panel :role :button-primary
                        :props {:layout :stack :align :center :pointer {:hit true} :focusable true}
                        :props-ui {:width 100 :height [:metric :dialog-button-height] :align-x :end}}]
              [:accept-label {:element :text :parent :accept :role :button-primary
                              :props {:padding 0 :pointer {:ignore true} :align-x :center :align-y :center}
                              :bind :accept-text}]
              [:cancel {:element :box :parent :panel :role :button
                        :props {:layout :stack :align :center :pointer {:hit true} :focusable true}
                        :props-ui {:width 100 :height [:metric :dialog-button-height] :align-x :end}}]
              [:cancel-label {:element :text :parent :cancel :role :button
                              :props {:padding 0 :pointer {:ignore true} :align-x :center :align-y :center}
                              :bind :cancel-text}]]
      :props {:title {:type :string :default ""}
              :accept-text {:type :string :default "OK"}
              :cancel-text {:type :string :default "" :default-key "w.common.cancel"}}
      :ui {:children :body}})

(add :area
     {:parts [[:root {:element :box :role :window :props-ui {:layout :stack}}]
              ;; Der Titel steht in einem Kopfband (Stapel); die Zeile liegt darin senkrecht mittig.
              [:header {:element :free :parent :root
                        :props-ui {:height [:metric :title-height] :align-y :start :layout :stack}}]
              [:title {:element :text :parent :header :role :heading
                       :props {:align-x :start :align-y :center} :bind :title}]]
      :props {:title {:type :string :default ""}}
      :ui {:children :root}})

(add :splitter
     ;; Im Layout nimmt der Teiler nur die 1 dp der Linie ein; der Griff (`.divider`) ist die Trefferzone
     ;; über den Nachbarflächen und zeichnet nichts. Die Linie (`.gap`) steht im Fluss, die Zone liegt als freies Kind
     ;; hinter den Flächen und trifft damit vor deren Inhalt.
     {:parts [[:root {:element :free :props {} :props-ui {:layout :free}}]
              [:body {:element :free :parent :root :props-ui {:layout :line :dir :row}}]
              [:first {:element :box :parent :body :role :panel :props-ui {:grow 1}}]
              [:gap {:element :box :parent :body :role :splitter :props-ui {:width [:metric :splitter-width]}}]
              [:second {:element :box :parent :body :role :panel :props-ui {:grow 1}}]
              [:divider {:element :box :parent :root
                         :props {:pointer {:hit true :drag true :cursor :ew-resize}
                                 :color [0 0 0 0]
                                 ;; Per Tastatur erreichbar (Pfeile verschieben den Griff).
                                 :focusable true :takes-arrows true}
                         :props-ui {:width [:metric :splitter-hit]}}]]
      :props {:axis {:type :keyword}}
      :ui {:children :first}})

(add :tabs
     {:parts [[:root {:element :free :props {} :props-ui {:layout :stack}}]
              [:strip {:element :box :parent :root :role :tab-strip
                       :props {:pointer {:hit true} :focusable true :takes-arrows true}
                       :props-ui {:height [:metric :tab-height] :align-y :start :layout :line :dir :row}}]
              [:body {:element :free :parent :root :props-ui {:margin [0 [:metric :tab-height] 0 0]}}]]
      :props {:on-change {:type :string}}
      :ui {:children :body}})

(add :disclosure
     {:parts [[:root {:element :free :props {} :props-ui {:layout :stack}}]
              [:header {:element :box :parent :root :role :disclosure
                        :props {:pointer {:hit true} :focusable true}
                        :props-ui {:height [:metric :disclosure-height] :align-y :start}
                        :event :on-change}]
              ;; Die Beschriftung steht in einem Kopfband (Stapel): Die Zeile liegt senkrecht mittig.
              [:head {:element :free :parent :root
                      :props-ui {:height [:metric :disclosure-height] :align-y :start :layout :stack}}]
              [:icon {:element :box :parent :root :role :symbol
                      :props {:symbol "tree-closed" :symbol-size [:metric :icon-size-small] :pointer {:ignore true}}
                      :props-ui {:width [:metric :icon-size-small] :height [:metric :icon-size-small] :align-x :start :align-y :start :margin [:metric :field-inset]}}]
              [:label {:element :text :parent :head :role :disclosure
                       :props {:align-x :start :align-y :center :pointer {:ignore true}}
                       :props-ui {:margin [[:metric :disclosure-indent] 0 0 0]} :bind :text}]
              [:body {:element :box :parent :root :role :panel
                      :props {:pointer {:hit true}}
                      :props-ui {:margin [0 [:metric :disclosure-height] 0 0]}}]]
      :props {:text {:type :string :default ""}
              :expanded {:type :boolean}
              :on-change {:type :string}}
      :ui {:children :body}})

(add :scroll-area
     {:parts [[:root {:element :free :props {} :props-ui {:layout :stack}}]
              [:viewport {:element :box :parent :root :layout :scroll
                          :props {:pointer {:hit true :wheel true}}
                          :props-ui {:margin [0 0 10 0]}}]
              [:track {:element :box :parent :root :role :scrollbar-track
                       :props {:pointer {:ignore true}}
                       :props-ui {:width [:metric :scrollbar-width] :align-x :end}}]
              [:thumb {:element :box :parent :root :role :scrollbar-thumb
                       :props {:pointer {:hit true :drag true :cursor :default}}
                       :props-ui {:width [:metric :scrollbar-width] :height [:metric :scroll-thumb-height] :align-x :end :align-y :start}}]]
      :props {:on-scroll {:type :string}}
      :ui {:children :viewport}})

(add :toolbar
     {:parts [[:root {:element :box :role :toolbar}]]
      :ui {:children :root}})

(add :status
     {:parts [[:root {:element :box :role :statusbar
                      :props {:pointer {:ignore true}}}]]
      :ui {:children :root}})

;;; Daten

(local list-parts
  [[:root {:element :box :role :panel :props-ui {:layout :stack}}]
   [:viewport {:element :box :parent :root :layout :scroll
               :props {:pointer {:hit true :wheel true} :focusable true :takes-arrows true}
               :props-ui {:margin [0 0 10 0]}}]
   [:content {:element :free :parent :viewport}]
   [:track {:element :box :parent :root :role :scrollbar-track :props {:pointer {:ignore true}}
            :props-ui {:width [:metric :scrollbar-width] :align-x :end}}]
   [:thumb {:element :box :parent :root :role :scrollbar-thumb
            :props {:pointer {:hit true :drag true}}
            :props-ui {:width [:metric :scrollbar-width] :height [:metric :scroll-thumb-height] :align-x :end :align-y :start}}]
   [:frame {:element :box :parent :root :role :entry :props {:hidden true :pointer {:ignore true}}}]])

(add :list
     {:parts list-parts
      :props {:on-select {:type :string} :on-activate {:type :string} :on-context {:type :string}
              :on-drop {:type :string} :on-drag-end {:type :string} :on-scroll {:type :string}
              :selection {:type :keyword} :selected {:type :number}
              :row-height {:type :number} :bar-width {:type :number}}
      :ui {:children :content}})

(add :tree
     {:parts list-parts
      :props {:on-select {:type :string} :on-activate {:type :string} :on-expand {:type :string}
              :on-move {:type :string} :on-mark {:type :string} :on-scroll {:type :string}
              :selection {:type :keyword} :selected {:type :number}
              :row-height {:type :number} :bar-width {:type :number}}
      :ui {:children :content}})

(add :table
     {:parts (let [parts []]
               (each [_ part (ipairs list-parts)] (table.insert parts part))
               (table.insert parts 2 [:header {:element :box :parent :root :role :table-header
                                               :props-ui {:height [:metric :table-header-height] :align-y :start}}])
               parts)
      :props {:on-select {:type :string} :on-activate {:type :string} :on-context {:type :string}
              :on-drop {:type :string} :on-drag-end {:type :string} :on-scroll {:type :string}
              :selection {:type :keyword} :selected {:type :number}
              :row-height {:type :number} :bar-width {:type :number}}
      :ui {:children :content}})

(add :cells
     {:parts [[:root {:element :cells :props {:cell-columns 64 :cell-rows 512
                                              :column-chars 3 :column-gap 0 :size [:metric :font-mono]
                                              :pointer {:hit true :wheel true}}
                      :props-from [["cell-columns" "columns"] ["cell-rows" "rows"]]}]]
      :props {:columns {:type :number}
              :rows {:type :number}
              :on-hit {:type :string}}})

(add :search-tree
     {:parts [[:root {:element :free :props {} :props-ui {:layout :stack}}]
              [:field {:element :box :parent :root :role :entry :props {:pointer {:hit true}}
                       :props-ui {:height [:metric :field-height] :align-y :start :layout :stack}}]
              [:text {:element :text :parent :field :role :body
                      :props {:focusable true :takes-arrows true :align-y :center
                              :pointer {:hit true}}
                      :props-ui {:margin [8 0 8 0]}
                      :bind :placeholder}]
              [:content {:element :free :parent :root :props-ui {:margin [0 [:metric :field-row] 0 [:metric :field-row]]}}]
              [:open {:element :box :parent :root :role :button
                      :props {:layout :stack :pointer {:hit true} :focusable true}
                      :props-ui {:width 100 :height [:metric :button-height] :align-x :start :align-y :end}}]
              [:open-label {:element :text :parent :open :role :button
                            :props {:text [:t "w.common.open"] :padding 0 :pointer {:ignore true} :align-x :center :align-y :center}}]
              [:clear {:element :box :parent :root :role :button
                       :props {:layout :stack :pointer {:hit true} :focusable true}
                       :props-ui {:width 100 :height [:metric :button-height] :align-x :start :align-y :end :margin [108 0 0 0]}}]
              [:clear-label {:element :text :parent :clear :role :button
                             :props {:text [:t "w.common.clear"] :padding 0 :pointer {:ignore true} :align-x :center :align-y :center}}]]
      :props {:placeholder {:type :string :default "" :default-key "w.common.search"}
              :on-open {:type :string} :on-filter {:type :string} :on-select {:type :string}
              :on-expand {:type :string}}
      :ui {:children :content}})

(add :browser
     {:parts [[:root {:element :free :props {} :props-ui {:layout :line :dir :row}}]
              [:first {:element :box :parent :root :role :panel
                       :props-ui {:width 216 :layout :stack}}]
              [:second {:element :free :parent :root :props-ui {:grow 1 :layout :stack}}]
              [:divider {:element :box :parent :root :role :splitter
                         :props {:pointer {:hit true :drag true :cursor :ew-resize}}
                         :props-ui {:width [:metric :splitter-width]}}]
              [:query {:element :box :parent :second :role :entry :props {:pointer {:hit true}}
                       :props-ui {:height [:metric :field-height] :align-y :start :layout :stack}}]
              [:query-text {:element :text :parent :query :role :body
                            :props {:focusable true :takes-arrows true :align-y :center}
                            :props-ui {:margin [8 0 8 0]}
                            :bind :placeholder}]
              [:content {:element :free :parent :second :props-ui {:margin [0 [:metric :field-row] 0 [:metric :field-row]]}}]
              [:description {:element :text :parent :second :role :dim
                             :props {:wrap true :pointer {:ignore true}}
                             :props-ui {:height [:metric :description-height] :align-y :end} :bind :text}]]
      :props {:path {:type :string :default ""}
              :placeholder {:type :string :default "" :default-key "w.common.search"}
              :text {:type :string :default ""}
              :on-open {:type :string} :on-select {:type :string} :on-filter {:type :string}}
      :ui {:children :content}})

(add :strip
     {:parts [[:root {:element :box :role :toolbar}]
              [:left {:element :box :parent :root :role :button-flat
                      :props {:pointer {:hit true} :focusable true :symbol "arrow-left" :symbol-size [:metric :icon-size-small]}}]
              [:right {:element :box :parent :root :role :button-flat
                       :props {:pointer {:hit true} :focusable true :symbol "arrow-right" :symbol-size [:metric :icon-size-small]}}]]
      :ui {:children :root}})

(add :tree-popup
     {:parts [[:root {:element :box :role :popup :props {:layout :free}
                      :props-ui {:layout :stack :padding [:metric :padding]}}]
              [:field {:element :box :parent :root :role :entry :props {:pointer {:hit true}}
                       :props-ui {:height [:metric :field-height] :align-y :start :layout :stack}}]
              [:text {:element :text :parent :field :role :body
                      :props {:focusable true :takes-arrows true :align-y :center}
                      :props-ui {:margin [8 0 8 0]}
                      :bind :placeholder}]
              [:content {:element :free :parent :root :props-ui {:margin [0 [:metric :field-row] 0 [:metric :field-row]]}}]
              [:ok {:element :box :parent :root :role :button-primary
                    :props {:layout :stack :align :center :pointer {:hit true} :focusable true}
                    :props-ui {:width 120 :height [:metric :button-height] :align-x :start :align-y :end}}]
              [:ok-label {:element :text :parent :ok :role :button-primary
                          :props {:text "OK" :padding 0 :pointer {:ignore true} :align-x :center :align-y :center}}]
              [:cancel {:element :box :parent :root :role :button
                        :props {:layout :stack :align :center :pointer {:hit true} :focusable true}
                        :props-ui {:width 120 :height [:metric :button-height] :align-x :start :align-y :end :margin [128 0 0 0]}}]
              [:cancel-label {:element :text :parent :cancel :role :button
                              :props {:text [:t "w.common.cancel"] :padding 0 :pointer {:ignore true}
                                      :align-x :center :align-y :center}}]]
      :props {:placeholder {:type :string :default "" :default-key "w.common.search"}
              :on-accept {:type :string} :on-cancel {:type :string} :on-select {:type :string}
              :on-filter {:type :string}}
      :ui {:children :content}})

;;; Menüs

(add :menu-bar
     {:parts [[:root {:element :box :role :toolbar
                      :props {:layout :line :dir :row :gap 0}}]]
      :props {:on-action {:type :string}}
      :ui {:children :root}})

(add :menu
     {:parts [[:root {:element :box :role :menu :props {:layout :free}}]]
      :props {:on-action {:type :string}}
      :ui {:children :root}})

(add :context-menu
     {:parts [[:root {:element :box :role :menu :props {:layout :free}}]]
      :props {:on-action {:type :string}}
      :ui {:children :root}})

(add :menu-button
     {:parts [[:root {:element :box :role :button
                      :props {:layout :line :dir :row :align :center :justify :center :gap [:metric :gap]
                              :pointer {:hit true} :focusable true :takes-arrows true}
                      :event :on-click}]
              [:label {:element :text :parent :root :role :button
                       :props {:padding 0 :align-y :center} :bind :text}]
              [:arrow {:element :text :parent :root :role :button
                       :props {:padding 0 :align-y :center :text "v"}}]]
      :props {:text {:type :string :default ""}
              :on-click {:type :string}
              :on-action {:type :string}}})

(add :search-menu
     {:parts [[:root {:element :box :role :menu :props {:layout :free}
                      :props-ui {:layout :stack :padding [:metric :gap]}}]
              [:field {:element :box :parent :root :role :entry :props {:pointer {:hit true}}
                       :props-ui {:height [:metric :field-height] :align-y :start :layout :stack}}]
              [:text {:element :text :parent :field :role :body
                      :props {:focusable true :takes-arrows true :align-y :center}
                      :props-ui {:margin [8 0 8 0]}
                      :bind :placeholder}]
              [:content {:element :free :parent :root :props-ui {:margin [0 [:metric :field-row] 0 0]}}]]
      :props {:placeholder {:type :string :default ""}
              :on-action {:type :string}}
      :ui {:children :content}})

(add :popup
     {:parts [[:root {:element :box :role :popup :props {:layout :free}}]]
      :ui {:children :root}})

;;; Werkzeuge des Editors

(add :inspector
     {:parts [[:root {:element :box :role :panel :props-ui {:layout :stack}}]
              [:content {:element :free :parent :root}]]
      :props {:on-change {:type :string}}
      :ui {:children :content}})

(add :scene-tree
     {:parts [[:root {:element :box :role :panel :props-ui {:layout :stack}}]
              [:content {:element :free :parent :root}]]
      :props {:on-select {:type :string} :on-expand {:type :string}}
      :ui {:children :content}})

(add :console
     {:parts [[:root {:element :free :props {} :props-ui {:layout :stack}}]
              [:cells {:element :cells :parent :root
                       :props {:cell-columns 64 :cell-rows 512 :column-chars 3 :column-gap 0 :size [:metric :font-mono]
                               :pointer {:hit true :wheel true}}
                       :props-from [["cell-columns" "columns"] ["cell-rows" "rows"]]}]]
      :props {:columns {:type :number} :rows {:type :number} :on-hit {:type :string}}})

(add :parameter
     {:parts [[:root {:element :free :props {} :props-ui {:layout :stack}}]
              [:label {:element :text :parent :root :role :body
                       :props {:align-y :center} :props-ui {:width 100 :align-x :start} :bind :label}]
              [:track {:element :box :parent :root :role :slider-track
                       :props {:pointer {:hit true :capture true}}
                       :props-ui {:margin [110 0 190 0]}}]
              [:fill {:element :box :parent :root :role :slider-fill
                      :props {:pointer {:ignore true}} :props-ui {:margin [110 0 190 0]}}]
              [:thumb {:element :box :parent :root :role :slider-thumb
                       :props {:pointer {:hit true :capture true} :focusable true :takes-arrows true}
                       :props-ui {:width [:metric :slider-thumb] :height [:metric :slider-thumb] :align-x :start :align-y :center :margin [110 0 0 0]}}]
              [:value {:element :text :parent :root :role :body
                       :props {:align-y :center :pointer {:ignore true}}
                       :props-ui {:align-x :end :align-y :center :margin [0 0 30 0]} :bind :text}]
              [:reset {:element :box :parent :root :role :button-flat
                       :props {:pointer {:hit true} :focusable true :symbol "undo" :symbol-size [:metric :icon-size-small]}
                       :props-ui {:width [:metric :icon-size] :height [:metric :icon-size] :align-x :end :align-y :center}}]]
      :props {:label {:type :string :default ""}
              :text {:type :string :default ""}
              :on-change {:type :string}
              :on-map {:type :string}
              :min {:type :number} :max {:type :number} :step {:type :number}}})

;; Aussehensangaben einer .ui-Zeile (style, color, radius, font, size, symbol) gehen an diesen Teil, wenn die Wurzel
;; selbst keine Fläche und keinen Text trägt (etwa das `free` eines Etiketts); Layoutangaben bleiben an der Wurzel.
(local style-parts
  {:label :text
   :bar :fill
   :progress :label
   :check :label
   :radio :label
   :switch :track
   :hint :body
   :text-field :text
   :text-area :text
   :number :text
   :choice :label
   :slider :label
   :knob :body
   :color :text
   :search :text
   :curve :panel
   :splitter :first
   :tabs :strip
   :disclosure :label
   :scroll-area :viewport
   :search-tree :text
   :browser :query-text
   :tree-popup :text
   :search-menu :text
   :console :cells
   :parameter :label})

(each [name part (pairs style-parts)]
  (let [spec (. types name)]
    (when spec
      (when (not spec.ui) (set spec.ui {}))
      (set spec.ui.style-part part))))

{:types types}
