;; Kleine Rückfragen des Editors als Dialog: eine Bestätigung mit Warnung (Datei löschen) und eine
;; Textabfrage (neuer Name, Name einer neuen Komponentenart). Die Antwort geht an einen benannten Rückruf der
;; Tabelle des aktuellen Skripts (F5), nie an eine gespeicherte Funktion.
;;
;;   (local ask (require :editor_dialogs))
;;   (ask.install-callbacks callbacks)                          ; beim Laden (F5)
;;   (ask.confirm {:title "Löschen?" :message "…" :ok "In den Papierkorb" :done "datei-loeschen-antwort" ; :cancel, :min-width
;;                 :data "assets/a.png" :area [w h] :font font :size 12})
;;   (ask.text {:title "Neues Skript" :message "Name" :text "" :ok "Anlegen" :done "art-antwort" …})
;;   ;; Rückruf: (fn [ok text data] …) — ok false bei Abbrechen und Escape
;;
;; Ein Dialog je Zeit; ein neuer schließt den offenen ohne Antwort. Der Zustand liegt in engine.state (F5).
(local engine (require :engine))
(local window (require :ui_widgets_window))
(local form (require :ui_widgets_form))
(local metrics (require :ui_metrics))
(local {: t} (require :lang))

(local BUTTON-CALLBACK "editor-dialog-button")

(fn store []
  (when (not engine.state.editor-dialogs)
    (set engine.state.editor-dialogs {:open nil :callbacks nil}))
  engine.state.editor-dialogs)

(fn close-open []
  (let [state (store)
        open state.open]
    (when open
      (set state.open nil)
      (window.dialog-close open.dialog nil :cancel)
      (window.dialog-remove open.dialog))))

(fn blank? [text] (= nil (string.find (or text "") "%S")))

(fn refresh-accept []
  "Bei leerem Namen ist der Hauptknopf gesperrt (Zustand „gesperrt“ des
  Themas), Eingabe im Feld legt nichts an; mit dem ersten Zeichen wird er scharf."
  (let [open (. (store) :open)]
    (when (and open open.field (engine.element? open.field.field))
      (window.dialog-set-enabled open.dialog :accept (not (blank? (engine.element-text open.field.field)))))))

(fn answer [ok]
  "Schließt den offenen Dialog und meldet die Antwort an seinen Rückruf. Ein leerer Name bestätigt nicht."
  (let [state (store)
        open state.open]
    (when (and open (not (and ok open.field (blank? (engine.element-text open.field.field)))))
      (let [text (if open.field (or (engine.element-text open.field.field) "") nil)]
        (set state.open nil)
        (window.dialog-remove open.dialog)
        (let [callback (and state.callbacks open.done (. state.callbacks open.done))]
          (when callback (callback ok text open.data)))))))

(fn open-dialog [options with-field]
  (close-open)
  (let [opts (or options {})
        size (or opts.size (metrics.get :font-body))
        ;; :min-width: breitere Dialoge für lange Antworten („Export abbrechen und wechseln“); Vorgabe 22 Schriftgrößen.
        dialog (window.dialog-open {:area (or opts.area [1280 720]) :min-width (or opts.min-width (* 22 size))
                                    :title (or opts.title "") :message (or opts.message "")
                                    :content-rows (if with-field 1 0)
                                    ;; Die Textabfrage ist genau so hoch wie
                                    ;; Beschriftung und Feld (keine leere Zeile vor den Knöpfen), die Beschriftung
                                    ;; über dem Feld gedämpft wie in Godot und Unity; Fett trägt nur der Titel.
                                    :content-height (when with-field (metrics.get :field-height))
                                    :message-role (if with-field :dim :body)
                                    :font opts.font :size size
                                    :buttons [{:id :cancel :text (or opts.cancel (t :ed.dialogs.cancel)) :kind :normal}
                                              {:id :accept :text (or opts.ok (t :ed.dialogs.ok)) :kind :primary}]
                                    :on-button BUTTON-CALLBACK})
        field (when with-field
                (let [(cx cy cw _) (table.unpack dialog.content-rect)
                      entry (form.text-field {:parent dialog.body :rect [cx cy cw (metrics.get :field-height)]
                                              :text (or opts.text "") :placeholder (or opts.placeholder "")
                                              ;; Ein Beispiel als Platzhalter bleibt mit Fokus stehen, bis getippt wird
                                              ;; (das Feld hat beim Öffnen immer den Fokus).
                                              :placeholder-focused (not= nil opts.placeholder)
                                              :font opts.font :size size :on-submit "editor-dialog-submit"
                                              :on-change "editor-dialog-change"})]
                  (form.add-root dialog.name dialog.root dialog.routes)
                  (engine.focus-element entry.field)
                  ((. (require :ui_text) :select-range) entry.field (length (or opts.text "")) 0)
                  entry))]
    (tset (store) :open {:dialog dialog :field field :done opts.done :data opts.data :message opts.message})
    (refresh-accept)
    dialog))

(fn confirm [options]
  "Bestätigung mit Abbrechen und einem Hauptknopf (:ok); Antwort (ok nil data) an :done."
  (open-dialog options false))

(fn text [options]
  "Textabfrage mit Feld (:text vorbelegt, ganz markiert); Eingabe im Feld gilt wie der Hauptknopf. Antwort
  (ok text data) an :done."
  (open-dialog options true))

(fn open? [] (not= nil (. (store) :open)))

(fn install-callbacks [callbacks]
  (tset (store) :callbacks callbacks)
  (tset callbacks BUTTON-CALLBACK (fn [_entry id] (answer (= id :accept))))
  (tset callbacks "editor-dialog-submit" (fn [_entry _text] (answer true)))
  (tset callbacks "editor-dialog-change" (fn [_entry _text] (refresh-accept))))

(fn set-callbacks [callbacks]
  "Je Schritt (F5): die Rückrufe des neu geladenen Skripts."
  (tset (store) :callbacks callbacks))

{: confirm : text : answer : open? : install-callbacks : set-callbacks :close close-open}
