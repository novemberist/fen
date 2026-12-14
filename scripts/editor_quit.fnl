;; Beenden mit Rückfrage. Der Schließwunsch des Hauptfensters (Knopf der Leiste des Systems oder der eigenen),
;; „Datei → Beenden“ (Strg+Q) und das Schließen mit offenen Fenstern des Betriebssystems gehen alle hierher: Ohne
;; ungespeicherte Dokumente endet der Editor sofort; mit welchen (gleich in welchem Fenster sie stehen)
;; fragt ein Dialog „Verwerfen | Abbrechen | Alle speichern“. Die Engine beendet beim Schließwunsch des Hauptfensters
;; nicht selbst (set-window-close-asks); ein Signal (SIGTERM) beendet weiter sofort.
;;
;;   (quit.install f)              ; in init: der Schließwunsch wartet auf das Skript
;;   (quit.step f)                 ; je Schritt: Schließwunsch abholen
;;   (quit.request f)              ; Beenden verlangen (Rückfrage bei ungespeicherten Dokumenten)
;;
;; Vertrag: `docs/intern/editor-rahmen.md`.
(local engine (require :engine))
(local {: t} (require :lang))
(local window (require :ui_widgets_window))
(local metrics (require :ui_metrics))
(local session-lib (require :editor_session))
(local settle (require :editor_field_settle))

(local BUTTON-CALLBACK "quit-button")

(fn dirty-entries [f]
  (icollect [_ entry (ipairs (if f.session (session-lib.entries f.session) []))]
    (when (session-lib.dirty? entry) entry)))

(fn install [f]
  "Der Schließwunsch des Hauptfensters wartet auf den Editor (Rückfrage)."
  (engine.set-window-close-asks true)
  f)

(fn decide [f]
  "Beenden: sofort ohne ungespeicherte Dokumente, sonst die Rückfrage (ein zweiter Wunsch bei offenem Dialog tut
  nichts). Liefert true, wenn der Editor endet."
  (let [dirty (dirty-entries f)]
    ;; Läuft ein Export, fragt zuerst „abbrechen und beenden?“ (editor_export_ui).
    (if ((. (require :editor_export_ui) :hold-quit?) f)
        false
        (= (length dirty) 0)
        (do (engine.quit) true)
        (do
          (when (not (and f.quit-dialog (not f.quit-dialog.closed)))
            (set f.quit-dialog
                 (window.dialog-open {:area [f.width f.height]
                                      :title (t :app.quit.title)
                                      :message (t :app.quit.message
                                                  {:count (tostring (length dirty))
                                                   :names (table.concat (icollect [_ entry (ipairs dirty)]
                                                                          (session-lib.title entry)) ", ")})
                                      :size (metrics.get :font-body)
                                      :buttons [{:id :discard :text (t :app.quit.discard) :kind :normal :left true}
                                                {:id :cancel :text (t :app.quit.cancel) :kind :normal}
                                                {:id :save :text (t :app.quit.save) :kind :primary}]
                                      :on-button BUTTON-CALLBACK})))
          false))))

(fn request [f]
  "Beenden verlangen; Getipptes im fokussierten Feld gilt vorher (editor_field_settle). Liefert true, wenn der Editor
  endet."
  (let [(ran ended) (settle.after (fn [] (decide f)))] (and ran ended)))

(fn save-all [f]
  "Sichert alle ungespeicherten Dokumente; liefert true, wenn keines scheiterte (Konflikt, Schreibfehler)."
  (var ok true)
  (each [_ entry (ipairs (dirty-entries f))]
    (let [(done) (session-lib.save f.session entry)]
      (when (not done) (set ok false))))
  ok)

(fn step [f]
  "Je Schritt: der Schließwunsch des Hauptfensters (Knopf der Leiste des Systems)."
  (when (engine.window-close-requested?) (request f)))

(fn install-callbacks [callbacks frame-state on-message]
  "Rückruf der Knöpfe der Rückfrage (Namen; F5 legt ihn neu an)."
  (tset callbacks BUTTON-CALLBACK
        (fn [dialog id]
          (let [f (frame-state)]
            (window.dialog-close dialog nil id)
            (window.dialog-remove dialog)
            (set f.quit-dialog nil)
            (if (= id :discard) (engine.quit)
                (= id :save) (if (save-all f) (engine.quit) (on-message f (t :app.quit.save_failed))))))))

{: install : request : step : install-callbacks : dirty-entries}
