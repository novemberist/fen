;; Vorhören der Komponente audio im Editor (Szenenreiter): Die Zeile „Vorhören“ im Inspektor spielt die Klangdatei ohne
;; Raum einmal ab (auch bei loop). near und far als Drahtkugeln zeichnet die Vorschau der Komponenten
;; (editor_scene_preview.fnl, Formen in component_preview.ENGINE).
;;
;;   (audio-ui.plan data unit)                     ; zusätzlicher Abschnitt für ui_widgets_editor (:extra-plan)
;;   (audio-ui.preview-play record row)            ; ▶
;;   (audio-ui.preview-stop record row)            ; ■
;;   (audio-ui.preview-info record row [running])   ; Dauer, Kanalzahl und Zustand als Text der Zeile
;;   (audio-ui.preview-voice record row)           ; die Stimme der Vorschau (nil nach ihrem Ende)
(local {: t} (require :lang))
(local model (require :ui_widgets_editor_model))
(local entity-audio (require :entity_audio))

(fn entry-of [record]
  "Die Komponentenzeile audio der Einheit, sonst nil."
  (let [(block _) (model.block-of record.doc.data record.unit)]
    (and block block.by-component.audio)))

(fn value [entry name default]
  (let [given (. (or (and entry entry.values) {}) name)]
    (if (= given nil) default given)))

(fn path-of [record]
  (let [entry (entry-of record)]
    (value entry :path nil)))

(fn plan [data unit]
  "Der zusätzliche Abschnitt für den Inspektor: eine Zeile „Vorhören“, wenn die Entity die Komponente audio hat."
  (let [(block _) (model.block-of data unit)]
    (if (and block block.by-component.audio)
        [{:component "audio"
          :fields [{:name :preview :type :preview :label (t :app.scene.audio_preview)}]}]
        [])))

(fn preview-path [record row] (path-of record))

(fn preview-play [record row]
  "Spielt die Datei der Zeile im Editorprozess einmal ab; eine frühere Vorschau endet."
  (let [entry (entry-of record) path (value entry :path nil)]
    (if (and path (not= path ""))
        (do
          (entity-audio.preview path (value entry :volume 1) (value entry :pitch 1))
          true)
        false)))

(fn preview-stop [record row]
  "Beendet eine laufende Vorschau; ohne laufende Vorschau tut der Aufruf nichts (auch ohne Inspektorzeile)."
  (entity-audio.preview-stop))

(fn channels-label [channels]
  "Mono und Stereo aus den Sprachdateien, jede andere Zahl als Zahl."
  (if (= channels 1) (t :app.scene.audio_channels_mono)
      (= channels 2) (t :app.scene.audio_channels_stereo)
      (tostring channels)))

(fn preview-info [record row running]
  "Dauer, Kanalzahl und ob die Vorschau gerade läuft, als Text der Zeile (wie der Inspektor eines AudioStreams in
  Godot und der Import-Inspektor in Unity die Kanäle nennt). `running` gibt der Schritt mit, wenn er den Stimmzustand
  in diesem Schritt schon gelesen hat; ohne Angabe liest ihn die Zeile hier."
  (let [path (preview-path record row)
        seconds (and path (not= path "") (entity-audio.preview-duration path))
        channels (and path (not= path "") (entity-audio.preview-channels path))
        running (if (not= running nil) running (if (entity-audio.preview-voice) true false))
        duration (and seconds (.. (string.format "%.2f" seconds) " s"))
        channel (and channels (channels-label channels))
        state (and running (t :app.scene.audio_preview_playing))]
    (if (and duration channel)
        (if state (.. duration " · " channel " · " state) (.. duration " · " channel))
        duration
        (if state (.. duration " · " state) duration)
        channel
        (if state (.. channel " · " state) channel)
        state
        state
        (t :app.scene.audio_preview_none))))

(fn preview-voice [record row]
  "Die Stimme der laufenden Vorschau oder nil; der Schritt liest sie einmal je Schritt, solange eine Vorschau läuft."
  (entity-audio.preview-voice))

{: plan : preview-play : preview-stop : preview-info : preview-path : preview-voice}
