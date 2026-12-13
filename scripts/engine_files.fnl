;; Teil des Moduls engine: Verzeichnisliste, Arbeitsbereich und Dateiangaben für Werkzeuge und Editoren,
;; Engine-Seite api_files.f90. Ladearbeit, nicht je Bild: Jeder Aufruf legt eine neue Liste an.
(local c (require :engine_c))
(local {: text} (require :engine_base))

;; Arten der Engine (platform.f90, ENTRY_*).
(local kinds {0 :file 1 :directory 2 :other})

(fn read-listing [count]
  (if (< count 0)
      (values nil (text (c.engine_directory_error)))
      (let [entries []]
        (for [position 0 (- count 1)]
          (tset entries (+ position 1)
                {:name (text (c.engine_directory_entry_name position))
                 :kind (. kinds (c.engine_directory_entry_kind position))
                 ;; int64 kommt als cdata an; als Zahl lässt es sich vergleichen und ausgeben.
                 :size (tonumber (c.engine_directory_entry_size position))}))
        entries)))

(fn read-info [kind]
  (if (< kind 0)
      (values nil (text (c.engine_file_info_error)))
      {:kind (. kinds kind)
       :size (tonumber (c.engine_file_info_size))
       :modified (tonumber (c.engine_file_info_modified))}))

(fn list-directory [path]
  "Einträge eines Verzeichnisses des Projekts, nach Namen aufsteigend sortiert: je Eintrag {:name \"…\" :kind
  :file/:directory/:other :size Bytes}. path wie bei Assets (erst im Arbeitsbereich, dann im Spiel, sonst in der
  Engine), nicht absolut und ohne ..; symbolischen Verweisen folgt das Dateisystem. Bei einem Fehler nil und die
  Ursache, die mit dem Pfad beginnt. Die Liste gilt nur bis zum nächsten Aufruf."
  (read-listing (c.engine_directory_list (or path ""))))

(fn list-directory-absolute [path]
  "Nur Lesen: wie list-directory für einen absoluten Pfad (mit / am Anfang) irgendwo im Dateisystem, auch außerhalb
  von Projekt, Anwendung und Engine; ein relativer Pfad ist ein Fehler (nil und die Ursache). Dieselbe Liste, dieselbe
  Sortierung und dieselben Grenzen; erlaubt auch mit --release (Daten des Nutzers). Ladearbeit, nie je Bild."
  (read-listing (c.engine_directory_list_absolute (or path ""))))

(fn home-directory []
  "Das Benutzerverzeichnis (HOME) ohne Schrägstrich am Ende, absolut; nil, wenn es keines gibt."
  (text (c.engine_home_directory)))

(fn file-info [path]
  "Angaben zu einem Pfad, wie ihn die Engine auflöst (erst im Arbeitsbereich, dann im Spiel, sonst in der Engine):
  {:kind :file/:directory/:other :size Bytes :modified Sekunden seit 1970 (UTC)}. nil und die Ursache, wenn der Pfad
  fehlt oder abgelehnt wird (absolut oder mit ..). :modified ist 0, wenn das Dateisystem keine Zeit nennt, und in
  ganzen Sekunden, damit LuaJIT sie genau trägt."
  (read-info (c.engine_file_info (or path ""))))

(fn file-info-absolute [path]
  "Nur Lesen: wie file-info für einen absoluten Pfad irgendwo im Dateisystem: {:kind :size :modified}; nil und die
  Ursache bei einem relativen Pfad oder wenn es den Pfad nicht gibt."
  (read-info (c.engine_file_info_absolute (or path ""))))

(fn workspace-file [path]
  "Pfad im Dateisystem zu path innerhalb des Arbeitsbereichs (Projektwurzel von --open oder open-workspace); die
  Datei muss nicht bestehen. Es wird nur unter der Projektwurzel gesucht, nicht im Spiel oder in der Engine; nil und
  die Ursache bei leerem Pfad, absolutem Pfad, einem Pfadteil .. oder ohne geöffneten Arbeitsbereich."
  (let [resolved (text (c.engine_workspace_file (or path "")))]
    (if resolved
        resolved
        (values nil (text (c.engine_workspace_file_error))))))

(fn open-workspace [path]
  "Öffnet ein Projektverzeichnis (mit project.game) als Arbeitsbereich der Werkzeuge; path darf absolut sein, ein
  Pfadteil .. ist abgelehnt. Der Aufrufer leert vorher die Welt (clear-world). true oder nil und die Ursache; bei
  einem Fehler bleibt der bisherige Arbeitsbereich geöffnet."
  (if (c.engine_open_workspace (or path ""))
      true
      (values nil (text (c.engine_open_workspace_error)))))

(fn workspace-directory []
  "Projektwurzel des Arbeitsbereichs ohne Schrägstrich am Ende; nil, wenn keine geöffnet ist."
  (text (c.engine_workspace_directory)))

(fn game-directory []
  "Verzeichnis des laufenden Spiels oder der Anwendung ohne Schrägstrich am Ende (ohne Arbeitsbereich und Engine); nil
  ohne Spiel."
  (text (c.engine_game_directory)))

{: game-directory : list-directory : list-directory-absolute : home-directory : file-info : file-info-absolute : workspace-file : open-workspace : workspace-directory}
