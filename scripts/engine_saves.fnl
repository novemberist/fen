;; Teil des Moduls engine: Spielstandordner und Szenenangaben der Projektdatei, Engine-Seite api_saves.f90.
(local c (require :engine_c))
(local {: text} (require :engine_base))

(fn save-directory [name create]
  "Spielstandordner mit / am Ende; name ist nil oder ein einzelner sicherer Unterordnername.
  create=true legt ihn an, sonst wird nur der Pfad ermittelt. Fehler liefern nil."
  (text (c.engine_save_directory (or name "") (= create true))))

(fn project-setting [name]
  "Szenenangabe der Projektdatei project.game als Text: \"start-scene\" oder \"scenes\"; nil, wenn das Projekt sie
  nicht nennt."
  (text (c.engine_project_setting name)))

(fn project-default [name]
  "Wirksamer Vorgabewert einer Angabe der Projektdatei, wenn keine Zeile sie nennt (width, height, max-fps …), als
  Text aus derselben Stelle wie der Leser der Projektdatei; nil ohne Vorgabe."
  (text (c.engine_project_default name)))

{: save-directory : project-setting : project-default}
