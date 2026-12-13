;; Double-Schnittstelle des Zeit-/Lichtvertrags (api_sky_time.f90), ohne Ergebniszeiger.
(local c (require :engine_c))
(fn sky-configure [enabled manual epoch elapsed rate latitude longitude sea-level north refraction pressure temperature azimuth altitude]
  "Vollständiger, atomarer Zeitstand; numerische Flags 0/1, Winkel in Grad, Zeit in UTC."
  (c.engine_sky_configure enabled manual epoch elapsed rate latitude longitude sea-level north refraction pressure temperature azimuth altitude))
(fn sun-position []
  "Azimut, geometrische Höhe, scheinbare Höhe (Grad) und Entfernung (AE) des aktuellen Spielschritts."
  (values (c.engine_sky_value 18) (c.engine_sky_value 19) (c.engine_sky_value 20) (c.engine_sky_value 21)))
(fn sun-direction []
  "Normierte Weltrichtung zur Sonne im aktuellen Spielschritt."
  (values (c.engine_sky_value 15) (c.engine_sky_value 16) (c.engine_sky_value 17)))
(fn world-time []
  "Epoche in Tagen seit 1999-12-31 UTC, verstrichene Sekunden und Zeitfaktor."
  (values (c.engine_sky_value 3) (c.engine_sky_value 4) (c.engine_sky_value 5)))
(fn sky-time? [] "Ob die neue Zeit-/Lichtsteuerung eingeschaltet ist." (= (c.engine_sky_value 1) 1))
{: sky-configure : sun-position : sun-direction : world-time : sky-time?
 :world-date c.engine_world_date :sky-value c.engine_sky_value
 :sky-restore c.engine_sky_restore}
