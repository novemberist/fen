;; Schalter und Werte aus der Umgebung, für Drehbücher, Messskripte und Spielwiesen:
;;   (switch? :FEN_UNATTENDED)     ob der Schalter an ist
;;   (setting :SWARM_COUNT 10000)  ein Wert mit Vorgabe: eine Zahl, wenn die Vorgabe eine ist, sonst der Text
;; Der Grund für dieses Modul: In Lua ist auch eine leere Zeichenkette wahr. (os.getenv :X) schaltet deshalb mit
;; „X=“ ein, und (when (os.getenv :X) ...) ebenso mit „X=0“. Hier gelten leer, 0, false, off und no als aus.
;; Braucht keine Engine und läuft auch unter LuaJIT allein.

(local off-words {"" true "0" true :false true :off true :no true})

(fn switch? [name default]
  "Ob die Umgebungsvariable name als Schalter an ist. Ist sie nicht gesetzt, gilt default (ohne Angabe: aus); leer,
  0, false, off und no (gleich wie geschrieben) heißen aus, alles andere an."
  (let [value (os.getenv name)]
    (if (= value nil)
        (= default true)
        (not (. off-words (string.lower value))))))

(fn setting [name default]
  "Der Wert der Umgebungsvariable name. Ist sie nicht gesetzt oder leer, gilt default (ohne Angabe nil). Ist default
  eine Zahl, kommt eine Zahl zurück; was sich nicht als Zahl lesen lässt, meldet eine Zeile, und es gilt default."
  (let [value (os.getenv name)]
    (if (or (= value nil) (= value ""))
        default
        (= (type default) :number)
        (let [number (tonumber value)]
          (when (= number nil)
            (print (.. "Schalter " name " erwartet eine Zahl, nicht „" value "“; es gilt " default)))
          (or number default))
        value)))

{: switch? : setting}
