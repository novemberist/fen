;; Lädt jedes Modul unter scripts/ einmal über require und nennt, was scheitert. Ausgenommen sind Makromodule
;; (*-macros, laufen nur im Compiler), Startskripte (main, hello: legen init und update an), Prüfskripte (test_*) und
;; die Lua-Teile des Starts (dev_bootstrap, runtime_fennel, load_timing: richten die VM ein, die Engine lädt sie selbst).
(local skip {:main true :hello true :dev_bootstrap true :runtime_fennel true :load_timing true})

(fn module-names []
  "Die Namen aller Module unter scripts/ in fester Folge."
  (let [names []
        listing (io.popen "ls scripts")]
    (each [file (listing:lines)]
      (let [name (or (file:match "^(.+)%.fnl$") (file:match "^(.+)%.lua$"))]
        (when (and name (not (. skip name)) (not (name:match "%-macros$")) (not (name:match "^test_")))
          (table.insert names name))))
    (listing:close)
    (table.sort names)
    names))

(fn forget-broken []
  "Vergisst Module, deren Laden abbrach: LuaJIT hält für sie eine Marke in package.loaded, und jedes weitere require
  meldete nur „loop or previous error“ statt des eigentlichen Fehlers."
  (each [name value (pairs package.loaded)]
    (when (= (type value) :userdata) (tset package.loaded name nil))))

(fn _G.init []
  (let [failed []
        names (module-names)]
    (each [_ name (ipairs names)]
      (let [(ok message) (pcall require name)]
        (when (not ok)
          (forget-broken)
          (table.insert failed name)
          ;; Höchstens zehn Zeilen: Ein Fehler in einem Grundmodul ließe sonst jedes scheitern.
          (when (<= (length failed) 10)
            (print (.. "require_all: " name " scheitert: " (: (tostring message) :match "^[^\n]*")))))))
    ;; Ohne gefundene Module (falsches Arbeitsverzeichnis) gäbe es sonst nichts zu prüfen und doch ein „alle“.
    (if (= (length names) 0)
        (print "require_all: keine Module unter scripts/ gefunden")
        (= (length failed) 0)
        (print (.. "require_all: alle " (length names) " Module geladen"))
        (print (.. "require_all: " (length failed) " von " (length names) " Modulen scheitern")))))
