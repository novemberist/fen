;; Herkunft eines Namens im Skripteditor. Ob ein Name an einer Stelle einer Standardschicht gehört (ohne Kopf über die
;; automatischen Importe oder mit Kopf `(local {: name} (require :schicht))`), exakt über Fennel; die Code-Hilfe
;; (ui_widgets_code_hover) zeigt es im Hinweisfenster. Ein eigener Name der Datei (local, var, fn, Parameter, auch
;; einer, der einen Schichtnamen verdeckt) gehört keiner Schicht.
;;
;;   (local origin (require :ui_widgets_code_origin))
;;   (origin.exact? text)                ; ob Fennel hier exakt antworten kann (sonst vorsichtige Regel)
;;   (origin.lookup text caret holder)   ; {:name :export :layer} oder nil und :limit/:unknown; holder merkt die
;;                                       ; Übersetzung je Editor (Reiter) und Textstand
;;   (origin.names)                      ; Name -> Schicht (Satz A)
;;
;; Daten: die Liste der Exporte aus dem Bau (`_layer_names.lua`, tools/layer_names.lua, scripts/auto_import.lua). Ob
;; der Name an der Stelle der Schicht gehört, sagt Fennel selbst: Der Text wird mit dem Vorspann der automatischen
;; Importe übersetzt, und jedes benutzte Symbol trägt danach sein bindendes Symbol (`referent`). Übersetzt wird erst,
;; wenn der Hinweis fällig ist, und einmal je Textstand; ohne Fennel (Paket ohne Fennel-Laufzeit), über MAX-BYTES und
;; mit eigenen Makros entscheidet die vorsichtige Regel der Code-Hilfe.
;; Sicher statt vollständig: eine Schicht wird nur genannt, wo die Bindung es belegt; im Zweifel nichts.
(local engine (require :engine))

(local LIST-MODULE "_layer_names")
(local LIST-FALLBACK "build/scripts/_layer_names.lua")

;; Zeichen eines Fennel-Namens: alles außer Leerraum und Trennzeichen.
(local NAME-BYTE "[^%s%(%)%[%]{}\"';,`~@]")

;; Modulzustand: nicht F5-fest gebraucht (die Liste und die Tabellen liest der nächste Zugriff neu).
(local cache {:auto nil :list nil :layers nil :analyses 0})

;; Größengrenze der Analyse: Eine Übersetzung samt Auflösung kostet grob 4 ms je KB (Richtwert unter Last: 18 KB 65 bis
;; 110 ms, 166 KB rund 0,5 s). Darüber gilt die vorsichtige Regel der Code-Hilfe; nur die Form um die Marke zu
;; übersetzen gäbe ohne die Definitionen der übrigen Datei falsche Antworten.
(local MAX-BYTES 60000)
;; Zeitgrenze einer Analyse (Makros des Projekts laufen beim Übersetzen; eine Endlosschleife darf den Editor nicht
;; hängen): Zählhaken alle HOOK-COUNT Anweisungen, Abbruch nach LIMIT-SECONDS Prozesszeit. JIT ist für die Dauer aus,
;; sonst riefen übersetzte Schleifen den Haken nie.
(local LIMIT-SECONDS 2)
(local HOOK-COUNT 10000)
(local LIMIT-MESSAGE "ui_widgets_code_origin: Zeitgrenze")

(fn auto []
  "scripts/auto_import.lua (reines Lua) oder false, wenn es fehlt."
  (when (= cache.auto nil)
    (let [(ok module) (pcall require :auto_import)]
      (set cache.auto (if (and ok (= (type module) :table)) module false))
      (when cache.auto
        (set cache.layers {})
        (each [_ layer (ipairs cache.auto.LAYERS)] (tset cache.layers layer true)))))
  cache.auto)

(fn list-path []
  (or (package.searchpath LIST-MODULE package.path)
      (let [found (engine.asset-file LIST-FALLBACK)]
        (if (and found (not= found "")) found LIST-FALLBACK))))

(fn layer-list []
  "Die Liste der automatischen Importe ({:names Name -> Schicht :ambiguous …}), abgeglichen mit den geladenen
  Schichten wie im Entwicklungsmodus; eine leere Liste, wenn sie fehlt."
  (let [module (auto)]
    (when (and module (= cache.list nil))
      (let [(ok list) (pcall module.load_names (list-path))]
        (set cache.list (if ok list false))))
    (if (and module cache.list)
        (let [(ok fresh) (pcall module.refresh cache.list package.loaded)]
          (if ok fresh cache.list))
        {:names {} :ambiguous {}})))

(fn names [] (. (layer-list) :names))

(fn name-at [text caret]
  "Der Name an der Marke oder direkt vor ihr: Name, erstes Byte (ab 1); nil ohne Namen."
  (var low (+ caret 1))
  (var high caret)
  (while (and (> low 1) (: (text:sub (- low 1) (- low 1)) :match NAME-BYTE)) (set low (- low 1)))
  (while (and (< high (length text)) (: (text:sub (+ high 1) (+ high 1)) :match NAME-BYTE)) (set high (+ high 1)))
  (when (<= low high)
    (values (text:sub low high) low)))

;; Ein umbenannter Kopf {:spawn make}: der Exportname zum eigenen Namen, wenn er in der Liste steht.
(fn renamed-key [text name list]
  (let [pattern (.. ":(" NAME-BYTE "+)%s+" (name:gsub "%p" "%%%0") "[%s}]")
        key (text:match pattern)]
    (when (and key (. list key)) key)))

;; --- Erster Satz eines Docstrings (Unterzeile der Vorschlagsliste) ---

;; Abkürzungen, an denen kein Satz endet (sonst schnitte „z. B.“ nach „z.“ ab).
(local ABBREVIATIONS {:z true :B true :u true :a true :d true :h true :bzw true :ca true :vgl true :usw true
                      :etc true :ggf true :evtl true :inkl true :Nr true :max true :min true :s true :o true :ä true
                      :e true :i true :S true :bspw true :sog true})

(fn first-sentence [description]
  "Erster Satz einer Beschreibung, nil für leere oder nichtssagende („generisch“, „Konstruktor“); „generisch: …“
  verliert das Vorwort. Kein Satzende nach Abkürzungen und nach einer Zahl vor einem großen Buchstaben (Ordnungszahl)."
  (let [trimmed (-> description (: :gsub "^%s+" "") (: :gsub "%s+$" ""))
        text (or (trimmed:match "^generisch:%s*(.*)$") trimmed)]
    ;; Vergleich mit Wörtern der erzeugten Tabelle, kein Text der Oberfläche
    (when (and (not= text "") (not= text "generisch") (not (text:match "^Konstruktor[%.:]?$"))) ; lang-ok (Tabellenwort)
      (var cut nil)
      (var from 1)
      (while (not cut)
        (let [(at stop) (text:find "[%.!?]%s+" from)]
          (if (not at)
              (set cut (length text))
              (let [before (text:sub 1 (- at 1))
                    word (or (before:match "([%a\128-\255]+)$") "")
                    number (before:match "%d$")
                    next-char (text:sub (+ stop 1) (+ stop 1))]
                (if (or (and (= (text:sub at at) ".") (. ABBREVIATIONS word))
                        (and (= (text:sub at at) ".") number (next-char:match "%u")))
                    (set from (+ stop 1))
                    (set cut at))))))
      (text:sub 1 cut))))

;; --- Bindung an der Stelle (Fennel) ---

(fn require-of [fennel value]
  "Die Schicht von (require :schicht) aus Satz A, sonst nil."
  (when (and (fennel.list? value) (fennel.sym? (. value 1)) (= (tostring (. value 1)) "require")
             (= (type (. value 2)) :string) (. cache.layers (. value 2)))
    (. value 2)))

(fn header-forms [fennel text]
  "Kopfformen der obersten Ebene, die aus einer Standardschicht auspacken: {:target Ziel :layer Schicht}. Auch in zwei
  Schritten: (local game-ui (require :ui_game)) und danach (local {: hud} game-ui)."
  (let [forms []
        aliases {}]
    (pcall (fn []
             (each [ok form (fennel.parser text)]
               (when (and ok (fennel.list? form) (fennel.sym? (. form 1)) (= (tostring (. form 1)) "local"))
                 (let [target (. form 2)
                       value (. form 3)
                       layer (or (require-of fennel value)
                                 (and (fennel.sym? value) (. aliases (tostring value))))]
                   (when layer
                     (if (fennel.sym? target)
                         (tset aliases (tostring target) layer)
                         (table.insert forms {: target : layer}))))))))
    forms))

(fn header-name [fennel forms referent]
  "Schicht und Exportname, wenn eine Kopfform das bindende Symbol auspackt ({: name} oder {:name eigener})."
  (var hit nil)
  (each [_ form (ipairs forms) &until hit]
    (let [target form.target]
      (when (and (= (type target) :table) (not (fennel.sym? target)) (not (fennel.list? target)))
        (each [key value (pairs target)]
          ;; Die Kopfformen stammen aus einem eigenen Lesen desselben Texts: gleich ist das Symbol an derselben Stelle.
          (when (and (= (type key) :string) (fennel.sym? value) (= value.bytestart referent.bytestart))
            (set hit [form.layer key]))))))
  (when hit (values (. hit 1) (. hit 2))))

(fn allowed-globals []
  "Eine KOPIE der erlaubten Globalen (Fennels global hängt neue Namen an die übergebene Liste an; das bloße Ansehen
  einer Datei änderte sonst die Prüfliste des Prozesses)."
  (let [source (rawget _G :engine_allowed_globals)
        list (when (= (type source) :function) (source))]
    (when (= (type list) :table)
      (icollect [_ name (ipairs list)] name))))

(fn compile-time? [compiler scope]
  "Ob der Bereich zur Übersetzungszeit gehört (Makrokörper, eval-compiler): dort gelten Fennels Namen, nie die Schichten."
  (var at scope)
  (var hit false)
  (while (and at (not hit))
    (when (rawequal at compiler.scopes.compiler) (set hit true))
    (set at at.parent))
  hit)

(fn guarded [f]
  "Führt f mit Zeitgrenze aus (Zählhaken, JIT aus, vorhandener Haken und JIT danach wie vorher). Liefert ok, Wert und
  ob die Grenze griff."
  (let [(old-hook old-mask old-count) (debug.gethook)
        jit-lib (rawget _G :jit)
        jit-on (and jit-lib (jit-lib.status))
        start (os.clock)
        state {:limited false}]
    (when jit-on (jit-lib.off))
    (debug.sethook (fn []
                     (when (> (- (os.clock) start) LIMIT-SECONDS)
                       (set state.limited true)
                       (error LIMIT-MESSAGE 0)))
                   "" HOOK-COUNT)
    (let [(ok value) (pcall f)]
      (debug.sethook)
      (when old-hook (debug.sethook old-hook old-mask old-count))
      (when jit-on (jit-lib.on))
      (values ok value state.limited))))

;; Texte mit eigenen Makros (macro, macros, eval-compiler, require-macros, include, import-macros eines anderen als der
;; Standardmakromodule) übersetzt die Analyse nicht: Die Übersetzung führte Code des Projekts aus (eine Schleife im
;; Makro hängte den Editor). Die Zeitgrenze (guarded) bleibt als zweite Sicherung.
(fn own-macros? [text]
  (let [module (auto)
        trusted (collect [_ entry (ipairs module.MACRO_MODULES)] (values (. entry 1) true))]
    (var own (or (not= nil (text:find "%(macros?[%s%)]")) (not= nil (text:find "eval%-compiler" 1))
                 (not= nil (text:find "require%-macros" 1)) (not= nil (text:find "%(include[%s%)]"))))
    (var from 1)
    (while (and (not own) from)
      (let [(at stop) (text:find "%(import%-macros[%s%)]" from)]
        (if (not at)
            (set from nil)
            (let [source (text:match "^%s*%b{}%s*[:\"]([^%s%)\"]+)" (+ stop 0))]
              (when (not (and source (. trusted source))) (set own true))
              (set from (+ stop 1))))))
    own))

(fn analyse [text]
  "Übersetzt den Text samt Vorspann einmal mit einem Plugin, das jedes benutzte Symbol nach seinem ersten Byte merkt.
  Liefert {:prelude :offset :symbols :compile-time :forms :resolved :definitions :allowed :fennel}, {:limit true}
  nach der Zeitgrenze, {:too-big true} über MAX-BYTES oder false (ohne Fennel)."
  (let [(has fennel) (pcall require :fennel)
        module (auto)]
    (if (not (and has module))
        false
        (> (length text) MAX-BYTES)
        {:too-big true}
        (own-macros? text)
        {:own-macros true}
        (let [compiler (require :fennel.compiler)
              compile (. compiler :compile-string)
              allowed (allowed-globals)
              symbols {}
              compile-time {}
              plugin {:name "code-origin" :versions [fennel.version]
                      :symbol-to-expression (fn [symbol scope]
                                              (when symbol.bytestart
                                                (tset symbols symbol.bytestart symbol)
                                                (when (compile-time? compiler scope)
                                                  (tset compile-time symbol.bytestart true))))}
              (ok result limited)
              (guarded
               (fn []
                 ;; Vorspann wie beim Übersetzen der Datei; scheitert die Auflösung (Tippfehler, mehrdeutig, Verwendung
                 ;; vor der Definition), wird ohne Vorspann übersetzt und freie Namen zählen nur eingeschränkt (lookup).
                 (let [(resolved prelude) (pcall module.resolve fennel compile text {:allowedGlobals allowed}
                                                 (layer-list))
                       prelude (if (and resolved (= (type prelude) :string)) prelude "")
                       combined (if (= prelude "") text (.. prelude " " text))]
                   (pcall compile combined {:plugins [plugin]})
                   {: prelude :offset (if (= prelude "") 0 (+ (length prelude) 1)) : symbols : compile-time : fennel
                    :resolved (and resolved true)
                    :definitions (module.top_level_definitions fennel text)
                    :forms (header-forms fennel combined)
                    :allowed (collect [_ name (ipairs (or allowed []))] name true)})))]
          (set cache.analyses (+ cache.analyses 1))
          (if limited {:limit true}
              ok result
              false)))))

(fn exact? [text]
  "Ob lookup für diesen Text exakt antworten kann (Code-Hilfe): Fennel ist da (nicht im Paket ohne Fennel-Laufzeit),
  der Text ist nicht größer als MAX-BYTES und hat keine eigenen Makros. Sonst nimmt die Code-Hilfe die vorsichtige Regel
  aus dem Lexer (ui_widgets_code_hover)."
  (let [(has) (pcall require :fennel)]
    (and has (auto) (<= (length text) MAX-BYTES) (not (own-macros? text)))))

(fn analysis-of [text holder]
  (let [last holder.analysis]
    (if (and last (rawequal last.text text))
        last.result
        (let [result (analyse text)]
          (set holder.analysis {: text : result})
          result))))

(fn analysed? [text holder]
  "Ob für diesen Text schon übersetzt wurde (dann kostet lookup nichts)."
  (let [last (and holder holder.analysis)] (and last (rawequal last.text text) true)))

(fn lookup [text caret holder]
  "Herkunft des Namens an der Marke: {:name :export :layer} oder nil (eigener Name, kein Name der Schichten,
  im Zweifel). Zweiter Wert :limit, wenn die Analyse dieses Textstands an der Zeitgrenze abbrach, :unknown, wenn die
  Übersetzung das Symbol nicht erreichte (Fehler oder offene Form davor)."
  (let [holder (or holder {})
        list (names)
        (name start) (name-at (or text "") (or caret 0))
        layer (and name (. list name))
        renamed (and name (not layer) (renamed-key text name list))]
    (when (or layer renamed)
      (let [found (analysis-of text holder)]
        (if (and found found.limit)
            (values nil :limit)
            (let [symbol (and found found.symbols (. found.symbols (+ start found.offset)))]
              (if (not (and symbol (= (tostring symbol) name)))
                  ;; Die Übersetzung kam nicht bis zu dieser Stelle (offene Klammer, Fehler davor): unbekannt. Die
                  ;; Code-Hilfe nimmt dann die vorsichtige Regel des Lexers.
                  (values nil :unknown)
                  (not (. found.compile-time (+ start found.offset)))
                (let [referent symbol.referent
                      fennel found.fennel]
                  (var origin nil)
                  (var export name)
                  (if (= referent nil)
                      ;; frei: nur wenn die Auflösung scheiterte (sonst bände der Vorspann den Namen) und die Datei ihn
                      ;; nirgends selbst definiert (auch nicht nach der Benutzung) und kein erlaubter Globaler
                      (when (and layer (not found.resolved) (not (. found.definitions name)) (not (. found.allowed name)))
                        (set origin layer))
                      (and (= referent.line 1) (<= (or referent.bytestart math.huge) (length found.prelude)))
                      (set origin layer)
                      (let [(from key) (header-name fennel found.forms referent)]
                        (when from
                          (set origin from)
                          (set export key))))
                  (when origin
                    {: name : export :layer origin})))))))))

{: lookup : analysed? : exact? : names : name-at : first-sentence : allowed-globals
 :MAX-BYTES MAX-BYTES :guarded guarded :own-macros? own-macros?
 :analyses (fn [] cache.analyses)
 :reset (fn [] (set cache.list nil))}
