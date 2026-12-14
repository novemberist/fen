;; Ausgabe des Spiels im eigenen Fenster in der Konsole des Editors. Das Kind startet mit
;; einem Rohr für Standard- und Fehlerausgabe (engine.process-start … {:output true}); dieses Modul liest es je Schritt
;; ohne Warten, teilt es in Zeilen, bestimmt die Art (Fehler, Warnung, Meldung) und den Verweis (Datei und Zeile einer
;; Fennel- oder Lua-Quelle) und begrenzt, was in die Konsole geht, damit ein Spiel mit print je Schritt den Editor nicht
;; ausbremst. Vertrag: `docs/intern/editor-spielen.md`, „Ausgabe des Spiels“.
;;
;;   (local output (require :editor_play_output))
;;   (set play.output (output.create resolve))      ; resolve: Pfad → {:path :inside} oder nil (editor_code)
;;   (output.read play.output callbacks)          ; je Schritt, solange das Spiel läuft
;;   (output.drain play.output callbacks)         ; beim Ende: den Rest des Rohrs, dann Angefangenes und Zurückgehaltenes
;;
;;   (output.classify "Skriptfehler in update …")  ; :error, :warning oder :message
;;   (output.link "… scripts/main.fnl:6: …" resolve) ; {:path "scripts/main.fnl" :line 6 :inside true} oder nil
;;
;; Rückruf :play-output (Tabelle des Skripts, F5) bekommt je Zeile {:text :kind :fore :link :continued}. Ein Feld
;; :quiet im Zustand nennt den Anfang einer Zeile, die einmal still entfällt (die Meldung des Kanals, den der
;; Editor vergab und selbst nennt).
(local engine (require :engine))
(local {: t} (require :lang))
(local theme (require :ui_theme))

;; Grenzen je Sekunde (60 Schritte): Meldungen und Warnungen, Fehler (eigene, höhere Grenze), alles zusammen (auch das
;; Ausgeben zurückgehaltener Zeilen vor einem Fehler). Die Rückverfolgung eines Fehlers hat höchstens TRACE-LINES Zeilen.
;; Je Schritt höchstens READ-BYTES gelesen (mehr wartet im Rohr; ist es voll, wartet das Kind beim Schreiben); eine Zeile
;; höchstens LINE-BYTES (Rest „ …“), eine Zeile ohne Ende höchstens PARTIAL-BYTES, der Rest bis zum nächsten LF entfällt.
;; Die Gesamtzahl begrenzt die Konsole selbst (4.096 Zeilen, ältere fallen fort).
(local READ-BYTES 16384)
(local LINES-PER-SECOND 120)
(local ERRORS-PER-SECOND 240)
(local SHOWN-PER-SECOND 360)
(local TRACE-LINES 30)
(local WINDOW-STEPS 60)
(local LINE-BYTES 1000)
(local PARTIAL-BYTES 4000)
;; Am Ende: höchstens so viele Lesungen für den Rest des Rohrs (64 × 16 KiB = 1 MiB).
(local DRAIN-READS 64)

(fn create [resolve]
  "Zustand des Lesens: angefangene Zeile, Fenster der Grenzen, Zähler, Ring der zurückgehaltenen Zeilen, ob die letzte
  Zeile zu einem Fehler gehört (Rückverfolgung darunter). resolve (freiwillig) prüft Pfade von Verweisen."
  {:partial "" :window -1 :lines 0 :errors 0 :shown 0 :dropped 0 :cut 0 :skipping false :in-error false
   :trace 0 :total 0 :resolve resolve
   :held-lines [] :held-kinds [] :held-continued [] :held-first 1 :held-count 0})

(fn plain [line]
  "Zeile ohne Farbfolgen des Terminals (ESC [ … m; Fennel markiert so die Fehlerstelle im Codeauszug). Tabulatoren
  (print trennt Werte so) werden vier Leerzeichen; das Zellraster hat kein Zeichen für sie."
  (let [line (if (string.find line "\027" 1 true) (pick-values 1 (string.gsub line "\027%[[%d;]*m" "")) line)]
    (if (string.find line "\t" 1 true) (pick-values 1 (string.gsub line "\t" "    ")) line)))

(fn classify [line]
  "Art einer Zeile der Ausgabe: Fehler beginnen mit „Skriptfehler“, „Skript laden“, „Ladefehler“, „Fehler“, „Error“
  oder „stack traceback“, oder nennen „Compile error“/„Parse error“ (Fennel); Warnungen beginnen mit „Warnung“ oder
  „Warning“; alles andere ist Meldung (print des Spiels)."
  (if (or (line:find "^Skriptfehler") (line:find "^Skript laden") (line:find "^Ladefehler") (line:find "^Fehler") ; lang-ok (Muster der Ausgabe)
          (line:find "^FEHLER") (line:find "^[Ee]rror") (line:find "^ERROR") (line:find "^stack traceback") ; lang-ok (Muster der Ausgabe)
          (line:find "Compile error" 1 true) (line:find "Parse error" 1 true)) ; lang-ok (Muster der Ausgabe)
      :error
      (or (line:find "^[Ww]arnung") (line:find "^WARNUNG") (line:find "^[Ww]arning") (line:find "^WARNING"))
      :warning
      :message))

(fn continuation? [line]
  "Ob eine Zeile nach einem Fehler zu ihm gehört: eingerückt (Rückverfolgung, Codeauszug), leer (Fennel setzt eine
  Leerzeile vor den Auszug), „* Try …“ (Rat von Fennel), „stack traceback:“, „#n …“ (Rückverfolgung von gfortran) oder
  nur Marken „^“."
  (or (= line "") (line:find "^%s") (line:find "^%* ") (line:find "^stack traceback") (line:find "^#%d") ; lang-ok (Muster der Ausgabe)
      (line:find "^[%^%s]+$")))

(local SOURCE-PATTERNS ["%.fnl:(%d+)" "%.lua:(%d+)"])

(fn candidates [line]
  "Mögliche Pfade vor dem ersten „.fnl:Zahl“ oder „.lua:Zahl“, längster zuerst: Sie beginnen am Zeilenanfang oder nach
  Leerraum, Anführungszeichen, Klammer oder Doppelpunkt (Pfade mit Leerzeichen sind so mit dabei)."
  (var found nil)
  (each [_ pattern (ipairs SOURCE-PATTERNS) &until found]
    (let [(start stop number) (line:find pattern)]
      (when start
        (set found {:stop (+ start 3) :number (tonumber number) :ext-start start}))))
  (when found
    (let [list []
          ;; Die Endung reicht bis vor den Doppelpunkt: ".fnl" ist 4 Zeichen.
          last (+ found.ext-start 3)]
      (for [i 1 found.ext-start]
        (let [before (if (= i 1) "" (string.sub line (- i 1) (- i 1)))
              char (string.sub line i i)]
          (when (and (or (= i 1) (before:find "[%s\"'(:]")) (not (char:find "%s")))
            (let [candidate (string.sub line i last)]
              (when (> (length candidate) 4) (table.insert list candidate))))))
      (values list found.number))))

(fn link [line resolve]
  "Verweis einer Zeile: der längste Pfad vor „.fnl:Zahl“ (oder .lua), den resolve als Quelle kennt ({:path :inside}
  oder nil; :ambiguous heißt mehrdeutig, dann kein Verweis). Ohne resolve der kürzeste Pfad ohne Leerzeichen (ohne
  Prüfung im Dateisystem)."
  (let [(list number) (candidates line)]
    (when (and list (> (length list) 0))
      (if resolve
          (do (var result nil)
              (var stop false)
              (each [_ candidate (ipairs list) &until stop]
                (let [resolved (resolve candidate)]
                  (if (= resolved :ambiguous) (set stop true)
                      resolved (do (set result {:path resolved.path :inside resolved.inside :line number})
                                   (set stop true)))))
              result)
          {:path (. list (length list)) :line number}))))

(fn say [callbacks entry]
  (let [action (and callbacks (. callbacks :play-output))]
    (when action (action entry))))

(fn shorten [line]
  "Kürzt eine überlange Zeile an einer Zeichengrenze (UTF-8) und hängt „ …“ an."
  (if (<= (length line) LINE-BYTES)
      line
      (do (var cut LINE-BYTES)
          ;; Folgebytes (10xxxxxx) nicht zerschneiden.
          (while (and (> cut 1) (let [byte (string.byte line (+ cut 1))] (and byte (>= byte 128) (< byte 192))))
            (set cut (- cut 1)))
          (.. (string.sub line 1 cut) " …"))))

(fn report-dropped [state callbacks]
  "Meldet Verlorenes als Warnung (höchstens je eine Zeile je Sekunde): Zeilen über der Grenze und Zeilen ohne Ende, deren
  Rest entfiel."
  (when (> state.dropped 0)
    (say callbacks {:text (t :app.play.output_dropped {:count (tostring state.dropped)
                                                        :limit (tostring LINES-PER-SECOND)})
                    :kind :warning :fore (theme.cell-index :warning)})
    (set state.dropped 0))
  (when (> state.cut 0)
    (say callbacks {:text (t :app.play.output_cut {:count (tostring state.cut) :limit (tostring PARTIAL-BYTES)})
                    :kind :warning :fore (theme.cell-index :warning)})
    (set state.cut 0)))

(fn show [state callbacks line kind continued]
  "Gibt eine Zeile der Ausgabe an die Konsole (Rückruf :play-output) und zählt sie."
  (set state.shown (+ state.shown 1))
  (if (= kind :error) (set state.errors (+ state.errors 1)) (set state.lines (+ state.lines 1)))
  ;; Zeilen der Rückverfolgung stehen eingerückt unter dem Fehler, ohne zweiten Vorsatz.
  (say callbacks {:text (if continued (.. "    " (pick-values 1 (string.gsub line "^%s+" ""))) (t :app.play.game_output {:text line}))
                  :kind kind
                  :fore (if (= kind :error) (theme.cell-index :error)
                            (= kind :warning) (theme.cell-index :warning)
                            nil)
                  :link (when (not= kind :message) (link line state.resolve))
                  :continued continued}))

(fn flush-held [state callbacks]
  "Gibt die zurückgehaltenen Zeilen in ihrer Folge aus, solange die Gesamtgrenze reicht (der Rest zählt als verloren),
  und leert den Ring (drei Felder: keine Tabelle je Zeile, kein Verschieben)."
  (for [i 0 (- state.held-count 1)]
    (let [slot (+ 1 (% (+ state.held-first -1 i) LINES-PER-SECOND))]
      (if (< state.shown SHOWN-PER-SECOND)
          (show state callbacks (. state.held-lines slot) (. state.held-kinds slot) (. state.held-continued slot))
          (set state.dropped (+ state.dropped 1)))))
  (set state.held-first 1)
  (set state.held-count 0))

(fn hold [state line kind continued]
  "Hält eine Zeile über der Grenze zurück; ist der Ring voll (LINES-PER-SECOND), fällt die älteste fort (gezählt)."
  (let [slot (+ 1 (% (+ state.held-first -1 state.held-count) LINES-PER-SECOND))]
    (tset state.held-lines slot line)
    (tset state.held-kinds slot kind)
    (tset state.held-continued slot continued)
    (if (< state.held-count LINES-PER-SECOND)
        (set state.held-count (+ state.held-count 1))
        (do (set state.held-first (+ 1 (% state.held-first LINES-PER-SECOND)))
            (set state.dropped (+ state.dropped 1))))))

(fn new-window [state callbacks]
  "Beginnt ein neues Fenster: Verlorenes melden, die Zählung neu beginnen, die zurückgehaltenen Zeilen zeigen."
  (report-dropped state callbacks)
  (set state.lines 0)
  (set state.errors 0)
  (set state.shown 0)
  (flush-held state callbacks))

(fn next-window [state callbacks]
  "Mit jedem neuen Fenster von 60 Schritten new-window."
  (let [window (math.floor (/ (engine.raw.engine_step_number) WINDOW-STEPS))]
    (when (not= window state.window)
      (set state.window window)
      (new-window state callbacks))))

(fn emit [state callbacks raw]
  "Eine fertige Zeile der Ausgabe: Art, Fortsetzung eines Fehlers (höchstens TRACE-LINES, der Rest zählt als verloren),
  Verweis; sie folgt nur einem gezeigten Fehler. Fehler gehen bis ERRORS-PER-SECOND sofort durch, vorher das Zurückgehaltene (Folge bleibt); Meldungen bis
  LINES-PER-SECOND, solange nichts zurückgehalten ist. Darüber hält der Ring die neuesten LINES-PER-SECOND zurück (wie
  ein Terminal, das das Ende zeigt); ältere gehen verloren und werden gezählt."
  (let [line (shorten (plain (if (= (string.byte raw -1) 13) (string.sub raw 1 -2) raw)))
        continued (and state.in-error (continuation? line) true)
        kind (if continued :error (classify line))]
    (if continued
        (set state.trace (+ state.trace 1))
        (do (set state.in-error (= kind :error))
            (set state.trace 0)))
    (set state.total (+ state.total 1))
    ;; Eine Rückverfolgung wird nie zurückgehalten: Sie folgt direkt ihrem gezeigten Fehler (bis TRACE-LINES und
    ;; den Grenzen) oder entfällt gezählt; so steht keine Rückverfolgung ohne ihren Fehler in der Konsole.
    (if continued
        (if (and state.head-shown (<= state.trace TRACE-LINES) (< state.errors ERRORS-PER-SECOND)
                 (< state.shown SHOWN-PER-SECOND))
            (show state callbacks line kind continued)
            (set state.dropped (+ state.dropped 1)))
        (= kind :error)
        (if (and (< state.errors ERRORS-PER-SECOND) (< state.shown SHOWN-PER-SECOND))
            (do (flush-held state callbacks)
                (if (< state.shown SHOWN-PER-SECOND)
                    (do (show state callbacks line kind continued)
                        (set state.head-shown true))
                    (do (hold state line kind continued)
                        (set state.head-shown false))))
            (do (hold state line kind continued)
                (set state.head-shown false)))
        (and (< state.lines LINES-PER-SECOND) (< state.shown SHOWN-PER-SECOND) (= state.held-count 0))
        (show state callbacks line kind continued)
        (hold state line kind continued))))

(fn take [state callbacks chunk]
  "Hängt ein gelesenes Stück an die angefangene Zeile und gibt jede fertige Zeile weiter. Eine Zeile ohne Ende, die
  über PARTIAL-BYTES wächst, geht mit ihrem Anfang hinaus; ihr Rest bis zum nächsten LF entfällt (gezählt)."
  (var text chunk)
  (when state.skipping
    (let [stop (string.find text "\n" 1 true)]
      (if stop
          (do (set state.skipping false) (set text (string.sub text (+ stop 1))))
          (set text ""))))
  (set text (.. state.partial text))
  (var start 1)
  (var stop (string.find text "\n" start true))
  (while stop
    (let [line (string.sub text start (- stop 1))]
      ;; Eine Zeile, die der Editor selbst meldet (der Kanal des Kindes), einmal still übergehen: Sie beginnt mit
      ;; :quiet, gefolgt von einem Leerzeichen oder dem Ende (der Rest darf sich ändern).
      (if (and state.quiet (= (string.sub line 1 (length state.quiet)) state.quiet)
               (let [next (string.sub line (+ (length state.quiet) 1) (+ (length state.quiet) 1))]
                 (or (= next "") (= next " "))))
          (set state.quiet nil)
          (emit state callbacks line)))
    (set start (+ stop 1))
    (set stop (string.find text "\n" start true)))
  (set state.partial (string.sub text start))
  (when (> (length state.partial) PARTIAL-BYTES)
    (emit state callbacks (string.sub state.partial 1 PARTIAL-BYTES))
    (set state.partial "")
    (set state.skipping true)
    (set state.cut (+ state.cut 1))))

(fn read [state callbacks]
  "Je Schritt: liest ohne Warten, was im Rohr steht (höchstens READ-BYTES), und gibt die fertigen Zeilen weiter.
  Liefert true, sobald das Rohr zu Ende ist."
  (next-window state callbacks)
  (let [(chunk done) (engine.process-output READ-BYTES)]
    (when chunk (take state callbacks chunk))
    done))

(fn close [state callbacks]
  "Beim Ende: das Zurückgehaltene in einem frischen Fenster zeigen und Verlorenes melden (auch das beim Zeigen)."
  (new-window state callbacks)
  (report-dropped state callbacks))

(fn drain [state callbacks]
  "Beim Ende des Spiels: den Rest des Rohrs lesen (begrenzt), die angefangene Zeile ausgeben und mit einem frischen
  Fenster das Zurückgehaltene (so steht das Ende des Spiels in der Konsole), Verlorenes melden."
  (var done false)
  (for [_ 1 DRAIN-READS &until done]
    (let [(chunk finished) (engine.process-output READ-BYTES)]
      (when chunk (take state callbacks chunk))
      (set done (or finished (not chunk)))))
  (when (and (not= state.partial "") (not state.skipping))
    (emit state callbacks state.partial))
  (set state.partial "")
  (close state callbacks))

{: create : classify : link : candidates : continuation? : plain : read : drain : close : shorten : hold : take
 : emit : flush-held : new-window : next-window : READ-BYTES : LINES-PER-SECOND : ERRORS-PER-SECOND : SHOWN-PER-SECOND : TRACE-LINES
 : LINE-BYTES : PARTIAL-BYTES}
