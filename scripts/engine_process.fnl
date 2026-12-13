;; Teil des Moduls engine: ein Kindprozess im Entwicklungsmodus. Der Editor startet damit das Spiel in einem eigenen
;; Fenster (Engine-Seite api_process.f90 und process_control.f90; SDL3-Prozess-API). Höchstens ein Kind je Prozess;
;; kein Shell-Aufruf. Zustand und Ursachen sind Ereignisarbeit, nicht je Schritt: Nur process-state und
;; process-exit-code dürfen je Bild laufen und legen nichts an.
;; Dazu der Auftrag (job-*): ein Werkzeug neben dem Spielplatz, in eigener Sitzung, Ausgabe in eine Datei; Stoppen
;; trifft auch seine Enkel.
(local c (require :engine_c))
(local {: text} (require :engine_base))

(fn process-program []
  "Pfad des laufenden Programms: Ordner aus SDL_GetBasePath, Name aus dem Aufruf. Damit startet der Editor dieselbe
  Programmdatei als Spiel. nil und die Ursache, wenn SDL keinen Ordner nennt."
  (let [path (text (c.engine_process_program))]
    (if path
        path
        (values nil (text (c.engine_process_error))))))

(fn process-start [program arguments options]
  "Startet program mit der Argumentliste arguments in einem eigenen Fenster, ohne Shell: Jede Zeichenkette der Liste
  wird genau ein Argument. Nur im Entwicklungsmodus (ohne --release); höchstens ein Kind, ein beendetes wird zuvor
  freigegeben, ein laufendes führt zum Fehlschlag. true oder nil und die Ursache. options
  {:output true} leitet Standard- und Fehlerausgabe des Kindes in ein Rohr, das process-output liest."
  (let [joined (table.concat (or arguments []) "\n")
        captured (and options options.output)]
    (if (if captured
            (c.engine_process_start_captured (or program "") joined)
            (c.engine_process_start (or program "") joined))
        true
        (values nil (text (c.engine_process_error))))))

(fn process-state []
  "Zustand des Kindes, ohne zu warten: :none (keines), :running (läuft) oder :finished (beendet). Ein beendetes Kind
  behält seinen Code, bis process-forget es freigibt; der Aufruf fragt bei SDL nach."
  (let [state (c.engine_process_state)]
    (if (= state 0) :none (if (= state 1) :running :finished))))

(fn process-running? []
  "Ob gerade ein Kind läuft."
  (= (c.engine_process_state) 1))

(fn process-finished? []
  "Ob ein Kind beendet ist und sein Code bereitsteht."
  (= (c.engine_process_state) 2))

(fn process-exit-code []
  "Code des beendeten Kindes (bei einem Signal der negative Signalwert); -256, wenn ihn der Kern eingesammelt hat und
  der Code verloren ist (SIGCHLD ignoriert); nil, solange es läuft oder keines geführt wird."
  (when (= (process-state) :finished)
    (c.engine_process_exit_code)))

(fn process-stop [force]
  "Bittet das laufende Kind zu enden: force false geordnet, true sofort. Das Ende erscheint mit dem nächsten
  process-state. true oder nil und die Ursache (kein Kind, bereits beendet, SDL lehnt ab)."
  (let [hard (if force true false)]
    (if (c.engine_process_stop hard)
        true
        (values nil (text (c.engine_process_error))))))

(fn process-wait [milliseconds]
  "Wartet höchstens milliseconds auf das Ende des Kindes (Ereignisarbeit, nicht je Schritt): true, wenn es beendet
  ist (auch schon vorher); nil und die Ursache ohne Kind oder nach Ablauf der Zeit."
  (if (c.engine_process_wait (or milliseconds 0))
      true
      (values nil (text (c.engine_process_error)))))

(fn process-forget []
  "Gibt ein beendetes Kind frei und vergisst seinen Code; ein laufendes wird abgelehnt. Ohne Kind ohne Wirkung und
  Erfolg. true oder nil und die Ursache."
  (if (c.engine_process_forget)
      true
      (values nil (text (c.engine_process_error)))))

(fn process-output [max-bytes]
  "Liest ohne Warten höchstens max-bytes (Vorgabe 16384 wie der Editor je Schritt) der Ausgabe des Kindes nach process-start
  mit {:output true}: Text (Zeilen mit LF; eine Zeile kann über zwei Aufrufe reichen) oder nil, wenn gerade nichts da
  ist. Zweiter Wert true, sobald das Rohr zu Ende ist (Kind beendet, alles gelesen) oder es keines gibt."
  (let [chunk (text (c.engine_process_output (or max-bytes 16384)))]
    (values chunk (c.engine_process_output_done))))

(fn process-error []
  "Ursache des letzten Fehlers der Prozess-Funktionen; nil, wenn es keinen gab."
  (text (c.engine_process_error)))

;; Ausgabedatei des zuletzt gestarteten Auftrags für job-output. Sie liegt in _G, damit sie F5 übersteht (der Auftrag
;; selbst gehört zur Engine und übersteht F5 ebenso).
(local OUTPUT-KEY "__engine_job_output")

(fn newline-in [arguments]
  "Das erste Argument mit einem Zeilenumbruch oder nil."
  (var found nil)
  (each [_ argument (ipairs (or arguments [])) &until found]
    (when (string.find (tostring argument) "\n" 1 true) (set found argument)))
  found)

(fn job-start [program arguments log-path]
  "Startet program mit der Argumentliste arguments als Auftrag neben dem Spielplatz von process-start: ohne Shell, in
  eigener Sitzung, Standard- und Fehlerausgabe in die Datei log-path (angelegt oder geleert; der Ordner muss bestehen).
  Nur im Entwicklungsmodus; höchstens ein Auftrag, ein beendeter wird zuvor freigegeben, ein laufender führt zum
  Fehlschlag (\"läuft noch\"). Höchstens 64 Argumente; eines mit Zeilenumbruch wird abgelehnt. true oder nil und die
  Ursache."
  (if (newline-in arguments)
      (values nil "Auftrag: Ein Argument enthält einen Zeilenumbruch; das lässt sich nicht als ein Argument übergeben.")
      (let [joined (table.concat (or arguments []) "\n")]
        (if (c.engine_job_start (or program "") joined (or log-path ""))
            (do (rawset _G OUTPUT-KEY log-path) true)
            (values nil (text (c.engine_job_error)))))))

(fn job-output [count]
  "Die letzten count nicht leeren Zeilen (Vorgabe 5) der Ausgabedatei des zuletzt gestarteten Auftrags, älteste zuerst;
  auch nach job-forget, bis der nächste Auftrag startet. Eine leere Liste, wenn es keinen gab oder die Datei fehlt.
  Ereignisarbeit, nicht je Schritt: liest die ganze Datei."
  (let [path (rawget _G OUTPUT-KEY)
        handle (and path (io.open path "rb"))
        all (if handle (handle:read "*a") "")
        lines []
        wanted (or count 5)]
    (when handle (handle:close))
    (each [line (string.gmatch all "[^\n]+")]
      (when (string.find line "%S") (table.insert lines line)))
    (let [result []]
      (for [i (math.max 1 (+ (- (length lines) wanted) 1)) (length lines)]
        (table.insert result (. lines i)))
      result)))

(fn job-state []
  "Zustand des Auftrags, ohne zu warten: :none, :running oder :finished. Darf je Schritt laufen und legt nichts an."
  (let [state (c.engine_job_state)]
    (if (= state 0) :none (if (= state 1) :running :finished))))

(fn job-exit-code []
  "Code des beendeten Auftrags (bei einem Signal der negative Signalwert); nil, solange er läuft oder keiner geführt
  wird; -256, wenn ihn der Kern eingesammelt hat und der Code verloren ist (SIGCHLD vom Starter ignoriert)."
  (when (= (c.engine_job_state) 2)
    (c.engine_job_exit_code)))

(fn job-stop [force]
  "Bittet den Auftrag samt seiner Prozessgruppe (auch Enkel) zu enden: force false geordnet (SIGTERM), true sofort
  (SIGKILL). Blockiert nicht; das Ende zeigt job-state. true oder nil und die Ursache."
  (if (c.engine_job_stop (if force true false))
      true
      (values nil (text (c.engine_job_error)))))

(fn job-forget []
  "Gibt einen beendeten Auftrag frei; ein laufender wird abgelehnt. Ohne Auftrag ohne Wirkung. true oder nil und die
  Ursache."
  (if (c.engine_job_forget)
      true
      (values nil (text (c.engine_job_error)))))

(fn job-error []
  "Ursache des letzten Fehlers der Auftragsfunktionen; nil, wenn es keinen gab."
  (text (c.engine_job_error)))

{: process-program : process-start : process-state : process-running? : process-finished? : process-exit-code
 : process-stop : process-wait : process-forget : process-error : process-output
 : job-start : job-state :job-identity (fn [] (c.engine_job_identity))
 : job-exit-code : job-stop : job-forget : job-error : job-output}
