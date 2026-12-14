;; Fragender am Befehlskanal eines anderen Laufs (--listen name), ohne zu warten: Schritt für Schritt statt in
;; einer Schleife. Im Editor wertet die Konsole Eingaben mit dem Ziel „Spiel“ so im laufenden Spiel aus
;; (`docs/intern/editor-spielen.md`).
;;
;;   (local client (require :channel_client))
;;   (local request (client.ask "play-1234" "(engine.camera-position)"))   ; oder nil und die Ursache
;;   (client.poll request)         ; je Schritt: nil (wartet) oder true/false, Stand („Schritt 12“), Text
;;   (client.cancel request)       ; aufgeben (zieht eine noch nicht gelesene Anfrage zurück)
;;   (client.directory "play-1234")  ; Verzeichnis des Kanals; ein Kind bekommt es mit --listen <verzeichnis>
;;
;; Anfrage: eine Datei <kanal>/.ask.<kennung> (erste Zeile die Kennung, dann der Text) wird mit link(2) als request
;; eingesetzt; das gelingt nur, wenn dort keine liegt (eine Anfrage nach der anderen, auch neben ask.sh). Liegt dort
;; schon eine, versucht poll es beim nächsten Mal wieder. Antwort: reply.<kennung> (ok oder error, Stand, Text).
;; Nur im Entwicklungsmodus sinnvoll (das Gegenüber lauscht nur dort); liest und schreibt nur unter control/ der
;; Schreibwurzel (`W/control/` oder `build/control/`, engine_paths), wo auch das Gegenüber lauscht.
(local ffi (require :ffi))

;; link, unlink und kill aus der libc; getpid und kill deklariert scripts/dev_bootstrap.lua schon, eine zweite
;; Deklaration wäre ein Fehler. Deshalb jede für sich und über pcall.
(pcall ffi.cdef "int link(const char *from, const char *to);")
(pcall ffi.cdef "int getpid(void);")
(pcall ffi.cdef "int kill(int pid, int signal);")

(local state (or _G.__engine-channel-client {:count 0}))
(set _G.__engine-channel-client state)

(fn own-pid []
  "Prozessnummer dieses Laufs (nil, wenn die libc-Funktion fehlt)."
  (let [(ok pid) (pcall (fn [] (ffi.C.getpid)))]
    (when ok (tonumber pid))))

(fn valid-name? [name]
  (and (= (type name) :string) (> (length name) 0) (<= (length name) 64) (not (string.find name "[^%w_%-]"))))

(fn directory [name]
  "Verzeichnis des Kanals name unter der Schreibwurzel dieses Laufs."
  (.. (or (?. package.loaded :engine_paths :root) "build/") "control/" name))

(fn read-file [path]
  (let [handle (io.open path "rb")]
    (when handle
      (let [text (handle:read "*a")]
        (handle:close)
        text))))

(fn listener [name]
  "Prozessnummer, die unter dem Kanal lauscht, wenn der Prozess lebt; sonst nil."
  (let [text (read-file (.. (directory name) "/pid"))
        pid (and text (tonumber (string.match text "^(%d+)")))]
    (when (and pid (let [(ok alive) (pcall (fn [] (= 0 (ffi.C.kill pid 0))))] (and ok alive)))
      pid)))

(fn place [request]
  "Versucht, die Anfrage als request einzusetzen; true, wenn sie liegt."
  (let [ok (= 0 (ffi.C.link request.draft request.target))]
    (when ok
      (os.remove request.draft)
      (set request.placed true))
    ok))

(fn ask [name text]
  "Stellt eine Anfrage an den Kanal name (Kurzform oder Fennel-Ausdruck). Liefert die Anfrage
  (für poll) oder nil und die Ursache."
  (if (not (valid-name? name))
      (values nil (.. "Kanal: ungültiger Name " (tostring name)))
      (not (listener name))
      (values nil (.. "Kanal: Unter " (directory name) " lauscht niemand."))
      (let [_ (set state.count (+ state.count 1))
            id (.. "editor-" (or (own-pid) 0) "-" state.count)
            dir (directory name)
            request {:name name :id id :draft (.. dir "/.ask." id) :target (.. dir "/request")
                     :reply (.. dir "/reply." id) :placed false :done false}
            handle (io.open request.draft "wb")]
        (if (not handle)
            (values nil (.. "Kanal: " request.draft " lässt sich nicht schreiben."))
            (do (handle:write id "\n" text "\n")
                (handle:close)
                (place request)
                request)))))

(fn cancel [request]
  "Gibt die Anfrage auf: Entwurf und Antwort entfallen; eine noch nicht gelesene Anfrage wird zurückgezogen."
  (when (and request (not request.done))
    (set request.done true)
    (os.remove request.draft)
    (when request.placed
      (let [text (read-file request.target)]
        (when (and text (= (string.match text "^([^\n]*)") request.id)) (os.remove request.target))))
    (os.remove request.reply)))

(fn poll [request]
  "Je Schritt: nil, solange keine Antwort da ist; sonst true (ok) oder false (Fehler), der Stand des Gegenübers
  (\"Schritt 12\", \"Schritt 12, Pause\") und der Text. Lauscht niemand mehr, false und die Ursache."
  (if (or (not request) request.done)
      nil
      (and (not request.placed) (not (place request)) (not (listener request.name)))
      (do (cancel request) (values false "" "Kanal: Das Spiel lauscht nicht mehr."))
      (let [text (and request.placed (read-file request.reply))]
        (if text
            (let [(status rest) (string.match text "^([^\n]*)\n?(.*)$")
                  (summary body) (string.match (or rest "") "^([^\n]*)\n?(.*)$")]
              (set request.done true)
              (os.remove request.reply)
              (values (= status "ok") (or summary "") (pick-values 1 (string.gsub (or body "") "\n$" ""))))
            (if (not (listener request.name))
                (do (cancel request) (values false "" "Kanal: Das Spiel hat sich beendet, bevor es antwortete."))
                nil)))))

{: ask : poll : cancel : listener : own-pid : valid-name? : directory}
