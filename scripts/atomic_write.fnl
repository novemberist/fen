;; Atomar schreiben: erst in eine eigene Nebendatei, nach geprüftem Schreiben, fsync und Schließen umbenannt.
;;
;; Der Name der Nebendatei trägt Prozessnummer und einen Zähler je Aufruf und wird mit O_CREAT|O_EXCL angelegt: Zwei
;; Schreiber teilen sich nie eine Nebendatei, und ein vorhandener Eintrag unter dem Namen (auch eine Verknüpfung auf
;; eine andere Datei) wird nie befolgt oder überschrieben; dann kommt der nächste Name. Alte Nebendateien fremder
;; Läufe bleiben unangetastet. Nur die eigene Nebendatei wird nach einem Fehler
;; entfernt.
;;
;;   (local atomic (require :atomic_write))
;;   (atomic.write-file "szene.scene" text)                         ; ohne Rechte und Verknüpfungen
;;   (atomic.write-file "szene.scene" text {:follow-links true :keep-mode true})
;;
;; follow-links löst das Ziel über Verknüpfungen auf (auch eine hängende, deren Ziel es noch nicht gibt: readlink
;; relativ zum Ordner der Verknüpfung); fehlt dessen Ordner, scheitert das Anlegen. Verknüpfungen, die im Kreis laufen
;; oder mehr als 40 Glieder haben, sind ein Fehler: Das Umbenennen ersetzte sonst eine Verknüpfung durch eine Datei.
;; keep-mode übernimmt die Rechte einer vorhandenen Datei auf die Nebendatei; scheitert das Setzen der Rechte, bleibt
;; die alte Datei stehen. Die Nebendatei entsteht mit 0600 und bekommt ihre Rechte per fchmod vor dem Schreiben (die
;; der alten Datei, sonst 0666 nach umask): Ihr Inhalt ist nie lesbarer als der der Datei, die er ersetzt. Vor dem
;; Umbenennen sichert fsync die Daten der Datei (ein Fehler dort heißt Abbruch), danach fsync des Ordners den Eintrag.
;; Liefert true oder nil und den Grund; scheitert nur fsync des Ordners (der neue Inhalt steht schon unter dem Namen),
;; true, nil und eine Warnung. create-file legt nur neue Dateien an (link statt Umbenennen: nie überschrieben).
;; Ohne Engine und ohne andere Module lauffähig.
(local ffi (require :ffi))

;; Linux: O_WRONLY 1, O_CREAT 64, O_EXCL 128 = 193; O_RDONLY 0, O_DIRECTORY 65536; 0600 = 384 für die Nebendatei,
;; 0666 = 438 für eine neue Datei (die Maske nimmt wie bei io.open der Prozess, umask). AT_FDCWD -100, STATX_MODE 2.
(local O_WRITE 193)
(local O_DIRECTORY 65536)
(local SCRATCH_MODE 384)
(local CREATE_MODE 438)
(local EEXIST 17)
(local EINTR 4)

(ffi.cdef "char *realpath(const char *, char *); void free(void *); int open(const char *, int, unsigned int);
long write(int, const void *, unsigned long); int close(int); int fsync(int); int fchmod(int, unsigned int);
unsigned int umask(unsigned int); int unlink(const char *); long readlink(const char *, char *, unsigned long);
int statx(int, const char *, int, unsigned int, void *); char *strerror(int); int getpid(void);
int mkdir(const char *, unsigned int); int link(const char *, const char *);")

(var serial 0)

(fn error-text [code]
  "Der Text des Fehlers, den errno nennt."
  (let [message (ffi.C.strerror code)]
    (if (= message nil) (.. "Fehler " code) (ffi.string message))))

(fn make-directories [path]
  "Legt path samt fehlender Elternordner an (wie `mkdir -p`), ohne Shell: Ein Anführungszeichen im Pfad bricht nichts
  und führt nichts Fremdes aus. Ein bestehender Ordner ist kein Fehler. Liefert true oder nil und den Grund."
  (let [text (tostring path)
        parts (icollect [part (text:gmatch "[^/]+")] part)]
    (var current (if (= (text:sub 1 1) "/") "/" ""))
    (var reason nil)
    (each [_ part (ipairs parts) &until reason]
      (set current (if (= current "") part (.. current (if (= current "/") "" "/") part)))
      ;; 0777, die Maske des Prozesses nimmt wie bei io.open.
      (when (not= 0 (ffi.C.mkdir current 511))
        (let [code (ffi.errno)]
          (when (not= code EEXIST) (set reason (.. current ": " (error-text code)))))))
    (if reason (values nil reason) true)))

;; Längste Namenskomponente (NAME_MAX, Bytes). Eine Nebendatei, die neben einem langen Namen länger würde, heißt kurz
;; `.<prozess>.<zähler>.new` im selben Ordner (wie scratch_files.f90); sonst scheiterte das Speichern einer Datei mit
;; einem Namen ab rund 240 Bytes.
(local NAME_MAX 255)

(fn scratch-name [target]
  "Ein neuer Name im Ordner des Ziels: `<ziel>.<prozess>.<zähler>.new`, an der Grenze NAME_MAX
  `<ordner>/.<prozess>.<zähler>.new`."
  (set serial (+ serial 1))
  (let [suffix (.. "." (ffi.C.getpid) "." serial ".new")
        (folder base) (target:match "^(.*/)([^/]*)$")]
    (if (> (+ (length (or base target)) (length suffix)) NAME_MAX)
        (.. (or folder "") suffix)
        (.. target suffix))))

(fn claim [target]
  "Legt eine Nebendatei neben target ausschließlich an (O_EXCL) und mit 0600: Ihr Inhalt bleibt beim Schreiben für
  andere unlesbar. Liefert Deskriptor und Pfad oder nil und den Grund."
  (var attempt 0)
  (var claimed nil)
  (var code EEXIST)
  (while (and (< attempt 100) (= claimed nil))
    (set attempt (+ attempt 1))
    (let [candidate (scratch-name target)
          fd (ffi.C.open candidate O_WRITE SCRATCH_MODE)]
      (if (>= fd 0)
          (set claimed {:fd fd :path candidate})
          (do
            (set code (ffi.errno))
            (when (not= code EEXIST)
              (set attempt 100))))))
  (if (and claimed claimed.fd)
      (values claimed.fd claimed.path)
      (values nil (.. "keine neue Nebendatei: " (error-text code)))))

(fn write-all [fd text]
  "Schreibt den ganzen Text; liefert true oder nil und den Grund (errno). EINTR wird wiederholt."
  (let [size (length text)
        base (ffi.cast "const char *" text)]
    (var offset 0)
    (var code 0)
    (while (and (= code 0) (< offset size))
      (let [written (ffi.C.write fd (+ base offset) (- size offset))]
        (if (> written 0)
            (set offset (+ offset written))
            (let [failure (if (< written 0) (ffi.errno) 5)]
              (when (not= failure EINTR) (set code failure))))))
    (if (= code 0) (values true) (values nil code))))

(fn sync-fd [fd]
  "Sichert die Daten des Deskriptors auf der Platte (fsync); 0 oder der Fehler. EINTR wird wiederholt."
  (var code 0)
  (var done false)
  (while (not done)
    (if (= 0 (ffi.C.fsync fd))
        (set done true)
        (let [failure (ffi.errno)]
          (when (not= failure EINTR)
            (set code failure)
            (set done true)))))
  code)

(fn umask-mode []
  "Die Rechte, die eine neue Datei mit 0666 bekäme: 0666 ohne die Maske des Prozesses. umask liefert die Maske nur,
  indem es sie setzt; sie wird deshalb gleich wieder gesetzt."
  (let [mask (ffi.C.umask 0)]
    (ffi.C.umask mask)
    (- CREATE_MODE (bit.band CREATE_MODE mask))))

(fn set-mode [fd mode]
  "Setzt die Rechte des offenen Deskriptors (fchmod); 0 oder der Fehler."
  (if (= 0 (ffi.C.fchmod fd mode)) 0 (ffi.errno)))

(fn file-mode [file]
  "Die Rechte einer Datei oder nil. statx: stx_mode liegt auf jeder Architektur bei Byte 28 des 256 Bytes großen
  Puffers."
  (let [buffer (ffi.new "uint8_t[256]")]
    (when (= (ffi.C.statx -100 file 0 2 buffer) 0)
      (% (. (ffi.cast "uint16_t *" (+ buffer 28)) 0) 4096))))

(fn directory [path]
  (let [at (path:match "^.*()/")]
    (if (not at) "."
        (= at 1) "/"
        (path:sub 1 (- at 1)))))

(fn join [folder name]
  (if (= (name:sub 1 1) "/") name
      (= folder "/") (.. "/" name)
      (.. folder "/" name)))

(fn link-target [path]
  "Das Ziel einer Verknüpfung, wie readlink es liefert; nil, wenn path keine ist."
  (let [buffer (ffi.new "char[4096]")
        written (ffi.C.readlink path buffer 4095)]
    (when (> written 0) (ffi.string buffer written))))

(fn dangling-target [path]
  "Löst Verknüpfungen auf, die realpath nicht auflösen kann (das Ziel fehlt): readlink relativ zum Ordner, bis
  zuletzt keine Verknüpfung mehr steht. nil und der Grund, wenn die Folge sich im Kreis dreht oder mehr als 40 Glieder
  hat."
  (var current path)
  (var steps 0)
  (var seen {})
  (var cycle false)
  (var done false)
  (while (and (not done) (not cycle) (< steps 40))
    (let [target (link-target current)]
      (if (not target)
          (set done true)
          (if (. seen current)
              (set cycle true)
              (do
                (tset seen current true)
                (set current (join (directory current) target))
                (set steps (+ steps 1)))))))
  (if cycle
      (values nil "Verknüpfungen im Kreis: nicht ersetzt")
      (if (link-target current)
          (values nil "zu viele Verknüpfungen (mehr als 40): nicht ersetzt")
          (values current))))

(fn final-target [file]
  "Der Pfad, den file am Ende meint (hinter Verknüpfungen); file selbst, wenn es ihn noch nicht gibt. nil und der
  Grund, wenn die Verknüpfungen nicht an ein Ziel führen."
  (let [resolved (ffi.C.realpath file nil)]
    (if (= resolved nil)
        (dangling-target file)
        (let [text (ffi.string resolved)]
          (ffi.C.free resolved)
          text))))

(fn sync-directory [path]
  "Sichert nach dem Umbenennen den Eintrag im Ordner von path (fsync des Ordners); 0 oder der Fehler."
  (let [fd (ffi.C.open (directory path) O_DIRECTORY 0)]
    (if (< fd 0)
        (ffi.errno)
        (let [code (sync-fd fd)]
          (ffi.C.close fd)
          code))))

(fn link-new [scratch target]
  "Legt target als zweiten Namen der fertigen Nebendatei an (link scheitert mit EEXIST, wenn es target schon gibt: nie
  überschrieben) und nimmt den Namen der Nebendatei danach fort. true oder nil und der Grund."
  (if (= 0 (ffi.C.link scratch target))
      (do (ffi.C.unlink scratch) true)
      (let [code (ffi.errno)]
        (values nil (if (= code EEXIST) "gibt es schon (nicht überschrieben)" (error-text code))))))

(fn write-file [file text options]
  "Ersetzt den Inhalt der Datei über eine eigene Nebendatei und ein Umbenennen. Liefert true oder nil und den Grund.
  options: :follow-links (Ziel über Verknüpfungen auflösen, auch hängende), :keep-mode (Rechte der alten Datei
  übernehmen, Fehler beim Setzen heißt Abbruch), :create (nur eine neue Datei anlegen; eine vorhandene bleibt, und es
  kommt nil). Scheitert nach dem Umbenennen nur fsync des Ordners, kommt true, nil und die Warnung."
  (let [follow-links (and options options.follow-links)
        keep-mode (and options options.keep-mode)
        create-only (and options options.create)
        (target target-reason) (if follow-links (final-target file) (values file nil))]
    (if (not target)
        (values nil (.. file ": " target-reason))
        (let [old-mode (file-mode target)
              probe (and keep-mode old-mode (io.open target "r+b"))
              final-mode (if (and keep-mode old-mode) old-mode (umask-mode))
              ;; Vor dem Schreiben die Rechte der alten Datei (sonst die der fertigen): Der Inhalt der Nebendatei
              ;; ist so nie lesbarer als der der Datei, die er ersetzt.
              write-mode (or old-mode final-mode)]
          (when probe (probe:close))
          (if (and keep-mode old-mode (not probe))
              (values nil (.. file ": lässt sich nicht schreiben"))
              (let [(fd scratch) (claim target)]
                (if (not fd)
                    (values nil (.. file ": " scratch))
                    (let [mode-code (set-mode fd write-mode)]
                      (if (not= mode-code 0)
                          (do
                            (ffi.C.close fd)
                            (ffi.C.unlink scratch)
                            (values nil (.. file ": Rechte nicht gesetzt: " (error-text mode-code))))
                          (let [(wrote code) (write-all fd text)
                                sync-code (if wrote (sync-fd fd) 0)
                                fix-code (if (and wrote (= sync-code 0) (not= write-mode final-mode))
                                             (set-mode fd final-mode)
                                             0)
                                closed (ffi.C.close fd)
                                close-code (if (= closed 0) 0 (ffi.errno))]
                            (if (or (not wrote) (not= sync-code 0) (not= fix-code 0) (not= closed 0))
                                (do
                                  (ffi.C.unlink scratch)
                                  (values nil
                                          (.. file ": "
                                              (if (not= fix-code 0) "Rechte nicht gesetzt: " "nicht geschrieben: ")
                                              (error-text (if (not wrote) code
                                                              (if (not= sync-code 0) sync-code
                                                                  (if (not= fix-code 0) fix-code close-code)))))))
                                (let [(placed message) (if create-only
                                                           (link-new scratch target)
                                                           (os.rename scratch target))]
                                  (if placed
                                      ;; Der neue Inhalt steht schon unter dem Namen: Ein Fehler beim Sichern des
                                      ;; Ordners ist kein Scheitern mehr (sonst hielte der Aufrufer die alte Datei
                                      ;; für gültig, etwa documents.save einen falschen Konflikt), nur eine Warnung
                                      ;; als dritter Wert.
                                      (let [dir-code (sync-directory target)]
                                        (if (= dir-code 0)
                                            true
                                            (values true nil (.. file ": geschrieben, Verzeichnis nicht gesichert: "
                                                                 (error-text dir-code)))))
                                      (do
                                        (ffi.C.unlink scratch)
                                        (values nil (.. file ": " (tostring message)))))))))))))))))

;; Getrennte Schritte für eine Veröffentlichung mit mehreren Dateien (Material als Bild speichern). prepare
;; schreibt den neuen Inhalt in eine eigene Nebendatei und merkt Rechte und Identität (Gerät, Inode) des alten Ziels;
;; publish benennt erst danach um, wenn das Ziel noch dasselbe ist. Der Nebendateiname wird wie in scratch_files.f90
;; an der Grenze einer Namenskomponente (NAME_MAX, 255 Bytes) zu `.<prozess>.<zähler>.new` im selben Ordner gekürzt,
;; wie für jede Nebendatei (scratch-name).
(fn short-scratch-name [target] (scratch-name target))

(fn identity [file]
  "Gerät und Inode einer Datei (ohne Verknüpfungen zu folgen) als Text `dev:ino`, nil wenn es sie nicht gibt.
  statx: stx_ino bei Byte 32, stx_dev_major/minor bei 136/140; AT_SYMLINK_NOFOLLOW 256, STATX_INO 256."
  (let [buffer (ffi.new "uint8_t[256]")]
    (when (= (ffi.C.statx -100 file 256 (+ 2 256) buffer) 0)
      (let [ino (. (ffi.cast "uint64_t *" (+ buffer 32)) 0)
            major (. (ffi.cast "uint32_t *" (+ buffer 136)) 0)
            minor (. (ffi.cast "uint32_t *" (+ buffer 140)) 0)]
        (.. (tostring major) "." (tostring minor) ":" (: (tostring ino) :gsub "ULL$" ""))))))

(fn prepare [file text options]
  "Schreibt text in eine eigene, ausschließlich angelegte Nebendatei neben file (kurzer Name an der Längengrenze),
  mit den Rechten der alten Datei (:keep-mode) und fsync. Liefert {:file :scratch :mode :identity} (identity der
  alten Datei oder nil, wenn es sie nicht gibt; options.digest kann dazu den Inhaltsstand der alten Datei rechnen)
  oder nil und den Grund. Verknüpfungen werden nicht befolgt."
  (let [old-mode (file-mode file)
        final-mode (if (and options options.keep-mode old-mode) old-mode (umask-mode))
        old-identity (identity file)
        ;; Wie write-file mit keep-mode: eine nur lesbare alte Datei wird nicht ersetzt.
        probe (and options options.keep-mode old-mode (io.open file "r+b"))]
    (when probe (probe:close))
    (var claimed nil)
    (var code EEXIST)
    (var attempt 0)
    (while (and (< attempt 100) (not claimed) (not (and options options.keep-mode old-mode (not probe))))
      (set attempt (+ attempt 1))
      (let [candidate (short-scratch-name file)
            fd (ffi.C.open candidate O_WRITE SCRATCH_MODE)]
        (if (>= fd 0) (set claimed {: fd :path candidate})
            (do (set code (ffi.errno)) (when (not= code EEXIST) (set attempt 100))))))
    (if (and options options.keep-mode old-mode (not probe)) (values nil (.. file ": lässt sich nicht schreiben"))
        (not claimed) (values nil (.. file ": keine neue Nebendatei: " (error-text code)))
        (let [{: fd :path scratch} claimed
              (wrote failure) (write-all fd text)
              sync-code (if wrote (sync-fd fd) 0)
              mode-code (if (and wrote (= sync-code 0)) (set-mode fd final-mode) 0)
              closed (ffi.C.close fd)]
          (if (or (not wrote) (not= sync-code 0) (not= mode-code 0) (not= closed 0))
              (do (ffi.C.unlink scratch)
                  (values nil (.. file ": nicht geschrieben: "
                                  (error-text (if (not wrote) failure (not= sync-code 0) sync-code
                                                  (not= mode-code 0) mode-code (ffi.errno))))))
              {: file : scratch :mode final-mode :identity old-identity
               :digest (and options options.digest old-identity (options.digest file))})))))

(fn publish [prepared]
  "Benennt die vorbereitete Nebendatei auf ihr Ziel um, wenn das Ziel noch dasselbe ist wie bei prepare (sonst
  nil und Grund, die Nebendatei bleibt dem Aufrufer). Danach fsync des Ordners; scheitert nur dieser, true, nil und
  die Warnung."
  (if (not= (identity prepared.file) prepared.identity)
      (values nil (.. prepared.file ": wurde seit dem Vorbereiten geändert"))
      (let [(placed message) (os.rename prepared.scratch prepared.file)]
        (if (not placed) (values nil (.. prepared.file ": " (tostring message)))
            (let [dir-code (sync-directory prepared.file)]
              (if (= dir-code 0) true
                  (values true nil (.. prepared.file ": geschrieben, Verzeichnis nicht gesichert: "
                                       (error-text dir-code)))))))))

(fn discard [prepared]
  "Entfernt die Nebendatei einer nicht veröffentlichten Vorbereitung."
  (when (and prepared prepared.scratch) (ffi.C.unlink prepared.scratch)))

(fn create-file [file text]
  "Legt eine neue Datei an (Nebendatei, geprüftes Schreiben, fsync, dann link): Eine vorhandene wird nie
  überschrieben, auch nicht von einem Schreiber, der sie zwischen Prüfen und Anlegen schuf; bei voller Platte bleibt
  keine halbe Datei. true oder nil und der Grund."
  (write-file file text {:create true}))

{: write-file : create-file : make-directories : final-target : link-target : prepare : publish : discard : identity
 :sync-directory sync-directory :short-scratch-name short-scratch-name}
