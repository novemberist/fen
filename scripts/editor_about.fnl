;; Hilfe → „Über den Editor …“ und „Systeminformationen kopieren“.
;;
;; Wie Godot (Hilfe → Über Godot, Systeminformationen kopieren), Unity (Help → About Unity; Report a Bug sammelt die
;; Systemangaben) und Unreal (Help → About Unreal Editor): ein kleiner Dialog mit Version, Grafikkarte, Treiber,
;; Compiler, Profil und Betriebssystem; der
;; Knopf „Kopieren“ und der Befehl „Systeminformationen kopieren“ legen sie als Text in die Zwischenablage (für
;; Fehlerberichte), dort dazu „Abgefragt: <Datum Zeit>“. Forum, Community und Spenden gibt es nicht.
;;
;; Woher die Angaben kommen (kein eigener C-Code, nichts geschätzt; fehlt ein Wert, steht „unbekannt“):
;;   Version        die Fassung der Engine (engine.system-info :version, version in fpm.toml) wie `fen --version`: in
;;                  einer Installation dahinter Commit und Profil aus `build/version` (build.sh install), sonst der
;;                  Stand aus dem Git-Verzeichnis im Projektverzeichnis der Engine (`.git`, auch `gitdir:` einer
;;                  Arbeitskopie), gelesen wie `git rev-parse`: HEAD, `commondir`, Verweis, `packed-refs`. Ein Paket
;;                  ohne beides zeigt nur die Fassung.
;;   Grafikkarte,   was SDL beim Öffnen des Geräts meldet (engine.system-info :gpu und :driver; dieselben Felder wie
;;   Treiber        `vulkaninfo` deviceName und driverInfo, die proof liest).
;;   Compiler       compiler_version() der Fortran-Laufzeit (engine.system-info :compiler), als „gfortran 16.2.1“.
;;   Profil         aus compiler_options() (debug, release, dist, sanitize, temps; Optionen je Profil in build.sh).
;;   System         PRETTY_NAME aus `/etc/os-release` (sonst `/usr/lib/os-release`) und `/proc/sys/kernel/osrelease`.
(local engine (require :engine))
(local {: t} (require :lang))
(local window (require :ui_widgets_window))
(local metrics (require :ui_metrics))

(local BUTTON-CALLBACK "about-button")

(fn store []
  (when (not engine.state.editor-about)
    (set engine.state.editor-about {:dialog nil}))
  engine.state.editor-about)

;;; Angaben

(fn read-file [path]
  (let [handle (io.open path "rb")]
    (when handle
      (let [text (handle:read "*a")]
        (handle:close)
        text))))

(fn first-line [text]
  (and text (let [line (text:match "^%s*([^\n]-)%s*\n?$")
                  line (or line (text:match "^%s*([^\n]*)"))]
              (and line (not= line "") line))))

(fn engine-root []
  "Projektverzeichnis der Engine (dort liegt `.git`), nicht das Arbeitsverzeichnis: über engine.asset-file einer Datei,
  die nur die Engine hat; im Paket das Paketverzeichnis."
  (let [path (or (engine.asset-file "fpm.toml") "fpm.toml")]
    (or (path:match "^(.*)/fpm%.toml$") ".")))

(fn git-dir [root]
  "Das Git-Verzeichnis unter root: `.git` selbst oder das Ziel von `gitdir:` (Arbeitskopie); nil ohne Git."
  (let [dot (.. root "/.git")]
    (if (read-file (.. dot "/HEAD"))
        dot
        (let [pointer (first-line (read-file dot))
              target (and pointer (pointer:match "^gitdir:%s*(.+)$"))]
          (if (not target) nil
              (= (target:sub 1 1) "/") target
              (.. root "/" target))))))

(fn ref-commit [dir common ref]
  "Commit eines Verweises (refs/heads/…): erst die lose Datei (Arbeitskopie, dann gemeinsam), dann packed-refs."
  (or (first-line (read-file (.. dir "/" ref)))
      (first-line (read-file (.. common "/" ref)))
      (let [packed (or (read-file (.. common "/packed-refs")) "")]
        (var found nil)
        (each [line (packed:gmatch "[^\n]+") &until found]
          (let [(hash name) (line:match "^(%x+) (%S+)$")]
            (when (= name ref) (set found hash))))
        found)))

(fn revision [root]
  "Kurzer Commit (neun Zeichen wie proof) und Zweig (nil bei losgelöstem HEAD), oder nil ohne Git. root: Verzeichnis
  mit `.git` (Vorgabe das der Engine; Drehbücher nennen erfundene Verzeichnisse)."
  (let [dir (git-dir (or root (engine-root)))]
    (when dir
      (let [common-rel (first-line (read-file (.. dir "/commondir")))
            common (if (not common-rel) dir
                       (= (common-rel:sub 1 1) "/") common-rel
                       (.. dir "/" common-rel))
            head (first-line (read-file (.. dir "/HEAD")))
            ref (and head (head:match "^ref:%s*(%S+)$"))
            hash (if ref (ref-commit dir common ref) head)]
        (when (and hash (hash:match "^%x+$") (>= (length hash) 9))
          (values (hash:sub 1 9) (and ref (pick-values 1 (ref:gsub "^refs/heads/" "")))))))))

(fn release-name [text]
  "PRETTY_NAME aus dem Text einer os-release, ohne Anführungszeichen (\" oder ')."
  (let [line (and text (or (text:match "^PRETTY_NAME=([^\n]*)") (text:match "\nPRETTY_NAME=([^\n]*)")))
        value (and line (or (line:match "^\"(.*)\"%s*$") (line:match "^'(.*)'%s*$") (line:match "^(.-)%s*$")))]
    (and value (not= value "") value)))

(fn operating-system [paths]
  "Betriebssystem und Kernel; paths {:release [Dateien …] :kernel Datei} für Drehbücher (Vorgabe /etc/os-release,
  dann /usr/lib/os-release, und /proc/sys/kernel/osrelease)."
  (let [p (or paths {})
        pretty (accumulate [found nil _ file (ipairs (or p.release ["/etc/os-release" "/usr/lib/os-release"]))
                            &until found]
                 (release-name (read-file file)))
        kernel (first-line (read-file (or p.kernel "/proc/sys/kernel/osrelease")))]
    (if (and pretty kernel) (.. pretty ", Linux " kernel)
        pretty pretty
        kernel (.. "Linux " kernel)
        nil)))

(fn compiler []
  (let [raw (engine.system-info :compiler)
        version (and raw (raw:match "^GCC version (%S+)"))]
    (if version (.. "gfortran " version) raw)))

(fn profile [options]
  "Bauprofil aus den Optionen des Compilers (compiler_options, Profile in build.sh): sanitize, dist, release, temps,
  debug; nil ohne Angabe."
  (let [o (or options (engine.system-info :compiler-options))]
    (if (not o) nil
        (o:find "-fsanitize" 1 true) "sanitize"
        (and (o:find "-O3" 1 true) (o:find "x86-64-v2" 1 true)) "dist"
        (o:find "-O3" 1 true) "release"
        (and (o:find "-fcheck=all" 1 true) (not (o:find "no-array-temps" 1 true))) "temps"
        "debug")))

(fn version-text [root]
  "Fassung wie fen --version, dahinter in Klammern build/version (Installation) oder der Stand aus Git; root wie bei
  revision."
  (let [base (or root (engine-root))
        number (engine.system-info :version)
        installed (first-line (read-file (.. base "/build/version")))
        (hash branch) (revision base)
        detail (if installed installed
                   (and hash branch) (t :app.about.revision {:commit hash :branch branch})
                   hash (t :app.about.detached {:commit hash})
                   nil)]
    (if (and number detail) (.. number " (" detail ")")
        (or number detail))))

(fn entries []
  "Die Angaben als Liste {:label :value}; ein fehlender Wert heißt „unbekannt“."
  (let [unknown (t :app.about.unknown)
        rows [[:app.about.version (version-text)]
              [:app.about.gpu (engine.system-info :gpu)]
              [:app.about.driver (or (engine.system-info :driver) (engine.system-info :driver-name))]
              [:app.about.compiler (compiler)]
              [:app.about.profile (profile)]
              [:app.about.system (operating-system)]]]
    (icollect [_ [key value] (ipairs rows)]
      {:label (t key) :value (if (and value (not= value "")) value unknown)})))

(fn report-text []
  "Die Angaben als Text für die Zwischenablage (eine Zeile je Angabe, Titel vorn, „Abgefragt:“ mit Datum und Zeit)."
  (let [lines [(t :app.about.heading)]]
    (each [_ entry (ipairs (entries))]
      (table.insert lines (.. entry.label ": " entry.value)))
    (table.insert lines (.. (t :app.about.queried) ": " (os.date "%Y-%m-%d %H:%M")))
    (.. (table.concat lines "\n") "\n")))

(fn copy []
  "Legt die Systeminformationen in die Zwischenablage; liefert den Text."
  (let [text (report-text)]
    (engine.set-clipboard-text text)
    text))

;;; Dialog

(fn close []
  (let [state (store)
        dialog state.dialog]
    (when dialog
      (set state.dialog nil)
      (when (not dialog.closed) (window.dialog-close dialog nil :cancel))
      (window.dialog-remove dialog))))

(fn open [f]
  "Öffnet den Dialog „Über den Editor“ (ein neuer ersetzt einen offenen)."
  (close)
  (let [size (metrics.get :font-body)
        font (. f.fonts :body)
        rows (entries)
        row-h (metrics.get :row-height)
        gap (* 2 (metrics.get :gap))
        label-w (accumulate [w 0 _ entry (ipairs rows)] (math.max w (or (engine.text-width entry.label size font) 0)))
        value-w (accumulate [w 0 _ entry (ipairs rows)] (math.max w (or (engine.text-width entry.value size font) 0)))
        inset (metrics.get :padding)
        dialog (window.dialog-open {:area [f.width f.height] :title (t :app.about.title)
                                    :message (t :app.about.heading)
                                    :width (math.ceil (+ label-w gap value-w (* 4 inset)))
                                    :min-width (* 26 size)
                                    :content-height (* (length rows) row-h)
                                    :font font :size size
                                    :buttons [{:id :copy :text (t :app.about.copy) :kind :normal :left true}
                                              {:id :accept :text (t :app.about.close) :kind :primary}]
                                    :on-button BUTTON-CALLBACK})
        (cx cy cw _) (table.unpack dialog.content-rect)
        ui (require :ui)
        labels []
        value-texts []]
    (each [index entry (ipairs rows)]
      (let [y (+ cy (* (- index 1) row-h))
            label (ui.build-under [:text {:id (.. dialog.name ".about-label-" index) :text entry.label :style :dim
                                          :font font :size size :rect [cx y label-w row-h] :align-y :center
                                          :pointer {:ignore true}}]
                                  {:parent dialog.body})
            value (ui.build-under [:text {:id (.. dialog.name ".about-value-" index) :text entry.value :style :body
                                          :font font :size size
                                          :rect [(+ cx label-w gap) y (math.max 1 (- cw label-w gap)) row-h]
                                          :align-y :center :pointer {:ignore true}}]
                                  {:parent dialog.body})]
        (table.insert labels label)
        (table.insert value-texts value)))
    (tset (store) :dialog dialog)
    (tset (store) :values value-texts)
    (tset (store) :labels labels)
    (tset (store) :rows rows)
    dialog))

(fn open? [] (let [dialog (. (store) :dialog)] (or (and dialog (not dialog.closed) true) false)))

(fn install-callbacks [callbacks frame-state message]
  "Rückruf der Knöpfe (beim Laden, F5): „Kopieren“ legt die Angaben in die Zwischenablage, beide schließen."
  (tset callbacks BUTTON-CALLBACK
        (fn [_entry id]
          (let [state (store)
                dialog state.dialog]
            (set state.dialog nil)
            (when dialog (window.dialog-remove dialog))
            (when (= id :copy)
              (copy)
              (message (frame-state) (t :app.about.copied)))))))

{: open : close : open? : copy : report-text : entries : revision : version-text : operating-system : profile
 : install-callbacks
 : store}
