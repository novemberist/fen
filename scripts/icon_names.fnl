;; Symbole, die ein Anwender oder eine Datei nennt (Symbol der Entity, :icon einer Komponente): `known` liefert den
;; Namen, wenn assets/icons/<name>.svg gefunden wird (Arbeitsbereich, Anwendung oder Engine), sonst nil, damit der
;; Aufrufer die Marke zeigt statt einer leeren Stelle.
;;
;;   (local names (require :icon_names))
;;   (names.known "figure")      ; => "figure"
;;   (names.known "gibt-es-nicht") ; => nil
(local engine (require :engine))

(local present {})

(fn available? [name]
  "Ob assets/icons/<name>.svg gefunden wird; das Ergebnis bleibt stehen."
  (let [known (. present name)]
    (if (not= known nil) known
        (let [info (engine.file-info (.. "assets/icons/" name ".svg"))
              found (and info (= info.kind :file) true)]
          (tset present name found)
          found))))

(fn known [name]
  "Der Name, wenn sich das Symbol zeichnen lässt, sonst nil: für Namen aus Dateien und Skripten, die ein Anwender
  tippt und die es nicht geben muss."
  (when (and (= (type name) :string) (> (length name) 0) (available? name))
    name))

{: known}
