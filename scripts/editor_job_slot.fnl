;; Der eine Auftragsplatz des Editors: Export und Backen teilen den einen
;; Auftrag der Engine (job-start). Die Engine gibt einen beendeten Auftrag beim nächsten job-start selbst frei; ohne
;; diese Marke könnte so ein Export starten, bevor das Backen sein Ergebnis abgeholt hat, und der Backschritt läse
;; danach Zustand, Code und Frist des Exports. Wer startet, belegt den Platz mit seinem Namen; frei wird er erst, wenn
;; derselbe sein Ergebnis abgeholt hat (job-forget). Zustand, Stopp und Freigabe gelten nur dem, der belegt hat.
;;
;;   (slot.busy?)            ; läuft ein Auftrag oder wartet ein beendeter auf seinen Abholer?
;;   (slot.claim :bake)      ; nach erfolgreichem job-start
;;   (slot.mine? :bake)      ; gehört der Auftrag diesem Abnehmer?
;;   (slot.release :bake)    ; nach job-forget (nur der Besitzer)
(local engine (require :engine))

(fn owner []
  (let [claim (. engine.state :editor-job-slot)]
    (if (and (= (type claim) :table) (= claim.identity (engine.job-identity)))
        claim.who
        (do (tset engine.state :editor-job-slot nil) nil))))

(fn busy? []
  "Wahr, solange ein Auftrag läuft oder ein beendeter noch nicht abgeholt ist. Ohne Auftrag der Engine (:none) ist eine
  alte Marke verwaist (etwa nach einem fremden job-forget) und gilt nicht."
  (let [state (engine.job-state)]
    (or (= state :running) (not= (owner) nil))))

(fn claim [who]
  (tset engine.state :editor-job-slot {:who who :identity (engine.job-identity)})
  who)

(fn mine? [who] (= (owner) who))

(fn release [who]
  (let [claim (. engine.state :editor-job-slot)]
    (when (and (= (type claim) :table) (= claim.who who))
      (tset engine.state :editor-job-slot nil))))

{: busy? : claim : mine? : release}
