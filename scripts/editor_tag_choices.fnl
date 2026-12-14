;; Die Tags, die im Projekt eines Editors vorkommen (Vorschläge der Tag-Zeile im Inspektor): aus den geöffneten
;; Szenendokumenten und aus den Szenendateien des Projektbaums, die nicht offen sind. Ohne Engine-Oberfläche, nur
;; lesend; der Editor ruft es, wenn er die Vorschläge öffnet, nicht je Schritt.
(local engine (require :engine))
(local session-lib (require :editor_session))
(local st (require :scene_text))
(local files (require :editor_project_files))
(local {: sorted-keys} (require :keys))

(fn collect-tags [data result]
  "Trägt die Tags aller Entities eines gelesenen Szenendokuments in result ein."
  (each [_ entity (ipairs (or (and data data.entities) []))]
    (each [_ component (ipairs (or entity.components []))]
      (when (= (tostring component.name) "tags")
        (each [_ tag (ipairs (or (and component.values (. component.values :list)) []))]
          (tset result (tostring tag) true))))))

(fn project-tags [session project-settings]
  "Die Tags des Projekts in fester Folge (sortiert): aus den geöffneten Szenendokumenten und den Szenendateien des
  Projektbaums, die nicht offen sind."
  (let [result {} seen {}]
    (each [_ entry (ipairs (or (and session (session-lib.entries session)) []))]
      (let [doc entry.doc]
        (when (and doc (= doc.format :scene))
          (tset seen entry.path true)
          (collect-tags doc.data result))))
    (when project-settings
      (let [paths (files.project-files project-settings)]
        (each [_ path (ipairs paths)]
          (when (and (= (path:sub (- (length path) 5)) ".scene") (not (. seen path)))
            (let [(file _) (engine.workspace-file path)]
              (when file
                (let [handle (io.open file "rb")]
                  (when handle
                    (let [text (handle:read "*a")]
                      (handle:close)
                      (let [(doc _) (st.read-scene text path)]
                        (when doc (collect-tags doc result))))))))))))
    (sorted-keys result)))

{:project-tags project-tags}
