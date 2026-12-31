;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.path-migrate
  "Rewrite a scope's stored ABSOLUTE `file:` tags to the root-relative form
   `path-anchor` writes today. Copy first, never delete.

   1. Plan (pure): every entry whose tags `path-anchor/encode-tags` would
      change, after re-anchoring a foreign absolute path onto this host's
      root. Rows that can be neither kept nor re-anchored are reported under
      `:unanchored` and left exactly as they are.
   2. Dry run is the default: the plan is returned, nothing is written.
   3. Apply: the ORIGINAL rows of the plan are written to a backup first
      (`:write-backup!`). If the backup fails, nothing is updated. Then each
      row's tags are updated in place, same id, so KG edges keyed by entry id
      survive. No row is deleted; reclaiming anything is a separate decision.

   Every effect is injected, so the plan and the ordering are testable with
   stubs."
  (:require [hive-carto.cartography.path-anchor :as anchor]
            [clojure.string]))

(defn plan-entry
  "One entry -> `{:id :old-tags :new-tags}` when its stored tags should be
   rewritten, `{:id :unanchored? true}` when its path names no file here, nil
   when it is already relative or outside the root but present."
  [root exists? {:keys [id tags]}]
  (when (some anchor/file-tag? tags)
    (let [decoded (anchor/decode-tags root exists? tags)]
      (if (anchor/unanchored? decoded)
        {:id id :unanchored? true :old-tags tags}
        (let [encoded (anchor/encode-tags root decoded)]
          (when (not= encoded (vec tags))
            {:id id :old-tags (vec tags) :new-tags encoded}))))))

(defn plan
  "Pure: entries -> `{:rewrite [...] :unanchored [...]}`."
  [root exists? entries]
  (let [ps (keep #(plan-entry root exists? %) entries)]
    {:rewrite    (vec (remove :unanchored? ps))
     :unanchored (mapv #(select-keys % [:id :old-tags]) (filter :unanchored? ps))}))

(defn migrate!
  "Relativize the stored `file:` tags of `scope`.

   deps:
     :root           absolute project root on this host (required)
     :exists?        (fn [abs-path] -> bool)
     :query          (fn [scope] -> entries)  RAW stored rows, not decoded
     :write-backup!  (fn [scope rows] -> truthy on success)
     :update-tags!   (fn [id new-tags] -> truthy on success)
   opts: :apply? (default false)

   Returns `{:scope :dry-run? :planned n :unanchored n :updated n :failed [...]
   :backup <write-backup! answer>}`, or `{:error ...}`."
  [{:keys [root exists? query write-backup! update-tags!]} scope {:keys [apply?]}]
  (if-not (anchor/absolute? root)
    {:error (str "No project root resolved for scope " (pr-str scope)
                 "; nothing to anchor against.")}
    (let [{:keys [rewrite unanchored]} (plan root exists? (or (query scope) []))
          base {:scope      scope
                :root       root
                :dry-run?   (not apply?)
                :planned    (count rewrite)
                :unanchored (count unanchored)
                :preview    (vec (take 20 (map #(select-keys % [:id :old-tags :new-tags])
                                               rewrite)))}]
      (cond
        (not apply?) base
        (empty? rewrite) (assoc base :updated 0 :failed [])
        :else
        (let [backup (try (write-backup! scope (mapv #(select-keys % [:id :old-tags]) rewrite))
                          (catch Throwable t {:error (ex-message t)}))]
          (if (or (not backup) (:error backup))
            (assoc base :error "backup failed; nothing was updated" :backup backup)
            (let [results (mapv (fn [{:keys [id new-tags]}]
                                  [id (try (boolean (update-tags! id new-tags))
                                           (catch Throwable _ false))])
                                rewrite)]
              (assoc base
                     :backup  backup
                     :updated (count (filter second results))
                     :failed  (mapv first (remove second results))))))))))

(defn- edn-backup!
  "Write `rows` to `<user.home>/.cache/hive-carto/path-migrate/<scope>-<ms>.edn`.
   The home directory is read at runtime, never stored. Returns {:file path}."
  [scope rows]
  (let [dir  (java.io.File. (System/getProperty "user.home")
                            ".cache/hive-carto/path-migrate")
        safe (clojure.string/replace (str scope) #"[^A-Za-z0-9._@~-]" "_")
        f    (java.io.File. dir (str safe "-" (System/currentTimeMillis) ".edn"))]
    (.mkdirs dir)
    (spit f (pr-str {:scope scope :rows rows}))
    {:file (.getPath f) :rows (count rows)}))

(defn migrate-scope!
  "Live `migrate!` for `scope`: root from `path-anchor/*anchor*`, stored rows
   from the :carto facade undecoded, backup as EDN, tags rewritten via
   `update-metadata!` (no re-embed, same id). Dry run unless `:apply? true`."
  ([scope] (migrate-scope! scope {}))
  ([scope {:keys [apply? limit] :or {limit 200000}}]
   (let [facade #(requiring-resolve (symbol "hive-carto.cartography.vectordb-facade" %))]
     (migrate! {:root          (anchor/-root anchor/*anchor* scope)
                :exists?       #(anchor/-exists? anchor/*anchor* %)
                :query         #((facade "query-raw-entries") % limit)
                :write-backup! edn-backup!
                :update-tags!  (fn [id tags] ((facade "update-metadata!") id {:tags tags}))}
               scope
               {:apply? apply?}))))
