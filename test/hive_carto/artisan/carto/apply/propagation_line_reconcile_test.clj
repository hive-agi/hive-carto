;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation-line-reconcile-test
  "A structural edit shifts every form below it. `index-file-now!` on an
   INCREMENTAL pass re-indexes the changed forms and then reconciles the
   `line:` tag of the file's other rows against the outline - a tag rewrite
   through the metadata lane, never a re-embed.

   The defect these pin: inserting one form
   left the rows below it 6 lines behind disk while only the touched form was
   refreshed."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.carto.apply.propagation :as prop]
            [hive-carto.artisan.carto.apply.propagation.common :as common]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.lang.tier :as lang-tier]
            [hive-carto.cartography.scan.digest :as digest]))

(def ^:private pid "acme")
(def ^:private file "/tmp/acme/src/acme/x.clj")
(def ^:private ns-name "acme.x")

(defn- form [nm line]
  {:name nm :type :defn :line line :body-str (str "(defn " nm " [] " line ")")})

(def ^:private outline-after-insert
  "alpha-two was inserted after alpha; beta/gamma/delta moved down 6 lines."
  {:ns-name ns-name
   :forms   [(form "alpha" 3) (form "alpha-two" 5)
             (form "beta" 11) (form "gamma" 13) (form "delta" 15)]})

(defn- qn [nm] (str ns-name "/" nm))

(defn- row
  "A stored carto row for `nm` at `line`, keyed by the id the scanner mints
   under `scope`."
  [nm line scope & extra-tags]
  {:id      (str (digest/generate-entry-id (qn nm) scope))
   :content (str "(defn " nm ")")
   :tags    (into ["carto" (str "ns:" ns-name) "form:defn" "vis:public"
                   (str "qn:" (qn nm)) (str "name:" nm)
                   (str "file:" file) (str "line:" line)]
                  extra-tags)})

(def ^:private stored-rows
  "What the store holds BEFORE the reconcile: the pre-insert lines, plus a
   path-keyed fossil of beta and a macro-generated row, neither of which may
   be touched."
  [(row "alpha" 3 pid)
   (row "beta" 5 pid)
   (row "gamma" 7 pid)
   (row "delta" 9 pid)
   (row "beta" 5 "/abs/path/acme")
   (row "map->Thing" 40 pid "macro-generated")])

(defn- line-tag? [^String t] (.startsWith t "line:"))

(defn- line-tag [tags] (some #(when (line-tag? %) %) tags))

(defn- run-index!
  "Drive `index-file-now!` (or, with `:via :snippet-stale`, `supersede-snippets!`,
   the handler the :file/write path really reaches) with every seam stubbed.
   `metadata-mode` is what the facade's update-metadata! answers; `no-facade?`
   removes that seam altogether. Returns {:result :adds :updates}."
  [{:keys [stale-forms metadata-mode no-facade? via] :or {metadata-mode :metadata}}]
  (let [adds    (atom [])
        updates (atom [])
        bridges (cond-> {'hive-carto.structural/outline
                         (fn [_] outline-after-insert)

                         'hive-carto.cartography.vectordb-facade/index-memory-entry!
                         (fn [entry] (swap! adds conj entry) (or (:id entry) "minted"))

                         'hive-carto.cartography.vectordb-facade/index-memory-entries!
                         (fn [entries]
                           (swap! adds into entries)
                           (mapv #(or (:id %) "minted") entries))

                         'hive-carto.cartography.vectordb-facade/content-hash
                         (fn [c] (str "h" (hash c)))

                         'hive-carto.carto-editing.bridges/query-memory
                         (fn [tags _scope & _]
                           (if (= tags ["carto" (str "file:" file)]) stored-rows []))

                         'hive-carto.cartography.vectordb-facade/update-metadata!
                         (fn [id upd]
                           (swap! updates conj [id upd])
                           {:mode metadata-mode})}
                  no-facade?
                  (dissoc 'hive-carto.cartography.vectordb-facade/update-metadata!))]
    (with-redefs [lang-tier/any-tier?               (constantly false)
                  carto-config/resolve-scope-or-pwd (constantly pid)
                  common/resolve-fn                  #(get bridges %)
                  prop/query-carto-entries           (fn [& _] [])]
      {:result  (if (= via :snippet-stale)
                  (prop/supersede-snippets! {:file          file
                                             :changed-forms (mapv qn stale-forms)
                                             :project-id    pid})
                  (prop/index-file-now! (cond-> {:file file :scope pid}
                                          stale-forms (assoc :stale-forms stale-forms))))
       :adds    @adds
       :updates @updates})))

(deftest an-incremental-pass-retags-the-rows-below-the-edit
  (let [{:keys [result adds updates]} (run-index! {:stale-forms ["alpha-two"]})]
    (testing "the touched form alone is re-indexed"
      (is (true? (:ok? result)))
      (is (= 1 (:forms-indexed result)))
      (is (= 1 (count adds)))
      (is (some #{(str "qn:" (qn "alpha-two"))} (:tags (first adds)))))
    (testing "the three shifted rows are retagged through the metadata lane"
      (is (= {:checked 4 :drifted 3 :reconciled 3 :reembedded 0 :failed 0}
             (:line-reconcile result)))
      (is (= #{[(:id (row "beta" 5 pid))  "line:11"]
               [(:id (row "gamma" 7 pid)) "line:13"]
               [(:id (row "delta" 9 pid)) "line:15"]}
             (set (map (fn [[id upd]] [id (line-tag (:tags upd))]) updates)))))
    (testing "a retag rewrites ONLY the line tag"
      (let [beta-id  (:id (row "beta" 5 pid))
            [_ upd]  (first (filter #(= beta-id (first %)) updates))]
        (is (= (set (remove line-tag? (:tags (row "beta" 5 pid))))
               (set (remove line-tag? (:tags upd)))))
        (is (= 1 (count (filter line-tag? (:tags upd)))))
        (is (not (contains? upd :content)) "content never travels on a retag")))
    (testing "the unshifted row, the path-keyed fossil and the macro row are untouched"
      (is (not-any? #{(:id (row "alpha" 3 pid))
                      (:id (row "beta" 5 "/abs/path/acme"))
                      (:id (row "map->Thing" 40 pid))}
                    (map first updates))))))

(deftest the-snippet-stale-handler-reconciles-too
  ;; :file/write reaches supersede-snippets!, not index-file-now! (the
  ;; :carto/re-scan event is only built from a :changed-forms coeffect nothing
  ;; sets). Measured 2026-09-07: the reconcile wired only into index-file-now!
  ;; left the live rows drifted after a real insert-form.
  (let [{:keys [result adds updates]} (run-index! {:stale-forms ["alpha-two"]
                                                   :via :snippet-stale})]
    (is (= 1 (count adds)) "the changed form is superseded once")
    (is (= {:checked 4 :drifted 3 :reconciled 3 :reembedded 0 :failed 0}
           (:line-reconcile result)))
    (is (= #{[(:id (row "beta" 5 pid))  "line:11"]
             [(:id (row "gamma" 7 pid)) "line:13"]
             [(:id (row "delta" 9 pid)) "line:15"]}
           (set (map (fn [[id upd]] [id (line-tag (:tags upd))]) updates))))))

(deftest a-whole-file-pass-rewrites-every-row-and-reconciles-nothing
  (let [{:keys [result adds updates]} (run-index! {})]
    (is (true? (:ok? result)))
    (is (= 5 (count adds)) "every named form is upserted, lines included")
    (is (empty? updates) "nothing is left over to retag")
    (is (not (contains? result :line-reconcile)))))

(deftest a-store-without-a-metadata-lane-is-counted-as-re-embedded
  (let [{:keys [result updates]} (run-index! {:stale-forms ["alpha-two"]
                                              :metadata-mode :reembed})]
    (is (= 3 (count updates)) "the rows are still repaired, at the slow price")
    (is (= {:checked 4 :drifted 3 :reconciled 0 :reembedded 3 :failed 0}
           (:line-reconcile result)))))

(deftest a-retag-that-cannot-run-is-counted-and-does-not-fail-the-boundary
  (let [{:keys [result]} (run-index! {:stale-forms ["alpha-two"] :no-facade? true})]
    (is (true? (:ok? result)) "the touched form was indexed; that claim stands")
    (is (= {:checked 4 :drifted 3 :reconciled 0 :reembedded 0 :failed 3}
           (:line-reconcile result)))))
