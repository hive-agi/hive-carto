;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.rollback-index-trifecta-test
  "A failed verification must roll back both source and the index it wrote."
  (:require [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.iso-baseline :as baseline]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as sut]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private original
  "(ns rollback.fixture)\n(defn value [] :before)\n")

(defn rolled-back-index
  "Model the KG's edge census at verify and at restored-source reprojection.
   All effects go through the verification and recovery ports."
  [recovery]
  (let [dir (str (java.nio.file.Files/createTempDirectory
                  "rollback-index-" (make-array java.nio.file.attribute.FileAttribute 0)))
        file (str dir "/fixture.clj")
        edges (atom #{[:value :before]})
        seen (atom [])
        candidate #{[:value :after] [:value :stale]}
        op (patch/carto-patch :patch/replace-form
                              {:qn "rollback.fixture/value"
                               :file file
                               :new-body "(defn value [] :after)"})]
    (spit file original)
    (try
      (binding [baseline/*edge-census*
                (fn [anchors _] {:anchors anchors :resolved anchors
                                 :outgoing (zipmap anchors (repeat 1))})
                sut/*verify-index!*
                (fn [_]
                  (reset! edges candidate)
                  (r/err :iso/not-isomorphic {:new-edges [[:value :stale]]}))
                sut/*restore-index!*
                (fn [files scope]
                  (swap! seen conj [(vec files) scope])
                  (if (= recovery :scan-fails)
                    {:snippets 0 :updated-files 0 :errors ["offline"]}
                    (do (reset! edges (if (= original (slurp file))
                                        #{[:value :before]} candidate))
                        {:snippets 2 :updated-files 1 :edges (count @edges)
                         :certified-files #{file} :errors []})))]
        (let [res (sut/apply-patch! op {:scope dir})]
          {:error (:error res)
           :rollback-ok? (:rollback-ok? res)
           :index-recovery-failed? (false? (get-in res [:index-recovery :ok?]))
           :file-restored? (= original (slurp file))
           :edges @edges
           :recovery-called? (= [[[file] dir]] @seen)}))
      (finally
        (.delete (java.io.File. file))
        (.delete (java.io.File. dir))))))

(deftrifecta rollback-index-certificate
  hive-carto.carto-editing.rollback-index-trifecta-test/rolled-back-index
  {:golden-path "test/golden/hive-carto/rollback-index.edn"
   :cases {:clean :ok :recovery-failure :scan-fails}
   :gen (gen/elements [:ok :scan-fails])
   :mutations [["keep-candidate-edges"
                (fn [_] {:error :verify-failed :rollback-ok? true
                         :index-recovery-failed? false :file-restored? true
                         :edges #{[:value :after] [:value :stale]}
                         :recovery-called? true})]]})
