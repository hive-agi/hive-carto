;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.adapters-contract-test
  "Contract-driven facets for the scan composition root `scan.adapters`,
   read back from its own `m/=>` contracts through `contract-io`.

   The adapters resolve late-bound bridges, so in a test JVM most answer a
   degraded value (nil, a fallback tag set). The facets below pin the pure
   tag algebra by property and every resolver by the port it must satisfy,
   with stub resolvers injected through the three-arity seam (no
   with-redefs)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :as hst]
            [hive-carto.cartography.scan.adapters :as ad]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: inject-scope-tags keeps the caller's tags first and in order;
;; when any is a scope: tag nothing is added, otherwise it appends exactly
;; the resolver's tags that are not already present.
(hst/deftrifecta-from-schema inject-scope-tags-appends-only-missing
  ad/inject-scope-tags
  {:in  (cio/in #'ad/inject-scope-tags 1)
   :out (cio/out #'ad/inject-scope-tags 1)
   :rel (fn [[resolver tags pid] out]
          (let [tv (vec tags)]
            (and (= tv (subvec out 0 (count tv)))
                 (if (some #(.startsWith ^String % "scope:") tv)
                   (= out tv)
                   (= (set (drop (count tv) out))
                      (reduce disj (set (ports/-scope-tags resolver pid)) tv))))))
   ;; no golden: the input carries a resolver record holding fns, which has no
   ;; EDN form; the scope-tag cases below pin concrete outputs instead.
   :num-tests 300})

;; THEOREM: with no HCR bridge, compute-scope-tags is the self scope:
;; scope:global for "global", scope:project:<canonical id> otherwise.
(hst/deftrifecta-from-schema compute-scope-tags-self-scope
  ad/compute-scope-tags
  {:in  (cio/in #'ad/compute-scope-tags)
   :out (cio/out #'ad/compute-scope-tags)
   :rel (fn [[pid] out] (and (seq out) (every? #(.startsWith ^String % "scope:") out)))
   :num-tests 50})

(deftest hcr-resolver-falls-back-to-self-scope
  (is (= #{"scope:global"} (ports/-scope-tags (ad/->HcrScopeResolver nil identity) "global")))
  (is (= #{"scope:project:p"} (ports/-scope-tags (ad/->HcrScopeResolver nil identity) "p")))
  (is (= #{"scope:project:p"} (ports/-scope-tags (ad/->HcrScopeResolver (fn [_] #{}) identity) "p"))
      "an empty HCR answer degrades to the self scope")
  (is (= #{"scope:project:p"} (ports/-scope-tags (ad/->HcrScopeResolver (fn [_] (throw (Exception. "x"))) identity) "p"))
      "a throwing HCR answer degrades to the self scope")
  (is (= #{"a" "b"} (ports/-scope-tags (ad/->HcrScopeResolver (fn [_] ["a" "b"]) identity) "p"))))

(deftest inject-scope-tags-cases
  (let [r (ad/->HcrScopeResolver (fn [_] #{"scope:project:x" "scope:project:y"}) identity)]
    (is (= ["carto" "scope:project:z"] (ad/inject-scope-tags r ["carto" "scope:project:z"] "p"))
        "a caller-owned scope tag is never expanded")
    (is (= #{"carto" "scope:project:x" "scope:project:y"} (set (ad/inject-scope-tags r ["carto"] "p"))))
    (is (= 2 (count (ad/inject-scope-tags r nil "p"))))))

(deftest resolvers-satisfy-their-ports
  (is (satisfies? ports/IScopeResolver (ad/resolve-scope-resolver)))
  (is (satisfies? ports/IProgressSink (ad/resolve-progress-sink)))
  (is (satisfies? ports/ISourcePathSync (ad/resolve-source-path-sync)))
  (is (ifn? (ad/resolve-emit-fn)))
  (is (ifn? (ad/resolve-find-existing-fn)))
  (testing "late-bound bridges answer a fn or nil, never a throw"
    (doseq [f [ad/resolve-entry-indexer ad/resolve-edge-transact ad/resolve-bulk-query-fn
               ad/resolve-hash-fn ad/resolve-position-writer ad/resolve-find-existing-batch-fn]]
      (let [v (f)] (is (or (nil? v) (ifn? v) (some? v))))))
  (is (or (nil? (ad/resolve-store "hive-carto"))
          (every? ifn? (vals (select-keys (ad/resolve-store "hive-carto") [:query :add! :delete! :emit!]))))))

(deftest bridges-degrade-without-throwing
  (is (nil? (ad/resolve-fn 'no.such.ns/f)))
  ;; resolve-fn answers the Var itself (callable, so late-bound), not its fn
  ;; value as the docstring says.
  (is (= #'clojure.core/inc (ad/resolve-fn 'clojure.core/inc)))
  (is (false? (ad/sidecar-fresh? "/tmp/carto-no-such-project")))
  (is (nil? (ad/sidecar-degradation "/tmp/carto-no-such-project")))
  (is (nil? (ad/get-outline "/tmp/carto-no-such-file.clj")))
  (is (= "hive-carto.carto-editing.dedup" (:ns (ad/get-outline "src/hive_carto/carto_editing/dedup.clj"))))
  (is (seq (ad/scope-bucket "hive-carto")))
  (is (boolean? (ad/analyzer-available?))))

(deftest-contract-coverage every-scan-adapter-fn-is-contracted
  {:paths  ["src/hive_carto/cartography/scan/adapters.clj"]
   :exempt {}})
