;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.scope-defs-test
  "Coverage for the shared scope enumerator (cards 20260822132848-22757eac).

   FOUR exclusions ride on this one function, and they are different in kind:
   a row can be dropped because the code is not the SCOPE'S (foreign), because
   the form is not a DEFINITION at all (declaration), because no one WROTE it
   (a var a macro emitted), or because its form type is not one the CALLER
   declared it reads (:form-types). The metadata has to keep them apart — an
   enumeration that collapsed reads as a small codebase, and a filter that
   drops most of its input has to say so."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.scope-defs :as scope-defs]
            [hive-carto.cartography.search-paths :as sp]))

(def ^:private rows
  [{:qn "acme.orders.util/total-cents" :type "defn" :file "/r/src/acme/orders/util.clj"}
   {:qn "acme.orders.util/=>:total-cents" :type "=>" :file "/r/src/acme/orders/util.clj"}
   {:qn "acme.orders.util/ns" :type "ns" :file "/r/src/acme/orders/util.clj"}
   ;; A defprotocol method and a defrecord constructor: both indexed as a plain
   ;; `def`, so only the projected provenance separates them from real code.
   {:qn "acme.orders.port/fetch" :type "def" :file "/r/src/acme/orders/port.clj"
    :macro-generated? true :defined-by "clojure.core/defprotocol"}
   {:qn "acme.orders.store-impl/->DatahikeOrderStore" :type "def"
    :file "/r/src/acme/orders/store_impl.clj"
    :macro-generated? true :defined-by "clojure.core/defrecord"}
   {:qn "clojure.core/binding" :type "defmacro" :file "/dep/clojure/core.clj"}])

(defn- enumerate []
  (with-redefs [cq/carto-search          (fn [_] rows)
                sp/resolve-search-paths  (fn [_] {:paths ["/r/src"]})]
    (scope-defs/project-defs "fixture-scope")))

(deftest a-contract-is-a-declaration-not-a-def-under-inspection
  (testing "an `m/=>` row is excluded from the enumeration entirely. The
            contract is attached to a var and is never itself a call target, so
            its caller count is zero however live the subject is — counting it
            makes the false-positive rate GROW with contract density"
    (is (= ["acme.orders.util/total-cents"] (mapv :qn (enumerate))))))

(deftest a-var-no-one-wrote-is-not-a-deletable-def
  (testing "`->X` and a defprotocol method have zero callers by construction in
            a scope that only implements them, and neither can be removed on
            its own — its lifetime is the emitting form's. Reporting them is
            advice no reader can act on"
    (let [kept (set (mapv :qn (enumerate)))]
      (is (not (contains? kept "acme.orders.port/fetch")))
      (is (not (contains? kept "acme.orders.store-impl/->DatahikeOrderStore"))))))

(deftest the-four-exclusions-stay-distinguishable-in-the-metadata
  (testing "foreign code, non-definitions, generated vars and an undeclared
            form type are dropped for different reasons and have different
            remedies, so one combined count would not be a report a reader
            could act on"
    (is (= {:scanned 6 :kept 1 :excluded-foreign 1 :excluded-decls 2
            :excluded-generated 2 :excluded-form-type 0 :roots ["/r/src"]}
           (meta (enumerate))))))

;; ============================================================================
;; :form-types — the declaration a detector makes about what it reads
;; ============================================================================

(defn- enumerate-typed [form-types]
  (with-redefs [cq/carto-search          (fn [_] rows)
                sp/resolve-search-paths  (fn [_] {:paths ["/r/src"]})]
    (scope-defs/project-defs "fixture-scope" {:form-types form-types})))

(deftest form-types-restricts-the-enumeration-to-the-declared-set
  (testing "a detector that declares it reads defns must not be handed a
            defmulti. Before this the declaration lived only in the
            registration footprint, where nothing read it, and struct-dup
            clustered two defmultis with each other"
    (let [rows' (conj rows {:qn "acme.orders.route/dispatch" :type "defmulti"
                            :file "/r/src/acme/orders/route.clj"})]
      (with-redefs [cq/carto-search         (fn [_] rows')
                    sp/resolve-search-paths (fn [_] {:paths ["/r/src"]})]
        (is (= ["acme.orders.util/total-cents"]
               (mapv :qn (scope-defs/project-defs
                          "fixture-scope" {:form-types #{"defn" "defn-"}})))
            "the defmulti is excluded by the declaration")
        (is (= #{"acme.orders.util/total-cents" "acme.orders.route/dispatch"}
               (set (mapv :qn (scope-defs/project-defs "fixture-scope"))))
            "and WITHOUT a declaration it is still enumerated — the filter is
             opt-in, so no existing caller silently loses rows")))))

(deftest an-empty-or-absent-form-types-restricts-nothing
  (testing "nil and #{} both mean \"every form type\", so a detector that
            declares no footprint keeps the behaviour it had"
    (is (= (mapv :qn (enumerate)) (mapv :qn (enumerate-typed nil))))
    (is (= (mapv :qn (enumerate)) (mapv :qn (enumerate-typed #{}))))))

(deftest form-types-is-consumed-not-forwarded-to-the-search
  (testing "carto-search filters on ONE exact :form-type tag, so handing it a
            SET would match nothing. The key must never reach it"
    (let [seen (atom nil)]
      (with-redefs [cq/carto-search         (fn [params] (reset! seen params) rows)
                    sp/resolve-search-paths (fn [_] {:paths ["/r/src"]})]
        (scope-defs/project-defs "fixture-scope" {:form-types #{"defn"}
                                                 :visibility "public"})
        (is (not (contains? @seen :form-types)))
        (is (= "public" (:visibility @seen))
            "every other opt still merges into the search params")))))

(deftest the-declaration-set-is-closed
  (testing "membership is decided by the form types the indexer emits, not by
            a name heuristic — so the set is data, enumerable and testable"
    (let [decls (var-get #'scope-defs/declaration-form-types)]
      (is (set? decls))
      (is (= #{"ns" "=>"} decls)))))

(deftest generated-vars-are-recognised-by-provenance-not-by-form-type
  (testing "the two generators emit a plain `def`, so a form-type rule cannot
            reach them however many types it lists — the fix has to read the
            indexer's provenance instead"
    (let [gen-rows (filterv :macro-generated? rows)]
      (is (= 2 (count gen-rows)))
      (is (= #{"def"} (set (map :type gen-rows)))
          "precondition: form type is identical to an ordinary def"))))
