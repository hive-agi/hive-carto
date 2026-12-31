;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.update-callers-trifecta-test
  "Trifecta tests for `update-callers-requires!` (W2 primitive composing
   `compute-cut-edges` + `ns-edit`):

   - Unit:     `plan-caller-updates` over synthetic resolvers — add-only,
               add+remove, alias derivation, self-ref exclusion, skipped
               file resolution, empty callers set.
   - Property: `plan-caller-updates` is an idempotent function of the
               caller-set once resolvers are fixed (calling it twice over
               the same inputs gives the same ops vector).
   - Golden:   daemon_selection → daemon_scoring extraction — pin the
               op shape for the characteristic split (one caller gains
               target, another caller both gains target and loses source).

   The effectful entry `update-callers-requires!` is covered by an
   integration test that drives it over an isolated tmp directory, with
   `compute-cut-edges` + the KG probes stubbed via `with-redefs`."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.carto-editing.queries :as q]
            [hive-carto.carto-editing.update-callers :as upc]))

;; =============================================================================
;; Unit helpers
;; =============================================================================

(defn- stub-ns->file
  "Map-backed ns resolver. Missing ns -> nil (skipped)."
  [m]
  (fn [ns-str] (get m ns-str)))

(defn- always-uses
  "Every caller still uses source (no removals)."
  [_] true)

(defn- never-uses
  "No caller uses source after the move (all sources removable)."
  [_] false)

;; =============================================================================
;; 1. UNIT — plan-caller-updates
;; =============================================================================

(deftest plan-adds-require-to-every-resolved-caller
  (testing "add-only: every caller gets target require, source kept"
    (let [plan (upc/plan-caller-updates
                {:callers-to-update #{"app.api" "app.worker"}
                 :source-ns        "shop.orders"
                 :target-ns        "shop.orders.core"
                 :target-alias     nil
                 :caller-still-uses? always-uses
                 :ns->file         (stub-ns->file
                                    {"app.api"    "/tmp/api.clj"
                                     "app.worker" "/tmp/worker.clj"})})]
      (is (= 2 (count (:requires-added plan))))
      (is (empty? (:requires-removed plan)))
      (is (empty? (:skipped plan)))
      (is (= "core" (:alias plan))
          "alias derives from last dot-segment when :target-alias nil")
      (is (every? #(= :add-require (:op-kind %)) (:ops plan)))
      (is (every? #(= "shop.orders.core" (:ns %)) (:ops plan)))
      (is (every? #(= "core" (:as %)) (:ops plan))))))

(deftest plan-removes-source-when-never-used
  (testing "add+remove: caller no longer references source-ns -> two ops"
    (let [plan (upc/plan-caller-updates
                {:callers-to-update #{"app.api"}
                 :source-ns        "shop.orders"
                 :target-ns        "shop.orders.core"
                 :target-alias     "core"
                 :caller-still-uses? never-uses
                 :ns->file         (stub-ns->file {"app.api" "/tmp/api.clj"})})]
      (is (= ["app.api"] (:requires-added plan)))
      (is (= ["app.api"] (:requires-removed plan)))
      (is (= 2 (count (:ops plan))))
      (is (= [:add-require :remove-require]
             (mapv :op-kind (:ops plan)))
          "add comes before remove so partial failure still adds target"))))

(deftest plan-skips-unresolvable-caller
  (testing "ns->file nil -> caller is :skipped, no ops generated"
    (let [plan (upc/plan-caller-updates
                {:callers-to-update #{"ghost.ns"}
                 :source-ns        "shop.orders"
                 :target-ns        "shop.orders.core"
                 :caller-still-uses? always-uses
                 :ns->file         (stub-ns->file {})})]
      (is (empty? (:ops plan)))
      (is (empty? (:requires-added plan)))
      (is (= [{:caller "ghost.ns" :reason :file-not-resolved}]
             (:skipped plan))))))

(deftest plan-excludes-source-and-target-from-callers
  (testing "a caller that IS source-ns or target-ns is dropped pre-plan"
    (let [plan (upc/plan-caller-updates
                {:callers-to-update #{"shop.orders"
                                       "shop.orders.core"
                                       "app.api"}
                 :source-ns        "shop.orders"
                 :target-ns        "shop.orders.core"
                 :caller-still-uses? always-uses
                 :ns->file         (stub-ns->file
                                    {"shop.orders"      "/x/a.clj"
                                     "shop.orders.core" "/x/b.clj"
                                     "app.api"          "/x/c.clj"})})]
      (is (= ["app.api"] (:requires-added plan))
          "self-imports excluded, only the non-source non-target survives"))))

(deftest plan-empty-callers-is-empty-plan
  (testing "no callers to update -> empty ops, empty result vectors"
    (let [plan (upc/plan-caller-updates
                {:callers-to-update #{}
                 :source-ns        "a.b"
                 :target-ns        "a.c"
                 :caller-still-uses? always-uses
                 :ns->file         (constantly "/x")})]
      (is (empty? (:ops plan)))
      (is (empty? (:requires-added plan)))
      (is (empty? (:requires-removed plan)))
      (is (empty? (:skipped plan))))))

(deftest plan-explicit-alias-overrides-default
  (testing ":target-alias wins over auto-derived last-segment"
    (let [plan (upc/plan-caller-updates
                {:callers-to-update #{"app.api"}
                 :source-ns        "x.y"
                 :target-ns        "x.y.core"
                 :target-alias     "cc"
                 :caller-still-uses? always-uses
                 :ns->file         (stub-ns->file {"app.api" "/tmp/api.clj"})})]
      (is (= "cc" (:alias plan)))
      (is (every? #(= "cc" (:as %)) (:ops plan))))))

;; =============================================================================
;; 2. PROPERTY — planner is a pure function (idempotent over inputs)
;; =============================================================================

(def ^:private ns-pool
  ["alpha" "beta.core" "gamma.util" "delta" "epsilon.impl"])

(defn- ns->path [ns-str]
  (str "/tmp/" (str/replace ns-str "." "/") ".clj"))

(tc/defspec plan-caller-updates-is-deterministic 50
  (prop/for-all
   [callers (gen/fmap set
                      (gen/vector-distinct (gen/elements ns-pool)
                                           {:max-elements 5}))
    removal gen/boolean]
   (let [args {:callers-to-update  callers
               :source-ns          "src.ns"
               :target-ns          "src.ns.core"
               :target-alias       "core"
               :caller-still-uses? (if removal never-uses always-uses)
               :ns->file           ns->path}
         a   (upc/plan-caller-updates args)
         b   (upc/plan-caller-updates args)]
     (= a b))))

(tc/defspec requires-added-never-includes-source-or-target 50
  (prop/for-all
   [callers (gen/fmap set
                      (gen/vector-distinct
                       (gen/elements (into ns-pool ["src.ns" "src.ns.core"]))
                       {:max-elements 6}))]
   (let [plan (upc/plan-caller-updates
               {:callers-to-update  callers
                :source-ns          "src.ns"
                :target-ns          "src.ns.core"
                :caller-still-uses? always-uses
                :ns->file           ns->path})]
     (not (some #{"src.ns" "src.ns.core"}
                (:requires-added plan))))))

;; =============================================================================
;; 3. GOLDEN — daemon_selection split plan
;;
;; Scenario mirrors the cut-edges golden: scoring helpers extracted from
;; `hive-mcp.emacs.daemon-selection` to `hive-mcp.emacs.daemon-scoring`.
;; Callers: daemon-selection itself (still uses other forms — add only)
;; and daemon-store (source deps fully subsumed — add + remove).
;; =============================================================================

(defn- daemon-ns->file [ns-str]
  (get {"hive-mcp.emacs.daemon-selection" "/virt/src/hive_mcp/emacs/daemon_selection.clj"
        "hive-mcp.emacs.daemon-store"     "/virt/src/hive_mcp/emacs/daemon_store.clj"}
       ns-str))

(defn- daemon-still-uses? [caller-ns]
  (case caller-ns
    "hive-mcp.emacs.daemon-selection" true   ; caller-ns IS source-ns — will be filtered
    "hive-mcp.emacs.daemon-store"     false  ; only referenced moved forms
    true))

(defn- stable-plan-shape
  "Stable, JSON-comparable slice of a plan — sorts :ops by (file, op-kind)."
  [plan]
  {:alias            (:alias plan)
   :requires-added   (:requires-added plan)
   :requires-removed (:requires-removed plan)
   :skipped          (:skipped plan)
   :ops
   (->> (:ops plan)
        (map (fn [o] (select-keys o [:op-kind :file :caller :ns :as])))
        (sort-by (juxt :file (comp str :op-kind)))
        vec)})

(deftest-golden daemon-selection-update-callers-plan
  "test/golden/carto-editing/update-callers-daemon-split.edn"
  (stable-plan-shape
   (upc/plan-caller-updates
    {:callers-to-update  #{"hive-mcp.emacs.daemon-selection"
                            "hive-mcp.emacs.daemon-store"}
     :source-ns          "hive-mcp.emacs.daemon-selection"
     :target-ns          "hive-mcp.emacs.daemon-scoring"
     :target-alias       nil
     :caller-still-uses? daemon-still-uses?
     :ns->file           daemon-ns->file})))

;; =============================================================================
;; 4. INTEGRATION — update-callers-requires! end-to-end with tmp files
;;
;; Drives the effectful entry over two real files under a tmp dir.
;; Stubs compute-cut-edges (returns pinned :callers-to-update) and the
;; KG probes that caller-still-uses-source? consults; the ns-edit +
;; spit path runs unmocked so we verify the real rewrite-clj output.
;; =============================================================================

(defn- write! [path content]
  (io/make-parents (io/file path))
  (spit (io/file path) content))

(defn- tmp-project!
  "Materialize a synthetic project dir with two caller files + return
   {:dir str :api str :worker str}."
  []
  (let [dir    (str (System/getProperty "java.io.tmpdir") "/upc-"
                    (System/currentTimeMillis))
        api    (str dir "/src/app/api.clj")
        worker (str dir "/src/app/worker.clj")]
    (write! api
            (str "(ns app.api\n"
                 "  (:require [shop.orders :as orders]))\n\n"
                 "(defn handle [] (orders/place-order))\n"))
    (write! worker
            (str "(ns app.worker\n"
                 "  (:require [shop.orders :as orders]))\n\n"
                 "(defn tick [] (orders/refresh-cache))\n"))
    {:dir dir :api api :worker worker}))

(defn- cleanup! [dir]
  (when (and dir (.exists (io/file dir)))
    (doseq [f (reverse (file-seq (io/file dir)))]
      (.delete ^java.io.File f))))

(defmacro ^:private with-upc-stubs [callers-to-update still-uses-map & body]
  `(let [su-map# ~still-uses-map]
     (with-redefs
       [q/compute-cut-edges
        (fn [_p#]
          {:ok {:internal          []
                :outbound          []
                :inbound           [] ; unused by update-callers
                :requires-needed   #{}
                :callers-to-update ~callers-to-update}})

        upc/caller-still-uses-source?
        (fn [caller# _src# _moved# _proj#]
          (boolean (get su-map# caller# true)))]
       ~@body)))

(deftest integration-add-only-keeps-source-require
  (let [{:keys [dir api worker]} (tmp-project!)
        orig-api    (slurp api)
        orig-worker (slurp worker)]
    (try
      (with-upc-stubs #{"app.api" "app.worker"}
        {"app.api" true "app.worker" true}
        (let [result (upc/update-callers-requires!
                      {:moved-qns   ["shop.orders/place-order"
                                     "shop.orders/refresh-cache"]
                       :source-ns   "shop.orders"
                       :target-ns   "shop.orders.core"
                       :project-dir dir
                       :scope       "test-upc"})
              post-api    (slurp api)
              post-worker (slurp worker)]
          (is (contains? result :ok))
          (is (= 2 (-> result :ok :callers-updated)))
          (is (empty? (-> result :ok :requires-removed)))
          (is (str/includes? post-api "shop.orders.core"))
          (is (str/includes? post-api "[shop.orders :as orders]")
              "shop.orders require preserved (still-used branch)")
          (is (str/includes? post-worker "shop.orders.core"))
          (is (not= orig-api post-api))
          (is (not= orig-worker post-worker))))
      (finally (cleanup! dir)))))

(deftest integration-remove-source-when-unused
  (let [{:keys [dir api]} (tmp-project!)]
    (try
      (with-upc-stubs #{"app.api"}
        {"app.api" false} ; caller no longer uses source-ns
        (let [result (upc/update-callers-requires!
                      {:moved-qns   ["shop.orders/place-order"]
                       :source-ns   "shop.orders"
                       :target-ns   "shop.orders.core"
                       :project-dir dir
                       :scope       "test-upc"})
              post-api (slurp api)]
          (is (contains? result :ok))
          (is (= ["app.api"] (-> result :ok :requires-added)))
          (is (= ["app.api"] (-> result :ok :requires-removed)))
          (is (str/includes? post-api "shop.orders.core"))
          (is (not (str/includes? post-api "[shop.orders :as orders]"))
              "shop.orders require should have been removed")))
      (finally (cleanup! dir)))))

(deftest integration-preview-leaves-disk-untouched
  (let [{:keys [dir api worker]} (tmp-project!)
        orig-api    (slurp api)
        orig-worker (slurp worker)]
    (try
      (with-upc-stubs #{"app.api" "app.worker"}
        {"app.api" true "app.worker" true}
        (let [result (upc/update-callers-requires!
                      {:moved-qns   ["shop.orders/place-order"]
                       :source-ns   "shop.orders"
                       :target-ns   "shop.orders.core"
                       :project-dir dir
                       :scope       "test-upc"
                       :preview?    true})]
          (is (contains? result :ok))
          (is (true? (-> result :ok :preview?)))
          (is (= orig-api (slurp api)) "preview must not touch api.clj")
          (is (= orig-worker (slurp worker)) "preview must not touch worker.clj")))
      (finally (cleanup! dir)))))

(deftest integration-empty-moved-qns-rop-error
  (testing "empty moved-qns short-circuits to {:error :empty-moved-qns}"
    (let [r (upc/update-callers-requires!
             {:moved-qns []
              :source-ns "x"
              :target-ns "y"})]
      (is (= :empty-moved-qns (:error r)))
      (is (not (contains? r :ok))))))

(deftest integration-blank-source-ns-rop-error
  (testing "blank source-ns short-circuits before compute-cut-edges"
    (let [r (upc/update-callers-requires!
             {:moved-qns ["a/b"]
              :source-ns "  "
              :target-ns "y"})]
      (is (= :missing-source-ns (:error r))))))
