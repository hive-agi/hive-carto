;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.ttrack-port-clocks-trifecta-test
  "deftrifecta for the ttrack-port-clocks EDN recipe pack (M3.1).

   Verifies that direct java.time.* / System/currentTimeMillis sites are
   detected by the EDN-loaded recipe entries and rewritten to the
   `hive-ttracking.clock` facade calls. Closes the ttrack DIP rule
   (memory `feedback_ttrack_time_dip.md`).

   Subject: `port-source` — given (recipe-key, source-str), runs the
   EDN-registered recipe through `data-scan/scan-source` against an
   in-memory file, returns the projected hit-vec.

   Facets:
     - Golden: 6 cases, one per ported pair (millis / instant / zoned /
       local-date-time / local-date / fq-millis). Snapshot at
       test/golden/cartography/recipes/ttrack-port-clocks.edn.
     - Property: scan-source against random ttrack patterns is total
       and always returns a vector.
     - Mutation: empty / nil / wrong-shape kills fail the snapshot.

   Plus direct deftests pinning:
     - Loader populates the registry (load-edn-recipes! is idempotent)
     - Guard skips hive-ttracking.clock itself (DIP-internal calls stay)"
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.recipes.core :as registry]
            [hive-carto.cartography.recipes.data-scan :as ds]
            [hive-carto.cartography.recipes.loader :as loader]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; Fixture: load EDN recipes once
;; =============================================================================

(use-fixtures :once
  (fn [f]
    (loader/load-edn-recipes!)
    (f)))

;; =============================================================================
;; Subject under test
;; =============================================================================

(defn port-source
  "Scan `source` against the EDN-registered recipe `recipe-key`. Adapter
   used by every facet so mutations on this var propagate end-to-end."
  [recipe-key source]
  (let [entry (registry/get-recipe recipe-key)
        spec  (ds/entry->spec entry)]
    (vec (ds/scan-source source spec))))

;; =============================================================================
;; Golden projection — old/new only (line/col vary across rewrite-clj versions)
;; =============================================================================

(defn- project-hit
  [h]
  {:old (:old-body-str h)
   :new (-> h :suggestion :new-body)})

(defn- project-hits [hits] (mapv project-hit hits))

;; =============================================================================
;; Generators — recipe-key paired with a random source string
;; =============================================================================

(def ^:private gen-recipe-key
  (gen/elements
   [:ttrack-port-current-time-millis
    :ttrack-port-fq-instant-now
    :ttrack-port-instant-now
    :ttrack-port-local-date-now
    :ttrack-port-local-date-time-now
    :ttrack-port-zoned-date-time-now]))

(def ^:private gen-source
  (gen/elements
   ["(ns a) (defn f [] (System/currentTimeMillis))"
    "(ns a) (defn f [] (java.time.Instant/now))"
    "(ns a) (defn f [] (Instant/now))"
    "(ns a) (defn f [] (LocalDate/now))"
    "(ns a) (defn f [] (ZonedDateTime/now))"
    "(ns a) (defn f [] 42)" ; no match
    "(ns hive-ttracking.clock) (defn f [] (System/currentTimeMillis))" ; guard skip
    "" ; empty
    "{{ malformed"]))

(def ^:private gen-args
  (gen/tuple gen-recipe-key gen-source))

;; =============================================================================
;; Trifecta — golden + property + mutation
;; =============================================================================

(deftrifecta ttrack-port-clocks-contract
  hive-carto.cartography.recipes.ttrack-port-clocks-trifecta-test/port-source
  {:golden-path "test/golden/cartography/recipes/ttrack-port-clocks.edn"
   :apply?      true
   :cases
   {:millis
    [:ttrack-port-current-time-millis
     "(ns a) (defn f [] (System/currentTimeMillis))"]

    :fq-millis
    [:ttrack-port-fully-qualified-current-time-millis
     "(ns a) (defn f [] (java.lang.System/currentTimeMillis))"]

    :instant
    [:ttrack-port-instant-now
     "(ns a) (defn f [] (Instant/now))"]

    :fq-instant
    [:ttrack-port-fq-instant-now
     "(ns a) (defn f [] (java.time.Instant/now))"]

    :local-date
    [:ttrack-port-local-date-now
     "(ns a) (defn f [] (LocalDate/now))"]

    :zoned-date-time
    [:ttrack-port-zoned-date-time-now
     "(ns a) (defn f [] (ZonedDateTime/now))"]

    ;; Guard skip — clock ns is excluded; no hits even though the call appears.
    :guard-skip-self-clock
    [:ttrack-port-current-time-millis
     "(ns hive-ttracking.clock) (defn f [] (System/currentTimeMillis))"]}

   :xf            project-hits
   :gen           gen-args
   :pred          vector?
   :num-tests     60
   :mutations     [["always-empty" (fn [& _] [])]
                   ["always-nil"   (fn [& _] nil)]
                   ["bogus-shape"  (fn [_ _] [{:wrong "shape"}])]]})

;; =============================================================================
;; Direct unit assertions
;; =============================================================================

(deftest loader-registers-ten-ttrack-recipes
  (testing "EDN recipe pack lands all 10 mappings into the registry"
    (let [keys (registry/known-keys)]
      (is (contains? keys "ttrack-port-current-time-millis"))
      (is (contains? keys "ttrack-port-instant-now"))
      (is (contains? keys "ttrack-port-fq-instant-now"))
      (is (contains? keys "ttrack-port-local-date-now"))
      (is (contains? keys "ttrack-port-fq-local-date-now"))
      (is (contains? keys "ttrack-port-local-date-time-now"))
      (is (contains? keys "ttrack-port-fq-local-date-time-now"))
      (is (contains? keys "ttrack-port-zoned-date-time-now"))
      (is (contains? keys "ttrack-port-fq-zoned-date-time-now"))
      (is (contains? keys "ttrack-port-fully-qualified-current-time-millis")))))

(deftest loader-is-idempotent
  (testing "running load-edn-recipes! twice does not duplicate entries"
    (let [before (count (registry/known-keys))]
      (loader/load-edn-recipes!)
      (loader/load-edn-recipes!)
      (let [after (count (registry/known-keys))]
        (is (= before after) "registry size unchanged on repeat load")))))

(deftest guard-skips-clock-ns-itself
  (testing "DIP rule: hive-ttracking.clock's own (System/currentTimeMillis) is left alone"
    (let [hits (port-source
                :ttrack-port-current-time-millis
                "(ns hive-ttracking.clock) (defn f [] (System/currentTimeMillis))")]
      (is (= [] hits) "guard :ns-not-in must filter the clock ns out"))))

(deftest captures-flow-through-rewrite
  (testing "rewrite renders the canonical facade call"
    (let [hits (port-source
                :ttrack-port-instant-now
                "(ns x) (defn f [] (Instant/now))")]
      (is (= 1 (count hits)))
      (is (= "(hive-ttracking.clock/now-instant)"
             (-> hits first :suggestion :new-body))))))

(deftest multiple-sites-in-one-file
  (testing "every match site emits its own hit (no early-exit)"
    (let [hits (port-source
                :ttrack-port-current-time-millis
                "(ns x) (defn f [] (System/currentTimeMillis)) (defn g [] (System/currentTimeMillis))")]
      (is (= 2 (count hits))))))
