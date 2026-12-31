;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.dead-code-batch-test
  "Batched-path coverage for the :dead-code detector.

   The detector routes every KG read through the `DeadCodeEdgeSource` seam so
   the whole scan issues exactly ONE batched edge fetch. These tests inject a
   stub record (DIP — no with-redefs on a concretion) that:
     1. serves a fixed fixture graph, and
     2. counts how many times `enumerate-forms` / `edge-maps` are called.

   Assertions:
     - run-fn against the stub yields exactly the findings the reachability +
       scoring rules dictate on the fixture (the result the pre-batch per-row
       algorithm produced), and
     - `edge-maps` is called once — reachability + entry-point classification
       are one batch, not O(forms) round-trips."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.dead-code :as dead-code]))

;; =============================================================================
;; Stub edge source (defrecord seam)
;; =============================================================================

(defrecord StubEdgeSource [rows graph enum-count fetch-count]
  dead-code/DeadCodeEdgeSource
  (enumerate-forms [_ _scope]
    (swap! enum-count inc)
    rows)
  (edge-maps [_ _qns _scope]
    (swap! fetch-count inc)
    graph))

(defn- stub
  [rows graph]
  (->StubEdgeSource rows graph (atom 0) (atom 0)))

;; =============================================================================
;; Fixture
;; =============================================================================

(defn- row [qn typ vis] {:qn qn :file "f.clj" :line 1 :type typ :visibility vis})

(def ^:private rows
  ;; four entry-points (name / mcp-tool-registrant / IAddon impl / defmethod)
  ;; plus a mix of reachable + dead defs exercising every confidence branch.
  [(row "app.main/-main"           "defn"      "public")   ; entry: -main
   (row "app.tools/register-all"   "defn"      "public")   ; entry: mcp tool registrant
   (row "app.addon/MyAddon"        "defrecord" "public")   ; entry: IAddon implementer
   (row "app.core/some-mm"         "defmethod" "public")   ; entry: reached by dispatch
   (row "app.core/live"            "defn"      "public")   ; reachable from -main
   (row "app.tools/helper"         "defn-"     "private")  ; reachable from register-all
   (row "app.core/mm-live"         "defn-"     "private")  ; reachable from some-mm
   (row "app.core/dead-priv"       "defn-"     "private")  ; dead, 0 callers -> 0.7
   (row "app.core/dead-pub"        "defn"      "public")   ; dead, 0 callers -> 0.9
   (row "app.core/orphan-caller"   "defn-"     "private")  ; dead, 0 callers -> 0.7
   (row "app.core/pub-caller-dead" "defn"      "public")   ; dead, dead caller -> 0.5
   (row "app.core/dead-multi"      "defmulti"  "public")   ; dead, 0 callers -> 0.9
   (row "app.core/mm-dead"         "defn-"     "private")]) ; dead, multimethod upstream -> 0.3 ; dead, multimethod upstream -> 0.3

(def ^:private graph
  {:qn->callees    {"app.tools/register-all" ["hive-mcp.tools/register-tool!"]}
   :qn->implements {"app.addon/MyAddon" ["hive-addon.protocol/IAddon"]}
   :qn->callers    {"app.core/live"            ["app.main/-main"]
                    "app.tools/helper"         ["app.tools/register-all"]
                    "app.core/mm-live"         ["app.core/some-mm"]
                    "app.core/pub-caller-dead" ["app.core/orphan-caller"]
                    "app.core/mm-dead"         ["app.core/dead-multi"]}})

(def ^:private expected-findings
  ;; `app.core/some-mm` is absent on purpose: a defmethod is an entry point, so
  ;; it never becomes a candidate, and `app.core/mm-live` is live through it.
  #{{:qn "app.core/dead-priv"       :file "f.clj" :line 1
     :reason "private with zero callers"                :confidence 0.7}
    {:qn "app.core/dead-pub"        :file "f.clj" :line 1
     :reason "no callers and not an entry-point"        :confidence 0.9}
    {:qn "app.core/orphan-caller"   :file "f.clj" :line 1
     :reason "private with zero callers"                :confidence 0.7}
    {:qn "app.core/pub-caller-dead" :file "f.clj" :line 1
     :reason "public surface unreached from entries"    :confidence 0.5}
    {:qn "app.core/dead-multi"      :file "f.clj" :line 1
     :reason "no callers and not an entry-point"        :confidence 0.9}
    {:qn "app.core/mm-dead"         :file "f.clj" :line 1
     :reason "unreachable from entry-points (degraded: multimethod upstream)"
     :confidence 0.3}})

;; =============================================================================
;; Tests
;; =============================================================================

(deftest batched-run-fn-matches-per-row-findings
  (testing "run-fn over the stub yields exactly the reachability+scoring result"
    (let [src     (stub rows graph)
          results (dead-code/run-fn {:scope "fixture"} src)]
      (is (vector? results))
      (is (= expected-findings
             (into #{} (map #(select-keys % [:qn :file :line :reason :confidence]))
                   results))
          "entry-points (name / tool-registrant / IAddon) are excluded; every
           dead def is flagged with the rule-dictated confidence + reason")
      (testing "and each row also carries the facts the scoring consumed"
        (is (= #{:visibility :form-type :caller-count :callers :multimethod-upstream?}
               (into #{} (mapcat #(keys (dissoc % :qn :file :line :reason :confidence)))
                     results)))))))

(deftest batched-run-fn-issues-single-fetch
  (testing "the whole scan is ONE batched edge fetch, not O(forms) queries"
    (let [src (stub rows graph)]
      (dead-code/run-fn {:scope "fixture"} src)
      (is (= 1 @(:fetch-count src))
          "edge-maps (reachability + entry-point edges) called exactly once")
      (is (= 1 @(:enum-count src))
          "forms enumerated exactly once"))))

(deftest blank-scope-short-circuits-before-fetch
  (testing "nil/blank scope returns [] without touching the edge source"
    (let [src (stub rows graph)]
      (is (= [] (dead-code/run-fn {:scope "   "} src)))
      (is (= [] (dead-code/run-fn {:scope nil} src)))
      (is (= 0 @(:fetch-count src)))
      (is (= 0 @(:enum-count src))))))
