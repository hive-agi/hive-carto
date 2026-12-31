;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.auto-polyglot-test
  "`carto auto`'s second leg: one index command covering a mixed repository.

   The load-bearing property is NOT that the polyglot leg runs — it is that
   the leg can never damage the Clojure one. A machine with no engine, a
   scope with no foreign source, an engine that throws mid-scan: each must
   leave `auto` reporting the Clojure work it actually did. Every test here
   injects a stub analyzer or stub deps; none requires the engine binary."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.auto :as auto]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.polyglot :as polyglot]
            [hive-carto.cartography.handlers.polyglot.leg :as leg]
            [hive-carto.cartography.scan.hashes :as hashes]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.index :as index]
            [hive-carto.cartography.scan.polyglot.ports :as ports]
            [hive-carto.cartography.scan.polyglot.promote :as promote]
            [hive-carto.cartography.scan.tags :as tags]))

;; =============================================================================
;; Stubs
;; =============================================================================

(defrecord LegAnalyzer [available? calls]
  ports/IPolyglotAnalyzer
  (-provider-id [_] :stub)
  (-available? [_] available?)
  (-row-spec [_] cbm/row-spec)
  (-ensure-index! [_ dir _]
    (swap! calls conj dir)
    {:handle (str "stub:" dir) :indexed? true})
  (-nodes [_ _] [])
  (-edges [_ _] []))

(defn- analyzer [available?] (->LegAnalyzer available? (atom [])))

(def ^:private checkout
  "This repository's own checkout, a pure-Clojure scope that exists on disk on
   any machine the suite runs on (the runner starts in the project root)."
  (.getCanonicalPath (java.io.File. (System/getProperty "user.dir"))))

;; =============================================================================
;; The leg never damages the Clojure work
;; =============================================================================

(deftest off-never-classifies-and-never-probes
  (let [a (analyzer true)
        out (polyglot/polyglot-leg! {:scope "/tmp" :analyzer a :polyglot-mode :off})]
    (is (= {:strategy :off} out))
    (is (empty? @(:calls a)) "an :off leg does not reach the engine at all")))

(deftest an-unresolvable-scope-is-data-not-an-error
  (let [out (polyglot/polyglot-leg! {:scope "::not-a-scope::"
                                     :analyzer (analyzer true)
                                     :polyglot-mode :auto})]
    (is (= :none (:strategy out)))
    (is (= :unresolvable-scope (:reason out)))
    (is (nil? (:error out)) "auto must not surface this as a failed command")))

(deftest a-missing-engine-degrades-with-an-actionable-reason
  (let [a (analyzer false)
        out (polyglot/polyglot-leg! {:scope checkout
                                     :analyzer a
                                     :polyglot-mode :force})]
    (is (false? (:indexed? out)))
    (is (= :analyzer-unavailable (:reason out)))
    (is (some->> (:message out) (re-find #"install the engine"))
        "the message names the fix, not just the fault")
    (is (empty? @(:calls a)) "an unavailable engine is never asked to index")))

(deftest the-leg-is-fully-rescued-at-the-auto-boundary
  (testing "an analyzer that throws leaves the Clojure leg's answer intact"
    (let [boom (reify ports/IPolyglotAnalyzer
                 (-provider-id [_] :boom)
                 (-available? [_] (throw (ex-info "engine exploded" {})))
                 (-row-spec [_] cbm/row-spec)
                 (-ensure-index! [_ _ _] {:handle "x" :indexed? true})
                 (-nodes [_ _] [])
                 (-edges [_ _] []))
          dir  (doto (java.io.File. (System/getProperty "java.io.tmpdir")
                                    (str "carto-auto-rescue-" (System/nanoTime)))
                 (.mkdirs))]
      (try
        ;; :force so the leg reaches the analyzer whatever the scope holds —
        ;; the subject here is the rescue, not the routing.
        (let [leg (#'auto/polyglot-leg {:scope (.getAbsolutePath dir)
                                        :analyzer boom
                                        :polyglot "force"})]
          (is (= {:strategy :none :reason :leg-failed} leg)))
        (finally (.delete dir))))))

;; =============================================================================
;; Mode coercion — this param crosses MCP, so it arrives as a string
;; =============================================================================

(deftest routing-accepts-every-spelling-the-wire-can-produce
  (testing "the routing vocabulary is closed, and coercion into it is total"
    (is (= :off   (leg/->routing "off")))
    (is (= :off   (leg/->routing false)))
    (is (= :off   (leg/->routing "false")) "JSON-encoded booleans arrive as strings")
    (is (= :force (leg/->routing "force")))
    (is (= :force (leg/->routing true)))
    (is (= :auto  (leg/->routing nil)))
    (is (= :auto  (leg/->routing "typo"))
        "an unrecognised value must not silently disable a tier")
    (is (every? leg/routings (map leg/->routing ["off" "force" "auto" "typo" nil true false]))
        "every answer is a member of the declared set")))

(deftest planning-is-separable-from-executing
  (testing "plan answers what auto WOULD do, without touching the engine"
    (let [a   (analyzer true)
          ctx (leg/plan {:scope checkout
                         :routing :auto
                         :analyzer a})]
      (is (= :skipped (:action ctx))
          "a pure-Clojure scope stops at gate 3, before the engine question")
      (is (empty? @(:calls a)) "and nothing was indexed to find that out")))
  (testing "every stage stamps an action from the declared closed set"
    (doseq [request [{:scope "/tmp" :routing :off}
                     {:scope "::nope::" :routing :auto}
                     {:scope checkout :routing :auto}
                     {:scope checkout :routing :force
                      :analyzer (analyzer false)}]]
      (is (contains? leg/actions (:action (leg/plan request)))
          (str "plan left an undeclared action for " (pr-str request))))))

(deftest gates-run-cheapest-first
  (testing "the :off gate precedes the target gate, so a bogus scope with the
            tier off is still just :off — the stat never happens"
    (is (= :off (:action (leg/plan {:scope "::nope::" :routing :off})))))
  (testing "the target gate precedes the baseline gate, so a scope that is not
            on disk is never classified"
    (is (= :unresolvable (:action (leg/plan {:scope "::nope::" :routing :force})))
        ":force must not push a nonexistent directory through to the engine"))
  (testing "the engine gate is last — reached only once a scan is warranted"
    (let [a (analyzer false)]
      (is (= :unavailable (:action (leg/plan {:scope checkout
                                              :routing :force
                                              :analyzer a})))))))

(deftest an-unplanned-action-degrades-instead-of-throwing
  (testing "a context carrying no known action still yields a report map"
    (let [out (leg/execute! (leg/map->LegContext {:action :something-new}))]
      (is (= :none (:strategy out)))
      (is (= :unplanned-action (:reason out))))))

;; =============================================================================
;; Envelope merging
;; =============================================================================

(deftest merge-payload-adds-to-the-inner-json-without-losing-it
  (let [inner (common/text-result {:command "auto" :strategy "cold" :files 3})
        out   (common/merge-payload inner {:polyglot {:strategy :none}})
        body  (json/read-str (:text out) :key-fn keyword)]
    (is (= "auto" (:command body)))
    (is (= 3 (:files body)) "the inner leg's own fields survive")
    (is (= "none" (get-in body [:polyglot :strategy])))))

(deftest merge-payload-degrades-rather-than-corrupting
  (testing "a non-JSON payload is returned untouched"
    (let [plain {:type "text" :text "not json at all"}]
      (is (= plain (common/merge-payload plain {:polyglot {:strategy :none}})))))
  (testing "nothing to merge is a no-op"
    (let [inner (common/text-result {:command "auto"})]
      (is (= inner (common/merge-payload inner {}))))))

;; =============================================================================
;; The hash tier — what makes the NEXT auto incremental
;; =============================================================================

(def ^:private outlines
  [{:file "/repo/cmd/main.go" :module "cmd" :lang :go :forms []}
   {:file "/repo/pkg/util.go" :module "pkg" :lang :go :forms []}])

(deftest outline-hashes-track-exactly-what-the-engine-indexed
  (let [hs (promote/outline-hashes (fn [p] (str "sha-" p)) outlines)]
    (is (= 2 (count hs)))
    (is (= "sha-/repo/cmd/main.go" (get hs "/repo/cmd/main.go"))))
  (testing "a file whose hash cannot be read is dropped, never tracked as nil"
    (let [hs (promote/outline-hashes (fn [p] (when (= p "/repo/pkg/util.go") "sha")) outlines)]
      (is (= {"/repo/pkg/util.go" "sha"} hs))
      (is (not (contains? hs "/repo/cmd/main.go"))
          "a nil sha would compare unequal forever; untracked re-reads as :added")))
  (testing "no hash fn means no baseline, not a crash"
    (is (= {} (promote/outline-hashes nil outlines)))))

(deftest barren-hashes-track-what-the-walk-offers-and-the-engine-refused
  (let [walked  ["/repo/cmd/main.go" "/repo/pkg/util.go" "/repo/scripts/ci.sh"]
        tracked (keys (promote/outline-hashes (fn [p] (str "sha-" p)) outlines))]
    (testing "only the difference is recorded — outlined files are not re-hashed here"
      (is (= {"/repo/scripts/ci.sh" "sha-/repo/scripts/ci.sh"}
             (promote/barren-hashes (fn [p] (str "sha-" p)) walked tracked))))
    (testing "an unreadable barren file is dropped, on outline-hashes' rule"
      (is (= {} (promote/barren-hashes (constantly nil) walked tracked))))
    (testing "no hash fn and no walk both mean no barren rows, not a crash"
      (is (= {} (promote/barren-hashes nil walked tracked)))
      (is (= {} (promote/barren-hashes (constantly "sha") nil tracked)))
      (is (= {} (promote/barren-hashes (constantly "sha") [] tracked))))
    (testing "nothing tracked yet means the whole walk is barren"
      (is (= 3 (count (promote/barren-hashes (constantly "sha") walked nil)))))))

(deftest outline-hashes-key-by-the-path-the-staleness-walk-will-report
  (testing "provider paths are RELATIVE; the tracked key must be absolutized"
    (let [relative [{:file "cmd/main.go" :module "cmd" :lang :go :forms []}
                    {:file "pkg/util.go" :module "pkg" :lang :go :forms []}]
          hs (promote/outline-hashes #(index/absolutize "/repo" %)
                                     (constantly "sha")
                                     relative)]
      (is (= #{"/repo/cmd/main.go" "/repo/pkg/util.go"} (set (keys hs)))
          "relative keys can never match the walk's absolute paths, so every
           file would read as :added on every pass and the tier would never
           reach :warm-fresh")))
  (testing "an already-absolute provider path is not re-rooted"
    (is (= "/elsewhere/a.go" (index/absolutize "/repo" "/elsewhere/a.go"))))
  (testing "no root means the provider path is tracked unchanged"
    (is (= "cmd/main.go" (index/absolutize nil "cmd/main.go")))))

(deftest index-scan-without-hash-seams-still-indexes
  (testing "the hash seams are optional — the pure index path needs no store"
    (let [report (index/index-scan!
                  {:embed-fn (fn [_] {})
                   :write-edges-fn (fn [_] {:committed 0 :requested 0})}
                  {:provider :stub :entries {} :edges [] :outlines outlines
                   :languages #{:go} :warnings []})]
      (is (= 2 (:files report)))
      (is (= 0 (:files-hashed report))))))

;; =============================================================================
;; Tier separation — the reason polyglot hashes are a different namespace
;; =============================================================================

(defn- mem-store []
  (let [rows (atom {})]
    {:rows    rows
     :query   (fn [tags] (filterv #(every? (set (:tags %)) tags) (vals @rows)))
     :add!    (fn [e] (swap! rows assoc (:id e) e) (:id e))
     :delete! (fn [id] (swap! rows dissoc id) nil)
     :exists? (constantly true)}))

(deftest the-two-hash-tiers-do-not-see-each-other
  (let [{:keys [rows] :as store} (mem-store)]
    (hashes/store-hashes!* store {"/repo/src/core.clj" "clj-sha"} "scope")
    (hashes/store-hashes!* store {"/repo/cmd/main.go" "go-sha"} "scope"
                           index/hash-opts)
    (testing "both tiers landed"
      (is (= 2 (count @rows))))
    (testing "a Clojure read sees only Clojure paths"
      (let [clj ((:query store) [tags/carto-tag tags/perfile-hash-tag])]
        (is (= ["/repo/src/core.clj"] (mapv tags/entry-file-path clj))
            "a .go path here would be handed to the Clojure parser by sync")))
    (testing "a polyglot read sees only polyglot paths"
      (let [pg ((:query store) [tags/carto-tag tags/polyglot-hash-tag])]
        (is (= ["/repo/cmd/main.go"] (mapv tags/entry-file-path pg)))))
    (testing "a Clojure pass does NOT reap the polyglot rows it did not index"
      (hashes/store-hashes!* store {"/repo/src/core.clj" "clj-sha-2"} "scope")
      (is (= 2 (count @rows))
          "the absent-path branch never even queries the other tier's tag"))))

(deftest one-file-in-both-tiers-keeps-two-rows
  (testing "the id prefixes differ, so neither tier overwrites the other"
    (let [{:keys [rows] :as store} (mem-store)]
      (hashes/store-hashes!* store {"/repo/shared.x" "a"} "scope")
      (hashes/store-hashes!* store {"/repo/shared.x" "b"} "scope" index/hash-opts)
      (is (= 2 (count @rows))))))
