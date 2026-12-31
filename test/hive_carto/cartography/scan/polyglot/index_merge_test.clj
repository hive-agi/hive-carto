;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.index-merge-test
  "Two analyzers over one scope.

   - the fold of their reports is a valid report that keeps each one's own
   - each analyzer embeds and REAPS only the namespaces it outlined, so a
     native tier and the engine sharing a scope never sweep each other"
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.lang.stub-tier :as stub]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.index :as index]
            [hive-carto.cartography.scan.polyglot.ports :as ports]
            [hive-carto.cartography.scan.polyglot.schema :as schema]
            [hive-carto.cartography.scan.polyglot.tier-analyzer :as ta]))

(deftest merging-reports-sums-counts-and-keeps-each-tier-s-own
  (let [a {:provider :go :files 7 :forms 38 :entries 38
           :edges-collected 100 :edges-committed 100 :edges-requested 100 :edges-dropped 5
           :files-hashed 7 :files-barren 0 :hash-summary {:added 7}
           :reap-summary {:retracted 3 :edges-retracted 10}
           :timings {:embed-ms 10 :index-ms 700} :languages #{:go} :warnings ["w1"]}
        b {:provider :cbm :files 3 :forms 9 :entries 9
           :edges-collected 4 :edges-committed 4 :edges-requested 4 :edges-dropped 0
           :files-hashed 3 :files-barren 1 :hash-summary {:added 2 :updated 1}
           :reap-summary {:retracted 0}
           :timings {:embed-ms 5 :index-ms 9000} :languages #{:py} :warnings []}
        m (index/merge-reports [a b])]
    (is (schema/valid-report? m))
    (is (= :go (:provider m)))
    (is (= [:go :cbm] (:providers m)))
    (is (= 10 (:files m)))
    (is (= 47 (:forms m)))
    (is (= 5 (:edges-dropped m)))
    (is (= #{:go :py} (:languages m)))
    (is (= ["w1"] (:warnings m)))
    (is (= {:embed-ms 15 :index-ms 9700} (:timings m)))
    (is (= {:added 9 :updated 1} (:hash-summary m)))
    (is (= {:retracted 3 :edges-retracted 10} (:reap-summary m)))
    (is (= [a b] (:reports m)) "the fold never hides which tier did what")))

(deftest a-crashed-tier-is-not-masked-by-a-healthy-one-in-the-fold
  ;; The fold's honesty invariant: [crashed ok] must not read as ok. The Go
  ;; segfault answered a nil-provider :crashed report while the engine answered
  ;; :ok; the aggregate has to be :crashed and every tier's row has to survive.
  (let [go   {:provider nil :status :crashed :reason "{:error :host-failed}"
              :files 0 :forms 0 :entries 0 :edges-collected 0 :edges-committed 0
              :edges-requested 0 :edges-dropped 0 :languages #{} :warnings ["host-failed"]}
        cbm  {:provider :cbm :status :ok :files 3 :forms 9 :entries 9
              :edges-collected 4 :edges-committed 4 :edges-requested 4 :edges-dropped 0
              :languages #{:py} :warnings []}
        m    (index/merge-reports [go cbm])]
    (is (schema/valid-report? m))
    (testing "the aggregate is worst-first, so a crashed tier is never hidden"
      (is (= :crashed (:status m))))
    (testing "every provider keeps its own row"
      (is (= [{:provider nil :status :crashed :forms 0 :reason "{:error :host-failed}"}
              {:provider :cbm :status :ok :forms 9 :reason nil}]
             (:provider-status m))))
    (testing "and crashed-providers names exactly the crashed one"
      (is (= [nil] (mapv :provider (index/crashed-providers m)))))))

(defrecord PyEngine []
  ports/IPolyglotAnalyzer
  (-provider-id [_] :engine)
  (-available? [_] true)
  (-row-spec [_] (assoc cbm/row-spec :exclude-exts #{"toy"}))
  (-ensure-index! [_ dir _] {:handle (str "engine:" dir) :indexed? true :nodes 2})
  (-nodes [_ _]
    [{"label" "Function" "name" "main" "qn" "p.src.m.main" "file" "src/m.py"
      "line" "1" "end_line" "3" "exported" "true" "test" "false" "doc" ""}
     ;; A toy-language row the engine also saw: refused, because the tier owns it.
     {"label" "Function" "name" "Caller" "qn" "p.pkg.b.b.Caller" "file" "pkg/b/b.toy"
      "line" "5" "end_line" "8" "exported" "true" "test" "false" "doc" ""}])
  (-edges [_ _] {:rows [] :skipped []}))

(deftest each-analyzer-reaps-only-what-it-outlined
  (let [reaps  (atom [])
        embeds (atom [])
        deps   {:embed-fn       (fn [entries]
                                  (swap! embeds conj (set (keys entries)))
                                  (into {} (map (fn [k] [k (str "id:" k)])) (keys entries)))
                :write-edges-fn (fn [edges] {:committed (count edges) :requested (count edges)})
                :reap-fn        (fn [spec] (swap! reaps conj spec) {:retracted 0})}
        report (index/scan-polyglot! {:project-id  "pid"
                                      :project-dir "/repo"
                                      :analyzers   [(ta/analyzer (stub/indexing-tier :toy "toy" stub/index-answer))
                                                    (->PyEngine)]
                                      :deps        deps})]
    (is (schema/valid-report? report))
    (is (= [:toy :engine] (:providers report)))
    (testing "the tier's rows and the engine's rows both landed, once each"
      (is (= [#{"pkg.a/Iface" "pkg.a/Iface.M" "pkg.a/T" "pkg.a/T.M" "pkg.b/Caller" "pkg.b/TestCaller"}
              #{"src.m/main"}]
             @embeds)
          "the engine's copy of the toy declaration was refused by its own spec"))
    (testing "each reap names only its own namespaces"
      (is (= 2 (count @reaps)))
      (is (= #{"pkg.a" "pkg.b" "pkg.a.a" "pkg.b.b" "pkg.b.b_test"} (set (keys (first @reaps))))
          "the tier sweeps its modules AND the legacy per-file addresses of its files")
      (is (= #{"src.m"} (set (keys (second @reaps))))
          "the engine never names a namespace the tier owns"))
    (is (= 4 (:files report)) "three toy files and one python file")
    (is (= 7 (:forms report)))
    (is (= #{:toy :py} (:languages report)))
    (is (number? (:total-ms (:timings report))))))

(deftest a-single-analyzer-reports-as-before
  (let [deps   {:embed-fn (fn [_] {}) :write-edges-fn (fn [_] {:committed 0 :requested 0})}
        report (index/scan-polyglot! {:project-id "pid" :project-dir "/repo"
                                      :analyzer (->PyEngine) :deps deps})]
    (is (schema/valid-report? report))
    (is (= :engine (:provider report)))
    (is (not (contains? report :providers)) "no fold, no fold keys")))
