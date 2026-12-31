(ns hive-carto.artisan.carto.apply.propagation-cached-lsp-test
  "Propagation reads project analysis from the sidecar CACHE, stale-ok, and
   never triggers an LSP dump. Before this, every carto write ran
   `resolve-lsp-data` once per changed fn, whose cache check missed (the file
   had just changed) and queued a FULL clojure-lsp dump of the project while
   holding the file's projection lock.

   Collaborators are injected (stubs / the `*lsp-data-reader*` seam); no
   with-redefs, no sleeps."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.apply.propagation :as prop]))

(defn- recording-reader
  "A read-analysis stub answering `dump`, recording every [id opts] call."
  [calls dump]
  (fn [id opts] (swap! calls conj [id opts]) dump))

(def ^:private base
  {:project-dir    (fn [pid] (str "/ws/" pid))
   :project-id-for (fn [root] (subs root 4))})

(deftest read-cached-analysis-is-stale-ok
  (testing "the cache is always read with :ignore-staleness - a stale view, never a dump"
    (let [calls (atom [])]
      (prop/read-cached-analysis
       (assoc base :read-analysis (recording-reader calls {:pre-extracted true}))
       "proj")
      (is (= [["proj" {:ignore-staleness true}]] @calls)))))

(deftest read-cached-analysis-projects-both-dump-shapes
  (testing "pre-extracted sidecar shape is used as-is"
    (is (= {:var-defs [:vd] :call-graph [:cg]}
           (prop/read-cached-analysis
            (assoc base :read-analysis (fn [_ _] {:pre-extracted true
                                                  :var-defs [:vd]
                                                  :call-graph [:cg]}))
            "proj"))))
  (testing "monolithic dump shape goes through the extractors"
    (is (= {:var-defs [[:vd :raw]] :call-graph [[:cg :raw]]}
           (prop/read-cached-analysis
            (assoc base
                   :read-analysis (fn [_ _] {:analysis :raw})
                   :extract-vd    (fn [raw] [[:vd raw]])
                   :extract-cg    (fn [raw] [[:cg raw]]))
            "proj")))))

(deftest read-cached-analysis-degrades-to-nil
  (testing "no cache -> nil"
    (is (nil? (prop/read-cached-analysis (assoc base :read-analysis (fn [_ _] nil))
                                         "proj"))))
  (testing "lsp-mcp absent (no reader resolved) -> nil"
    (is (nil? (prop/read-cached-analysis base "proj"))))
  (testing "project outside the sidecar workspace -> nil, cache never read"
    (let [calls (atom [])]
      (is (nil? (prop/read-cached-analysis
                 (assoc base
                        :project-id-for (fn [_] nil)
                        :read-analysis  (recording-reader calls {:pre-extracted true}))
                 "proj")))
      (is (empty? @calls))))
  (testing "nil scope -> nil"
    (is (nil? (prop/read-cached-analysis
               (assoc base :read-analysis (fn [_ _] {:pre-extracted true}))
               nil)))))

(deftest find-callers-via-lsp-reads-through-the-seam
  (let [calls (atom 0)
        cg    [{:caller-ns 'a.b :caller-fn 'caller :callee-ns 'x.y :callee-fn 'target
                :file "file:///a/b.clj" :row 3}]]
    (testing "callers come from the cached call graph, one read"
      (binding [prop/*lsp-data-reader* (fn [_] (swap! calls inc) {:call-graph cg})]
        (is (seq (prop/find-callers-via-lsp "x.y" "target" "proj")))
        (is (= 1 @calls))))
    (testing "no cached analysis -> [] (no analysis is started)"
      (binding [prop/*lsp-data-reader* (fn [_] nil)]
        (is (= [] (prop/find-callers-via-lsp "x.y" "target" "proj")))))))

(deftest default-reader-never-resolves-the-dumping-path
  (testing "the default seam is the stale-ok cache reader, not resolve-lsp-data"
    (is (= #'prop/cached-lsp-data prop/*lsp-data-reader*))))
