(ns hive-carto.cartography.scan.kondo-primary-test
  "CARTO-SCAN-PERF: without a fresh sidecar generation a full scan answers
   from its kondo prefetch instead of waiting out the LSP timebox."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.analysis :as analysis]))

(defn- pf
  "A prefetch handle whose future answers `v`."
  [v]
  {:result (future v)})

(def ^:private kondo-ok
  {:var-defs [{:ns 'a :name 'f :file "file:///p/a.clj"}]
   :call-graph [{:caller-ns 'a :caller-fn 'f :callee-ns 'b :callee-fn 'g}]})

(defn- recording
  "An lsp-fn that records its params and answers `v`."
  [calls v]
  (fn [params] (swap! calls conj params) v))

(deftest source-selection-is-a-pure-table
  (is (= :kondo-primary (analysis/analysis-source {:lsp-fresh? false :prefetch? true :enabled? true})))
  (is (= :lsp (analysis/analysis-source {:lsp-fresh? true :prefetch? true :enabled? true})))
  (is (= :lsp (analysis/analysis-source {:lsp-fresh? false :prefetch? false :enabled? true})))
  (is (= :lsp (analysis/analysis-source {:lsp-fresh? false :prefetch? true :enabled? false}))))

(deftest a-stale-sidecar-answers-from-kondo-and-never-waits-on-lsp
  (let [calls (atom [])
        warm  (atom [])
        out   (analysis/resolve-analysis
               {:fresh-fn (constantly false)
                :lsp-fn   (recording calls {:var-defs [{:name 'lsp}]})
                :warm-fn  #(swap! warm conj %)}
               {:project-root "/p" :kondo-prefetch (pf kondo-ok)})]
    (is (= [] @calls) "the LSP resolve is never called")
    (is (= ["/p"] @warm) "the sidecar is asked, once, to build a generation for the next scan")
    (is (= :kondo-primary (:analysis-source out)))
    (is (= (:var-defs kondo-ok) (:var-defs out)))
    (is (= (:call-graph kondo-ok) (:call-graph out)))
    (is (= [] (:ns-graph out)))
    (is (not (:error out)))
    (is (nat-int? (:analysis-ms out)))))

(deftest a-fresh-sidecar-keeps-the-lsp-path
  (let [calls (atom [])
        warm  (atom [])
        out   (analysis/resolve-analysis
               {:fresh-fn (constantly true)
                :lsp-fn   (recording calls {:var-defs [{:name 'lsp}] :call-graph []})
                :warm-fn  #(swap! warm conj %)}
               {:project-root "/p" :kondo-prefetch (pf kondo-ok)})]
    (is (= [{:project-root "/p"}] @calls))
    (is (= [] @warm))
    (is (= :lsp (:analysis-source out)))
    (is (= [{:name 'lsp}] (:var-defs out)))))

(deftest an-unusable-kondo-answer-falls-back-to-lsp
  (doseq [[label v expected] [["error" {:error :analysis/kondo-failed} :analysis/kondo-failed]
                              ["empty" {:var-defs [] :call-graph []} :empty-var-defs]]]
    (testing label
      (let [calls (atom [])
            out   (analysis/resolve-analysis
                   {:fresh-fn (constantly false)
                    :lsp-fn   (recording calls {:error :analysis/resolve-timeout})}
                   {:project-root "/p" :kondo-prefetch (pf v)})]
        (is (= 1 (count @calls)))
        (is (= :lsp-fallback (:analysis-source out)))
        (is (= expected (:kondo-failure out)))
        (is (= :analysis/resolve-timeout (:error out)) "the LSP answer, error included, is kept"))))
  (testing "a prefetch that outlives the budget"
    (let [out (analysis/resolve-analysis
               {:fresh-fn   (constantly false)
                :lsp-fn     (constantly {:var-defs [{:name 'lsp}]})
                :timeout-ms 20}
               {:project-root "/p" :kondo-prefetch {:result (future (Thread/sleep 2000) kondo-ok)}})]
      (is (= :lsp-fallback (:analysis-source out)))
      (is (= :timeout (:kondo-failure out))))))

(deftest a-throwing-freshness-probe-reads-as-stale
  (let [out (analysis/resolve-analysis
             {:fresh-fn (fn [_] (throw (ex-info "probe blew up" {})))
              :lsp-fn   (fn [_] (throw (ex-info "must not run" {})))}
             {:project-root "/p" :kondo-prefetch (pf kondo-ok)})]
    (is (= :kondo-primary (:analysis-source out)))))

(deftest no-prefetch-or-switch-off-is-the-old-behaviour
  (testing "no prefetch (CARTO_KONDO_PREFETCH=off)"
    (let [calls (atom [])]
      (analysis/resolve-analysis {:fresh-fn (constantly false) :lsp-fn (recording calls {:var-defs []})}
                                 {:project-root "/p" :kondo-prefetch nil})
      (is (= 1 (count @calls)))))
  (testing "CARTO_KONDO_PRIMARY=off"
    (let [calls (atom [])
          out   (analysis/resolve-analysis {:fresh-fn (constantly false) :enabled? false
                                            :lsp-fn (recording calls {:var-defs []})}
                                           {:project-root "/p" :kondo-prefetch (pf kondo-ok)})]
      (is (= 1 (count @calls)))
      (is (= :lsp (:analysis-source out)))))
  (is (analysis/kondo-primary-enabled? nil))
  (doseq [v ["off" " OFF" "false" "0"]]
    (is (not (analysis/kondo-primary-enabled? v)) v)))
