(ns hive-carto.cartography.scan.kondo-union-prefetch-test
  "CARTO-SCAN-PERF: the kondo union pass is started before the LSP wait and
   reused by `analyze` when it covers the files the scan finally indexes."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.kondo-union :as ku]))

(defn- fake-resolve
  "Resolver that records each call and answers one def + one call per file."
  [calls]
  (fn [{:keys [files]}]
    (swap! calls conj (set files))
    {:var-defs   (mapv (fn [f] {:file (str "file://" f) :name 'x}) files)
     :call-graph (mapv (fn [f] {:file f :callee-fn 'y}) files)}))

(deftest analyze-reuses-a-covering-prefetch
  (let [calls (atom [])
        pf    (ku/prefetch ["/p/a.clj" "/p/b.cljc" "/p/c.cljel" "/p/d.edn"] (fake-resolve calls))
        out   (ku/analyze ["/p/a.clj" "/p/d.edn"] identity
                          {:prefetched pf :resolve-fn (fn [_] (throw (ex-info "fresh pass ran" {})))})]
    (testing "one resolve only, the prefetched one, over the clj candidates"
      (is (= [#{"/p/a.clj" "/p/b.cljc"}] @calls)))
    (testing "rows are restricted to the files analyze was asked for (URI or bare path)"
      (is (= :ok (:status out)))
      (is (= ["file:///p/a.clj"] (map :file (:var-defs out))))
      (is (= ["/p/a.clj"] (map :file (:call-graph out)))))))

(deftest analyze-runs-fresh-when-the-prefetch-does-not-cover
  (let [calls (atom [])
        pf    (ku/prefetch ["/p/a.clj"] (fake-resolve calls))
        fresh (atom nil)
        out   (ku/analyze ["/p/a.clj" "/p/z.clj"] identity
                          {:prefetched pf
                           :resolve-fn (fn [{:keys [files]}] (reset! fresh (set files))
                                         {:var-defs [{:file "/p/z.clj"}] :call-graph []})})]
    (is (= #{"/p/a.clj" "/p/z.clj"} @fresh))
    (is (= :ok (:status out)))
    (is (= 1 (count (:var-defs out))))))

(deftest a-failed-prefetch-reports-its-error
  (let [pf  (ku/prefetch ["/p/a.clj"] (fn [_] (throw (ex-info "kondo blew up" {}))))
        out (ku/analyze ["/p/a.clj"] identity {:prefetched pf})]
    (is (= :error (:status out)))
    (is (= :analysis/kondo-union-threw (:error out)))
    (is (= [] (:var-defs out) (:call-graph out)))))

(deftest analyze-without-prefetch-is-unchanged
  (let [calls (atom [])
        out   (ku/analyze ["/p/a.clj"] identity {:resolve-fn (fake-resolve calls)})]
    (is (= [#{"/p/a.clj"}] @calls))
    (is (= :ok (:status out)))))

(deftest prefetch-switch-reads-the-env-value
  (is (ku/prefetch-enabled? nil) "unset: on")
  (is (ku/prefetch-enabled? "on"))
  (doseq [v ["off" "OFF " "false" "0"]]
    (is (not (ku/prefetch-enabled? v)) v))
  (testing "a nil handle (prefetch off) is ignored by analyze and cancel"
    (is (nil? (ku/cancel-prefetch! nil)))
    (let [calls (atom [])
          out   (ku/analyze ["/p/a.clj"] identity {:prefetched nil :resolve-fn (fake-resolve calls)})]
      (is (= [#{"/p/a.clj"}] @calls))
      (is (= :ok (:status out))))))
