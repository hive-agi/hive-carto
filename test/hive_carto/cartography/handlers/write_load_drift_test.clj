;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.write-load-drift-test
  "The handler side of load verification: standalone write-form hands the
   verifier the pre-image and the alias-repair opt-in, a confirmed silent
   no-op reload rolls the write back, and refactor-tx forwards the opt-in
   only when it is asked for."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.handlers.refactor-tx :as rtx]
            [hive-carto.cartography.op-schemas :as ops]))

(def ^:private counter (atom 0))

(defn- loaded-fixture []
  (let [ns-name  (str "write-drift.n" (System/nanoTime) "x" (swap! counter inc))
        f        (doto (java.io.File/createTempFile "write-load-drift-" ".clj") (.deleteOnExit))
        path     (.getAbsolutePath f)
        original (str "(ns " ns-name ")\n\n(defn value [] :old)\n")]
    (spit f original)
    (load-file path)
    {:ns-name ns-name :path path :qn (str ns-name "/value") :original original}))

(defn- decode [response]
  (json/read-str (:text response) :key-fn keyword))

(deftest standalone-write-rolls-back-a-confirmed-silent-no-op
  (let [{:keys [ns-name path qn original]} (loaded-fixture)]
    (try
      (let [result (binding [patch-apply/*load-file!* (fn [_] nil)]
                     (decode (form-ops/handle-write-form
                              {:file path :qn qn :new-body "(defn value [] :new)"
                               :verify-load? true :rollback-on-load-fail? true})))]
        (is (= "load-verify-failed" (:error result)))
        (is (true? (:rolled-back? result)))
        (is (false? (get-in result [:load-verify :load-ok?])))
        (is (= "line-drift" (get-in result [:load-verify :load-results 0 :status])))
        (is (= original (slurp path))))
      (finally (remove-ns (symbol ns-name))))))

(deftest standalone-write-accepts-the-real-reload
  (let [{:keys [ns-name path qn]} (loaded-fixture)]
    (try
      (let [result (decode (form-ops/handle-write-form
                            {:file path :qn qn :new-body "(defn value [] :new)"
                             :verify-load? true :rollback-on-load-fail? true}))]
        (is (nil? (:error result)))
        (is (true? (get-in result [:load-verify :load-ok?])))
        (is (= "confirmed" (get-in result [:load-verify :load-results 0 :line-verdict])))
        (is (= :new ((resolve (symbol qn))))))
      (finally (remove-ns (symbol ns-name))))))

(deftest standalone-write-forwards-pre-image-and-repair-opt-in
  (let [seen (atom [])
        run  (fn [extra]
               (let [{:keys [ns-name path qn original]} (loaded-fixture)]
                 (try
                   (binding [form-ops/*load-verifier*
                             (fn [files & [qns opts]]
                               (swap! seen conj {:qns qns :opts opts :path path
                                                 :original original})
                               {:load-ok? true
                                :load-results [{:file (first files) :status :ok}]})]
                     (form-ops/handle-write-form
                      (merge {:file path :qn qn :new-body "(defn value [] :new)"
                              :verify-load? true}
                             extra)))
                   (finally (remove-ns (symbol ns-name))))))]
    (testing "default: the pre-image is handed over and repair stays off"
      (run {})
      (let [{:keys [opts path original qns]} (last @seen)]
        (is (= 1 (count qns)))
        (is (= {path original} (:pre-images opts)))
        (is (false? (:repair-aliases? opts)))))
    (testing "the opt-in reaches the verifier, as a boolean or a string"
      (run {:repair-aliases? true})
      (is (true? (get-in (last @seen) [:opts :repair-aliases?])))
      (run {:repair-aliases? "true"})
      (is (true? (get-in (last @seen) [:opts :repair-aliases?]))))))

(deftest refactor-tx-forwards-alias-repair-only-on-request
  (let [flags->opts (fn [params]
                      (#'rtx/apply-options "pid" (#'rtx/refactor-tx-flags params) [] []))]
    (is (= {:scope "pid"} (flags->opts {})) "default off: no key at all")
    (is (= {:scope "pid" :verify-load? true}
           (flags->opts {:verify-load? true})))
    (is (= {:scope "pid" :verify-load? true :repair-aliases? true}
           (flags->opts {:verify_load? true :repair_aliases? true})))
    (is (= {:scope "pid"} (flags->opts {:repair-aliases? "yes"}))
        "anything but true leaves the repair off")))

(deftest alias-repair-is-advertised-where-it-is-read
  (doseq [command ["write-form" "refactor-tx"]]
    (testing command
      (let [advertised (set (keys (ops/command-input-properties command)))]
        (is (contains? advertised :repair-aliases?))
        (is (contains? advertised :verify-load?))
        (is (contains? advertised :rollback-on-load-fail?))))))
