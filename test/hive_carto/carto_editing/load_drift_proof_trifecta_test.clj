;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.load-drift-proof-trifecta-test
  "A CONFIRMED silent no-op reload fails load verification; a reload that ran
   never does.

   Every scenario writes a real file, loads it with the real compiler, edits
   it on disk and verifies the reload twice: once through the real `load-file`
   (must always pass) and once through a loader that does nothing (the silent
   no-op). Only the no-op of a target whose own definition changed may report
   :line-drift; every case the witness cannot decide stays :unverifiable."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]))

(def scenarios
  "name -> {:pre body :post body} plus optional :target (short name, default
   value), :ns-opts (extra ns clauses), :preload? and :pre-image?."
  {;; the form keeps its line; only its body changes
   :body-edit      {:pre "(defn value [] :old)" :post "(defn value [] :new)"}
   :docstring-only {:pre "(defn value \"old\" [] 1)" :post "(defn value \"new\" [] 1)"}
   ;; root stays the identical cached Long: only the metadata map can witness
   :def-docstring  {:pre "(def value \"old\" 1)" :post "(def value \"new\" 1)"}
   :def-comment    {:pre "(def value 1)" :post "(def value ;; why\n  1)"}
   ;; a correct reload keeps the root on purpose
   :defonce        {:pre "(defonce value (Object.))" :post "(defonce value (do (Object.)))"}
   :defmulti       {:pre "(defmulti value identity)" :post "(defmulti value (fn [x] x))"}
   ;; the edited form defines no Var; the multimethod's own text is unchanged
   :defmethod      {:pre  "(defmulti value identity)\n(defmethod value :a [_] 1)"
                    :post "(defmulti value identity)\n(defmethod value :a [_] 2)"}
   ;; the target is the ns form: no Var at all
   :ns-form        {:pre "(def value 1)" :post "(def value 1)\n(comment :edited)" :target "ns"}
   ;; another form changed; the target's definition did not
   :sibling-edit   {:pre "(def value 1)\n(def other 1)" :post "(def value 1)\n(def other 2)"}
   ;; moved, text unchanged
   :line-shift     {:pre "(defn value [] 1)" :post "\n\n;; moved\n(defn value [] 1)"}
   :duplicate      {:pre "(def value 1)" :post "(def value 2)\n(def value 3)"}
   :second-switch  {:pre "(defn value [] :old)"
                    :post "(in-ns 'user)\n(in-ns '%NS%)\n(clojure.core/defn value [] :new)"}
   ;; `defn` here is a local macro that defines the Var only once
   :custom-defn    {:ns-opts "(:refer-clojure :exclude [defn])"
                    :pre  "(defmacro defn [n & _] (when-not (resolve n) `(def ~n :once)))\n(defn value [] :old)"
                    :post "(defmacro defn [n & _] (when-not (resolve n) `(def ~n :once)))\n(defn value [] :new)"}
   :new-var        {:pre "(def other 1)" :post "(def other 1)\n(defn value [] 1)"}
   :unloaded-ns    {:pre "(defn value [] :old)" :post "(defn value [] :new)" :preload? false}
   :no-pre-image   {:pre "(defn value [] :old)" :post "(defn value [] :new)" :pre-image? false}})

(def ^:private counter (atom 0))

(defn- fresh-ns-name []
  (str "drift-proof.n" (System/nanoTime) "x" (swap! counter inc)))

(defn- render [ns-name ns-opts body]
  (str "(ns " ns-name (when ns-opts (str " " ns-opts)) ")\n\n"
       (.replace ^String body "%NS%" ^String ns-name) "\n"))

(defn drift-outcome
  "Verify the reload of one SCENARIO through LOADER (:real or :noop)."
  [[scenario loader]]
  (let [{:keys [pre post target ns-opts preload? pre-image?]
         :or   {target "value" preload? true pre-image? true}} (get scenarios scenario)
        ns-name (fresh-ns-name)
        f       (doto (java.io.File/createTempFile "drift-proof-" ".clj") (.deleteOnExit))
        path    (.getAbsolutePath f)
        before  (render ns-name ns-opts pre)]
    (try
      (spit f before)
      (when preload? (load-file path))
      (spit f (render ns-name ns-opts post))
      (let [result (binding [patch-apply/*load-file!* (if (= :real loader)
                                                        load-file
                                                        (fn [_] nil))]
                     (patch-apply/verify-load!
                      [path] [(str ns-name "/" target)]
                      (if pre-image? {:pre-images {path before}} {})))
            loaded (get-in result [:load-results 0])]
        {:loader   loader
         :load-ok? (:load-ok? result)
         :status   (:status loaded)
         :verdict  (:line-verdict loaded)
         :reason   (:reason loaded)})
      (finally
        (remove-ns (symbol ns-name))))))

(def ^:private all-inputs
  (vec (for [scenario (sort (keys scenarios)) loader [:real :noop]]
         [scenario loader])))

(defn- sound?
  "A reload that ran is never failed, and only a failed status fails the load."
  [{:keys [loader load-ok? status verdict]}]
  (and (= (= :line-drift status) (false? load-ok?))
       (= (= :drift verdict) (= :line-drift status))
       (or (= :noop loader)
           (and (true? load-ok?) (= :ok status)))))

(deftrifecta silent-no-op-proof
  hive-carto.carto-editing.load-drift-proof-trifecta-test/drift-outcome
  {:golden-path "test/golden/hive-carto/load-drift-proof.edn"
   :cases (into (sorted-map)
                (map (fn [[scenario loader :as in]]
                       [(keyword (name loader) (name scenario)) in]))
                all-inputs)
   :gen (gen/elements all-inputs)
   :pred sound?
   :num-tests 40
   :mutations [["trust-load-return"
                (fn [[_ loader]]
                  {:loader loader :load-ok? true :status :ok
                   :verdict :confirmed :reason nil})]
               ["never-confirm-drift"
                (fn [[_ loader]]
                  {:loader loader :load-ok? true :status :ok
                   :verdict :unverifiable :reason :cannot-distinguish-reload})]
               ["fail-every-unchanged-root"
                (fn [[_ loader]]
                  {:loader loader :load-ok? false :status :line-drift
                   :verdict :drift :reason :reload-not-observed})]]})

;; =============================================================================
;; The drift verdict reaches the same rollback path as a failed load
;; =============================================================================

(defn- loaded-fixture
  "A loaded one-defn namespace on disk: {:ns-name :path :qn :original}."
  []
  (let [ns-name  (fresh-ns-name)
        f        (doto (java.io.File/createTempFile "drift-rollback-" ".clj") (.deleteOnExit))
        path     (.getAbsolutePath f)
        original (str "(ns " ns-name ")\n\n(defn value [] :old)\n")]
    (spit f original)
    (load-file path)
    {:ns-name ns-name :path path :qn (str ns-name "/value") :original original}))

(defn- replace-value [{:keys [qn path]}]
  (patch/carto-patch :patch/replace-form
                     {:qn qn :file path :new-body "(defn value [] :new)"}))

(deftest confirmed-drift-rolls-the-transaction-back
  (testing "a reload that silently skipped the patched form restores the file"
    (let [{:keys [ns-name path qn original] :as fx} (loaded-fixture)]
      (try
        (let [res (binding [patch-apply/*load-file!* (fn [_] nil)]
                    (patch-apply/apply-patch!
                     (replace-value fx)
                     {:verify-load? true :rollback-on-load-fail? true}))]
          (is (r/err? res))
          (is (= :load-verify-failed (:error res)))
          (is (= :line-drift (get-in res [:load-verify :load-results 0 :status])))
          (is (false? (get-in res [:load-verify :load-ok?])))
          (is (= original (slurp path)) "the pre-image is back on disk")
          (is (= :old ((resolve (symbol qn)))) "the JVM still runs what the file says"))
        (finally (remove-ns (symbol ns-name))))))

  (testing "without the rollback flag the drift is reported, not hidden"
    (let [{:keys [ns-name path] :as fx} (loaded-fixture)]
      (try
        (let [res (binding [patch-apply/*load-file!* (fn [_] nil)]
                    (patch-apply/apply-patch! (replace-value fx) {:verify-load? true}))
              lv  (get-in res [:ok :load-verify])]
          (is (r/ok? res))
          (is (false? (:load-ok? lv)))
          (is (= :line-drift (get-in lv [:load-results 0 :status])))
          (is (re-find #"did not redefine" (get-in lv [:load-results 0 :error])))
          (is (re-find #":new" (slurp path))))
        (finally (remove-ns (symbol ns-name))))))

  (testing "the same patch through the real compiler is accepted"
    (let [{:keys [ns-name path qn] :as fx} (loaded-fixture)]
      (try
        (let [res (patch-apply/apply-patch!
                   (replace-value fx)
                   {:verify-load? true :rollback-on-load-fail? true})
              lv  (get-in res [:ok :load-verify])]
          (is (r/ok? res))
          (is (true? (:load-ok? lv)))
          (is (= :confirmed (get-in lv [:load-results 0 :line-verdict])))
          (is (= :new ((resolve (symbol qn)))))
          (is (re-find #":new" (slurp path))))
        (finally (remove-ns (symbol ns-name)))))))
