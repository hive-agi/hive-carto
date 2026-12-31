(ns hive-carto.carto-editing.load-line-drift-trifecta-test
  (:require [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn line-confirmation
  "Exercise source evidence with a no-op loader and an existing Var."
  [scenario]
  (let [f (doto (java.io.File/createTempFile "line-confirm-" ".clj") (.deleteOnExit))
        path (.getAbsolutePath f)
        ns-name (str "line-confirm-" (System/nanoTime))
        n (symbol "value")
        qn (str ns-name "/" n)
        namespace (create-ns (symbol ns-name))
        v (when-not (= scenario :absent-var) (intern namespace n :old))
        source (str "(ns " ns-name ")\n\n"
                    (cond
                      (= scenario :renamed) "(def other :new)\n"
                      (= scenario :deleted) "\n"
                      (= scenario :macro-call) "(defmacro make-value [] '(def value :new))\n(make-value)\n"
                      :else "(def value :new)\n")
                    (when (= scenario :duplicates) "(def value :again)\n"))]
    (spit f source)
    (when v (when-not (= scenario :missing-var-line)
              (alter-meta! v assoc :line (if (= scenario :metadata-mismatch) 42 3))))
    (try
      (binding [patch-apply/*load-file!* (fn [_]
                                           (when (= scenario :loaded)
                                             (alter-var-root v (constantly :new))))]
        (let [result (patch-apply/verify-load! [path] [qn])]
          {:load-ok? (:load-ok? result)
           :status (get-in result [:load-results 0 :status])
           :verdict (get-in result [:load-results 0 :line-verdict])
           :reason (get-in result [:load-results 0 :reason])}))
      (finally
        (remove-ns (symbol ns-name))))))

(deftrifecta reload-line-contract
  hive-carto.carto-editing.load-line-drift-trifecta-test/line-confirmation
  {:golden-path "test/golden/hive-carto/load-line-drift.edn"
   :cases {:loaded :loaded :silent-no-op :silent-no-op
           :absent :absent-var :renamed :renamed :deleted :deleted
           :duplicates :duplicates :metadata-mismatch :metadata-mismatch
           :missing-var-line :missing-var-line :macro-call :macro-call}
   :gen (gen/elements [:loaded :silent-no-op :absent-var :renamed :deleted
                       :duplicates :metadata-mismatch :missing-var-line :macro-call])
   :mutations [["trust-load-return"
                (fn [_] {:load-ok? true :status :ok :verdict :confirmed :reason nil})]]})
