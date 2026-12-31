;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.form-verb-receipt-test
  "write-form / insert-form / delete-form share raw-splice's write x reindex
   outcome and call receipt, and a failed
   re-projection of their write is owed instead of only logged.

   Witnesses:
   - the dispatch boundary answers a deadline or a throw AFTER a form verb's
     write landed from its receipt: applied, not timed out;
   - each verb's handler publishes that receipt the moment its :file/write
     landed, and answers the projected outcome;
   - a re-projection whose projection lock times out marks the file owed,
     and reconcile clears it."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.artisan.carto.apply.interceptors :as carto-interceptors]
            [hive-carto.artisan.carto.apply.propagation :as propagation]
            [hive-carto.carto-editing.edit-outcome :as outcome]
            [hive-carto.carto-editing.edit-progress :as progress]
            [hive-carto.carto-editing.projection-lock :as plock]
            [hive-carto.carto-editing.reprojection-owed :as owed]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.tools :as tools]))

(use-fixtures :each (fn [run] (owed/reset-for-test!) (try (run) (finally (owed/reset-for-test!)))))

(defn- decode [answer] (json/read-str (:text answer) :key-fn keyword))

;; ---------------------------------------------------------------------------
;; Dispatch boundary: a deadline after the write landed answers applied.
;; ---------------------------------------------------------------------------

(def ^:private verbs ["write-form" "insert-form" "delete-form"])

(defn- deadline-answer
  "The decoded answer the public dispatch gives VERB when its handler
   publishes RECEIPT-FN's receipt and then outlives a 200 ms deadline
   (:block), or throws after publishing (:throw)."
  [verb mode]
  (let [release (promise)
        done    (promise)
        handler (fn [_]
                  (try
                    (some-> progress/*receipt*
                            (reset! {:command verb :applied? true :landed? true
                                     :file "/tmp/fv.clj" :scope "fv-test"}))
                    (case mode
                      :block @release
                      :throw (throw (ex-info "after the write" {})))
                    (finally (deliver done true))))]
    (try
      (binding [tools/*handler-of* (fn [_] handler)]
        (decode (tools/handle-codebase-map
                 {:command verb :qn "fv/x" :file "/tmp/fv.clj" :new-body "(defn x [])"
                  :after "fv/y" :scope "fv-test" :timeout-ms 200})))
      (finally (deliver release nil) (deref done 5000 nil)))))

(deftest a-form-verb-deadline-after-its-write-reports-the-landed-write
  (doseq [verb verbs mode [:block :throw]]
    (testing (str verb " " mode)
      (let [answer (deadline-answer verb mode)]
        (is (true? (:ok? answer)))
        (is (true? (:applied? answer)))
        (is (false? (:reindexed? answer)))
        (is (not (contains? answer :landed?)))
        (is (not (str/includes? (str (:error answer)) "timed out")))
        (is (str/includes? (:next answer) "write landed; do not retry"))
        (is (not (str/includes? (:next answer) "journaled")))))))

(deftest a-form-verb-deadline-before-its-write-is-unknown-not-false
  (let [release (promise)]
    (try
      (binding [tools/*handler-of* (fn [_] (fn [_] @release))]
        (let [answer (decode (tools/handle-codebase-map
                              {:command "write-form" :qn "fv/x" :new-body "(defn x [])"
                               :scope "fv-test" :timeout-ms 150}))]
          (is (false? (:ok? answer)))
          (is (nil? (:applied? answer)))
          (is (= "unknown" (:write-outcome answer)))))
      (finally (deliver release nil)))))

;; ---------------------------------------------------------------------------
;; Handlers: each verb publishes its receipt when its :file/write lands.
;; ---------------------------------------------------------------------------

(def ^:private src "(ns fv.core)\n\n(defn alpha [x] (inc x))\n\n(defn beta [y] (dec y))\n")

(defn- temp-file []
  (let [f (doto (java.io.File/createTempFile "form-verb-receipt-" ".clj") .deleteOnExit)]
    (spit f src)
    (.getAbsolutePath f)))

(defn- run-verb
  "Run VERB's handler on a fresh file through a landing :file/write stub,
   with a receipt bound. -> {:receipt :answer}."
  [verb]
  (let [path    (temp-file)
        receipt (atom nil)
        loc     {:resolved/loc {:file path :line 3 :col 1 :entry-id "e"
                                :form-text "(defn alpha [x] (inc x))"}}]
    (with-redefs [carto-interceptors/resolve-form-location* (constantly loc)]
      (binding [progress/*receipt*              receipt
                form-ops/*file-write-dispatch* (fn [[_ {:keys [path content]}]]
                                                 (spit path content)
                                                 {:effects {}})]
        (let [answer (case verb
                       "write-form"  (form-ops/handle-write-form
                                      {:qn "fv.core/alpha" :new-body "(defn alpha [x] (+ x 2))"
                                       :scope "fv-test"})
                       "insert-form" (form-ops/handle-insert-form
                                      {:file path :new-body "(defn gamma [] 3)"
                                       :after "fv.core/alpha" :scope "fv-test"})
                       "delete-form" (form-ops/handle-delete-form
                                      {:qn "fv.core/beta" :scope "fv-test"}))]
          {:receipt @receipt :answer (decode answer) :path path})))))

(defn verb-outcome
  "The fields the receipt decides, for VERB's landed write."
  [verb]
  (let [{:keys [receipt answer path]} (run-verb verb)]
    {:receipt-landed? (true? (:landed? receipt))
     :receipt-file?   (= path (:file receipt))
     :ok              (:ok answer)
     :applied?        (:applied? answer)
     :reindexed?      (:reindexed? answer)
     :pending?        (:reindex-pending answer)
     :owed?           (:reprojection-owed? answer)}))

(def ^:private expected
  {:receipt-landed? true :receipt-file? true :ok true :applied? true
   :reindexed? false :pending? true :owed? false})

(deftrifecta form-verb-publishes-its-receipt
  hive-carto.cartography.form-verb-receipt-test/verb-outcome
  {:golden-path "test/golden/hive-carto/form-verb-receipt.edn"
   :cases       {:write-form "write-form" :insert-form "insert-form" :delete-form "delete-form"}
   :gen         (gen/elements verbs)
   :num-tests   6
   :pred        #(= expected %)
   :mutations   [["no-receipt (pre-fix)"
                  (fn [_] (assoc expected :receipt-landed? false :receipt-file? false
                                 :applied? nil :reindexed? nil :pending? nil :owed? nil))]]})

(deftest a-refused-write-publishes-no-landed-receipt
  (let [path    (temp-file)
        receipt (atom nil)]
    (binding [progress/*receipt*              receipt
              form-ops/*file-write-dispatch* (fn [_] nil)]
      (form-ops/handle-insert-form {:file path :new-body "(defn gamma [] 3)"
                                    :after "fv.core/alpha" :scope "fv-test"}))
    (is (nil? @receipt))
    (is (= src (slurp path)))))

;; ---------------------------------------------------------------------------
;; The shared outcome: a form verb's landed write projects as final, no journal.
;; ---------------------------------------------------------------------------

(deftest an-unjournaled-form-verb-write-is-still-ok
  (let [answer (outcome/project {:write {:write :applied} :index {:reindex :pending}
                                 :journaled? false :file "/f.clj" :scope "s"})]
    (is (true? (:ok? answer)))
    (is (str/includes? (:next answer) ":reprojection-owed"))
    (is (str/includes? (:next answer) "carto sync scope=s paths=[/f.clj]"))))

;; ---------------------------------------------------------------------------
;; Card 578b4103: a re-projection that cannot take its lock is owed.
;; ---------------------------------------------------------------------------

(defn- hold-lock-while
  "Hold FILE's projection lock on another thread while F runs."
  [file f]
  (let [held    (promise)
        release (promise)
        holder  (future (plock/with-projection-locks* [file]
                          (fn [] (deliver held true) @release)))]
    (try @held (f)
         (finally (deliver release true) @holder))))

(deftest a-locked-snippet-reprojection-leaves-the-file-owed
  (let [path (temp-file)]
    (hold-lock-while path
      #(binding [plock/*lock-timeout-ms* 1]
         @(propagation/handle-snippet-stale {:file path :changed-forms ["fv.core/alpha"]
                                             :deleted-forms [] :project-id "fv-test"})))
    (is (owed/owed? path))
    (is (str/includes? (:reason (first (owed/owed))) "projection lock"))))

(deftest a-locked-edges-reprojection-leaves-the-file-owed
  (let [path (temp-file)]
    (hold-lock-while path
      #(binding [plock/*lock-timeout-ms* 1]
         @(propagation/handle-edges-dirty {:file path :changed-fns ["alpha"] :scope "fv-test"})))
    (is (owed/owed? path))))

(deftest reconcile-reprojects-and-clears-an-owed-file
  (let [path    (temp-file)
        scanned (atom [])]
    (owed/mark! path "fv-test" "lock timeout")
    (binding [commit/*scan-files!* (fn [{:keys [files]}] (swap! scanned into files)
                                     {:snippets 1 :edges 0 :errors []})]
      (let [res (commit/reconcile-unreprojected-commits!)]
        (is (= [path] @scanned))
        (is (= 1 (get-in res [:files :owed])))
        (is (= [{:file (.getCanonicalPath (java.io.File. path)) :scope "fv-test"}]
               (get-in res [:files :reconciled])))))
    (is (not (owed/owed? path)))))

(deftest a-failed-reconcile-keeps-the-file-owed
  (let [path (temp-file)]
    (owed/mark! path "fv-test" "lock timeout")
    (binding [commit/*scan-files!* (fn [_] {:snippets 0 :errors ["lsp down"]})]
      (commit/reconcile-unreprojected-commits!))
    (is (owed/owed? path))))

(deftrifecta mark-keeps-the-oldest-debt owed/mark
  {:golden-path "test/golden/hive-carto/reprojection-owed-mark.edn"
   :apply?      true
   :cases       {:fresh  [{} {:file "/a.clj" :scope "s" :since 5 :reason "r"}]
                 :second [{"/a.clj" {:file "/a.clj" :scope "s" :since 1}}
                          {:file "/a.clj" :since 9 :reason "again"}]}
   :gen         (gen/tuple (gen/return {"/a.clj" {:file "/a.clj" :since 1}})
                           (gen/fmap (fn [n] {:file "/a.clj" :since (+ 2 n)}) gen/nat))
   :num-tests   30
   :pred        #(= 1 (get-in % ["/a.clj" :since]))
   :mutations   [["reset-since" (fn [state entry]
                                  (assoc state "/a.clj" (select-keys entry [:file :since])))]]})
