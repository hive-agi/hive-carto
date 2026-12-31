;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.comment-ops-test
  "`carto delete-comment` at the handler boundary: preview by default, write
   only on an explicit apply, refuse everything outside its bounds. The scope
   root, the source read and the write are ports, so no store or project is
   needed."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.cartography.detectors.orphaned-comments :as orphaned]
            [hive-carto.cartography.handlers.comment-ops :as ops]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [hive-carto.cartography.tools :as tools]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private root "/scope/app")
(def ^:private path "/scope/app/src/demo.clj")

(def ^:private source
  "(ns demo)\n\n;;; Stale section\n;;; nothing lives here\n\n;;; Live section\n(defn alive [] 1)\n")

(def ^:private stale ";;; Stale section\n;;; nothing lives here")

(defn- payload [result]
  (json/read-str (:text result) :key-fn keyword))

(defn- exercise
  [{:keys [params write-answer]}]
  (let [reads  (atom [])
        writes (atom [])
        ports  {:scope-root   (fn [_scope] root)
                :read-source  (fn [file] (swap! reads conj file) source)
                :write-source (fn [file scope pre-hash content]
                                (swap! writes conj {:file file :scope scope
                                                    :pre-hash pre-hash :content content})
                                (or write-answer {:write-mode :indexed}))}
        out    (binding [ops/*ports* ports]
                 (payload (ops/handle-delete-comment (merge {:scope root} params))))]
    {:error?    (boolean (:error out))
     :reason    (:reason out)
     :applied?  (:applied? out)
     :preview?  (:preview? out)
     :removed   (:removed-lines out)
     :reads     (count @reads)
     :writes    (count @writes)
     :written   (:content (first @writes))
     :guarded?  (or (empty? @writes)
                    (= (fg/content-hash source) (:pre-hash (first @writes))))}))

(def ^:private range-params
  {:file path :start-line 3 :end-line 4 :expected-text stale})

(def ^:private cases
  {:preview-by-default   {:params range-params}
   :apply                {:params (assoc range-params :apply? true)}
   :apply-string-flag    {:params (assoc range-params :apply? "true")}
   :apply-false          {:params (assoc range-params :apply? false)}
   :preview-wins         {:params (assoc range-params :apply? true :preview? true)}
   :relative-file        {:params (assoc range-params :file "src/demo.clj" :apply? true)}
   :by-hash              {:params {:file path :start-line 3 :end-line 4 :apply? true
                                   :expected-hash (fg/content-hash stale)}}
   :finding-keys         {:params {:file path :line 6 :apply? true
                                   :expected-text ";;; Live section"}}
   :no-guard             {:params (-> range-params (dissoc :expected-text)
                                      (assoc :apply? true))}
   :drifted              {:params (assoc range-params :apply? true
                                         :expected-text ";;; something else\n;;; x")}
   :code-line            {:params {:file path :start-line 7 :apply? true
                                   :expected-text "(defn alive [] 1)"}}
   :outside-scope        {:params (assoc range-params :apply? true
                                         :file "/scope/malli/src/malli/core.cljc")}
   :escapes-root         {:params (assoc range-params :apply? true
                                         :file "../baston/src/x.clj")}
   :not-clojure          {:params (assoc range-params :apply? true
                                         :file "/scope/app/README.md")}
   :no-file              {:params (dissoc range-params :file)}
   :write-refused        {:params (assoc range-params :apply? true)
                          :write-answer {:error "changed since the delete was planned"}}})

(deftrifecta delete-comment-handler-contract exercise
  {:golden-path "test/golden/hive-carto/delete-comment-handler.edn"
   :cases cases
   :gen (gen/elements (vec (vals cases)))
   :num-tests 30
   :pred (fn [{:keys [error? applied? writes written guarded?]}]
           (and guarded?
                (<= writes 1)
                ;; A write happens only for an apply, and never loses code.
                (or (zero? writes)
                    (and (str/includes? written "(defn alive [] 1)")
                         (or error? applied?)))
                ;; Nothing is reported applied without a write.
                (or (not applied?) (= 1 writes))))
   :mutations [["writes-on-preview"
                (fn [example]
                  (exercise (assoc-in example [:params :apply?] true)))]
               ["never-writes"
                (fn [example]
                  (exercise (update example :params dissoc :apply?)))]]})

(deftest preview-is-the-default-and-shows-the-result
  (let [reads (atom 0)
        out   (binding [ops/*ports* {:scope-root   (constantly root)
                                     :read-source  (fn [_] (swap! reads inc) source)
                                     :write-source (fn [& _] (throw (ex-info "wrote" {})))}]
                (payload (ops/handle-delete-comment (assoc range-params :scope root))))]
    (is (true? (:preview? out)))
    (is (false? (:applied? out)))
    (is (= stale (:text out)))
    (is (= (fg/content-hash stale) (:hash out)))
    (is (= (str/replace source (str stale "\n") "") (:new-content out)))
    (is (= 1 @reads))))

(deftest only-an-explicit-apply-writes
  (is (zero? (:writes (exercise (:preview-by-default cases)))))
  (is (zero? (:writes (exercise (:apply-false cases)))))
  (is (zero? (:writes (exercise (:preview-wins cases)))))
  (let [applied (exercise (:apply cases))]
    (is (= 1 (:writes applied)))
    (is (true? (:applied? applied)))
    (is (= (str/replace source (str stale "\n") "") (:written applied)))))

(deftest refusals-write-nothing
  (doseq [[k reason] {:no-guard      "comment/guard-required"
                      :drifted       "comment/guard-mismatch"
                      :code-line     "comment/not-a-comment"
                      :outside-scope "comment/outside-scope"
                      :escapes-root  "comment/outside-scope"
                      :not-clojure   "comment/unsupported-file"}]
    (let [out (exercise (cases k))]
      (is (:error? out) (str k))
      (is (= reason (:reason out)) (str k))
      (is (zero? (:writes out)) (str k))))
  (is (zero? (:reads (exercise (:outside-scope cases))))
      "a file outside the scope root is not even read"))

(deftest a-detector-finding-feeds-the-op
  (let [[finding] (orphaned/source-findings path source)
        out       (exercise {:params (-> (select-keys finding [:file :line :end-line
                                                               :expected-hash])
                                         (assoc :apply? true))})]
    (is (= [3 4] [(:line finding) (:end-line finding)]))
    (is (= stale (:text finding)))
    (is (false? (:error? out)))
    (is (= 2 (:removed out)))
    (is (= (str/replace source (str stale "\n") "") (:written out)))))

(def ^:private planned (str/replace source (str stale "\n") ""))

(def ^:private write-via @#'ops/write-via)

(defn- temp-project!
  "A fresh temp directory holding src/demo.clj with `source`.
   -> {:dir path :src File :file path}"
  []
  (let [dir  (.toFile (java.nio.file.Files/createTempDirectory
                       "delete-comment-"
                       (make-array java.nio.file.attribute.FileAttribute 0)))
        src  (doto (java.io.File. dir "src") .mkdirs)
        file (java.io.File. src "demo.clj")]
    (spit file source)
    {:dir (.getCanonicalPath dir) :src src :file (.getCanonicalPath file)}))

(defn- apply-for-real
  "handle-delete-comment with apply? true and the REAL write port; only the
   scope root is a stub."
  [dir file]
  (binding [ops/*ports* (assoc ops/*ports* :scope-root (constantly dir))]
    (payload (ops/handle-delete-comment
              (assoc range-params :file file :scope dir :apply? true)))))

(deftest a-dispatch-that-wrote-nothing-is-never-reported-as-indexed
  (doseq [answer [{:effects {}} nil {:ok {:effects {}}}]]
    (let [{:keys [file]} (temp-project!)
          events (atom [])
          result (write-via (fn [event] (swap! events conj event) answer)
                            file "s" (fg/content-hash source) planned)]
      (is (= [:file/write] (mapv first @events)))
      (is (= {:write-mode :fallback} result)
          "the direct guarded write ran, and the mode says the index did not follow")
      (is (= planned (slurp file))))))

(deftest a-dispatch-that-wrote-is-indexed
  (let [{:keys [file]} (temp-project!)
        result (write-via (fn [[_ {:keys [path content]}]]
                            (spit path content)
                            {:effects {}})
                          file "s" (fg/content-hash source) planned)]
    (is (= {:write-mode :indexed} result))
    (is (= planned (slurp file)))))

(deftest a-refused-or-thrown-dispatch-is-an-error-and-writes-nothing
  (doseq [dispatch [(fn [_] {:effects {:carto-conflict {:message "changed"}}})
                    (fn [_] (throw (ex-info "bus down" {})))]]
    (let [{:keys [file]} (temp-project!)
          result (write-via dispatch file "s" (fg/content-hash source) planned)]
      (is (string? (:error result)))
      (is (not (contains? result :write-mode)))
      (is (= source (slurp file))))))

(deftest a-file-that-changed-under-a-silent-dispatch-is-refused
  (let [{:keys [file]} (temp-project!)
        result (write-via (fn [_] (spit file "(ns someone.else)\n") {:effects {}})
                          file "s" (fg/content-hash source) planned)]
    (is (string? (:error result)))
    (is (= "(ns someone.else)\n" (slurp file)))))

(deftest an-apply-through-the-real-write-port-changes-the-file
  (let [{:keys [dir file]} (temp-project!)
        out (apply-for-real dir file)]
    (is (true? (:applied? out)))
    (is (contains? #{"indexed" "fallback"} (:write-mode out)))
    (is (= planned (slurp file)) "applied? true means the file holds the planned content")))

(deftest a-write-that-cannot-land-is-an-error-never-applied
  (let [{:keys [dir ^java.io.File src file]} (temp-project!)]
    (.setWritable src false)
    (try
      ;; A superuser ignores the permission bit; nothing to assert then.
      (when-not (.canWrite src)
        (doseq [dispatch [nil (fn [_] {:effects {}}) (fn [_] nil)]]
          (let [result (write-via dispatch file "s" (fg/content-hash source) planned)]
            (is (string? (:error result)))
            (is (not (contains? result :write-mode)))))
        (let [out (apply-for-real dir file)]
          (is (string? (:error out)))
          (is (not (true? (:applied? out))))
          (is (= "comment/write-refused" (:reason out))))
        (is (= source (slurp file))))
      (finally
        (.setWritable src true)))))

(deftest command-routes-in-tools
  (is (contains? @#'tools/handlers "delete-comment"))
  (is (contains? @#'tools/write-commands "delete-comment"))
  (is (contains? op-schemas/schemas :carto/delete-comment-args))
  (is (= :carto/delete-comment-args (op-schemas/command-schema-key "delete-comment")))
  (let [props (op-schemas/command-input-properties "delete-comment")]
    (is (every? props [:file :start-line :end-line :expected-text :expected-hash
                       :apply? :scope]))))

(deftest the-dispatcher-refuses-a-scopeless-relative-delete
  (let [out (payload (tools/handle-codebase-map
                      {:command "delete-comment" :file "src/demo.clj"
                       :start-line 3 :expected-text ";;; Stale section"}))]
    (is (str/includes? (str (:error out)) "explicit scope"))))
