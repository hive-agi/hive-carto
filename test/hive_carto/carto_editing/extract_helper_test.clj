(ns hive-carto.carto-editing.extract-helper-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-dsl.result :as r]
            [hive-schemas.test :as hst]
            [hive-test.sandbox :as sb]
            [hive-carto.carto-editing.extract-helper :as extract]
            [hive-carto.carto-editing.extract-helper.ports :as ports]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-shape.fs.ops :as file-ops]))

(def ^:private fixture-names ["a" "b" "c" "d" "e"])

(def ^:private helper-body
  "(defn byte-array? [value]\n  (bytes? value))")

(defn- source-body
  [suffix]
  (str "(ns fixture." suffix ")\n\n"
       "(defn- byte-array? [value]\n  (bytes? value))\n\n"
       "(defn caller [value]\n  (byte-array? value))\n"))

(defn- fixture-spec []
  (into {}
        (map (fn [suffix]
               [(str "src/fixture/" suffix ".clj") (source-body suffix)]))
        fixture-names))

(defn- source-paths [sandbox]
  (mapv #((:file sandbox) (str "src/fixture/" % ".clj")) fixture-names))

(defn- target-path [sandbox]
  ((:file sandbox) "src/fixture/shared.clj"))

(defn- extraction-params [sandbox]
  {:target-ns       "fixture.shared"
   :target-file     (target-path sandbox)
   :helper-body     helper-body
   :require-as      "shared"
   :caller-rewrites
   (mapv (fn [suffix]
           {:qn       (str "fixture." suffix "/caller")
            :file     ((:file sandbox) (str "src/fixture/" suffix ".clj"))
            :new-body "(defn caller [value]\n  (shared/byte-array? value))"})
         fixture-names)
   :delete-qns
   (mapv (fn [suffix]
           {:qn   (str "fixture." suffix "/byte-array?")
            :file ((:file sandbox) (str "src/fixture/" suffix ".clj"))})
         fixture-names)})

(defn- sandbox-file-state [lookups]
  (reify ports/TargetFileState
    (target-file-exists? [_ target-file]
      (swap! lookups conj target-file)
      (.exists (io/file target-file)))))

(defn- atomic-transaction [calls]
  (reify ports/PatchTransaction
    (commit-patch! [_ carto-patch options]
      (swap! calls conj {:patch carto-patch :options options})
      (patch-apply/apply-patch! carto-patch options))))

(defn- failing-transaction [calls]
  (reify ports/PatchTransaction
    (commit-patch! [_ carto-patch options]
      (swap! calls conj {:patch carto-patch :options options})
      (with-redefs [file-ops/delete-form-file
                    (fn [_] {:error "synthetic delete failure"})]
        (patch-apply/apply-patch! carto-patch options)))))

(defn- source-snapshot [sandbox]
  (into {} (map (fn [path] [path (slurp path)]) (source-paths sandbox))))

(defn- with-fixture [prefix f]
  (let [sandbox (sb/sandbox! (fixture-spec) {:prefix prefix})]
    (try
      (f sandbox)
      (finally
        (sb/destroy! sandbox)))))

(def ^:private plan-input
  {:target-ns       "fixture.shared"
   :target-file     "/tmp/extract-helper/fixture/shared.clj"
   :target-exists?  false
   :helper-body     helper-body
   :require-as      "shared"
   :caller-rewrites
   (mapv (fn [suffix]
           {:qn       (str "fixture." suffix "/caller")
            :file     (str "/tmp/extract-helper/fixture/" suffix ".clj")
            :new-body "(defn caller [value] (shared/byte-array? value))"})
         fixture-names)
   :delete-qns
   (mapv (fn [suffix]
           {:qn   (str "fixture." suffix "/byte-array?")
            :file (str "/tmp/extract-helper/fixture/" suffix ".clj")})
         fixture-names)})

(def ^:private ExtractHelperPlanInput
  [:enum {} plan-input])

(def ^:private ExtractHelperPlanOutput
  [:map {:closed false}
   [:ok [:map {:closed false}
         [:patch :any]
         [:target [:map
                   [:ns [:= "fixture.shared"]]
                   [:file [:= "/tmp/extract-helper/fixture/shared.clj"]]
                   [:created? [:= true]]]]
         [:caller-rewrites [:= 5]]
         [:definitions-deleted [:= 5]]
         [:requires-added [:= 5]]
         [:preview [:map
                    [:summary [:map
                               [:ops [:= 17]]
                               [:deletes [:= 5]]
                               [:inserts [:= 1]]
                               [:replaces [:= 5]]
                               [:requires-added [:= 5]]
                               [:files-created [:= 1]]]]
                    [:operations [:vector [:map {:closed false} [:op :string]]]]
                    [:files-touched [:vector :string]]]]]]])

(defn- plan-law [input result]
  (let [plan (:ok result)]
    (and (= (:target-ns input) (get-in plan [:target :ns]))
         (= (:target-file input) (get-in plan [:target :file]))
         (= (count (:caller-rewrites input)) (:caller-rewrites plan))
         (= (count (:delete-qns input)) (:definitions-deleted plan))
         (= 17 (get-in plan [:preview :summary :ops])))))

(hst/deftrifecta-from-schema extract-helper-plan-contract
  #'extract/plan
  {:in ExtractHelperPlanInput
   :out ExtractHelperPlanOutput
   :rel plan-law
   :contract true
   :num-tests 12
   :seed 0
   :n-cases 1})

(deftest preview-is-complete-and-nonmutating
  (with-fixture "extract-helper-preview"
    (fn [sandbox]
      (let [lookups (atom [])
            calls   (atom [])
            target  (target-path sandbox)
            before  (source-snapshot sandbox)
            result  (extract/apply! (sandbox-file-state lookups)
                                    (atomic-transaction calls)
                                    (assoc (extraction-params sandbox) :mode :preview))]
        (is (r/ok? result))
        (is (true? (get-in result [:ok :preview?])))
        (is (= [target] @lookups))
        (is (empty? @calls))
        (is (= 17 (get-in result [:ok :preview :summary :ops])))
        (is (= 5 (get-in result [:ok :preview :summary :deletes])))
        (is (= 5 (get-in result [:ok :preview :summary :requires-added])))
        (is (= 5 (get-in result [:ok :preview :summary :replaces])))
        (is (= helper-body
               (:body (second (get-in result [:ok :preview :operations])))))
        (is (= before (source-snapshot sandbox)))
        (is (false? (.exists (io/file target))))))))

(deftest five-local-helpers-become-one-shared-helper
  (with-fixture "extract-helper-apply"
    (fn [sandbox]
      (let [lookups (atom [])
            calls   (atom [])
            target  (target-path sandbox)
            result  (extract/apply! (sandbox-file-state lookups)
                                    (atomic-transaction calls)
                                    (assoc (extraction-params sandbox) :mode :apply))]
        (is (r/ok? result))
        (is (= [target] @lookups))
        (is (= 1 (count @calls)))
        (is (= 17 (get-in result [:ok :apply :ops-executed])))
        (is (str/includes? (slurp target) "(ns fixture.shared)"))
        (is (str/includes? (slurp target) helper-body))
        (doseq [source (source-paths sandbox)]
          (let [content (slurp source)]
            (is (str/includes? content "[fixture.shared :as shared]"))
            (is (str/includes? content "(shared/byte-array? value)"))
            (is (not (str/includes? content "(defn- byte-array?")))))))))

(deftest transaction-failure-rolls-back-all-five-callers
  (with-fixture "extract-helper-rollback"
    (fn [sandbox]
      (let [lookups (atom [])
            calls   (atom [])
            target  (target-path sandbox)
            before  (source-snapshot sandbox)
            result  (extract/apply! (sandbox-file-state lookups)
                                    (failing-transaction calls)
                                    (assoc (extraction-params sandbox) :mode :apply))]
        (is (r/err? result))
        (is (= :rollback (:error result)))
        (is (true? (:rollback-ok? result)))
        (is (= [target] @lookups))
        (is (= 1 (count @calls)))
        (is (= before (source-snapshot sandbox)))
        (is (false? (.exists (io/file target))))))))
