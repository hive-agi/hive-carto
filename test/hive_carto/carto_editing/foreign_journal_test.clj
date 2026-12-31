;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.foreign-journal-test
  "A landed foreign-tier transaction is an ActionCommit: HEAD advances, the
   commit names the verb and its qn, and `action_undo` puts the bytes back. A
   failed or rolled-back transaction appends nothing. Driven through a real
   temp directory (undo restores real bytes) and the toy tier double; the
   action store is the in-memory one the post-write fixture provides."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as r]
            [hive-test.trifecta :as trifecta]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.artisan.action-algebra.undo :as undo]
            [hive-carto.carto-editing.foreign-journal :as sut]
            [hive-carto.cartography.handlers.foreign-ops :as fo]
            [hive-carto.cartography.handlers.foreign-tx :as ftx]
            [hive-carto.cartography.handlers.foreign-tx-test :as tt]
            [hive-carto.cartography.lang.stub-tier :as stub]
            [hive-carto.cartography.test-support.post-write :as pw]))

(use-fixtures :each pw/with-post-write-store)

(def ^:private cases
  {:refactor {:command "refactor-tx" :language :toy
              :ops [{:op :write-form :qn "f/two" :file "/r/f.toy" :replaced-lines 1}
                    {:op :delete-form :qn "g/gee" :file "/r/g.toy"}]
              :files ["/r/g.toy" "/r/f.toy"]}
   :rename   {:command "rename-symbol" :language :toy :qn "f/one" :new-name "uno"
              :ops [{:op :rename-symbol :qn "f/one"}]
              :files ["/r/f.toy"]}
   :imports  {:command "refactor-tx" :language :toy
              :ops [{:op :edit-imports :file "/r/f.toy"}]
              :files ["/r/f.toy"]}})

(defn action-contract [k] (sut/action-of (get cases k)))

(trifecta/deftrifecta foreign-action-names-verb-and-qn
  hive-carto.carto-editing.foreign-journal-test/action-contract
  {:cases {:refactor :refactor :rename :rename :imports :imports}
   :golden-path "test/golden/carto-editing/foreign-journal-action.edn"
   :gen (gen/elements (keys cases))
   :pred (fn [a] (and (= :Action (:adt/type a))
                      (true? (:foreign? a))
                      (#{:action/rename-symbol :action/foreign-refactor-tx} (:adt/variant a))
                      (= (sort (:files a)) (:files a))))
   :property-type :pred
   :num-tests 30
   :mutations [["unsorted-files" (fn [_] {:adt/type :Action :adt/variant :action/foreign-refactor-tx
                                          :foreign? true :files ["b" "a"]})]
               ["not-foreign" (fn [_] {:adt/type :Action :adt/variant :action/foreign-refactor-tx
                                       :foreign? false :files []})]]})

(defn- body [result] (json/read-str (:text result) :key-fn keyword))

(defn- temp-dir []
  (let [d (.toFile (java.nio.file.Files/createTempDirectory "fjournal" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (.deleteOnExit d)
    d))

(defn- head-row [] (some-> (store/head-commit) (select-keys [:commit/id :commit/action])))

(defmacro with-real-tx
  "Bind a real-file workspace over a temp dir holding f.toy, tier T, and
   expose FILE (absolute path) and DIR to BODY."
  [[t file] & forms]
  `(let [dir# (temp-dir)
         ~file (str (io/file dir# "f.toy"))
         _# (spit ~file "decl one end\n\ndecl two end\n")]
     (binding [fo/*workspace* (fo/->FileWorkspace (constantly {:indexed? true}))
               fo/*locate* (fn [qn# _#] {:qn qn# :file ~file :line 3 :end-line 3 :tier ~t})
               ftx/*root-of* (constantly (str dir#))]
       ~@forms)))

(deftest a-landed-transaction-advances-head-and-undo-restores-the-bytes
  (let [t (#'tt/tier)]
    (with-real-tx [t file]
      (is (nil? (head-row)))
      (let [out (body (ftx/refactor-tx {:ops [{:op :write-form :qn "f/two" :new-body "decl dos end"}]
                                        :scope "s" :reindex? false}))]
        (is (true? (:ok? out)) (pr-str out))
        (is (true? (:journaled? out)))
        (is (= "decl one end\n\ndecl dos end\n" (slurp file)))
        (testing "HEAD is the commit the answer names, for the verb and qn"
          (is (= (:commit-id out) (:commit/id (head-row))))
          (is (= :action/foreign-refactor-tx (get-in (head-row) [:commit/action :adt/variant])))
          (is (= "f/two" (get-in (head-row) [:commit/action :qn]))))
        (testing "undo puts the pre-image back and HEAD returns to the root"
          (let [res (undo/undo {:scope "s"})]
            (is (r/ok? res) (pr-str res))
            (is (= "decl one end\n\ndecl two end\n" (slurp file)))
            (is (nil? (head-row)))))))))

(deftest undo-refuses-to-overwrite-a-file-edited-since
  (let [t (#'tt/tier)]
    (with-real-tx [t file]
      (ftx/refactor-tx {:ops [{:op :write-form :qn "f/two" :new-body "decl dos end"}]
                        :scope "s" :reindex? false})
      (spit file "decl someone else end\n")
      (let [res (undo/undo {:scope "s"})]
        (is (r/err? res))
        (is (= "decl someone else end\n" (slurp file)))))))

(deftest a-rename-is-journaled-as-a-rename
  (let [t (#'tt/tier :before {:nodes [{:id "f/one"}] :edges []}
                     :after {:nodes [{:id "f/uno"}] :edges []}
                     :refs {"f/one" {:root "/r" :id "f/one" :name "one"
                                     :sites [{:file "f.toy" :line 1 :col 6 :end-col 9 :kind :def :text "one"}]
                                     :errors []}})]
    (with-real-tx [t file]
      (let [out (body (ftx/rename-symbol {:qn "f/one" :new-name "uno" :scope "s" :reindex? false}))]
        (is (true? (:ok? out)) (pr-str out))
        (is (= "decl uno end\n\ndecl two end\n" (slurp file)))
        (is (= :action/rename-symbol (get-in (head-row) [:commit/action :adt/variant])))
        (is (= "f/one" (get-in (head-row) [:commit/action :qn])))
        (is (= "uno" (get-in (head-row) [:commit/action :new-name])))
        (is (r/ok? (undo/undo {:scope "s"})))
        (is (= "decl one end\n\ndecl two end\n" (slurp file)))))))

(deftest a-rolled-back-transaction-appends-nothing
  (let [t (#'tt/tier :before {:nodes [] :edges []}
                     :check (fn [_] {:ok false :runs [{:gate "toy vet" :ok false}]}))]
    (with-real-tx [t file]
      (let [out (body (ftx/refactor-tx {:ops [{:op :write-form :qn "f/two" :new-body "decl dos end"}]
                                        :scope "s" :reindex? false}))]
        (is (false? (:ok? out)))
        (is (true? (:rolled-back? out)))
        (is (nil? (:journaled? out)))
        (is (nil? (head-row)) "no ActionCommit for a rolled-back transaction")
        (is (= "decl one end\n\ndecl two end\n" (slurp file)))))))

(deftest a-preview-appends-nothing
  (let [t (#'tt/tier)]
    (with-real-tx [t file]
      (ftx/refactor-tx {:ops [{:op :write-form :qn "f/two" :new-body "decl dos end"}]
                        :scope "s" :preview? true})
      (is (nil? (head-row))))))

(deftest a-journal-that-throws-never-changes-the-answer
  (let [t (#'tt/tier)]
    (with-real-tx [t file]
      (binding [sut/*record!* (fn [& _] (throw (ex-info "store down" {})))]
        (let [out (body (ftx/refactor-tx {:ops [{:op :write-form :qn "f/two" :new-body "decl dos end"}]
                                          :scope "s" :reindex? false}))]
          (is (true? (:ok? out)))
          (is (false? (:journaled? out)))
          (is (= "store down" (:journal-error out)))
          (is (= "decl one end\n\ndecl dos end\n" (slurp file))))))))
