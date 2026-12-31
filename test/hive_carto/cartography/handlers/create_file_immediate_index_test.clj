(ns hive-carto.cartography.handlers.create-file-immediate-index-test
  "Regression: create-file is a synchronous single-file indexing boundary."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.test-support.carto-isolation]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.runtime.ports :as ports]
            [hive-dsl.result :as r]
            [hive-spi.memory.ports :as memory]
            [hive-test.isolation :as iso]))

(use-fixtures :each (iso/with-isolations :carto))

(defn- tmp-path []
  (str (System/getProperty "java.io.tmpdir")
       "/create-file-immediate-index-" (System/nanoTime) ".clj"))

(deftest next-qn-operation-resolves-without-a-rescan
  (testing "create returns only after the new file's qn is in the index"
    (let [path    (tmp-path)
          scope   "create-file-immediate-index-test"
          qn      "create-file-immediate-index-subject/answer"
          entries (atom {})
          content (str "(ns create-file-immediate-index-subject)\n\n"
                       "(defn answer [] 42)\n")]
      (try
        (with-redefs [patch-apply/apply-patch!
                      (fn [_patch _opts]
                        (spit path content)
                        (r/ok {:ops-executed 1
                               :files-changed [path]}))
                      memory/add-entry!
                      (fn [_store entry]
                        (swap! entries assoc (:id entry) entry)
                        (:id entry))
                      memory/get-entry
                      (fn [_store id] (get @entries id))
                      memory/query-entries
                      (fn [_store {:keys [tags project-id project-ids limit
                                          include-content?]}]
                        (let [projects (set (or project-ids
                                                (when project-id [project-id])))
                              wanted   (set tags)]
                          (->> (vals @entries)
                               (filter #(or (empty? projects)
                                            (contains? projects (:project-id %))))
                               (filter #(every? (set (:tags %)) wanted))
                               (take (or limit 100))
                               (mapv #(if include-content?
                                        %
                                        (dissoc % :content))))))]
          (ports/with-ports {:memory/store (constantly ::memory-store)}
            (let [created (form-ops/handle-create-file {:path path
                                                        :content content
                                                        :scope scope})
                  next-read (form-ops/handle-read-form {:qn qn :scope scope})
                  next-write (form-ops/handle-write-form
                              {:qn qn
                               :new-body "(defn answer [] 43)"
                               :scope scope
                               :preview? true})]
              (is (str/includes? (:text created) "\"ok?\":true")
                  (:text created))
              (is (str/includes? (:text created) "\"mode\":\"single-file\"")
                  (:text created))
              (is (str/includes? (:text next-read) "\"mode\":\"indexed\"")
                  (:text next-read))
              (is (str/includes? (:text next-read) "(defn answer [] 42)")
                  (:text next-read))
              (is (str/includes? (:text next-write) "\"mode\":\"indexed\"")
                  (:text next-write)))))
        (finally
          (.delete (java.io.File. path)))))))
