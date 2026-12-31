(ns hive-carto.cartography.runtime-port-facades-test
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.cartography.vectordb-facade :as vectordb]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as memory]))

(use-fixtures :each
  (fn [f]
    (ports/clear!)
    (scope/clear-alias-cache!)
    (try (f)
         (finally
           (scope/clear-alias-cache!)
           (ports/clear!)))))

(deftest vectordb-facade-routes-through-spi-store
  (let [calls (atom [])]
    (ports/install! {:memory/store (fn [slot]
                                     (swap! calls conj [:store slot])
                                     ::store)})
    (with-redefs [memory/add-entry! (fn [store entry]
                                      (swap! calls conj [:add store entry])
                                      (:id entry))]
      (is (= "carto-1"
             (vectordb/index-memory-entry! {:id "carto-1" :content "x"})))
      ;; the store is resolved for the stored-vector lookup and for the write;
      ;; the row carries the hash a later lookup finds it by
      (is (= [[:store :carto]
              [:store :carto]
              [:add ::store {:id "carto-1" :content "x"
                             :content-hash (vectordb/content-hash "x")}]]
             @calls)))))

(deftest vectordb-facade-batch-delete-reports-each-outcome
  (ports/install! {:memory/store (constantly ::store)})
  (with-redefs [memory/delete-entry!
                (fn [store id]
                  (if (= "bad" id)
                    {:success? false :id id :error :delete-failed}
                    {:success? true :id id :store store}))]
    (is (= {:requested 3
            :deleted 2
            :deleted-ids ["a" "b"]
            :failed [{:id "bad" :result {:success? false
                                          :id "bad"
                                          :error :delete-failed}}]}
           (vectordb/delete-entries! ["a" "bad" "b"])))))

(deftest pure-id-helpers-preserve-legacy-shape
  (is (= (vectordb/content-hash "hello world")
         (vectordb/content-hash "  hello   world\n\n")))
  (is (re-matches #"\d{14}-[0-9a-f]{8}" (vectordb/generate-id))))

(deftest scope-resolves-only-through-injected-ports
  (ports/install!
   {:kg/infer-scope (fn [path]
                      (when (.contains ^String path "alpha") "alpha"))
    :kg/resolve-project-id (fn [scope-id]
                             (if (= scope-id "a") "alpha" scope-id))
    :kg/query (fn [_slot _query]
                [["alpha"] ["a"] ["/tmp/alpha"] ["beta"]])})
  (is (= "alpha" (:ok (scope/canonical "/tmp/alpha"))))
  (is (= "alpha" (:ok (scope/canonical "a"))))
  (is (= #{"alpha" "a" "/tmp/alpha"}
         (set (:scopes (scope/resolve-scope "alpha"))))))
