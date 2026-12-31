(ns hive-carto.carto-editing.patch-apply-cancel-test
  "A transaction whose caller gave up stops at the next op boundary, rolls
   back and releases its file locks (tool an earlier bug report:
   a refactor-tx timed out at 120 s with nothing on disk and kept its locks,
   so a create-file on its path was refused for 10+ minutes)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.admission :as admission]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as pa]))

(defn- tmp-file [content]
  (let [f (java.io.File/createTempFile "cancel" ".clj")]
    (.deleteOnExit f)
    (spit f content)
    (.getAbsolutePath f)))

(def ^:private src
  "(ns demo.cancel)\n\n(defn alpha [] 1)\n\n(defn beta [] 2)\n")

(defn- two-op-patch [f]
  (patch/concat-patch
   (patch/carto-patch :patch/replace-form
                      {:qn "demo.cancel/alpha" :file f :new-body "(defn alpha [] 10)"})
   (patch/carto-patch :patch/replace-form
                      {:qn "demo.cancel/beta" :file f :new-body "(defn beta [] 20)"})))

(defn- cancelled-token []
  (doto (admission/new-token) (admission/cancel!)))

(deftest a-cancelled-transaction-writes-nothing-and-holds-no-lock
  (let [f   (tmp-file src)
        res (binding [admission/*cancel-token* (cancelled-token)]
              (pa/apply-patch! (two-op-patch f) {}))]
    (is (r/err? res))
    (is (= :carto/cancelled (:reason res)) (pr-str (dissoc res :snapshot)))
    (is (str/includes? (str (get-in res [:detail :message])) "time budget ran out"))
    (is (= src (slurp f)) "nothing was written")
    (testing "its file lock is free the moment it answers"
      (is (= :entered (binding [fg/*lock-timeout-ms* 200]
                        (fg/with-file-locks [f] :entered)))))))

(deftest a-parent-cancellation-reaches-a-nested-transaction
  (let [f      (tmp-file src)
        parent (cancelled-token)
        res    (binding [admission/*cancel-token*        (admission/new-token)
                         admission/*outer-cancel-tokens* [parent]]
                 (pa/apply-patch! (two-op-patch f) {}))]
    (is (= :carto/cancelled (:reason res)))
    (is (= src (slurp f)))))

(deftest an-uncancelled-transaction-applies-every-op
  (let [f   (tmp-file src)
        res (binding [admission/*cancel-token* (admission/new-token)]
              (pa/apply-patch! (two-op-patch f) {}))]
    (is (r/ok? res) (pr-str res))
    (is (str/includes? (slurp f) "(defn alpha [] 10)"))
    (is (str/includes? (slurp f) "(defn beta [] 20)"))))
