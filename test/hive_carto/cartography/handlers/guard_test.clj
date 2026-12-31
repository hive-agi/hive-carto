;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.guard-test
  "carto guard-status / guard-release over a real held stripe."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.stripe-lock :as sl]
            [hive-carto.cartography.handlers.guard :as guard]
            [hive-carto.cartography.tools :as tools])
  (:import [java.util.concurrent CountDownLatch TimeUnit]))

(defn- body [result] (json/read-str (:text result) :key-fn keyword))

(deftest both-commands-are-registered
  (let [cmds (set (get-in tools/tool-def [:inputSchema :properties "command" :enum]))]
    (is (contains? cmds "guard-status"))
    (is (contains? cmds "guard-release")))
  (let [usage (:usage @(resolve 'hive-carto.cartography.tools/help-text))]
    (is (contains? usage "guard-status"))
    (is (contains? usage "guard-release"))))

(deftest release-needs-a-stripe-or-file
  (is (re-find #"needs :stripe" (:error (body (guard/handle-guard-release {})))))
  (is (re-find #"outside" (:error (body (guard/handle-guard-release {:stripe 99999}))))))

(deftest status-and-release-over-a-held-stripe
  (let [f        (doto (java.io.File/createTempFile "guard-cmd-" ".clj") (.deleteOnExit))
        path     (.getCanonicalPath f)
        stripe   (fg/stripe-index path)
        acquired (CountDownLatch. 1)
        release  (CountDownLatch. 1)
        holder   (future
                   (binding [sl/*holder-context* {:op "extract-namespace"}]
                     (fg/with-file-locks [path]
                       (.countDown acquired)
                       (.await release 10 TimeUnit/SECONDS))))]
    (try
      (is (.await acquired 5 TimeUnit/SECONDS))
      (testing "status lists the stripe with its holder"
        (let [row (first (filter #(= stripe (:stripe %))
                                 (:stripes (body (guard/handle-guard-status {})))))]
          (is (= "extract-namespace" (:op row)))
          (is (= "live" (:liveness row)))))
      (testing "release by file refuses a live holder without force"
        (let [b (body (guard/handle-guard-release {:file path}))]
          (is (false? (:released b)))
          (is (= "live-holder" (:reason b)))))
      (testing "force reclaims it"
        (let [b (body (guard/handle-guard-release {:stripe (str stripe) :force "true"}))]
          (is (true? (:released b)))
          (is (= "forced" (:reason b))))
        (is (= :entered (fg/with-file-locks [path] :entered))))
      (finally
        (.countDown release)
        (deref holder 5000 nil)))))
