;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.form-ops-concurrent-write-test
  "The event-routed form handlers refuse a write whose file changed between
   the read the edit was computed from and the write, instead of silently
   overwriting the other edit; the :file/write handler enforces
   :expected-hash under the file lock."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.events :as events]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-shape.core :as structural])
  (:import [java.util.concurrent CountDownLatch TimeUnit]))

(def ^:private src
  (str "(ns my.app.core)\n\n"
       "(defn alpha [x] (inc x))\n\n"
       "(defn beta  [y] (dec y))\n"))

(def ^:private foreign
  (str/replace src "(dec y)" "(* 2 y)"))

(defn- temp-clj-file
  [content]
  (let [f (doto (java.io.File/createTempFile "form-ops-concurrent-" ".clj") .deleteOnExit)]
    (spit f content)
    (.getCanonicalPath f)))

(defn- result-text
  [result]
  (or (:text result) (pr-str result)))

(defn- event-core
  "A dispatcher that runs :file/write through the real handler, the way
   hive.events/dispatch-sync would, and answers the ctx shape."
  []
  (fn [sym]
    (when (= sym 'hive.events/dispatch-sync)
      (fn [[id :as event]]
        {:effects (if (= :file/write id)
                    (events/handle-file-write {} event)
                    {})}))))

(defn- insert-racing-a-foreign-edit
  "Call structural/insert-form, then land `foreign` on disk before the handler
   writes, as a second agent would."
  [original]
  (fn [{:keys [file] :as args}]
    (let [res (original args)]
      (spit file foreign)
      res)))

(deftest insert-form-refuses-when-the-file-changed-after-its-read
  (testing "event-routed path"
    (let [path     (temp-clj-file src)
          original structural/insert-form]
      (with-redefs [common/try-resolve    (event-core)
                    structural/insert-form (insert-racing-a-foreign-edit original)]
        (let [res (form-ops/handle-insert-form
                   {:file path :new-body "(defn gamma [z] z)" :after "alpha"})]
          (is (str/includes? (result-text res) "refused") (result-text res))
          (is (str/includes? (result-text res) "changed since"))))
      (is (= foreign (slurp path)) "the other edit survives, gamma is not written")))
  (testing "fallback path without an event core"
    (let [path     (temp-clj-file src)
          original structural/insert-form]
      (with-redefs [common/try-resolve    (fn [_] nil)
                    structural/insert-form (insert-racing-a-foreign-edit original)]
        (let [res (form-ops/handle-insert-form
                   {:file path :new-body "(defn gamma [z] z)" :after "alpha"})]
          (is (str/includes? (result-text res) "refused") (result-text res))))
      (is (= foreign (slurp path))))))

(deftest insert-form-lands-when-nothing-raced
  (let [path (temp-clj-file src)]
    (with-redefs [common/try-resolve (event-core)]
      (let [res (form-ops/handle-insert-form
                 {:file path :new-body "(defn gamma [z] z)" :after "alpha"})]
        (is (not (str/includes? (result-text res) "refused")) (result-text res))))
    (is (str/includes? (slurp path) "(defn gamma [z] z)"))
    (is (str/includes? (slurp path) "(dec y)"))))

(deftest file-write-enforces-expected-hash
  (let [path (temp-clj-file src)]
    (testing "a stale expected hash is refused and nothing is written"
      (let [fx (events/handle-file-write
                {} [:file/write {:path path :content "(ns overwritten)\n"
                                 :expected-hash (fg/content-hash "(ns something-else)")}])]
        (is (= :carto/write-conflict (get-in fx [:carto-conflict :error])))
        (is (= src (slurp path)))))
    (testing "the current hash is accepted, with or without the sha256: prefix"
      (let [fx (events/handle-file-write
                {} [:file/write {:path path :content foreign
                                 :expected-hash (str "sha256:" (fg/content-hash src))}])]
        (is (nil? (:carto-conflict fx)))
        (is (= foreign (slurp path)))))))

(deftest file-write-refuses-a-locked-file-loudly
  (let [path     (temp-clj-file src)
        acquired (CountDownLatch. 1)
        release  (CountDownLatch. 1)
        holder   (future
                   (fg/with-file-locks [path]
                     (.countDown acquired)
                     (.await release 10 TimeUnit/SECONDS)))]
    (try
      (is (.await acquired 10 TimeUnit/SECONDS))
      (let [fx (binding [fg/*lock-timeout-ms* 100]
                 (events/handle-file-write
                  {} [:file/write {:path path :content foreign}]))]
        (is (= :carto/file-locked (get-in fx [:carto-conflict :error])))
        (is (= path (get-in fx [:carto-conflict :file])))
        (is (= src (slurp path))))
      (finally
        (.countDown release)
        (deref holder 10000 nil)))))
