;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.outline-cache-test
  "Scan-lifetime outline cache (ledger H3): one outline per file per scan,
   identical answers, cleared at scan end. Injected counting outline-fn, no
   with-redefs."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.kondo-data :as kondo-data]
            [hive-carto.cartography.scan.outline-cache :as oc]
            [hive-carto.structural :as structural]))

(defn- tmp-clj [body]
  (let [f (java.io.File/createTempFile "oc-test" ".clj")]
    (.deleteOnExit f)
    (spit f body)
    (.getAbsolutePath f)))

(defn- counting []
  (let [n (atom 0)]
    [n (fn [params] (swap! n inc) (structural/outline params))]))

(deftest pass-through-outside-a-scan
  (let [f (tmp-clj "(ns a)\n(defn x [] 1)\n")
        [n of] (counting)]
    (is (= (structural/outline {:file f}) (oc/outline of {:file f})))
    (oc/outline of {:file f})
    (oc/take-outline of {:file f})
    (is (= 3 @n) "no scan open: every call outlines")
    (is (zero? (:size (oc/stats))))))

(deftest one-outline-per-file-per-scan
  (let [f (tmp-clj "(ns b)\n(defn y [] 2)\n(defmethod m :k [_] (y))\n")
        [n of] (counting)
        want (structural/outline {:file f})]
    (oc/with-scan-cache
      (is (= want (oc/outline of {:file f})))
      (is (= want (oc/outline of {:file f})) "second reader is served")
      (is (= 1 @n))
      (is (= want (oc/take-outline of {:file f})) "pool takes the same outline")
      (is (= 1 @n))
      (is (zero? (:size (oc/stats))) "take removes the entry")
      (oc/outline of {:file f}))
    (is (zero? (:size (oc/stats))) "closing the scan clears the cache")
    (is (zero? (:open (oc/stats))))))

(deftest rewritten-file-misses
  (let [f (tmp-clj "(ns c)\n(defn z [] 3)\n")
        [n of] (counting)]
    (oc/with-scan-cache
      (oc/outline of {:file f})
      (spit f "(ns c)\n(defn z [] 3)\n(defn w [] 4)\n")
      (.setLastModified (io/file f) (+ 2000 (.lastModified (io/file f))))
      (is (= (structural/outline {:file f}) (oc/take-outline of {:file f})))
      (is (= 2 @n) "new bytes are outlined afresh, never served stale"))))

(deftest errors-are-not-cached
  (let [f (tmp-clj "(ns d)\n")
        n (atom 0)
        of (fn [_] (swap! n inc) {:error "boom"})]
    (oc/with-scan-cache
      (oc/outline of {:file f})
      (oc/outline of {:file f}))
    (is (= 2 @n))))

(deftest nested-scans-share-and-last-out-clears
  (let [f (tmp-clj "(ns e)\n(defn v [] 5)\n")
        [n of] (counting)]
    (oc/with-scan-cache
      (oc/with-scan-cache (oc/outline of {:file f}))
      (is (= 1 (:size (oc/stats))) "inner close keeps the outer scan's entries")
      (oc/outline of {:file f})
      (is (= 1 @n)))
    (is (zero? (:size (oc/stats))))))

(deftest kondo-spans-identical-through-the-cache
  (let [f (tmp-clj "(ns g)\n(defmulti m :k)\n(defn h [] 1)\n(defmethod m :a [_] (h))\n")
        direct (kondo-data/resolve-for-files {:files [f] :outline-fn structural/outline})]
    (when-not (:error direct)
      (oc/with-scan-cache
        (is (= direct (kondo-data/resolve-for-files {:files [f]})))
        (is (= 1 (:size (oc/stats))) "the kondo pass leaves the outline for the pool")))))
