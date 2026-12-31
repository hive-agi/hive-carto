;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.cbm-pool-test
  "The pool's claims: a released session serves the next scan, concurrent
   scans never share one, a failed session is never pooled, an idle one is
   reaped, and a pooled session that died while idle costs a retry, not a
   failed scan. Engines are scripted fakes behind the transport seam; every
   test owns its pool."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.polyglot.cbm-pool :as pool]
            [hive-carto.cartography.scan.polyglot.cbm-session :as session]
            [hive-carto.cartography.scan.polyglot.ports :as ports]))

(defn- engine-factory
  "-> {:open! (fn [] transport) :opens atom :closes atom :kill! (fn [])}.
   Every open is a new fake engine process answering initialize and
   index_repository. `kill!` makes every engine opened so far hit EOF."
  []
  (let [opens  (atom 0)
        closes (atom 0)
        dead?  (atom #{})]
    {:opens  opens
     :closes closes
     :kill!  (fn [] (reset! dead? (set (range 1 (inc @opens)))))
     :open!  (fn []
               (let [n   (swap! opens inc)
                     out (atom clojure.lang.PersistentQueue/EMPTY)]
                 {:write-line! (fn [s]
                                 (let [{:strs [id method]} (json/read-str s)]
                                   (when (and id (not (contains? @dead? n)))
                                     (swap! out conj
                                            (json/write-str
                                             {"jsonrpc" "2.0" "id" id
                                              "result" (if (= "initialize" method)
                                                         {}
                                                         {"project" (str "p-" n)
                                                          "status"  "indexed"})})))))
                  :read-line!  (fn [] (let [h (peek @out)] (swap! out pop) h))
                  :close!      (fn [] (swap! closes inc))}))}))

(defn- analyzer [factory p]
  (pool/make-pooled-analyzer {:open!      (:open! factory)
                              :pool       p
                              :json-read  (constantly json/read-str)
                              :json-write (constantly json/write-str)}))

(defn- index! [a] (:handle (ports/-ensure-index! a "/repo" {})))

(deftest a-released-session-serves-the-next-scan
  (let [f (engine-factory) p (atom {})]
    (dotimes [_ 3]
      (let [a (analyzer f p)]
        (is (= "p-1" (index! a)))
        (session/release! a)))
    (is (= 1 @(:opens f)) "three scans, one engine boot")
    (is (= 0 @(:closes f)))))

(deftest concurrent-scans-never-share-a-session
  (let [f (engine-factory) p (atom {})
        a (analyzer f p)
        b (analyzer f p)]
    (is (= ["p-1" "p-2"] [(index! a) (index! b)]))
    (session/release! a)
    (session/release! b)
    (is (= 2 @(:opens f)))
    (is (= 2 (count (get @p "codebase-memory-mcp"))))))

(deftest a-planned-but-unused-analyzer-opens-nothing
  (let [f (engine-factory) p (atom {})]
    (session/release! (analyzer f p))
    (is (= 0 @(:opens f)))
    (is (empty? (get @p "codebase-memory-mcp")))))

(deftest a-call-after-release-is-an-error
  (let [f (engine-factory) p (atom {})
        a (analyzer f p)]
    (index! a)
    (session/release! a)
    (session/release! a)
    (is (= :cbm/session-closed (:error (ports/-ensure-index! a "/repo" {}))))
    (is (= 1 (count (get @p "codebase-memory-mcp"))) "released once, pooled once")))

(deftest a-failed-session-is-closed-not-pooled
  (let [f (engine-factory) p (atom {})
        a (analyzer f p)]
    (index! a)
    ((:kill! f))
    (is (ports/error? (ports/-ensure-index! a "/repo" {})) "fresh session dies: error, no retry")
    (session/release! a)
    (is (empty? (get @p "codebase-memory-mcp")))
    (is (= 1 @(:closes f)))))

(deftest a-pooled-session-that-died-idle-costs-a-retry
  (let [f (engine-factory) p (atom {})
        a (analyzer f p)]
    (index! a)
    (session/release! a)
    ((:kill! f))
    (let [b (analyzer f p)]
      (testing "the scan succeeds on a fresh engine"
        (is (= "p-2" (index! b))))
      (session/release! b))
    (is (= 2 @(:opens f)))
    (is (= 1 (count (get @p "codebase-memory-mcp"))))))

(deftest idle-sessions-are-reaped
  (let [f (engine-factory) p (atom {})
        a (analyzer f p)
        b (analyzer f p)]
    (index! a) (index! b)
    (session/release! a)
    (session/release! b)
    (swap! p update "codebase-memory-mcp" (fn [es] (assoc-in es [0 :idle-since] 0)))
    (is (= 1 (pool/reap-idle! p 1000 500)))
    (is (= 1 @(:closes f)))
    (is (= 1 (count (get @p "codebase-memory-mcp"))))))
