;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation.index-file-test
  "The Clojure single-file indexer against plain-fn ports: one prior-rows
   read, one batch write and one edge write per file, whatever the form
   count, and the status map the sequencing boundary owes its caller."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.apply.propagation.index-file :as ixf]
            [hive-carto.cartography.identity :as cid]))

(def ^:private pid "acme")
(def ^:private file "/tmp/acme/src/acme/x.clj")
(def ^:private ns-name "acme.x")

(defn- form [nm line]
  {:name nm :type :defn :line line :body-str (str "(defn " nm " [] " line ")")})

(defn- qn [nm] (str ns-name "/" nm))

(defn- forms [n] (mapv #(form (str "f" %) (inc (* 2 %))) (range n)))

(defn- recording-ports
  "Ports over atoms. `prior` is the rows prior-rows answers; `fail-qns` are
   qns the batch write answers nil for."
  [{:keys [outline prior fail-qns throw-batch?]}]
  (let [calls   (atom {:prior-rows 0 :index-entries! 0 :add-edges! 0 :reconcile 0})
        bump    #(swap! calls update % inc)
        seen    (atom {:entries [] :edges []})
        failing (set (map #(str "qn:" %) fail-qns))]
    {:calls calls
     :seen  seen
     :ports {:outline        (fn [_] outline)
             :prior-rows     (fn [f p] (bump :prior-rows)
                               (is (= [file pid] [f p])) prior)
             :index-entries! (fn [entries]
                               (bump :index-entries!)
                               (when throw-batch? (throw (ex-info "store down" {})))
                               (swap! seen update :entries into entries)
                               (mapv (fn [e] (when-not (some failing (:tags e)) (:id e)))
                                     entries))
             :add-edges!     (fn [edges] (bump :add-edges!)
                               (swap! seen update :edges into edges))
             :content-hash   (fn [c] (str "h" (hash c)))
             :reconcile      (fn [_] (bump :reconcile) {:checked 0 :drifted 0})}}))

(defn- run [opts event]
  (let [{:keys [calls seen ports]} (recording-ports opts)
        result (ixf/index-clojure-file! (merge {:file-path file :project-id pid} event) ports)]
    {:result result :calls @calls :seen @seen}))

(deftest thirty-forms-cost-one-read-one-batch-and-no-edge
  (let [{:keys [result calls seen]} (run {:outline {:ns-name ns-name :forms (forms 30)}} {})]
    (is (= {:ok? true :mode :single-file :file file :scope pid
            :forms-indexed 30 :forms-attempted 30}
           result))
    (is (= {:prior-rows 1 :index-entries! 1 :add-edges! 0 :reconcile 0} calls)
        "store round-trips are O(1) per file, not O(forms)")
    (is (= (mapv #(cid/canonical-id (qn (str "f" %)) pid) (range 30))
           (mapv :id (:entries seen)))
        "every row is written at its canonical (qn, scope) id, in outline order")
    (is (every? #(some #{(str "file:" file)} (:tags %)) (:entries seen)))
    (is (every? :content-hash (:entries seen)))))

(deftest a-legacy-row-is-superseded-and-a-canonical-one-is-not
  (let [canon  (cid/canonical-id (qn "f0") pid)
        prior  [{:id "legacy-f0" :tags [(str "qn:" (qn "f0"))]}
                {:id canon       :tags [(str "qn:" (qn "f0"))]}
                {:id (cid/canonical-id (qn "f1") pid) :tags [(str "qn:" (qn "f1"))]}]
        {:keys [calls seen]} (run {:outline {:ns-name ns-name :forms (forms 2)}
                                   :prior   prior} {})]
    (is (= [{:from canon :to "legacy-f0" :relation :supersedes :scope pid :confidence 1.0}]
           (:edges seen))
        "one edge canonical -> legacy; the self-upsert of f1 emits none")
    (is (= 1 (:add-edges! calls)) "all edges go in one KG write")))

(deftest a-failed-form-is-reported-by-qn
  (let [{:keys [result seen]} (run {:outline  {:ns-name ns-name :forms (forms 3)}
                                    :prior    [{:id "old-f1" :tags [(str "qn:" (qn "f1"))]}]
                                    :fail-qns [(qn "f1")]} {})]
    (is (false? (:ok? result)))
    (is (= 2 (:forms-indexed result)))
    (is (= 3 (:forms-attempted result)))
    (is (re-find #"failed for 1 form\(s\): acme.x/f1" (:error result)))
    (is (empty? (:edges seen)) "a failed write supersedes nothing")))

(deftest a-batch-that-throws-fails-every-form-without-throwing
  (let [{:keys [result]} (run {:outline {:ns-name ns-name :forms (forms 2)}
                               :throw-batch? true} {})]
    (is (false? (:ok? result)))
    (is (zero? (:forms-indexed result)))
    (is (= 2 (:forms-attempted result)))))

(deftest a-whole-file-pass-naming-no-form-is-barren
  (let [{:keys [result calls]} (run {:outline {:forms [{:name nil :type :other :line 1}]}} {})]
    (is (false? (:ok? result)))
    (is (re-find #"named no form" (:error result)))
    (is (zero? (:prior-rows calls)) "nothing to write, nothing to read")))

(deftest an-incremental-pass-writes-the-stale-forms-and-reconciles
  (let [{:keys [result calls seen]} (run {:outline {:ns-name ns-name :forms (forms 5)}}
                                         {:stale-forms ["f3"]})]
    (is (true? (:ok? result)))
    (is (= 1 (:forms-indexed result)))
    (is (= [(cid/canonical-id (qn "f3") pid)] (mapv :id (:entries seen))))
    (is (= 1 (:reconcile calls)))
    (is (= {:checked 0 :drifted 0} (:line-reconcile result)))))

(deftest an-incremental-pass-matching-nothing-is-not-barren
  (let [{:keys [result calls]} (run {:outline {:ns-name ns-name :forms (forms 1)}}
                                    {:stale-forms ["absent"]})]
    (is (true? (:ok? result)))
    (is (zero? (:forms-indexed result)))
    (is (nil? (:error result)))
    (is (zero? (:index-entries! calls)))))

(deftest no-outline-is-a-failure
  (let [{:keys [result]} (run {:outline nil} {})]
    (is (= (ixf/failure file pid (str "Single-file indexing could not parse an outline for " file))
           result))))
