;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.tools-actor-fact-e2e-test
  "End to end through the carto MCP boundary: the identity the host injects
   into a request is the :actor/id on every `:carto/operation-*` fact the
   write emits.

   No seam is stubbed. `handle-codebase-map` resolves the caller, the real
   `create-file` handler runs, the real `apply-patch!` writes a temp file, and a
   registered hive-events observer records the facts it publishes.

   Covered:
     E1 a session-suffixed caller id attributes the facts to its agent
     E2 an explicit agent id attributes the facts to that agent
     E3 a request with no identity keeps the \"carto\" default
     E4 a write batched through `multi` carries the batch caller's identity"
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive.events.observer :as observer]
            [hive-carto.carto-editing.operation-events :as events]
            [hive-carto.cartography.test-support.carto-isolation]
            [hive-carto.cartography.tools :as tools]
            [hive-test.isolation :as iso]
            [clojure.string :as str]))

(def ^:private operation-events
  #{events/planned-event events/started-event events/stage-event
    events/completed-event events/failed-event events/rolled-back-event})

(def ^:private sink (atom []))

(defn- isolated-observer-registry
  [f]
  (let [before (observer/observers)]
    (try
      (observer/clear-observers!)
      (reset! sink [])
      (observer/register-observer!
       (observer/on-events ::facts operation-events
                           (fn [context]
                             (swap! sink conj (get-in context [:coeffects :event])))))
      (f)
      (finally
        (observer/clear-observers!)
        (run! observer/register-observer! (vals before))))))

(use-fixtures :each (iso/with-isolations :carto) isolated-observer-registry)

(defn- temp-dir!
  []
  (let [dir (io/file (System/getProperty "java.io.tmpdir")
                     (str "carto-actor-e2e-" (System/nanoTime)))]
    (.mkdirs dir)
    (.deleteOnExit dir)
    (.getAbsolutePath dir)))

(defn- create-file-request
  "A create-file request for a fresh file under a fresh temp scope, merged with
   `identity-params`."
  [identity-params]
  (let [dir (temp-dir!)
        path (str dir "/attributed.clj")]
    (.deleteOnExit (io/file path))
    (merge {:command "create-file"
            :path path
            :content "(ns attributed)\n"
            :scope dir}
           identity-params)))

(defn- written-actors
  "The facts recorded so far, as [event-id actor-id] pairs."
  []
  (mapv (fn [[event-id payload]] [event-id (:actor/id payload)]) @sink))

(defn- assert-write-attributed-to
  [actor]
  (let [event-ids (mapv first @sink)]
    (is (= events/started-event (first event-ids))
        "the write reached apply-patch!")
    (is (= events/completed-event (peek event-ids))
        "the write completed"))
  (is (= #{actor} (set (map second (written-actors))))
      (str "every operation fact names " actor)))

(deftest E1-a-session-suffixed-caller-id-attributes-to-its-agent
  (tools/handle-codebase-map
   (create-file-request {:_caller_id "swarm-ling-7:12345"}))
  (assert-write-attributed-to "swarm-ling-7"))

(deftest E2-an-explicit-agent-id-attributes-to-that-agent
  (tools/handle-codebase-map
   (create-file-request {:agent_id "swarm-ling-9"
                         :_caller_id "coordinator:12345"}))
  (assert-write-attributed-to "swarm-ling-9"))

(deftest E3-no-identity-keeps-the-carto-default
  (tools/handle-codebase-map (create-file-request {}))
  (assert-write-attributed-to "carto"))

(deftest E4-a-batched-write-carries-the-batch-callers-identity
  (let [{:keys [path content scope]} (create-file-request {})]
    (testing "the op carries no identity of its own; the batch caller's applies"
      (tools/handle-codebase-map
       {:command "multi"
        :scope scope
        :_caller_id "swarm-ling-11:777"
        :ops [{:command "create-file" :path path :content content}]})
      (assert-write-attributed-to "swarm-ling-11"))))

(deftest E5-a-completed-fact-carries-the-creation-diff
  (let [{:keys [path] :as request} (create-file-request {:_caller_id "swarm-ling-8:12346"})
        _ (tools/handle-codebase-map request)
        {:keys [diff file-deltas diff-truncated?]}
        (some (fn [[event-id payload]]
                (when (= events/completed-event event-id) payload))
              @sink)]
    (is (= 1 (count file-deltas)))
    (is (= :create (:change (first file-deltas))))
    (is (str/ends-with? (:path (first file-deltas)) "attributed.clj")
        (str "the delta names the created file, not " (pr-str path)))
    (is (false? diff-truncated?))
    (is (str/starts-with? diff "--- /dev/null\n+++ b/"))
    (is (str/includes? diff "\n+(ns attributed)"))))
