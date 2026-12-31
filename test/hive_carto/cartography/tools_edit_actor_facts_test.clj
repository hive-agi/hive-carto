;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.tools-edit-actor-facts-test
  "End to end through the carto MCP boundary for the structural-edit entry
   points that never reach `apply-patch!`: write-form, insert-form,
   delete-form and raw-splice.

   No seam is stubbed. `handle-codebase-map` resolves the caller, the real
   handler edits a temp file, and a registered hive-events observer records the
   `:carto/operation-*` facts the edit publishes.

   Covered:
     A1 write-form  names the calling agent on every fact
     A2 insert-form names the calling agent on every fact
     A3 delete-form names the calling agent on every fact
     A4 raw-splice  names the calling agent on every fact
     A5 a request with no identity keeps the \"carto\" default"
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is use-fixtures]]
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

(defn- temp-source!
  "A fresh scope directory holding one source file with CONTENT.
   -> {:dir :path}"
  [file-name content]
  (let [dir (io/file (System/getProperty "java.io.tmpdir")
                     (str "carto-edit-actor-" (System/nanoTime)))
        _ (.mkdirs dir)
        target (io/file dir file-name)]
    (.deleteOnExit dir)
    (.deleteOnExit target)
    (spit target content)
    {:dir (.getAbsolutePath dir) :path (.getAbsolutePath target)}))

(defn- payload-of
  [response]
  (or (try (json/read-str (:text response) :key-fn keyword)
           (catch Exception _ nil))
      {}))

(defn- facts
  []
  (mapv (fn [[event-id payload]]
          [event-id (:actor/id payload) (:op/command payload)])
        @sink))

(defn- refused?
  "True when the MCP envelope reports a refusal rather than a clean edit."
  [payload]
  (boolean (or (contains? payload :error)
               (false? (:ok payload))
               (false? (:ok? payload)))))

(defn- completed-payload
  "The payload of the completed fact recorded so far, or nil."
  []
  (some (fn [[event-id payload]]
          (when (= events/completed-event event-id) payload))
        @sink))

(defn- terminal-payload
  "The payload of the fact that closed the edit: the last one recorded."
  []
  (second (peek @sink)))

(defn- assert-attributed
  "Every fact this edit emitted names COMMAND and ACTOR, opening with a started
   fact and closing with the terminal fact the envelope's own outcome implies."
  [command actor response]
  (let [payload  (payload-of response)
        observed (facts)]
    (is (= events/started-event (ffirst observed))
        (str command " emitted a started fact"))
    (is (= (if (refused? payload) events/failed-event events/completed-event)
           (first (peek observed)))
        (str command " closed with the fact its own outcome implies: "
             (pr-str (:text response))))
    (is (= #{actor} (set (map second observed)))
        (str "every " command " fact names " actor))
    (is (= #{command} (set (map peek observed)))
        (str "every fact names the " command " operation"))))

(deftest A1-write-form-names-the-calling-agent
  (let [{:keys [dir path]} (temp-source! "edited.clj"
                                         "(ns edited)\n(defn alpha [] 1)\n")
        response (tools/handle-codebase-map
                  {:command "write-form"
                   :qn "edited/alpha"
                   :file path
                   :new-body "(defn alpha [] 2)"
                   :scope dir
                   :_caller_id "swarm-ling-21:9001"})]
    (is (true? (:ok (payload-of response))) "the edit landed")
    (assert-attributed "write-form" "swarm-ling-21" response)))

(deftest A2-insert-form-names-the-calling-agent
  (let [{:keys [dir path]} (temp-source! "edited.clj"
                                         "(ns edited)\n(defn alpha [] 1)\n")
        response (tools/handle-codebase-map
                  {:command "insert-form"
                   :file path
                   :new-body "(defn beta [] 3)"
                   :after "alpha"
                   :scope dir
                   :_caller_id "swarm-ling-22:9002"})]
    (is (true? (:ok (payload-of response))) "the insert landed")
    (assert-attributed "insert-form" "swarm-ling-22" response)))

(deftest A3-delete-form-names-the-calling-agent
  (let [{:keys [dir path]} (temp-source! "edited.clj"
                                         "(ns edited)\n(defn alpha [] 1)\n(defn beta [] 3)\n")
        response (tools/handle-codebase-map
                  {:command "delete-form"
                   :qn "edited/beta"
                   :file path
                   :scope dir
                   :_caller_id "swarm-ling-23:9003"})]
    (is (true? (:ok (payload-of response))) "the delete landed")
    (assert-attributed "delete-form" "swarm-ling-23" response)))

(deftest A4-raw-splice-names-the-calling-agent
  (let [{:keys [dir path]} (temp-source! "spliced.clj"
                                         "(ns spliced)\n(defn alpha [] 1)\n")
        response (tools/handle-codebase-map
                  {:command "raw-splice"
                   :file path
                   :start-line 2 :start-col 16
                   :end-line 2 :end-col 17
                   :new-text "2"
                   :apply? true
                   :scope dir
                   :_caller_id "swarm-ling-24:9004"})]
    (is (true? (:applied? (payload-of response))) "the splice landed")
    (assert-attributed "raw-splice" "swarm-ling-24" response)))

(deftest A5-no-identity-keeps-the-carto-default
  (let [{:keys [dir path]} (temp-source! "edited.clj"
                                         "(ns edited)\n(defn alpha [] 1)\n")
        response (tools/handle-codebase-map
                  {:command "write-form"
                   :qn "edited/alpha"
                   :file path
                   :new-body "(defn alpha [] 2)"
                   :scope dir})]
    (is (true? (:ok (payload-of response))) "the edit landed")
    (assert-attributed "write-form" "carto" response)))

(deftest B1-a-write-form-completed-fact-carries-the-diff-and-the-file-change
  (let [{:keys [dir path]} (temp-source! "edited.clj"
                                         "(ns edited)\n(defn alpha [] 1)\n")
        response (tools/handle-codebase-map
                  {:command "write-form"
                   :qn "edited/alpha"
                   :file path
                   :new-body "(defn alpha [] 2)"
                   :scope dir
                   :_caller_id "swarm-ling-31:9101"})
        {:keys [diff file-deltas diff-truncated?]} (completed-payload)
        rel (str/replace path #"^/+" "")]
    (is (true? (:ok (payload-of response))) "the edit landed")
    (is (= [{:path path :change :modify}] file-deltas))
    (is (false? diff-truncated?))
    (is (str/starts-with? diff (str "--- a/" rel "\n+++ b/" rel)))
    (is (str/includes? diff "\n-(defn alpha [] 1)\n+(defn alpha [] 2)"))))

(deftest B2-a-raw-splice-terminal-fact-carries-the-diff-whatever-its-verdict
  ;; In a scope with no index the splice lands and is journaled, then the
  ;; immediate reindex fails and the handler answers :ok? false: the fact that
  ;; closes the edit is a FAILED one, and the file changed all the same. The
  ;; diff must ride whichever terminal fact closes the edit.
  (let [{:keys [dir path]} (temp-source! "spliced.clj"
                                         "(ns spliced)\n(defn alpha [] 1)\n")
        response (tools/handle-codebase-map
                  {:command "raw-splice"
                   :file path
                   :start-line 2 :start-col 16
                   :end-line 2 :end-col 17
                   :new-text "2"
                   :apply? true
                   :scope dir
                   :_caller_id "swarm-ling-32:9102"})
        {:keys [diff file-deltas]} (terminal-payload)]
    (is (true? (:applied? (payload-of response))) "the splice landed")
    (is (= "(ns spliced)\n(defn alpha [] 2)\n" (slurp path)))
    (is (contains? #{events/completed-event events/failed-event} (first (peek @sink))))
    (is (= [{:path path :change :modify}] file-deltas))
    (is (str/includes? diff "\n-(defn alpha [] 1)\n+(defn alpha [] 2)"))))

(deftest B3-a-delete-form-completed-fact-carries-the-diff
  (let [{:keys [dir path]} (temp-source! "edited.clj"
                                         "(ns edited)\n(defn alpha [] 1)\n(defn beta [] 3)\n")
        response (tools/handle-codebase-map
                  {:command "delete-form"
                   :qn "edited/beta"
                   :file path
                   :scope dir
                   :_caller_id "swarm-ling-33:9103"})
        {:keys [diff file-deltas]} (completed-payload)]
    (is (true? (:ok (payload-of response))) "the delete landed")
    (is (= [{:path path :change :modify}] file-deltas))
    (is (str/includes? diff "\n-(defn beta [] 3)"))
    (is (not (str/includes? diff "\n+(defn beta")))))

(deftest B4-a-preview-holds-no-pre-image-and-changes-nothing
  (let [{:keys [dir path]} (temp-source! "edited.clj"
                                         "(ns edited)\n(defn alpha [] 1)\n")
        _ (tools/handle-codebase-map
           {:command "write-form"
            :qn "edited/alpha"
            :file path
            :new-body "(defn alpha [] 2)"
            :scope dir
            :preview? true
            :_caller_id "swarm-ling-34:9104"})]
    (is (= [events/planned-event] (mapv first @sink)) "a preview plans and closes nothing")
    (is (nil? (completed-payload)))
    (is (= "(ns edited)\n(defn alpha [] 1)\n" (slurp path)) "nothing was written")))
