;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.cbm-session-test
  "Trifecta for the persistent-session analyzer.

   The claim under test is the whole reason the sibling exists: a scan's engine
   calls ride ONE session, so the engine is opened once however many calls the
   scan makes. The engine below is a scripted fake behind the transport seam,
   speaking the real framing (JSON-RPC lines, an MCP content envelope), so the
   handshake, the id matching and the payload normalization are all exercised
   without the binary."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.cbm-session :as session]
            [hive-carto.cartography.scan.polyglot.ports :as ports]))

(defn- envelope
  "A tool answer the way the engine wraps a large one: the payload re-encoded
   as a JSON string inside the MCP content envelope."
  [payload]
  {"content" [{"type" "text" "text" (json/write-str payload)}]})

(defn- fake-engine
  "A transport backed by a scripted engine. -> {:transport t :log atom}.
   `n-functions` Function rows are answered; every other label is empty.
   `noise?` interleaves a notification before each response."
  [n-functions noise?]
  (let [out (atom clojure.lang.PersistentQueue/EMPTY)
        log (atom [])
        push! (fn [m] (swap! out conj (json/write-str m)))]
    {:log log
     :transport
     {:write-line!
      (fn [s]
        (let [{:strs [id method params]} (json/read-str s)]
          (swap! log conj [method (get params "name")])
          (when noise?
            (push! {"jsonrpc" "2.0" "method" "notifications/message" "params" {}}))
          (when id
            (push!
             {"jsonrpc" "2.0" "id" id
              "result"
              (case method
                "initialize" {"protocolVersion" session/protocol-version}
                "tools/call"
                (case (get params "name")
                  "index_repository" {"project" "p-1" "status" "indexed"
                                      "nodes" n-functions "edges" 0}
                  "query_graph"
                  (let [q (get-in params ["arguments" "query"])]
                    (envelope
                     (if (and (clojure.string/includes? q "(n:Function)") (pos? n-functions))
                       {"columns" ["name" "qn" "file"]
                        "rows"    (mapv (fn [i] [(str "f" i) (str "p.f" i) "a.go"])
                                        (range n-functions))}
                       {"columns" ["name" "qn" "file"] "rows" []})))))})))
        nil)
      :read-line! (fn [] (let [h (peek @out)] (swap! out pop) h))
      :close!     (fn [] (swap! log conj [:closed]))}}))

(defn run-scan
  "1-arg entrypoint for deftrifecta: a whole analyzer pass over a fake engine
   answering `n` functions, reduced to observables a reader can branch on."
  [n]
  (let [{:keys [transport log]} (fake-engine n false)
        opens    (atom 0)
        a        (session/make-session-analyzer
                  {:open!      (fn [] (swap! opens inc) transport)
                   :json-read  (constantly json/read-str)
                   :json-write (constantly json/write-str)})
        idx      (ports/-ensure-index! a "/repo/p" {})
        nodes    (ports/-nodes a (:handle idx))
        edges    (ports/-edges a (:handle idx))]
    ((:close! a))
    {:opens       @opens
     :handle      (:handle idx)
     :node-count  (count nodes)
     :labelled?   (every? #(= "Function" (get % "label")) nodes)
     :edge-rows   (count (:rows edges))
     :tool-calls  (count (filter (comp #{"index_repository" "query_graph"} second) @log))
     :handshakes  (count (filter (comp #{"initialize"} first) @log))
     :closed      (count (filter #{[:closed]} @log))}))

(deftrifecta one-session-serves-the-whole-scan
  hive-carto.cartography.scan.polyglot.cbm-session-test/run-scan
  {:golden-path "test/golden/hive-carto/cbm-session-scan.edn"
   :cases {:empty-repo 0 :three-functions 3}
   :gen (gen/choose 0 20)
   :pred (fn [r]
           (and (= 1 (:opens r))
                (= 1 (:handshakes r))
                (= 1 (:closed r))
                (= "p-1" (:handle r))
                (:labelled? r)
                (= 0 (:edge-rows r))
                ;; index + one query per node label + one per edge label:
                ;; many calls, still one open.
                (< 2 (:tool-calls r))))
   :num-tests 20
   :mutations [["open-per-call"
                (fn [n] {:opens 1000 :handshakes 1000 :closed 1 :handle "p-1"
                         :labelled? true :edge-rows 0 :tool-calls (+ 3 n)
                         :node-count n})]
               ["never-close"
                (fn [n] {:opens 1 :handshakes 1 :closed 0 :handle "p-1"
                         :labelled? true :edge-rows 0 :tool-calls (+ 3 n)
                         :node-count n})]]})

(deftest function-rows-survive-the-session-envelope
  (testing "rows reach the promoter the way the cli path delivers them"
    (is (= 3 (:node-count (run-scan 3))))
    (is (= 0 (:node-count (run-scan 0))))))

(deftest unrelated-lines-do-not-answer-a-request
  (testing "a notification between request and response is skipped, not misread"
    (let [{:keys [transport]} (fake-engine 2 true)
          {:keys [call close!]}
          (session/make-caller {:open!       (fn [] transport)
                                :json-read   (constantly json/read-str)
                                :json-write  (constantly json/write-str)})
          res (call "index_repository" {:repo_path "/r"})]
      (is (= "p-1" (get res "project")))
      (close!))))

(deftest a-closed-engine-is-an-error-not-an-empty-repository
  (testing "EOF mid-call must not read as a repository with nothing in it"
    (let [{:keys [call]}
          (session/make-caller
           {:open!       (fn [] {:write-line! (fn [_] nil)
                                 :read-line!  (fn [] nil)
                                 :close!      (fn [] nil)})
            :json-read   (constantly json/read-str)
            :json-write  (constantly json/write-str)})
          res (call "query_graph" {})]
      (is (ports/error? res)))))

(deftest a-json-rpc-error-becomes-an-error-map
  (is (= :cbm/rpc-error
         (:error (session/response->payload
                  json/read-str {"id" 1 "error" {"code" -32601 "message" "no"}})))))

(deftest the-session-analyzer-shares-the-cli-analyzers-spec
  (testing "same row-spec, same refusal set: only the transport differs"
    (is (= cbm/row-spec (ports/-row-spec (session/make-session-analyzer {}))))
    (is (= #{".go"}
           (:exclude-exts
            (ports/-row-spec (session/make-session-analyzer {:exclude-exts [".go"]})))))
    (is (= (ports/-row-spec (cbm/make-analyzer {:exclude-exts [".go"]}))
           (ports/-row-spec (session/make-session-analyzer {:exclude-exts [".go"]}))))))

(defn- silent-transport
  "A transport whose engine never answers a tool call. -> {:transport t :closed atom}."
  []
  (let [closed (atom 0)
        out    (atom clojure.lang.PersistentQueue/EMPTY)
        p      (promise)]
    {:closed closed
     :transport
     {:write-line! (fn [s]
                     (let [{:strs [id method]} (json/read-str s)]
                       (when (= "initialize" method)
                         (swap! out conj (json/write-str {"jsonrpc" "2.0" "id" id "result" {}})))))
      :read-line!  (fn [] (if-let [h (peek @out)]
                            (do (swap! out pop) h)
                            (deref p 5000 nil)))
      :close!      (fn [] (swap! closed inc))}}))

(deftest a-hung-engine-times-out-and-closes-the-session
  (testing "a call that gets no answer returns an error within the cap and closes the session"
    (let [{:keys [transport closed]} (silent-transport)
          {:keys [call close!]}
          (session/make-caller {:open!      (fn [] transport)
                                :json-read  (constantly json/read-str)
                                :json-write (constantly json/write-str)
                                :timeout-ms 50})
          t0  (System/nanoTime)
          res (call "query_graph" {})
          ms  (/ (- (System/nanoTime) t0) 1e6)]
      (is (= :cbm/session-timeout (:error res)))
      (is (< ms 2000))
      (is (= 1 @closed))
      (testing "and every later call answers closed, without touching the transport"
        (is (= :cbm/session-closed (:error (call "query_graph" {}))))
        (close!)
        (is (= 1 @closed))))))

(deftest a-call-after-close-is-an-error-not-an-io-exception
  (let [{:keys [transport log]} (fake-engine 1 false)
        {:keys [call close!]}
        (session/make-caller {:open!      (fn [] transport)
                              :json-read  (constantly json/read-str)
                              :json-write (constantly json/write-str)})]
    (is (= "p-1" (get (call "index_repository" {:repo_path "/r"}) "project")))
    (close!)
    (close!)
    (is (= :cbm/session-closed (:error (call "index_repository" {:repo_path "/r"}))))
    (is (= 1 (count (filter #{[:closed]} @log))))))

(deftest release-closes-a-session-and-ignores-other-analyzers
  (let [{:keys [transport log]} (fake-engine 1 false)
        a (session/make-session-analyzer {:open!      (fn [] transport)
                                          :json-read  (constantly json/read-str)
                                          :json-write (constantly json/write-str)})]
    (ports/-ensure-index! a "/repo/p" {})
    (is (nil? (session/release! a)))
    (is (= 1 (count (filter #{[:closed]} @log))))
    (is (nil? (session/release! (cbm/make-analyzer))))
    (is (nil? (session/release! nil)))))
