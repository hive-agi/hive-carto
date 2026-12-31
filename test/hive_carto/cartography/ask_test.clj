;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.ask-test
  "Coverage for the auto-routing `ask` entry and the static⊕dynamic
   `understand` (kanban [CARTO-QUERY] 20260615030251-6ad97f1e).

   Routing is a PURE decision, so it is tested as one — a table over the
   question shapes, plus a property that the router is total and always names a
   modality that has an engine. What the modalities return is exercised against
   a temp project, never the live tree.

   The `understand` contract that matters most is negative: without :sample
   nothing is invoked. That is asserted with a var whose call is observable, so
   a regression to implicit evaluation cannot pass."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.ask :as ask]
            [hive-carto.cartography.handlers.ask :as handler]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [hive-carto.cartography.q :as q]
            [hive-carto.cartography.runtime-trace :as rt])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:dynamic *project-root* nil)

(defn- write-fixture!
  [root rel content]
  (let [f (io/file root rel)]
    (io/make-parents f)
    (spit f content)
    f))

(defn- temp-project-fixture
  [f]
  (let [dir (.toFile (Files/createTempDirectory
                      "ask-test" (make-array FileAttribute 0)))]
    (try
      (write-fixture! dir "deps.edn" (pr-str {:paths ["src"]}))
      (write-fixture! dir "src/fix/core.clj"
                      (str "(ns fix.core)\n"
                           "(defn tick [s] (swap! s inc :extra :more))\n"))
      (binding [*project-root* (.getPath dir)]
        (f))
      (finally
        (doseq [^java.io.File x (reverse (file-seq dir))]
          (.delete x))))))

(use-fixtures :each temp-project-fixture)

;; =============================================================================
;; Routing — a pure table
;; =============================================================================

(def ^:private routing-table
  "question -> expected modality, with the reason the row exists."
  [[{:ns-pattern "acme.core"}        :multi       "a map is multi-search params"]
   ['{:keys ?ks :or ?defaults}       :structural  "a map holding a ?capture is a template"]
   ['{:keys [_ ?b]}                  :structural  "so is one holding _ at any depth"]
   ['{:keys [_]}                     :structural  "a map holding ONLY _ is still a template"]
   ["{:keys [_]}"                    :structural  "and its string form"]
   ["{:keys ?ks :or ?defaults}"      :structural  "and the string form of either"]
   [{:query "?not-a-capture"}        :multi       "a capture-looking STRING value is a param"]
   ['(swap! ?a ?f)                   :structural  "an s-expression is a template"]
   ["(swap! ?a ?f ?&rest)"           :structural  "so is its string form"]
   ["acme.core/handler"              :definition  "ns/name is a definition lookup"]
   ["how does scope resolution work" :multi       "prose is a multi-modal search"]
   ["acme.core"                      :multi       "a bare ns is not a qn — no slash"]
   ["acme/a/b"                       :multi       "two slashes is not a qn"]])

(deftest route-picks-the-modality-from-the-question-shape
  (doseq [[question expected why] routing-table]
    (is (= expected (:modality (ask/route question)))
        (str why " — " (pr-str question)))))

(deftest a-saved-pattern-key-routes-to-the-library
  (is (= :pattern (:modality (ask/route :silent-catch))))
  (testing "an unregistered keyword is NOT claimed by the pattern rule"
    (is (= :multi (:modality (ask/route :no-such-saved-pattern))))))

(deftest qn-string-predicate-is-exact
  (is (ask/qn-string? "a/b"))
  (is (ask/qn-string? "acme.core/handle-it"))
  (is (not (ask/qn-string? "acme.core")))
  (is (not (ask/qn-string? "a/b/c")))
  (is (not (ask/qn-string? "a / b")))
  (is (not (ask/qn-string? "/b")))
  (is (not (ask/qn-string? "a/"))))

(defspec routing-is-total-and-always-answerable 200
  ;; Every question routes, and the modality it names has an engine — a router
  ;; that can produce an unanswerable route is worse than no router.
  (prop/for-all [q (gen/one-of [gen/string gen/keyword gen/small-integer
                                (gen/map gen/keyword gen/string)
                                (gen/list gen/symbol)])]
    (let [{:keys [modality]} (ask/route q)]
      (and (keyword? modality)
           (contains? (set (keys (methods ask/answer))) modality)))))

(deftest an-unroutable-modality-says-so
  (is (thrown? clojure.lang.ExceptionInfo
               (ask/answer {:modality ::nobody-answers-this :params {}} {}))))

;; =============================================================================
;; ask — the modality travels with the answer
;; =============================================================================

(deftest ask-reports-the-modality-it-chose
  (let [a (ask/ask "(swap! ?a ?f ?&rest)" {:scope *project-root*})]
    (is (= :structural (:modality a)))
    (is (= 1 (get-in a [:result :count]))
        "the fixture's four-arg swap! is only reachable with a segment")
    (is (string? (:question a)))
    (is (= *project-root* (:scope a)))))

;; =============================================================================
;; understand — the negative contract first
;; =============================================================================

(def evaluated (atom 0))

(defn observable-fn
  "Increments a counter when called, so 'nothing was invoked' is checkable."
  [x]
  (swap! evaluated inc)
  (str x))

(deftest understand-invokes-nothing-without-a-sample
  (reset! evaluated 0)
  (let [u (q/understand "hive-carto.cartography.ask-test/observable-fn"
                        {:scope *project-root*})]
    (is (= 0 @evaluated) "understand must not run the code it explains")
    (is (false? (get-in u [:runtime :observed?])))
    (is (re-find #"no :sample" (get-in u [:runtime :reason])))
    (testing "the static half is still fully populated"
      (is (contains? u :definition))
      (is (contains? u :callers))
      (is (contains? u :callees))
      (is (contains? u :implements))
      (is (contains? u :impact)))))

(deftest understand-with-a-sample-observes-real-behaviour
  (reset! evaluated 0)
  (let [u (q/understand "hive-carto.cartography.ask-test/observable-fn"
                        {:scope  *project-root*
                         :sample [[1] [:two] ["three"]]})
        rt* (:runtime u)]
    (is (= 3 @evaluated) "one invocation per sample, no more")
    (is (true? (:observed? rt*)))
    (is (= 3 (:calls rt*)))
    (is (= 0 (:errors rt*)))
    (is (= 0.0 (:error-rate rt*)))
    (is (pos? (:confidence rt*)))
    (is (= [:string] (:return-shapes rt*)))
    (is (= 3 (count (:runs rt*))))))

(deftest a-throwing-sample-is-data-not-a-failure
  (let [u (q/understand "clojure.core/inc" {:scope  *project-root*
                                            :sample [[1] [:not-a-number]]})
        rt* (:runtime u)]
    (is (true? (:observed? rt*)))
    (is (= 2 (:calls rt*)))
    (is (= 1 (:errors rt*)) "the throwing sample counts as an error, not a crash")
    (is (= 0.5 (:error-rate rt*)))
    (is (some :error (:runs rt*)))))

(deftest understand-reads-an-injected-recorder-without-invoking
  (reset! evaluated 0)
  (let [rec (rt/make-in-memory-recorder "test-rec")]
    (rt/record! rec {:caller-qn "fix.core/tick" :ok? true
                     :arg-shapes [:map] :return-shape :int})
    (let [u (q/understand "fix.core/tick" {:scope *project-root* :recorder rec})]
      (is (= 0 @evaluated))
      (is (true? (get-in u [:runtime :observed?])))
      (is (= :recorder (get-in u [:runtime :source])))
      (is (= 1 (get-in u [:runtime :calls]))))))

(deftest an-unresolvable-qn-refuses-the-sample-run
  (let [u (q/understand "no.such.ns/nope" {:scope *project-root* :sample [[1]]})]
    (is (false? (get-in u [:runtime :observed?])))
    (is (re-find #"cannot resolve" (get-in u [:runtime :reason])))))

;; =============================================================================
;; Dual-surface parity
;; =============================================================================

(defn- parse-result
  [{:keys [text]}]
  (if-let [read-str (common/try-resolve 'clojure.data.json/read-str)]
    (read-str text :key-fn keyword)
    (read-string text)))

(deftest repl-and-mcp-answer-identically
  (testing "ask"
    (let [repl (q/ask "(swap! ?a ?f ?&rest)" {:scope *project-root*})
          mcp  (parse-result (handler/handle-ask {:question "(swap! ?a ?f ?&rest)"
                                                  :scope    *project-root*}))]
      (is (= (name (:modality repl)) (name (keyword (:modality mcp)))))
      (is (= (get-in repl [:result :count]) (get-in mcp [:result :count])))))

  (testing "understand"
    (let [repl (q/understand "fix.core/tick" {:scope *project-root*})
          mcp  (parse-result (handler/handle-understand {:qn    "fix.core/tick"
                                                         :scope *project-root*}))]
      (is (= (:qn repl) (:qn mcp)))
      (is (= (get-in repl [:runtime :observed?]) (get-in mcp [:runtime :observed?]))))))

(deftest handlers-refuse-a-missing-required-param
  (is (:error (parse-result (handler/handle-ask {:scope *project-root*}))))
  (is (:error (parse-result (handler/handle-understand {:scope *project-root*})))))

(deftest a-malformed-sample-is-refused-not-guessed
  (let [out (parse-result (handler/handle-understand {:qn     "clojure.core/inc"
                                                      :scope  *project-root*
                                                      :sample "not-a-vector"}))]
    (is (:error out))
    (is (re-find #"argument vectors" (str (:error out))))))

;; =============================================================================
;; Wiring
;; =============================================================================

(deftest commands-route-in-tools
  (let [handlers @(requiring-resolve 'hive-carto.cartography.tools/handlers)]
    (doseq [cmd ["ask" "understand"]]
      (is (contains? handlers cmd) (str cmd " is not in the handlers map"))
      (is (ifn? (get handlers cmd))))))

(deftest op-schemas-advertise-the-commands
  (doseq [k [:carto/ask-args :carto/understand-args]]
    (is (contains? op-schemas/schemas k) (str k " missing from op-schemas")))
  (let [props (op-schemas/input-properties)]
    (is (contains? props :question))
    (is (contains? props :sample))))
