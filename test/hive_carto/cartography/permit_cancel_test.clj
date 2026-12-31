;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.permit-cancel-test
  "A caller that times out sets the call's cancel token; the work must poll it
   or it keeps its heavy-lane permit. Detectors and relocate-plan now do, and
   relocate-plan is labelled and planned by its :source / :target, not by the
   cwd-derived :scope. Fakes only: no scan, no index, no live server."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.admission :as admission]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.handlers.relocate :as relocate]
            [hive-carto.cartography.tools :as tools]
            [hive-carto.relocate.port :as port]))

(defn- cancelled? [e]
  (= :carto/cancelled (:tag (ex-data e))))

(defn- cancelled-token []
  (doto (admission/new-token) (admission/cancel!)))

(defmacro ^:private with-token [token & body]
  `(binding [admission/*cancel-token* ~token] ~@body))

(deftest a-cancelled-detector-call-stops-before-and-is-not-wrapped
  (let [ran (atom 0)
        k   (keyword (str "permit-cancel-" (random-uuid)))]
    (detectors/register! k {:run-fn (fn [_] (swap! ran inc) [])})
    (try
      (testing "a live token runs the detector"
        (is (= [] (detectors/run-detector k {:scope "x"})))
        (is (= 1 @ran)))
      (testing "a cancelled token never starts it"
        (let [e (try (with-token (cancelled-token) (detectors/run-detector k {:scope "x"}))
                     nil
                     (catch clojure.lang.ExceptionInfo e e))]
          (is (some? e))
          (is (cancelled? e))
          (is (= 1 @ran))))
      (testing "a run-fn cancelled mid-run surfaces :carto/cancelled, not run-fn-failed"
        (let [token (admission/new-token)
              _     (detectors/register!
                     k {:run-fn (fn [_]
                                  (admission/cancel! token)
                                  (admission/check-cancelled!)
                                  [])})
              e     (try (with-token token (detectors/run-detector k {:scope "x"}))
                         nil
                         (catch clojure.lang.ExceptionInfo e e))]
          (is (cancelled? e))
          (is (nil? (:type (ex-data e))))))
      (finally (detectors/unregister! k)))))

(def ^:private many-files
  (into {} (map (fn [i] [(str "/fake/hk/src/hk/n" i ".clj") (str "(ns hk.n" i ")")]))
        (range 50)))

(defn- recording-fs [roots-seen reads token cancel-after]
  (reify port/IRepoFs
    (-source-files [_ _] (vec (sort (keys many-files))))
    (-source-roots [_ {:keys [:repo/root]}]
      (swap! roots-seen conj root)
      ["src"])
    (-read-file [_ path]
      (when (= cancel-after (swap! reads inc))
        (admission/cancel! token))
      (get many-files path))
    (-git-clean? [_ _] true)))

(def ^:private layering
  (reify port/INsLayering
    (-ns-deps [_ _ _] {})))

(defn- plan [fs params]
  (relocate/plan-relocation
   (merge {:from-prefix "hk" :to-prefix "hc" :fs fs :layering layering
           :consumer-repos []}
          params)))

(deftest relocate-plan-plans-the-named-source-and-target-not-the-scope
  (let [seen  (atom [])
        reads (atom 0)
        res   (plan (recording-fs seen reads (admission/new-token) -1)
                    {:scope "hive-mcp" :source "/fake/hk" :source-root "/fake/hk"
                     :target "/fake/hc" :target-root "/fake/hc"})]
    (is (not (:error res)) (pr-str (:error res)))
    (is (= #{"/fake/hk" "/fake/hc"} (set @seen))
        "only the named repos were consulted, never the cwd-derived scope")))

(deftest relocate-plan-polls-the-cancel-token-between-files
  (let [seen  (atom [])
        reads (atom 0)
        token (admission/new-token)
        e     (try (with-token token
                     (plan (recording-fs seen reads token 5)
                           {:source-root "/fake/hk" :target-root "/fake/hc"}))
                   nil
                   (catch clojure.lang.ExceptionInfo e e))]
    (is (cancelled? e))
    (is (< @reads (count many-files))
        "the loop stopped at the cancel instead of reading every file")))

(deftest a-relocate-plan-permit-is-labelled-with-its-source-not-the-cwd-scope
  (let [occ #'tools/call-occupant]
    (is (= "/fake/hk" (:scope (occ "relocate-plan" {:scope "hive-mcp" :source "/fake/hk"}))))
    (is (= "/fake/root" (:scope (occ "relocate-plan" {:scope "hive-mcp" :source-root "/fake/root"}))))
    (testing "other commands keep their scope"
      (is (= "hive-mcp" (:scope (occ "carto_detect" {:scope "hive-mcp" :source "/x"})))))))
