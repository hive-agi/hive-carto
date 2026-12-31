;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.cut-safety-test
  "Extract-stage cuts that must terminate, keep behaviour and refuse what they
   cannot carry, and the planner -> action_plan wire."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.derive :as derive]
            [hive-carto.artisan.action-algebra.stage-name :as stage-name]
            [hive-carto.cartography.detectors.complexity :as complexity]
            [hive-carto.cartography.detectors.cut-plan :as cut-plan]
            [hive-carto.cartography.formulas.complexity :as remediation]
            [hive-carto.cartography.formulas.rules :as rules]
            [hive-carto.cartography.handlers.action :as action]
            [rewrite-clj.zip :as z]))

(defn- bounded
  "`(f)` within 5 s, else ::hung."
  [f]
  (let [p (future (f))]
    (deref p 5000 ::hung)))

(defn- eval-in-fresh-ns
  "The value of calling `fname` with `args` after evaluating the defn source
   strings `srcs` in a fresh namespace, or [::threw class-name]."
  [srcs fname args]
  (let [ns-sym (gensym "cut-safety-eval")
        the-ns (create-ns ns-sym)]
    (try
      (binding [*ns* the-ns]
        (refer-clojure)
        (doseq [s srcs] (eval (read-string s)))
        (apply (ns-resolve the-ns (symbol fname)) args))
      (catch Throwable t [::threw (.getName (class t))])
      (finally (remove-ns ns-sym)))))

(defn- extracted
  "Stage helper bodies then the rewritten defn for `cuts` on `source`."
  [source cuts]
  (let [{:keys [stages proposed]} (:ok (derive/extract-stages-bodies {:source source :cuts cuts}))]
    (when proposed (conj (mapv :helper-body stages) proposed))))

(deftest fallback-names-terminate-for-any-caller
  (doseq [caller ["-main" "->thing" "*x*" "+plus"]]
    (testing caller
      (let [source (str "(defn " caller " [& args] (let [a 1] (if a a args)))")
            res (bounded #(derive/extract-stage-bodies {:source source :cut-point [3 2]}))]
        (is (not= ::hung res))
        (is (re-matches #"[A-Za-z_][A-Za-z0-9_?!*+<>=.'-]*" (get-in res [:ok :stage-name] "")) (pr-str res)))))
  (testing "pick-name gives up instead of looping"
    (is (nil? (bounded #(stage-name/pick-name nil "-bad" #{}))))))

(deftest derived-names-never-shadow-what-the-defn-calls
  (doseq [[label source path fname args]
          [["notify" "(defn f [live] (doseq [u live] (notify u) (when (odd? u) (notify u))))" [3]
            "f" [[1 2]]]
           ["parse" "(defn f [s] (try (parse s) (catch Exception _ 0)))" [3] "f" ["42"]]]]
    (testing label
      (let [prelude ["(def log (atom []))"
                     "(defn notify [u] (swap! log conj u) nil)"
                     "(defn parse [s] (Long/parseLong s))"]
            res (derive/extract-stage-bodies {:source source :cut-point path})
            stage (get-in res [:ok :stage-name])]
        (is (not (str/includes? source (str "(" stage " "))) stage)
        (is (= (eval-in-fresh-ns (conj prelude source) fname args)
               (eval-in-fresh-ns (into prelude [(get-in res [:ok :helper-body]) (get-in res [:ok :proposed])])
                                 fname args)))))))

(deftest derived-names-skip-locals
  (let [res (derive/extract-stage-bodies {:source "(defn f [pos-branch] (if (pos? pos-branch) 1 0))" :cut-point [3]})]
    (is (not= "pos-branch" (get-in res [:ok :stage-name])) (pr-str res)))
  (testing "a given stage-name that is a local in scope is refused"
    (is (= :invalid-stage-name
           (:error (derive/extract-stage-bodies {:source "(defn f [x] (let [a 1] (if a a x)))"
                                                 :cut-point [3 2] :stage-name "a"}))))))

(deftest unknown-binders-refuse-the-cut
  (doseq [[label source path]
          [["r/let-ok" "(defn f [s] (r/let-ok [x (g s)] (when (even? x) (inc x))))" [3 2]]
           ["as->" "(defn f [y] (as-> y name (str \"hi \" name)))" [3 3]]]]
    (testing label
      (is (= :unsupported-cut-point (:error (derive/extract-stage-bodies {:source source :cut-point path})))))))

(deftest reader-sensitive-cuts-are-refused
  (doseq [source ["(defn f [x y] (when x `(let [~y ~x] ~y)))"
                  "(defn f [x y] (when x #?(:clj (foo y) :cljs (bar y))))"]]
    (is (= :unsupported-cut-point (:error (derive/extract-stage-bodies {:source source :cut-point [3 2]}))) source)))

(def ^:private deep-source
  "(defn handle [x]
  (let [a (inc x)]
    (if (pos? a)
      (when-let [b (get {2 3 4 5} a)]
        (let [c (inc b)]
          (if (odd? c)
            (when c (let [d c] (if d (str d) :none)))
            :even)))
      :neg)))")

(def ^:private flat-source
  "(defn boot! [log]
  (swap! log conj
         {:name \"a\"
          :doc  \"first\"})
  (swap! log conj
         {:name \"b\"
          :doc  \"second\"})
  (swap! log conj
         {:name \"c\"
          :doc  \"third\"})
  (swap! log conj
         {:name \"d\"
          :doc  \"fourth\"})
  @log)")

(deftest planned-cuts-keep-behaviour
  (let [deep (assoc complexity/default-thresholds :nesting-depth 3)
        flat (assoc complexity/default-thresholds :body-loc 8)]
    (doseq [[label source thresholds fname args]
            [["nested" deep-source deep "handle" [1]]
             ["nested, other branch" deep-source deep "handle" [-5]]
             ["flat" flat-source flat "boot!" [(atom [])]]]]
      (testing label
        (let [{:keys [cuts]} (:ok (cut-plan/plan source thresholds))
              after (extracted source cuts)]
          (is (seq cuts))
          (is (= (eval-in-fresh-ns [source] fname (if (= "flat" label) [(atom [])] args))
                 (eval-in-fresh-ns after fname (if (= "flat" label) [(atom [])] args)))))))))

(deftest planner-never-lifts-a-whole-body
  (let [{:keys [ok]} (cut-plan/plan "(defn f [x] (if x (when x (when x (inc x))) 0))"
                                    (assoc complexity/default-thresholds :nesting-depth 1))]
    (is (not-any? #(= [3] (:cut-point %)) (:cuts ok)) (pr-str ok))))

(deftest whole-body-cuts-are-recognised
  (let [whole-body? @#'cut-plan/whole-body?
        one (z/of-string "(defn f [x] (inc x))")
        two (z/of-string "(defn f [x] (a x) (b x))")]
    (is (whole-body? one {:cut-point [3]}))
    (is (whole-body? two {:cut-point [3] :cut-end 4}))
    (is (not (whole-body? two {:cut-point [3]})))
    (is (not (whole-body? two {:cut-point [4]})))))

(deftest planner-takes-no-cut-that-buys-nothing
  (testing "a two-line run removes one line, under min-loc-gain"
    (is (= :cut-point/none-accepted
           (:error (cut-plan/plan "(defn f []\n  (a)\n  (b)\n  :ok)"
                                  (assoc complexity/default-thresholds :body-loc 2)))))))

(deftest a-plan-carries-every-cut-the-formula-sends
  (let [planned (:ok (cut-plan/plan deep-source (assoc complexity/default-thresholds :nesting-depth 3)))]
    (is (= [{:cut-point [3 2 2 2 2 2]} {:cut-point [3 2 2]}] (:cuts planned)))
    (is (= (:cuts planned) (:cuts (#'remediation/plan-fields planned))))
    (is (= [3 2 2 2 2 2] (:cut-point (#'remediation/plan-fields planned))))))

(defn- wire
  "The decoded action_plan answer for `params` on the defn `source` at qn
   a.b/<name>, resolved against an explicit ctx."
  [source params]
  (let [qn (str "a.b/" (second (re-find #"\(defn-? (\S+)" source)))
        ctx {:source {qn source} :file-of {qn "a/b.clj"} :ctx/missing #{:proposed}}]
    (json/read-str (:text (#'action/resolved-plan-result :action/extract-stage qn params ctx))
                   :key-fn keyword)))

(deftest the-formula-request-carries-every-planned-cut
  (let [qn "a.b/handle"
        smell (remediation/hydrate-smell {:kind :nesting-depth :qn qn :file "a/b.clj" :source deep-source})
        req (get-in (rules/select smell) [:bindings :action-plan])
        planned (:ok (cut-plan/plan deep-source))]
    (is (= (:cuts planned) (or (:cuts req) [(select-keys req [:cut-point :cut-end])])))
    (is (= (:cut-point (first (:cuts planned))) (:cut-point req)))
    (is (= (:low-value? planned) (get-in req [:cut-plan :low-value?])))))

(deftest action-plan-lowers-every-cut-and-echoes-the-plan
  (let [cuts [{:cut-point [3 2 2 2 2 2]} {:cut-point [3 2 2]}]
        out (wire deep-source {:cut-point [3 2 2 2 2 2] :cuts cuts :cut-plan {:low-value? false}})]
    (is (= "ok" (:action_plan out)) (pr-str out))
    (is (= 2 (count (:stage-names out))))
    (is (= 3 (:op-count out)) "two inserts and one rewrite")
    (is (= {:low-value? false} (:cut-plan out))))
  (testing "string-keyed cuts read the same"
    (let [out (wire deep-source {:cuts [{"cut-point" [3 2 2 2 2 2]} {"cut-point" [3 2 2]}]})]
      (is (= 2 (count (:stage-names out))) (pr-str out)))))

(deftest a-refused-cut-is-named-in-the-rejection
  (let [out (wire "(defn f [x] (inc x) (dec x))" {:cut-point [3] :cuts [{:cut-point [3]} {:cut-point [9]}]})]
    (is (= "rejected" (:action_plan out)))
    (is (= [9] (:cut-point out)))))
