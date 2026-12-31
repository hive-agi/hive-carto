;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.complexity-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.complexity :as complexity]
            [hive-carto.cartography.formulas.hydrate :as hydrate]
            [hive-carto.cartography.formulas.plan :as plan]
            [hive-carto.cartography.formulas.registry :as registry]
            [hive-carto.cartography.formulas.rules :as rules]
            [hive-carto.cartography.handlers.formulas :as formulas]
            [hive-carto.cartography.formulas.complexity :as remediation]
            [clojure.string :as str]
            [hive-carto.cartography.detectors.hotspot :as hotspot]
            [hive-carto.cartography.detectors.cut-point :as cut-point]))

(def ^:private qn "demo.core/f")
(def ^:private file "src/demo/core.clj")
(def ^:private nested-source
  "(defn f [x] (if x (when x (inc x)) ; a shallower branch
                           (if x (let [y x] y) :no)))")

(defn- row [source thresholds]
  (complexity/source->row {:qn qn :file file :source source :thresholds thresholds}))

(deftest select-rebinding-plans-thread-the-chain
  (let [source "(defn f\n  \"Doc.\"\n  ([x] ; keep this\n   (let [s (str x) s (str/trim s) s (str s #\"-\")] s))\n  ([x y] (f y)))"
        finding (row source {})
        smell (hydrate/hydrate (get-in finding [:proposal :formula-smell])
                                (constantly {:source source}))
        sel (rules/select smell)
        request (get-in sel [:bindings :action-plan])
        proposed (:proposed request)
        planned (plan/plan (registry/get-formula (:formula sel)) sel)]
    (is (= :rebinding (:worst finding)))
    (is (= {:rule/id :rebinding->thread-the-chain :formula :thread-the-chain
            :status :needs-review :mode :brownfield}
           (select-keys sel [:rule/id :formula :status :mode])))
    (is (= {:command "action_plan" :verb "split-rebound-symbol" :qn qn :symbol "s"
            :allowed-new-edges [{:from qn :to "clojure.core/->"}]}
           (dissoc request :proposed)))
    (is (= '(defn f "Doc." ([x] (clojure.core/-> (str x) str/trim (str "-")))
                ([x y] (f y)))
           (some-> proposed (str/replace "#\"-\"" "\"-\"") edn/read-string)))
    (is (and proposed (str/includes? proposed "#\"-\"")))
    (is (and proposed (str/includes? proposed "; keep this")))
    (is (= {:ok {:formula :thread-the-chain :mode :brownfield :action-plan request}}
           planned))
    (testing "a finding with no supported rewrite does not create a request"
      (let [unsupported (rules/select (assoc smell :source "(defn f [x] x)"))]
        (is (= :formula/insufficient-smell (:reason unsupported)))
        (is (nil? (:bindings unsupported)))))))

(deftest select-nesting-depth-plans-extract-stage
  (let [finding (row nested-source {:nesting-depth 1})
        smell (complexity/row->smell finding)
        fetcher (constantly {:file file :source nested-source :args '[x]})
        sel (rules/select (hydrate/hydrate smell fetcher))
        request {:command "action_plan" :verb "extract-stage" :qn qn :cut-point [3 3 2]
                 :cut-plan {:low-value? true}}
        [hot-row] (hotspot/join-hotspots [finding] [{:file file :churn 7}] {})
        command (get-in hot-row [:proposal :command])
        wire-smell (str/replace-first command "carto formula smell=" "")
        params {:smell wire-smell :scope "demo"}
        unexpected! (fn [& _] (throw (ex-info "Not a patch plan" {})))
        deps {:hydrate-fn (fn [s _] (hydrate/hydrate s fetcher))
              :lower-fn unexpected! :pre-certify-fn unexpected! :apply-fn unexpected!}
        preview (formulas/run-formula params deps)]
    (is (= :nesting-depth (:worst finding)))
    (is (= {:rule/id :nesting-depth->extract-stage :formula :extract-stage
            :status :needs-review :mode :brownfield}
           (select-keys sel [:rule/id :formula :status :mode])))
    (is (= request (get-in sel [:bindings :action-plan])))
    (is (= {:ok {:formula :extract-stage :mode :brownfield :action-plan request}}
           (plan/plan (registry/get-formula (:formula sel)) sel)))
    (is (= :preview (:status preview)))
    (is (= (assoc request :scope "demo") (:action-plan preview)))
    (is (= (:action-plan preview)
           (:action-plan (formulas/run-formula
                          (assoc params :smell (pr-str (assoc smell :source "(defn f [x] x)")))
                          deps))))
    (is (= :formula/untrusted-executable-mode
           (:error (formulas/run-formula (assoc params :threshold 0.0 :apply? true) deps))))))

(deftest bare-nesting-smell-hydrates-to-an-extract-stage-preview
  (let [reads (atom [])
        fetcher (fn [target]
                  (swap! reads conj target)
                  {:file file :source nested-source})
        preview (formulas/run-formula {:smell (pr-str {:kind :nesting-depth :qn qn})}
                                      {:hydrate-fn (fn [s _] (hydrate/hydrate s fetcher))})]
    (is (= [qn] @reads))
    (is (= :preview (:status preview)))
    (is (true? (:preview? preview)))
    (is (= :extract-stage (:formula preview)))
    (is (= [3 3 2] (get-in preview [:action-plan :cut-point])))))

(deftest bare-rebinding-smell-hydrates-to-a-thread-the-chain-preview
  (let [source "(defn f [x] (let [a x a (inc a) a (+ a 2)] a))"
        reads (atom [])
        fetcher (fn [target]
                  (swap! reads conj target)
                  {:file file :source source})
        preview (formulas/run-formula {:smell (pr-str {:kind :rebinding :qn qn})}
                                      {:hydrate-fn (fn [s _] (hydrate/hydrate s fetcher))})]
    (is (= [qn] @reads))
    (is (= :preview (:status preview)))
    (is (true? (:preview? preview)))
    (is (= :thread-the-chain (:formula preview)))
    (is (= "split-rebound-symbol" (get-in preview [:action-plan :verb])))
    (is (= '(defn f [x] (clojure.core/-> x inc (+ 2)))
           (some-> (get-in preview [:action-plan :proposed]) edn/read-string)))))

(deftest hydrate-smell-fills-only-missing-complexity-fields
  (let [base {:kind :nesting-depth :qn qn :file file :source nested-source}
        metrics (:ok (complexity/metrics-of nested-source))]
    (testing "supplied dimensions and metrics survive independently"
      (is (= (assoc base :metrics metrics :dimensions [:nesting-depth])
             (remediation/hydrate-smell (assoc base :dimensions [:nesting-depth]))))
      (let [supplied (assoc metrics :nesting-depth 12)]
        (is (= (assoc base :metrics supplied :dimensions [])
               (remediation/hydrate-smell (assoc base :metrics supplied))))))
    (testing "unavailable and unparseable source does not fabricate facts"
      (doseq [smell [(dissoc base :source) (assoc base :source "(defn f [x")]]
        (let [hydrated (remediation/hydrate-smell smell)]
          (is (= smell hydrated))
          (is (= :formula/invalid-smell (:reason (rules/select hydrated)))))))))

(deftest nesting-cut-point-is-pure
  (is (= {:ok [3 3 2]} (cut-point/nesting-cut-point nested-source)))
  (is (= {:ok [3 2]} (cut-point/nesting-cut-point "(defn f [x] (if x (when x x) (when x nil)))")))
  (is (= :cut-point/none-accepted
         (:error (cut-point/nesting-cut-point "(defn f [x] (if x (inc x) (dec x)))"))))
  (is (= :cut-point/none-accepted
         (:error (cut-point/nesting-cut-point "(defn f [] '(if x (when x x) nil))"))))
  (is (= :source/unreadable (:error (cut-point/nesting-cut-point "(defn f [x"))))
  (is (= :source/not-one-form (:error (cut-point/nesting-cut-point "(defn f [x] x) (defn g [] 1)")))))

(deftest nesting-cut-point-breaks-depth-ties-by-source-order
  (is (= {:ok [3 1 2]}
         (cut-point/nesting-cut-point
          "(defn f [x] (do (if x (when x 1) 0)) (if x (when x 2) 0))"))))

(deftest body-loc-cut-point-table
  (let [cases
        [{:label "largest extractable subform"
          :source "(defn f [x]\n  (let [a 1\n        b 2]\n    (when (and a b)\n      (inc a))))"
          :expect {:ok [3 2]}}
         {:label "thread steps are skipped"
          :source "(defn f [x]\n  (-> x\n      (assoc :a 1)\n      (update :b inc)))"
          :expect {:error :cut-point/none-accepted}}
         {:label "no acceptable cut point"
          :source "(defn f [x] x)"
          :expect {:error :cut-point/none-accepted}}]]
    (doseq [{:keys [label source expect]} cases]
      (testing label
        (is (= expect (select-keys (cut-point/body-loc-cut-point source) [:ok :error])))))))

(deftest whole-body-cuts-are-refused-across-defn-layouts
  (doseq [[label source] [["tagged arglist" "(defn f ^String [x] (str x))"]
                          ["tagged arity list" "(defn f (^String [x] (str x)))"]
                          ["condition map" "(defn f [x] {:pre [x]} (str x))"]
                          ["discarded form" "(defn f [x] #_(old x) (str x))"]]]
    (testing label
      (is (= :cut-point/none-accepted (:error (cut-point/body-loc-cut-point source)))))))

(deftest none-accepted-carries-the-first-derive-refusal
  (let [res (cut-point/body-loc-cut-point "(defn f [x] (reify P (m [_ y] (+ x y))))")]
    (is (= :cut-point/none-accepted (:error res)))
    (is (= {:error :unsupported-cut-point :path [3 2]}
           (select-keys (:cause res) [:error :path])))))

(deftest each-smell-kind-binds-with-its-own-picker
  (let [cut-of (fn [kind source]
                 (let [sel (rules/select (remediation/hydrate-smell
                                          {:kind kind :qn qn :file file :source source}))]
                   [(:formula sel) (get-in sel [:bindings :action-plan :cut-point])]))
        flat "(defn f [x]\n  (println x)\n  (str x\n       x\n       x))"
        mixed "(defn f [x]\n  (println x)\n  (str x\n       x\n       x)\n  (when x (if x 1 2)))"]
    (testing "a flat body-loc smell has no nesting form, yet selects extract-stage"
      (is (= [:extract-stage [4]] (cut-of :body-loc flat))))
    (testing "when the pickers disagree each kind keeps its own cut point"
      (is (= [:extract-stage [5 2]] (cut-of :nesting-depth mixed)))
      (is (= [:extract-stage [4]] (cut-of :body-loc mixed))))))

(deftest insufficient-smell-carries-the-picker-reason
  (doseq [[kind source cause]
          [[:nesting-depth "(defn f [x] (if x (inc x) (dec x)))" :cut-point/none-accepted]
           [:body-loc "(defn f [x] x)" :cut-point/none-accepted]
           [:rebinding "(defn f [x] (let [s x s (inc s)] s s))" :complexity/no-unique-threadable-let]]]
    (testing (name kind)
      (let [bound ((get (rules/binds) (keyword (name kind) "bind-request")) 
                   (remediation/hydrate-smell {:kind kind :qn qn :file file :source source}))]
        (is (= :formula/insufficient-smell (:error bound)))
        (is (= qn (:qn bound)))
        (is (= cause (get-in bound [:cause :error])))))))
