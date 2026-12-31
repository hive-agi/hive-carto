;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.action-handler-test
  "AAMCP-F1: action_plan echoes the touched form's source so the plan is
   self-contained — the agent sees the current body (and its proposed rewrite,
   when supplied) without a separate read_form. Especially load-bearing on the
   `incomplete` path, where the agent needs the current body to WRITE :proposed.

   resolve-ctx is stubbed so the handler runs with zero IO / no live carto."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [hive-carto.artisan.action-algebra.resolve-ctx :as rc]
            [hive-carto.cartography.handlers.action :as h]
            [hive-carto.artisan.action-algebra.verdict-cache :as vc]
            [hive-carto.artisan.action-algebra.derive :as derive]
            [rewrite-clj.zip :as z]
            [hive-carto.artisan.action-algebra.core :as aac]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [malli.core :as m]))

(defn- parsed [res] (json/read-str (:text res)))

(deftest plan-ok-echoes-current-and-proposed
  (testing "a compiled plan echoes :source {:qn :current :proposed}"
    (with-redefs [rc/resolve-ctx
                  (fn [_] {:source      {"a.b/foo" "(defn foo [] (io!) 1)"}
                           :file-of     {"a.b/foo" "a/b.clj"}
                           :proposed    {"a.b/foo" "(defn foo [x] x)"}
                           :ctx/missing #{}})]
      (let [out (parsed (h/handle-action-plan
                         {:verb "make-pure" :qn "a.b/foo"
                          :proposed "(defn foo [x] x)" :scope "test"}))
            src (get out "source")]
        (is (= "ok" (get out "action_plan")))
        (is (string? (get out "verdict-id")))
        (is (= "a.b/foo" (get src "qn")))
        (is (= "(defn foo [] (io!) 1)" (get src "current"))
            "the current on-disk body is echoed verbatim")
        (is (= "(defn foo [x] x)" (get src "proposed"))
            "the proposed rewrite rides along for a one-shot diff")))))

(deftest split-rebound-plan-caches-only-the-thread-edge
  (let [qn "a.b/foo"
        edges [{:from qn :to "clojure.core/->"}]
        proposed "(defn foo [x] (clojure.core/-> x inc))"
        req {:verb "split-rebound-symbol" :qn qn :symbol "x" :proposed proposed
             :scope "test" :allowed-new-edges edges}]
    (with-redefs [rc/resolve-ctx
                  (fn [_] {:source {qn "(defn foo [x] (let [x x x (inc x)] x))"}
                           :file-of {qn "a/b.clj"} :proposed {qn proposed}})]
      (let [out (parsed (h/handle-action-plan req))
            entry (vc/fetch (get out "verdict-id"))]
        (is (= "ok" (get out "action_plan")))
        (is (= edges (get-in entry [:commit-ctx :allowed-new-edges])))
        (is (= {"from" qn "to" "clojure.core/->"}
               (get-in out ["allowed-new-edges" 0]))))
      (doseq [bad [(assoc req :allowed-new-edges [{:from qn :to "a.b/other"}])
                   (assoc req :verb "make-pure")]]
        (is (re-find #"allowed-new-edges must name only" (get (parsed (h/handle-action-plan bad)) "error")))))))

(deftest plan-ok-derives-before-after-diff-bounded-by-verbosity
  (testing "the compiled plan carries a derived source diff; the knob drops it"
    (with-redefs [rc/resolve-ctx
                  (fn [_] {:source      {"a.b/foo" "(defn foo [] (io!) 1)"}
                           :file-of     {"a.b/foo" "a/b.clj"}
                           :proposed    {"a.b/foo" "(defn foo [x] x)"}
                           :ctx/missing #{}})]
      (let [plan  (fn [verbosity]
                    (parsed (h/handle-action-plan
                             (cond-> {:verb "make-pure" :qn "a.b/foo"
                                      :proposed "(defn foo [x] x)" :scope "test"}
                               verbosity (assoc :verbosity verbosity)))))
            dflt  (get (plan nil) "diff-preview")
            none  (plan "summary")]
        (is (= 1 (get dflt "forms")))
        (is (false? (get dflt "truncated?")))
        (is (clojure.string/includes? (get dflt "diff") "-(defn foo [] (io!) 1)"))
        (is (clojure.string/includes? (get dflt "diff") "+(defn foo [x] x)"))
        (is (= "ok" (get none "action_plan")))
        (is (nil? (get none "diff-preview")) "summary carries counts only")))))

(deftest plan-incomplete-still-echoes-current-source
  (testing "needs-source: the current body is echoed so :proposed can be written"
    (with-redefs [rc/resolve-ctx
                  (fn [_] {:source      {"a.b/foo" "(defn foo [] (io!) 1)"}
                           :file-of     {"a.b/foo" "a/b.clj"}
                           :ctx/missing #{:proposed}})]
      (let [out (parsed (h/handle-action-plan
                         {:verb "make-pure" :qn "a.b/foo" :scope "test"}))
            src (get out "source")]
        (is (= "incomplete" (get out "action_plan")))
        (is (= "a.b/foo" (get src "qn")))
        (is (= "(defn foo [] (io!) 1)" (get src "current"))
            "the agent gets the current body even when the plan can't compile")
        (is (nil? (get src "proposed")) "no proposed was supplied")
        (is (re-find #"supply :proposed" (get out "hint")))))))

(deftest move-plan-returns-target-requires-and-full-patch-preview
  (with-redefs [rc/resolve-ctx
                (fn [_] {:source      {"a.b/foo" "(defn foo [] :ok)"}
                         :proposed    {"a.b/foo" "(defn foo [] :ok)"}
                         :file-of     {"a.b/foo" "a/b.clj"}
                         :move/to-ns  "a.dest"
                         :requires    {"a.b/foo" #{"clojure.string"}}
                         :effect-set  {"a.b/foo" #{:io}}
                         :move/target {:status :existing
                                       :file "a/dest.clj"
                                       :ns "a.dest"}
                         :move/requirements {:status :resolved
                                             :all #{"clojure.string"}
                                             :source-specs [{:ns "clojure.string"}]
                                             :target-specs []
                                             :present-specs []
                                             :add-specs [{:ns "clojure.string"}]
                                             :conflicts []
                                             :missing-source-nses #{}}
                         :ctx/missing #{}})]
    (let [out     (parsed (h/handle-action-plan
                           {:verb "move-form"
                            :qn "a.b/foo"
                            :target-file "a/dest.clj"
                            :scope "test"}))
          target  (get out "target")
          preview (get out "patch-preview")]
      (is (= "ok" (get out "action_plan")))
      (is (= "a.dest" (get target "target-ns")))
      (is (= ["clojure.string"] (get target "requires")))
      (is (= ["io"] (get target "effects")))
      (is (= "existing" (get-in out ["move" "target" "status"])))
      (is (= "(defn foo [] :ok)" (get-in out ["move" "proposed" "body"])))
      (is (<= 2 (get-in preview ["summary" "ops"])))
      (is (every? (set (map #(get % "op") (get preview "operations")))
                  ["delete-form" "insert-form" "add-require"]))
      (is (= "(defn foo [] :ok)"
             (some #(when (= "insert-form" (get % "op")) (get % "body"))
                   (get preview "operations")))))))

(deftest plan-unknown-verb-and-missing-qn-are-rejected
  (testing "guard rails are unchanged by the F1 echo"
    (is (re-find #"unknown verb"
                 (get (parsed (h/handle-action-plan {:verb "frobnicate" :qn "a/b"}))
                      "error")))
    (is (re-find #"qn .*required"
                 (get (parsed (h/handle-action-plan {:verb "make-pure"}))
                      "error")))))

(deftest pipeline-action-verbs-compile-from-proposed-body
  (let [verbs [{:verb "let-ok->fsm-pipeline"}
               {:verb "extract-stage" :stage-name "read-subtitle-source"}
               {:verb "split-rebound-symbol" :symbol "job" :helper-name "complete-job"}
               {:verb "infer-coeffects-map"}
               {:verb "pipeline-stage-vector" :stage-prefix "captioning.subtitle"}
               {:verb "refactor-pipeline-red-green"}]]
    (with-redefs [rc/resolve-ctx
                  (fn [{:keys [qn proposed]}]
                    {:source      {qn "(defn flow [] :old)"}
                     :file-of     {qn "a/b.clj"}
                     :proposed    (cond-> {}
                                    proposed (assoc qn proposed))
                     :ctx/missing #{}})]
      (doseq [params verbs]
        (let [out (parsed (h/handle-action-plan
                           (assoc params
                                  :qn "a.b/flow"
                                  :proposed "(defn flow [] :new)"
                                  :scope "test")))]
          (is (= "ok" (get out "action_plan")) (:verb params))
          (is (= 1 (get out "op-count")) (:verb params)))))))

(deftest extract-stage-cut-point-path
  (let [root (z/of-string "(defn flow [x] ; trivia\n (let [a (inc x), b 0] (if a (+ a x) b)))")]
    (is (= '(+ a x) (some-> (derive/cut-point-loc root [3 2 2]) z/sexpr)))
    (doseq [path [[3 2 99] [3 0 0] [] [-1]]]
      (is (nil? (derive/cut-point-loc root path)) (pr-str path)))))

(deftest cut-point-loc-matches-its-contract-on-plain-and-tracked-zippers
  (let [source "(defn flow [x] ; trivia\n (let [a (inc x), b 0] (if a (+ a x) b)))"
        out (last (m/children (get-in (m/function-schemas)
                                      ['hive-carto.artisan.action-algebra.derive 'cut-point-loc :schema])))]
    (doseq [root [(z/of-string source) (z/of-string source {:track-position? true})]
            path [[3 2 2] [3 2 99] [] nil]]
      (let [loc (derive/cut-point-loc root path)]
        (is (m/validate out loc) (pr-str path))
        (when (= [3 2 2] path)
          (is (= '(+ a x) (z/sexpr loc))))))))
(deftest extract-stage-bodies-refuses-unsafe-cuts
  (doseq [[source path stage-name reason message]
          [["(defn flow [x] (loop [y x] (if (pos? y) (recur (dec y)) y)))"
            [3 2] nil :recur-cut-point #"contains recur"]
           ["(defn flow [x] (inc x))" [3 7] nil :invalid-cut-point #"does not resolve"]
           ["(defn flow [x] (inc x))" [3] "a.b/stage" :invalid-stage-name #"unqualified"]
           ["(defn flow [x] (reify Runnable (run [_] (inc x))))"
            [3 2] nil :unsupported-cut-point #"expression position"]
           ["(defn flow [x] (proxy [Object] [] (toString [] (str x))))"
            [3 3] nil :unsupported-cut-point #"expression position"]
           ["(defn flow [x] (extend-type String P (m [s] (inc x))))"
            [3 3] nil :unsupported-cut-point #"expression position"]
           ["(defn flow [x] (letfn [(g [y] (inc y))] (g x)))"
            [3 1 0] nil :unsupported-cut-point #"expression position"]
           ["(defn flow [x] (reify P (m [_ y] (+ x y))))"
            [3 2 2] nil :unsupported-cut-point #"expression position"]
           ["(defn flow [x] (proxy [Object] [] (toString [] (str x))))"
            [3 3 2] nil :unsupported-cut-point #"expression position"]
           ["(defn flow [x] (clojure.core/reify Runnable (run [_] (inc x))))"
            [3 2] nil :unsupported-cut-point #"expression position"]]]
    (let [res (derive/extract-stage-bodies {:source source :cut-point path :stage-name stage-name})]
      (is (= reason (:error res)) source)
      (is (re-find message (or (:message res) "")) source)
      (is (nil? (:ok res))))))

(deftest extract-stage-bodies-accepts-a-letfn-body
  (let [res (derive/extract-stage-bodies {:source "(defn flow [x] (letfn [(g [y] (inc y))] (g x)))"
                                          :cut-point [3 1 0 2]})]
    (is (= '(defn- inc-stage [y] (inc y))
           (some-> res :ok :helper-body z/of-string z/sexpr))
        (pr-str res))))

(deftest extract-stage-refusals-match-the-stage-result-error-shape
  (let [error-shape [:map {:closed true} [:error :keyword] [:message :string]]]
    (doseq [[source path] [["(defn flow [x] (reify Runnable (run [_] (inc x))))" [3 2]]
                           ["(defn flow [x] (reify P (m [_ y] (+ x y))))" [3 2 2]]
                           ["(defn flow [x] (proxy [Object] [] (toString [] (str x))))" [3 3 2]]
                           ["(defn flow [x] (clojure.core/reify Runnable (run [_] (inc x))))" [3 2]]
                           ["(defn flow [x] (letfn [(g [y] (inc y))] (g x)))" [3 1 0]]
                           ["(defn flow [x] (inc x))" [3 7]]]]
      (let [res (derive/extract-stage-bodies {:source source :cut-point path})]
        (is (m/validate error-shape res) (pr-str [path res]))
        (is (m/validate @#'derive/StageResult res) (pr-str [path res]))))))

(deftest extract-stage-bodies-captures-only-free-locals
  (let [source "(defn flow [unused {:keys [x]}] (let [a (inc x)] (if (pos? a) (max a x) 0)))"
        res (derive/extract-stage-bodies {:source source :cut-point [3 2]})
        {:keys [stage-name helper-body proposed]} (:ok res)]
    (is (= "pos-branch" stage-name) (pr-str res))
    (is (= '(defn- pos-branch [a x] (if (pos? a) (max a x) 0))
           (some-> helper-body z/of-string z/sexpr)))
    (is (= '(defn flow [unused {:keys [x]}] (let [a (inc x)] (pos-branch a x)))
           (some-> proposed z/of-string z/sexpr)))))

(deftest extract-stage-lowers-to-law-ok-plan
  (let [qn "a.b/flow"
        file "a/b.clj"
        source "(defn flow [x] (let [a (inc x)] (if (pos? a) a x)))"
        result (#'h/lower-stage {:source {qn source} :file-of {qn file}
                                :ctx/missing #{:proposed :related-memories}}
                               qn {:cut-point [3 2] :stage-name "check-flow"})
        {:keys [ctx stage-name]} (:ok result)
        action {:adt/type :Action :adt/variant :action/extract-stage :qn qn :stage-name stage-name}
        verdict (:ok (aac/plan action ctx))
        ops (some-> verdict :patch patch/flatten-patch)
        insert (some #(when (= :patch/insert-form (:adt/variant %)) %) ops)
        replace-op (some #(when (= :patch/replace-form (:adt/variant %)) %) ops)]
    (is (= "check-flow" stage-name) (pr-str result))
    (is (true? (get-in verdict [:law :ok?])))
    (is (= 2 (count ops)))
    (is (= qn (:before insert)))
    (is (= file (:file insert)))
    (is (= (get-in ctx [:proposed qn]) (:new-body replace-op)))
    (is (= #{:related-memories} (:ctx/missing ctx)))))


(deftest pipeline-action-verbs-report-generator-hint-without-proposed-body
  (with-redefs [rc/resolve-ctx
                (fn [{:keys [qn]}]
                  {:source      {qn "(defn flow [] :old)"}
                   :file-of     {qn "a/b.clj"}
                   :ctx/missing #{:proposed}})]
    (let [out (parsed (h/handle-action-plan
                       {:verb "let-ok->fsm-pipeline"
                        :qn "a.b/flow"
                        :scope "test"}))]
      (is (= "incomplete" (get out "action_plan")))
      (is (= "generated-patch" (get-in out ["patch-status" "need"])))
      (is (re-find #"let-ok->fsm-pipeline" (get out "hint"))))))

(deftest pipeline-action-verbs-include-generated-artifacts
  (with-redefs [rc/resolve-ctx
                (fn [{:keys [qn]}]
                  {:source {qn "(defn flow [] (r/let-ok [text (p.src/read-text reader source) parsed (p.sub/parse parser text format)] parsed))"}
                   :file-of {qn "a/b.clj"}
                   :ctx/missing #{:proposed}})]
    (let [cofx (parsed (h/handle-action-plan
                        {:verb "infer-coeffects-map"
                         :qn "a.b/flow"
                         :scope "test"}))
          stages (parsed (h/handle-action-plan
                          {:verb "pipeline-stage-vector"
                           :qn "a.b/flow"
                           :stage-prefix "captioning.subtitle"
                           :stages [{:id :read :fn "read-subtitle-source"}
                                    {:id :parse :fn "parse-subtitle-source"}]
                           :scope "test"}))]
      (is (= "{:reader reader\n :parser parser}"
             (get-in cofx ["generated" "coeffects-map"])))
      (is (= "[(->JobStage :captioning.subtitle/read read-subtitle-source)\n (->JobStage :captioning.subtitle/parse parse-subtitle-source)]"
             (get-in stages ["generated" "stage-vector"]))))))
