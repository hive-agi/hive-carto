;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.rebinding
  "Plan the split-rebound-symbol rewrite of a defn: find the direct-body `let`
   that re-binds one symbol through a chain of calls, and lower it to a
   thread-first form as an action_plan request."
  (:require [hive-carto.artisan.action-algebra.defn-form :as defn-form]
            [hive-carto.artisan.action-algebra.request :as request]
            [hive-carto.artisan.action-algebra.select :refer [sole]]
            [hive-carto.artisan.action-algebra.zip :refer [children parse safe-sexpr]]
            [hive-carto.carto-editing.lsp-transforms :as lt]
            [hive-dsl.result :as r]
            [rewrite-clj.node :as n]
            [rewrite-clj.zip :as z]))

(def ^:private non-call-step-heads
  '#{-> ->> some-> some->> as-> cond-> cond->> let letfn loop fn
     when when-not when-let when-some when-first if-let if-some
     and or cond condp case for doseq dotimes binding with-open with-redefs
     comment assert delay future lazy-seq lazy-cat locking dosync doto
     with-in-str with-out-str time})

(defn- direct-trivia? [loc]
  (some #(#{:comment :uneval} (n/tag %)) (n/children (z/node loc))))

(defn- mentions-symbol? [sym loc]
  (some #(and (= :token (n/tag %)) (= sym (n/sexpr %)))
        (tree-seq n/inner? n/children (z/node loc))))

(defn- thread-step? [sym loc]
  (when (and (= :list (z/tag loc)) (not (direct-trivia? loc)))
    (let [[op input & more] (children loc)
          head (some-> op safe-sexpr)]
      (and (or (keyword? head)
               (and (= :token (z/tag op))
                    (symbol? head)
                    (not= sym head)
                    (let [plain (symbol (name head))]
                      (not (or (special-symbol? plain) (non-call-step-heads plain))))))
           (= :token (z/tag input))
           (= sym (safe-sexpr input))
           (not-any? #(mentions-symbol? sym %) more)))))

(defn- rebinding-chain
  "Return the symbol, seed and step locs of a supported let, or nil."
  [loc]
  (when (= :list (z/tag loc))
    (let [[op bindings body & extra] (children loc)]
      (when (and (#{'let 'clojure.core/let} (some-> op safe-sexpr))
                 (= :vector (z/tag bindings))
                 (= :token (z/tag body))
                 (empty? extra)
                 (not (or (direct-trivia? loc) (direct-trivia? bindings))))
        (let [items (vec (children bindings))
              sym   (safe-sexpr body)
              names (take-nth 2 items)
              [seed & steps] (take-nth 2 (rest items))]
          (when (and (simple-symbol? sym) (not= '& sym) (not (special-symbol? sym))
                     (even? (count items)) (seq steps)
                     (every? #(and (= :token (z/tag %)) (= sym (safe-sexpr %))) names)
                     (every? #(thread-step? sym %) steps))
            {:symbol sym :seed seed :steps steps}))))))

(defn- thread-chain
  "Lower the step spine over a sentinel, then replace its base with the seed."
  [{:keys [seed steps]} col]
  (let [nested (reduce (fn [input step]
                         (-> step z/down z/right (z/replace input) z/up z/node))
                       (n/token-node nil) steps)
        core-thread 'clojure.core/->
        thread (some-> nested (vary-meta assoc :col (+ col (- (count (str core-thread)) 2)))
                       z/of-node lt/thread-first-all first :loc)
        [op input] (children thread)]
    (when (and (= '-> (some-> op safe-sexpr))
               (= :token (z/tag input))
               (= "nil" (z/string input)))
      (-> op
          (z/replace (n/token-node core-thread))
          z/right (z/replace (z/node seed)) z/up z/node))))

(defn- thread-let [loc]
  (when-let [{:keys [symbol] :as chain} (rebinding-chain loc)]
    (when-let [node (thread-chain chain (:col (meta (z/node loc)) 1))]
      {:symbol symbol :node node :rebindings (count (:steps chain))})))

(defn- proposal-payload [qn proposed]
  {:proposed proposed
   :allowed-new-edges [{:from qn :to "clojure.core/->"}]})

(defn generate-rebinding
  "Result of the thread-first rewrite of a let form (data or source) for the
   qualified name string `qn`: {:proposed :allowed-new-edges}. Accepts one
   plain symbol initialized once, rebound by calls taking it only as first
   argument, and returned as the sole body form. Assumes step heads are
   ordinary calls; does not resolve macros. Refuses direct comments or reader
   discards on the let, bindings or calls. Errors: `:complexity/invalid-qn`,
   `:source/unreadable`, `:complexity/not-a-threadable-let`."
  [qn let-form]
  (if-not (and (string? qn) (qualified-symbol? (symbol qn)))
    (r/err :complexity/invalid-qn {:qn qn})
    (r/let-ok [loc (if (string? let-form)
                     (parse let-form)
                     (r/try-effect* :source/unreadable (z/of-node (n/coerce let-form))))]
      (if-let [{:keys [node]} (when-not (z/right loc) (thread-let loc))]
        (r/ok (proposal-payload qn (n/string node)))
        (r/err :complexity/not-a-threadable-let {})))))

(defn threadable-lets
  "Promote: every direct-body `let` of defn `root`, across arities, that
   `thread-let` can lower to a thread-first chain, as value maps
   {:loc :node :symbol :rebindings}. Lazy and in source order."
  [root]
  (for [{:keys [body]} (defn-form/arities root)
        {:keys [loc]} body
        :let [threaded (thread-let loc)]
        :when threaded]
    (assoc threaded :loc loc)))

(defn- matching-let
  "Pipeline: the only threadable let of `root` that rebinds `rebindings` times,
   as a Result. Error `:complexity/no-unique-threadable-let` when there is none
   or more than one."
  [root rebindings]
  (if-let [target (sole (filter #(= rebindings (:rebindings %))
                                (threadable-lets root)))]
    (r/ok target)
    (r/err :complexity/no-unique-threadable-let {:rebindings rebindings})))

(defn- thread-the-chain-request
  "Boundary: the split-rebound-symbol request that swaps `target`'s let for its
   threaded form in the defn `target` was found in."
  [qn scope {:keys [loc node symbol]}]
  (request/action-plan-request
   "split-rebound-symbol" qn scope
   (assoc (proposal-payload qn (z/root-string (z/replace loc node)))
          :symbol (name symbol))))

(defn rebinding-action-plan
  "Result of the action_plan request for the single threadable direct-body let
   of the defn `source` whose rebinding count is `rebindings`. Errors:
   `:complexity/no-rebinding`, the `defn-form/defn-root` errors,
   `:complexity/no-unique-threadable-let`."
  [qn scope source rebindings]
  (if (pos? rebindings)
    (r/let-ok [root   (defn-form/defn-root source)
               target (matching-let root rebindings)]
      (r/ok (thread-the-chain-request qn scope target)))
    (r/err :complexity/no-rebinding {:rebindings rebindings})))
