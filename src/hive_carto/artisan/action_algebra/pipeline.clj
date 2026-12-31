;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.pipeline
  "Pure helpers for pipeline refactor action proposals.

   This namespace deliberately returns data, not patches. Action lowering can
   use these helpers to detect rebound symbols, infer coeffects, build stage
   descriptors, and gate return-shape drift before committing concrete Carto
   patches."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [malli.core :as m]))

(def ignored-rebound-symbols
  "Binding names that are intentionally repeatable guard slots."
  '#{_})

(defn binding-pairs
  "Return ordered [sym expr] pairs from a Clojure binding vector.
   Non-symbol bind targets are skipped; odd trailing forms are ignored."
  [binding-vector]
  (if (vector? binding-vector)
    (->> (partition 2 binding-vector)
         (filter (comp symbol? first))
         (mapv vec))
    []))

(defn rebound-symbols
  "Ordered symbols bound more than once in `binding-vector`, excluding `_`."
  [binding-vector]
  (let [symbols (map first (binding-pairs binding-vector))
        counts  (frequencies symbols)]
    (->> symbols
         distinct
         (remove ignored-rebound-symbols)
         (filter #(< 1 (get counts % 0)))
         vec)))

(defn- protocol-call?
  [x]
  (and (seq? x)
       (qualified-symbol? (first x))
       (str/starts-with? (namespace (first x)) "p.")
       (symbol? (second x))))

(defn infer-coeffects-map
  "Infer {:coeffect-key receiver-symbol} from aliased protocol calls in `form`.

   Example: `(p.sub/parse parser text format)` yields `{:parser 'parser}`.
   Duplicate receivers collapse to one key."
  [form]
  (let [calls (atom [])]
    (walk/postwalk (fn [x]
                     (when (protocol-call? x)
                       (let [receiver (second x)]
                         (swap! calls conj [(keyword receiver) receiver])))
                     x)
                   form)
    (into (array-map) @calls)))

(defn coeffects-map-source
  "Render inferred coeffects as a Clojure map literal string."
  [form]
  (let [pairs (distinct (seq (infer-coeffects-map form)))]
    (str "{"
         (str/join "\n " (map (fn [[k v]] (str (pr-str k) " " v)) pairs))
         "}")))

(defn- namespaced-stage-id
  [stage-prefix stage-id]
  (if (qualified-keyword? stage-id)
    stage-id
    (keyword stage-prefix (name stage-id))))

(defn pipeline-stage-vector
  "Build ordered stage descriptors and reject duplicate stage ids.

   `stages` is an ordered seq of {:id <kw|sym|string> :fn <sym>} maps.
   Returns a vector of {:stage-id <qualified-kw> :fn <sym>} maps."
  [stage-prefix stages]
  (let [stage-ids (mapv #(namespaced-stage-id stage-prefix (:id %)) stages)
        duplicates (->> stage-ids
                        frequencies
                        (keep (fn [[stage-id n]] (when (< 1 n) stage-id)))
                        set)]
    (when (seq duplicates)
      (throw (ex-info "Duplicate stage ids" {:duplicates duplicates})))
    (mapv (fn [stage stage-id]
            {:stage-id stage-id
             :fn       (:fn stage)})
          stages
          stage-ids)))

(defn pipeline-stage-vector-source
  "Render ordered stage descriptors as a JobStage vector literal string."
  ([stage-prefix stages]
   (pipeline-stage-vector-source stage-prefix stages '->JobStage))
  ([stage-prefix stages constructor]
   (let [stage-vector (pipeline-stage-vector stage-prefix stages)]
     (str "["
          (str/join "\n " (map (fn [{:keys [stage-id fn]}]
                                  (str "(" constructor " " (pr-str stage-id) " " fn ")"))
                                stage-vector))
          "]"))))

(defn preserve-return-shape
  "Compare public return key sets and report leaked keys in the after shape."
  [before-keys after-keys]
  (let [before (set before-keys)
        after  (set after-keys)
        leaked (set/difference after before)]
    {:ok?    (empty? leaked)
     :before before
     :after  after
     :leaked leaked}))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Bindings
  "A binding vector, or anything else (which binds nothing). Generates real
   let-style vectors with repeated symbols so rebinding is reached."
  [:any {:gen/elements [['a 1 'b 2 'a 3] ['_ 1 '_ 2 'x 3] ['x 1 'x 2 'y 3 'y 4]
                        [{:keys ['k]} 'm 'z 1] ['odd] [] nil '(not a vector)]}])

(def ^:private Form
  "Any form read as data, with aliased protocol calls among the samples."
  [:any {:gen/elements ['(p.sub/parse parser text format)
                        '(do (store/save! db x) (store/load db y) (q/run db z))
                        '(inc x) 7 nil]}])

(def ^:private StageId
  [:or :keyword :symbol :string])

(def ^:private Stages
  "Ordered stage descriptors. Ids are drawn from a small pool so duplicates
   (which throw) stay rare but distinct ids still vary."
  [:sequential [:map [:id [:and {:gen/elements [:a :b :c 'd "e"]} StageId]] [:fn :symbol]]])

(m/=> binding-pairs [:=> [:cat Bindings] [:vector [:tuple :any :any]]])
(m/=> rebound-symbols [:=> [:cat Bindings] [:vector :symbol]])
(m/=> infer-coeffects-map [:=> [:cat Form] [:map-of :keyword :symbol]])
(m/=> coeffects-map-source [:=> [:cat Form] :string])
(m/=> pipeline-stage-vector [:=> [:cat [:or :string :keyword :symbol] Stages]
                             [:vector [:map [:stage-id :qualified-keyword] [:fn :symbol]]]])
(m/=> pipeline-stage-vector-source
      [:function
       [:=> [:cat [:or :string :keyword :symbol] Stages] :string]
       [:=> [:cat [:or :string :keyword :symbol] Stages :any] :string]])
(m/=> preserve-return-shape [:=> [:cat [:maybe [:or [:sequential :any] [:set :any]]]
                                    [:maybe [:or [:sequential :any] [:set :any]]]]
                             [:map [:ok? :boolean] [:before set?] [:after set?] [:leaked set?]]])