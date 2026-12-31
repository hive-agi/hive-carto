(ns hive-carto.artisan.carto.recipes.tidy-empty-require-trifecta-test
  "Trifecta for tidy's empty-clause handling ([CARTO-TIDY-EMPTY-REQUIRE],
   an earlier bug report).

   Measured defect: tidy removed a file's single unused require and wrote the
   ns form back as `(:require )`. clj-kondo lints that clean, but clojure.core/ns
   rejects it at load (`((:require)) - failed: Extra input`). A clause whose
   every libspec is pruned must be dropped, not emitted empty."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-carto.artisan.carto.recipes.tidy :as tidy]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn- unused-ns [ns] {:type :unused-namespace :ns (symbol ns)})

(def ^:private one-require
  "(ns acme.tool-intents\n  \"doc\"\n  (:require [taoensso.timbre :as log]))\n\n(def x 1)\n")

(def ^:private two-requires
  "(ns acme.b\n  (:require [clojure.string :as str]\n            [clojure.set :as set]))\n\n(defn f [x] (str/join x))\n")

(def ^:private two-clauses
  "(ns acme.c\n  (:require [clojure.walk :as walk])\n  (:require [clojure.string :as str]))\n")

(defn- empty-require-text?
  "True when `src` carries a `(:require)` clause, whitespace ignored."
  [src]
  (str/includes? (str/replace src #"\s" "") "(:require)"))

(defn- loadable-ns-form?
  "True when the first form of `src` is an ns form with no empty clause."
  [src]
  (let [form (edn/read-string src)]
    (and (seq? form)
         (= 'ns (first form))
         (not-any? #(and (seq? %) (= 1 (count %))) form))))

(defn tidy-subject
  "Subject: run tidy and report what a loader would see."
  [content findings]
  (let [{:keys [new-content changed? removed-requires]}
        (tidy/tidy-ns-source content findings [])]
    {:changed?         changed?
     :removed-requires (vec (sort removed-requires))
     :empty-require?   (empty-require-text? new-content)
     :loadable?        (loadable-ns-form? new-content)
     :new-content      new-content}))

(def ^:private gen-args
  (gen/let [src   (gen/elements [one-require two-requires two-clauses])
            drops (gen/vector (gen/elements ["taoensso.timbre" "clojure.string"
                                             "clojure.set" "clojure.walk"])
                              0 4)]
    [src (mapv unused-ns (distinct drops))]))

(deftrifecta tidy-drops-emptied-require-clause
  hive-carto.artisan.carto.recipes.tidy-empty-require-trifecta-test/tidy-subject
  {:golden-path "test/golden/carto/tidy-empty-require.edn"
   :apply?      true
   :cases
   {:only-require-unused   [one-require [(unused-ns "taoensso.timbre")]]
    :one-of-two-unused     [two-requires [(unused-ns "clojure.set")]]
    :both-unused           [two-requires [(unused-ns "clojure.set")
                                          (unused-ns "clojure.string")]]
    :first-clause-emptied  [two-clauses [(unused-ns "clojure.walk")]]
    :nothing-unused        [one-require []]}
   :gen       gen-args
   :pred      (fn [{:keys [empty-require? loadable?]}]
                (and (not empty-require?) loadable?))
   :num-tests 100
   :mutations
   [;; The pre-fix behaviour: write the pruned clause back even when empty.
    ["emit-empty-clause"
     (fn [content _findings]
       (let [out (str/replace content "[taoensso.timbre :as log]" "")]
         {:changed?         true
          :removed-requires ["taoensso.timbre"]
          :empty-require?   (empty-require-text? out)
          :loadable?        false
          :new-content      out}))]
    ;; Over-correction: report nothing removed and leave the source untouched.
    ["never-prune"
     (fn [content _findings]
       {:changed?         false
        :removed-requires []
        :empty-require?   false
        :loadable?        true
        :new-content      content})]]})

(deftest only-unused-require-leaves-a-loadable-ns
  (let [{:keys [new-content changed? removed-requires]}
        (tidy/tidy-ns-source one-require [(unused-ns "taoensso.timbre")] [])]
    (is changed?)
    (is (= ["taoensso.timbre"] removed-requires))
    (is (not (str/includes? new-content ":require")))
    (is (str/includes? new-content "\"doc\""))
    (is (loadable-ns-form? new-content))))

(deftest a-surviving-require-keeps-its-clause
  (let [{:keys [new-content]}
        (tidy/tidy-ns-source two-requires [(unused-ns "clojure.set")] [])]
    (is (str/includes? new-content "[clojure.string :as str]"))
    (is (not (str/includes? new-content "clojure.set")))
    (is (loadable-ns-form? new-content))))
