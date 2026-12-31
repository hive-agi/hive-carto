;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.dependency-semantics-contract-test
  "Contract-driven facets for `scan.dependency-semantics`, read back from its
   own `m/=>` contracts through `contract-io`.

   `KondoConfig` and `MacroSource` carry `:gen/elements` pools that mix
   qualified and bare heads, and macro-bearing, macro-free, ns-less and
   prose-only sources, so the projections below reach their keep and drop
   branches. `dependency-semantics-test` keeps the jar, disk-slot and
   classpath cases."
  (:require [clojure.test :refer [deftest is]]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :as hst]
            [hive-carto.cartography.scan.dependency-semantics :as ds]
            [hive-carto.test-support.contract-io :as cio]))

(defn- tag-value [prefix tags]
  (some #(when (.startsWith ^String % prefix) (subs % (count prefix))) tags))

;; THEOREM: config->entries keys every QUALIFIED head of the four semantic
;; paths by its qn, tags it with that qn, and drops bare heads.
(hst/deftrifecta-from-schema config-entries-key-qualified-heads
  ds/config->entries
  {:in  (cio/in #'ds/config->entries)
   :out (cio/out #'ds/config->entries)
   :rel (fn [[_file config] out]
          (let [heads (mapcat (fn [p] (keys (get-in config p)))
                              [[:lint-as] [:hooks :analyze-call] [:hooks :macroexpand] [:config-in-call]])
                qualified (set (keep (fn [h] (let [s (symbol (str h))] (when (namespace s) (str s)))) heads))]
            (and (= qualified (set (keys out)))
                 (every? (fn [[qn e]] (= qn (tag-value "qn:" (:tags e)))) out))))
   :golden-path "test/golden/carto/dependency-semantics-config-entries.edn"
   :n-cases 6
   :num-tests 200})

;; THEOREM: source->macro-entries answers only defmacro forms of an ns-bearing
;; source, each keyed ns/name and tagged with its visibility.
(hst/deftrifecta-from-schema macro-entries-are-the-ns-macros
  ds/source->macro-entries
  {:in  (cio/in #'ds/source->macro-entries)
   :out (cio/out #'ds/source->macro-entries)
   :rel (fn [[source _prov] out]
          (and (or (empty? out) (ds/may-define-macro? source))
               (every? (fn [[qn e]]
                         (and (= qn (tag-value "qn:" (:tags e)))
                              (= "defmacro" (tag-value "form:" (:tags e)))
                              (.startsWith ^String qn "d.m/")))
                       out)))
   :golden-path "test/golden/carto/dependency-semantics-macro-entries.edn"
   :n-cases 6
   :num-tests 100})

;; THEOREM: slots-to-prune names exactly the excess oldest slots, so at most
;; max-files remain, and never a slot newer than one it keeps.
(hst/deftrifecta-from-schema prune-drops-the-oldest-excess
  ds/slots-to-prune
  {:in  [:cat [:vector {:gen/max 6} [:tuple [:string {:gen/elements ["a" "b" "c" "d"]}]
                                           [:int {:min 0 :max 5}]]]
         [:int {:min 0 :max 4}]]
   :out (cio/out #'ds/slots-to-prune)
   :rel (fn [[slots max-files] out]
          (let [excess (max 0 (- (count slots) max-files))
                ordered (sort-by (juxt second first) slots)]
            (= out (set (map first (take excess ordered))))))
   :golden-path "test/golden/carto/dependency-semantics-prune.edn"
   :n-cases 6
   :num-tests 300})

;; THEOREM: a classpath slot is stored only for a string stamp and a
;; non-empty sequential classpath, and then holds it as a vector.
(hst/deftrifecta-from-schema classpath-slot-caches-only-real-answers
  ds/classpath-slot
  {:in  [:cat [:maybe [:string {:gen/elements ["abc" "def"]}]]
         [:or [:= []] [:vector {:gen/max 3} [:string {:gen/elements ["/a.jar" "src"]}]] :nil]]
   :out (cio/out #'ds/classpath-slot)
   :rel (fn [[stamp cp] out]
          (if (and (string? stamp) (seq cp))
            (= out {:stamp stamp :entries (vec cp)})
            (nil? out)))
   :num-tests 200})

;; THEOREM: may-define-macro? never answers true for text without the token.
(hst/deftrifecta-from-schema macro-prefilter-needs-the-token
  ds/may-define-macro?
  {:in  [:cat [:or (cio/in #'ds/source->macro-entries) :nil :int]]
   :out (cio/out #'ds/may-define-macro?)
   :rel (fn [[s] out]
          (if (and (string? s) (.contains ^String s "defmacro")) true (false? out)))
   :num-tests 200})

(deftest macro-prefilter-reads-a-call-head-not-prose
  (is (true? (ds/may-define-macro? "(defmacro m [] 1)")))
  (is (true? (ds/may-define-macro? "( core/defmacro m [] 1)")))
  (is (false? (ds/may-define-macro? ";; use defmacro\n(def x 1)")))
  (is (false? (ds/may-define-macro? "(defmacro-x m [] 1)")))
  (is (false? (ds/may-define-macro? :defmacro))))

(deftest fresh-entries-needs-a-map-slot-with-the-same-stamp
  (is (= {:a 1} (ds/fresh-entries {:stamp [1 2] :entries {:a 1}} [1 2])))
  (is (= {} (ds/fresh-entries {:stamp [1 2] :entries {}} [1 2])) "an empty answer is an answer")
  (is (nil? (ds/fresh-entries {:stamp [1 3] :entries {:a 1}} [1 2])))
  (is (nil? (ds/fresh-entries nil [1 2]))))

(deftest run-bounded-keeps-order-and-marks-failures
  (let [deadline (+ (System/nanoTime) (* 5000 1000000))]
    (is (= [] (ds/run-bounded 2 deadline inc [])))
    (is (= [2 3 4] (ds/run-bounded 2 deadline inc [1 2 3])))
    (is (= [1 ::ds/failed] (ds/run-bounded 2 deadline #(if (= % :x) (throw (ex-info "x" {})) %) [1 :x])))))

(deftest jar-slot-key-is-a-sha256-hex
  (let [k (ds/jar-slot-key (java.io.File. "/tmp/carto-no-such.jar"))]
    (is (re-matches #"[0-9a-f]{64}" k))
    (is (= k (ds/jar-slot-key (java.io.File. "/tmp/carto-no-such.jar"))))
    (is (not= k (ds/jar-slot-key (java.io.File. "/tmp/carto-other.jar"))))))

(deftest project-readers-degrade-on-a-missing-project
  (is (= [] (ds/config-files "/tmp/carto-no-such-project")))
  (is (= {} (ds/project->entries "/tmp/carto-no-such-project")))
  (is (nil? (ds/read-config "/tmp/carto-no-such-project/config.edn")))
  (is (nil? (ds/deps-stamp "/tmp/carto-no-such-project")))
  (is (= [] (ds/resolve-classpath "/tmp/carto-no-such-project")))
  (is (nil? (ds/read-disk-slot nil (java.io.File. "/tmp/x.jar")))))

(deftest-contract-coverage every-dependency-semantics-fn-is-contracted
  {:paths  ["src/hive_carto/cartography/scan/dependency_semantics.clj"]
   :exempt {}})
