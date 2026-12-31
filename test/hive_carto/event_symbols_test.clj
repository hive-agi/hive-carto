(ns hive-carto.event-symbols-test
  "Every event symbol this repo soft-resolves must actually exist.

   Soft resolution buys independence from the host and costs the compile-time
   check. A symbol that was renamed, moved, or never existed does not fail: it
   resolves to nil, the surrounding `when-let` / `if-let` binds nil, and the
   emit silently does nothing. Forever, and with no log line.

   Measured 2026-09-02: `'hive-mcp.events.core/dispatch-async` has NEVER been
   defined. hive-carto named it in two places,
   `carto-editing.preview/emit-bench!` and
   `cartography.scan.adapters/resolve-store`, so the A/B benchmark event and
   the :carto/hash-updated sink emitted nothing at all, for as long as that
   stood. Nothing failed. Nothing warned.

   This suite runs WITH the host on the classpath, so every event symbol named
   in src must resolve. That restores the check the soft resolve gave away."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private event-ns-re
  "Namespaces whose vars this repo reaches by quoted symbol."
  #"^(hive-mcp\.events\.|hive\.events)")

(defn- clj-sources []
  (->> (file-seq (io/file "src"))
       (filter #(.isFile ^java.io.File %))
       (filter #(re-find #"\.cljc?$" (.getName ^java.io.File %)))))

(defn- forms [^java.io.File file]
  (try
    (with-open [r (java.io.PushbackReader. (io/reader file))]
      (let [eof (Object.)]
        (doall (take-while #(not= eof %)
                           (repeatedly #(read {:read-cond :allow :eof eof} r))))))
    (catch Exception _ nil)))

(defn- event-symbols
  "Qualified event symbols named anywhere in `file`, as a set."
  [^java.io.File file]
  (->> (forms file)
       (mapcat #(tree-seq coll? seq %))
       (filter symbol?)
       (filter namespace)
       (filter #(re-find event-ns-re (namespace %)))
       set))

(defn- all-event-symbols []
  (into {} (keep (fn [f]
                   (when-let [syms (seq (event-symbols f))]
                     [(.getPath ^java.io.File f) (vec (sort syms))]))
                 (clj-sources))))

(defn- resolves? [sym]
  (try (some? (requiring-resolve sym)) (catch Throwable _ false)))

(deftest event-symbols-were-found-test
  (let [found (all-event-symbols)]
    (is (seq found)
        "no event symbols were read, so an empty unresolvable set would mean nothing")
    (testing "the sweep reaches the known emit paths"
      (is (contains? found "src/hive_carto/cartography/scan/adapters.clj")))))

(deftest every-named-event-symbol-resolves-test
  (let [unresolvable (into {}
                           (keep (fn [[file syms]]
                                   (when-let [bad (seq (remove resolves? syms))]
                                     [file (vec bad)])))
                           (all-event-symbols))]
    (is (= {} unresolvable)
        (str "these event symbols do not resolve, so every site naming them is a "
             "silent no-op: " unresolvable))))

;; =============================================================================
;; The guard's own falsification
;; =============================================================================

(deftest resolves-predicate-actually-discriminates-test
  (testing "a var that exists resolves"
    (is (true? (resolves? 'hive.events/dispatch))))
  (testing "the var this whole suite exists because of does not"
    (is (false? (resolves? 'hive-mcp.events.core/dispatch-async))
        (str "if hive-mcp.events.core/dispatch-async now EXISTS, this suite's "
             "premise changed: re-check the two emit paths and delete this case")))
  (testing "a namespace that cannot be loaded is false, not a throw"
    (is (false? (resolves? 'no.such.namespace.anywhere/nope)))))
