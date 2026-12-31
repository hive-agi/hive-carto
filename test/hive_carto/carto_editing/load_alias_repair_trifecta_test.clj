;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.load-alias-repair-trifecta-test
  "Orphaned alias: a reload refused because an alias of the reloaded namespace
   still points at another namespace is always DETECTED and reported with the
   exact repair form; it is REPAIRED (ns-unalias, one retry) only when the
   caller opted in. No namespace is ever removed, and a failed retry leaves
   the alias where it was found.

   The conflict is produced by the real compiler: a namespace is loaded with
   `[clojure.string :as a]`, then its file is rewritten to `[clojure.set :as a]`."
  (:require [clojure.test.check.generators :as gen]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private counter (atom 0))

(def scenario-names
  [:flag-off :repaired :retry-fails :foreign-namespace :plain-compile-error :no-error])

(defn alias-outcome
  "Reload a namespace whose alias `a` moved, under SCENARIO."
  [scenario]
  (let [ns-name  (str "alias-repair.n" (System/nanoTime) "x" (swap! counter inc))
        ns-sym   (symbol ns-name)
        other    (str ns-name ".other")
        f        (doto (java.io.File/createTempFile "alias-repair-" ".clj") (.deleteOnExit))
        path     (.getAbsolutePath f)
        pre      (str "(ns " ns-name " (:require [clojure.string :as a]))\n\n"
                      "(def value (a/upper-case \"x\"))\n")
        moved    (str "(ns " ns-name " (:require [clojure.set :as a]))\n\n"
                      "(def value (a/union #{1} #{2}))\n")
        post     (case scenario
                   :retry-fails         (str moved "(def broken (no-such-fn))\n")
                   :plain-compile-error (str pre "(def broken (no-such-fn))\n")
                   :no-error            (str pre "(def extra 1)\n")
                   moved)]
    (try
      (spit f pre)
      (load-file path)
      (when (= :foreign-namespace scenario)
        (.addAlias (create-ns (symbol other)) 'a (the-ns 'clojure.string)))
      (let [ns-before (find-ns ns-sym)
            _         (spit f post)
            loader    (if (= :foreign-namespace scenario)
                        ;; the conflict belongs to a namespace this file does not declare
                        (fn [_]
                          (throw (ex-info "Syntax error compiling" {}
                                          (IllegalStateException.
                                           (str "Alias a already exists in namespace "
                                                other ", aliasing clojure.string")))))
                        load-file)
            result    (binding [patch-apply/*load-file!* loader]
                        (patch-apply/verify-load!
                         [path] [] {:repair-aliases? (not= :flag-off scenario)}))
            loaded    (get-in result [:load-results 0])
            conflict  (:alias-conflict loaded)
            target-of (fn [n] (some-> (find-ns (symbol n)) ns-aliases (get 'a) clojure.core/ns-name str))]
        {:load-ok?          (:load-ok? result)
         :status            (:status loaded)
         :conflict          (some-> conflict (select-keys [:alias :stale-target]))
         :conflict-own-ns?  (when conflict (= ns-name (:ns conflict)))
         :repair-form?      (when conflict
                              (= (:repair conflict)
                                 (str "(ns-unalias (the-ns '" (:ns conflict) ") 'a)")))
         :hint?             (string? (:hint loaded))
         :alias-repair      (some-> (:alias-repair loaded) (dissoc :ns))
         :alias-target      (target-of ns-name)
         :foreign-alias     (target-of other)
         :ns-kept?          (identical? ns-before (find-ns ns-sym))
         :dependents-kept?  (boolean (and (find-ns 'clojure.string) (find-ns 'clojure.set)))})
      (finally
        (remove-ns ns-sym)
        (remove-ns (symbol other))))))

(defn- safe?
  "Nothing is removed, and a repair is only ever claimed on a load that passed."
  [{:keys [load-ok? ns-kept? dependents-kept? alias-repair]}]
  (and ns-kept? dependents-kept?
       (= (boolean (:repaired? alias-repair))
          (boolean (and load-ok? alias-repair)))))

(deftrifecta orphaned-alias-contract
  hive-carto.carto-editing.load-alias-repair-trifecta-test/alias-outcome
  {:golden-path "test/golden/hive-carto/load-alias-repair.edn"
   :cases (into (sorted-map) (map (juxt identity identity)) scenario-names)
   :gen (gen/elements scenario-names)
   :pred safe?
   :num-tests 30
   :mutations [["never-detect"
                (fn [_]
                  {:load-ok? false :status :error :conflict nil :conflict-own-ns? nil
                   :repair-form? nil :hint? false :alias-repair nil
                   :alias-target "clojure.string" :foreign-alias nil
                   :ns-kept? true :dependents-kept? true})]
               ["repair-without-the-flag"
                (fn [_]
                  {:load-ok? true :status :ok :conflict nil :conflict-own-ns? nil
                   :repair-form? nil :hint? false
                   :alias-repair {:alias "a" :stale-target "clojure.string"
                                  :repaired? true :retried? true}
                   :alias-target "clojure.set" :foreign-alias nil
                   :ns-kept? true :dependents-kept? true})]
               ["remove-ns-instead"
                (fn [_]
                  {:load-ok? true :status :ok :conflict nil :conflict-own-ns? nil
                   :repair-form? nil :hint? false
                   :alias-repair {:alias "a" :stale-target "clojure.string"
                                  :repaired? true :retried? true}
                   :alias-target "clojure.set" :foreign-alias nil
                   :ns-kept? false :dependents-kept? true})]]})
