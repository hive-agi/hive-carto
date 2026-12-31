;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.resolve-test
  "Contract for the ONE definition of `try-resolve` and every re-export of it.

   `hive-carto.resolve/try-resolve` is the single source. Eleven namespaces
   re-export it. The contract is that all of them absorb ANY Throwable —
   including an Error — because `requiring-resolve` on a namespace whose
   transitive deps are absent throws NoClassDefFoundError, and that is the
   case a late-binding resolve exists for.

   The re-export inventory is DERIVED from the loaded namespaces rather than
   transcribed, so a twelfth copy cannot appear without this namespace failing.

   Sibling of `cartography.scan.extract-tag-test`, same shape and same reason."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.resolve :as lazy]
            [hive-carto.artisan.carto.read.resolve :as rsv]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.carto-editing.config]
            [hive-carto.carto-editing.effect-oracle]
            [hive-carto.carto-editing.update-callers]
            [hive-carto.carto-init]
            [hive-carto.cartography.catchup-status]
            [hive-carto.cartography.config]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.datalog]
            [hive-carto.cartography.multi-search]
            [hive-carto.init]))

(def ^:private canonical lazy/try-resolve)

(defn- private-fn
  "Deref a var by symbol, so a private re-export is reachable."
  [sym]
  (deref (requiring-resolve sym)))

(def ^:private re-exports
  "{namespace-name callable} for every re-export of the canonical fn."
  {"hive-carto.carto-editing.bridges"           bridges/try-resolve
   "hive-carto.artisan.carto.read.resolve"      rsv/try-resolve
   "hive-carto.cartography.handlers.common"     common/try-resolve
   "hive-carto.carto-init"
   (private-fn 'hive-carto.carto-init/try-resolve)
   "hive-carto.init"
   (private-fn 'hive-carto.init/try-resolve)
   "hive-carto.cartography.catchup-status"
   (private-fn 'hive-carto.cartography.catchup-status/try-resolve)
   "hive-carto.cartography.multi-search"
   (private-fn 'hive-carto.cartography.multi-search/try-resolve)
   "hive-carto.cartography.config"
   (private-fn 'hive-carto.cartography.config/try-resolve)
   "hive-carto.carto-editing.config"
   (private-fn 'hive-carto.carto-editing.config/try-resolve)
   "hive-carto.cartography.handlers.datalog"
   (private-fn 'hive-carto.cartography.handlers.datalog/try-resolve)
   "hive-carto.carto-editing.effect-oracle"
   (private-fn 'hive-carto.carto-editing.effect-oracle/try-resolve)
   "hive-carto.carto-editing.update-callers"
   (private-fn 'hive-carto.carto-editing.update-callers/try-resolve)})

;; ---------------------------------------------------------------------------
;; The two pre-fix implementations, kept verbatim as MUTANTS. Three of the
;; twelve definitions were written this way, and both let an Error escape.
;; ---------------------------------------------------------------------------

(defn- catch-exception-variant
  [sym]
  (try (requiring-resolve sym) (catch Exception _ nil)))

;; ---------------------------------------------------------------------------
;; The ordinary path
;; ---------------------------------------------------------------------------

(deftest it-resolves-what-exists-and-answers-nil-for-what-does-not
  (is (= #'clojure.core/inc (canonical 'clojure.core/inc)))
  (is (nil? (canonical 'clojure.core/definitely-not-a-var-here)))
  (testing "an unloadable namespace is nil, not a throw"
    (is (nil? (canonical 'no.such.namespace.anywhere/f)))))

;; ---------------------------------------------------------------------------
;; The discriminator: an ERROR, not an Exception
;; ---------------------------------------------------------------------------

(deftest an-error-is-absorbed-which-is-the-whole-point
  ;; requiring-resolve throws NoClassDefFoundError when a namespace loads but
  ;; its transitive deps are absent — precisely the optional-collaborator case
  ;; every caller of try-resolve is guarding against.
  (testing "the canonical definition absorbs it"
    (is (nil? (with-redefs [requiring-resolve
                            (fn [_] (throw (NoClassDefFoundError. "absent dep")))]
                (canonical 'whatever/f)))))

  (testing "and so does every re-export"
    (doseq [[nm f] re-exports]
      (is (nil? (with-redefs [requiring-resolve
                              (fn [_] (throw (NoClassDefFoundError. "absent dep")))]
                  (f 'whatever/f)))
          (str nm " let an Error escape a never-throws helper"))))

  (testing "NEGATIVE — the pre-fix spelling did NOT, which is why this is a fix"
    (is (thrown? NoClassDefFoundError
                 (with-redefs [requiring-resolve
                               (fn [_] (throw (NoClassDefFoundError. "absent dep")))]
                   (catch-exception-variant 'whatever/f))))))

(deftest every-re-export-agrees-on-ordinary-inputs
  (doseq [sym ['clojure.core/inc
               'clojure.core/definitely-not-a-var-here
               'no.such.namespace.anywhere/f]]
    (let [expected (canonical sym)]
      (doseq [[nm f] re-exports]
        (is (= expected (f sym)) (str nm " disagrees on " sym))))))

;; ---------------------------------------------------------------------------
;; OCP closure — the inventory is derived, so a 12th copy cannot appear quietly
;; ---------------------------------------------------------------------------

(deftest no-namespace-defines-its-own-try-resolve
  (testing "every hive-carto var named try-resolve must be a re-export declared
            above; a new private copy fails here rather than drifting silently"
    (let [found (into (sorted-set)
                      (for [n    (all-ns)
                            :let [nm (str (ns-name n))]
                            :when (str/starts-with? nm "hive-carto.")
                            [s _] (ns-interns n)
                            :when (= 'try-resolve s)]
                        nm))
          declared (into (sorted-set) (keys re-exports))]
      (is (= declared (into (sorted-set) (remove #{"hive-carto.resolve"} found)))
          (str "undeclared try-resolve definitions: "
               (pr-str (remove (conj declared "hive-carto.resolve") found)))))))

(deftest every-re-export-is-the-var-not-a-captured-value
  (testing "a re-export that captured the fn would freeze it at load time"
    (doseq [[nm _] re-exports]
      (let [v (requiring-resolve (symbol nm "try-resolve"))]
        (is (var? (deref v))
            (str nm " holds a value, not the var — a reload would not reach it"))))))
