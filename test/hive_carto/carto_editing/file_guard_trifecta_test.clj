;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.file-guard-trifecta-test
  "Schema-derived facets for the carto write guard, driven by the `m/=>`
   contracts in `carto-editing.file-guard`. File effects run in a fresh temp
   directory per test."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: normalize-hash lower-cases, trims and drops a sha256:/sha-256:
;; prefix; blank input answers nil.
(hst/deftrifecta-from-schema normalize-hash-canonicalizes
  fg/normalize-hash
  {:in  (cio/in #'fg/normalize-hash)
   :out (cio/out #'fg/normalize-hash)
   :rel (fn [[h] out]
          (let [s (some-> h str/trim str/lower-case)]
            (if (str/blank? s)
              (nil? out)
              (= out (str/replace s #"^sha-?256:" "")))))
   :num-tests 200})

;; THEOREM: content-hash is a 64-hex SHA-256 that separates distinct content
;; and answers nil only for nil.
(hst/deftrifecta-from-schema content-hash-is-sha256
  fg/content-hash
  {:in  (cio/in #'fg/content-hash)
   :out (cio/out #'fg/content-hash)
   :rel (fn [[c] out]
          (if (nil? c)
            (nil? out)
            (and (= 64 (count out))
                 (not= out (fg/content-hash (str c "\u0000"))))))
   :num-tests 200})

;; THEOREM: a lock plan lists each canonical path once, under its own stripe,
;; in ascending stripe order, and drops nil and blank paths.
(hst/deftrifecta-from-schema lock-plan-is-ordered-and-complete
  fg/lock-plan
  {:in  (cio/in #'fg/lock-plan)
   :out (cio/out #'fg/lock-plan)
   :rel (fn [[paths] out]
          (let [expected (set (keep #(when-not (or (nil? %) (= "" (str %))) (fg/canonical-path %)) paths))]
            (and (= (map :stripe out) (sort (distinct (map :stripe out))))
                 (= expected (set (mapcat :files out)))
                 (every? (fn [{:keys [stripe files]}] (every? #(= stripe (fg/stripe-index %)) files)) out))))
   :num-tests 200})

;; THEOREM: exactly the three refusal keywords classify as a conflict.
(hst/deftrifecta-from-schema conflict-error-classifies-refusals
  fg/conflict-error?
  {:in  [:cat [:or [:enum nil 1 "x"]
               [:fn {:gen/fmap (fn [k] (ex-info "e" {:error k}))
                     :gen/schema [:enum :carto/write-conflict :carto/file-locked
                                  :carto/lock-revoked :carto/other nil]}
                #(instance? clojure.lang.ExceptionInfo %)]]]
   :out (cio/out #'fg/conflict-error?)
   :rel (fn [[t] out]
          (= out (contains? #{:carto/write-conflict :carto/file-locked :carto/lock-revoked}
                            (:error (ex-data t)))))
   :num-tests 200})

(defn- temp-dir []
  (str (doto (java.io.File/createTempFile "fguard" "") (.delete) (.mkdirs))))

(deftest-golden guarded-write-lifecycle
  "test/golden/hive-carto/file-guard-lifecycle.edn"
  (let [p        (str (temp-dir) "/a.clj")
        journal  (fg/new-journal)
        absent   (fg/file-hash p)
        _        (binding [fg/*journal* journal] (fg/guarded-write! p "one"))
        journal1 (vals @journal)
        conflict (try (fg/guarded-write! p "two" "sha256:00") nil
                      (catch clojure.lang.ExceptionInfo e (:error (ex-data e))))
        planned  (fg/guarded-write! p "two" (str "SHA256:" (str/upper-case (fg/content-hash "one"))))
        upd      (fg/update-file! p #(str % "+"))
        noop     (fg/update-file! p (constantly nil))
        restore1 (fg/restore-if-unchanged! p "orig" "deadbeef")
        restore2 (fg/restore-if-unchanged! p "orig" (fg/content-hash "two+"))
        content  (slurp p)
        locked   (fg/with-file-locks* [p p nil ""] (constantly :ran))
        deleted  [(fg/guarded-delete! p) (fg/file-hash p) (fg/delete-file! p)]]
    {:absent   absent
     :journal1 (= [(fg/content-hash "one")] journal1)
     :conflict conflict
     :planned  planned
     :update   upd
     :noop     noop
     :restore  [restore1 restore2 content]
     :locked   locked
     :deleted  deleted}))

(deftest write-conflict-error-names-the-file
  (let [d (ex-data (fg/write-conflict-error "/x.clj" "a" "b"))]
    (is (= {:error :carto/write-conflict :file "/x.clj" :expected-hash "a" :actual-hash "b"} d))
    (is (fg/conflict-error? (fg/write-conflict-error "/x.clj" nil nil)))
    (is (not (fg/locked-error? (fg/write-conflict-error "/x.clj" nil nil))))))
