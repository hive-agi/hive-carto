;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.write-diff-contract-test
  "Schema-derived facets for `carto-editing.write-diff`, driven by its own
   `m/=>` contracts (read back through `contract-io`).

   `FormName` and the outline `:body-str` carry small `:gen/elements` pools,
   so generated old/new outlines overlap and `diff-forms` reaches its
   added, removed, body-changed and unchanged branches. The KG-reading fns
   (`resolve-fn-name-to-location*`, `query-callers`, ...) are pinned on the
   no-store path a test JVM has; `write-diff-test` keeps the scanned cases."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :as hst]
            [hive-carto.carto-editing.write-diff :as wd]
            [hive-carto.test-support.contract-io :as cio]))

;; =============================================================================
;; Signatures + indexing
;; =============================================================================

;; THEOREM: form->sig keeps exactly name, type and the arities as a vector.
(hst/deftrifecta-from-schema sig-keeps-name-type-arities
  wd/form->sig
  {:in  (cio/in #'wd/form->sig)
   :out (cio/out #'wd/form->sig)
   :rel (fn [[form] out]
          (= out {:name (:name form) :type (:type form) :arities (vec (:arities form))}))
   :golden-path "test/golden/carto/write-diff-form-sig.edn"
   :n-cases 6
   :num-tests 200})

;; THEOREM: forms-by-name indexes exactly the named forms, last one winning.
(hst/deftrifecta-from-schema forms-by-name-indexes-named-forms
  wd/forms-by-name
  {:in  (cio/in #'wd/forms-by-name)
   :out (cio/out #'wd/forms-by-name)
   :rel (fn [[forms] out]
          (let [named (filter #(some? (:name %)) forms)]
            (and (= (set (keys out)) (set (map :name named)))
                 (every? (fn [[n f]] (= f (last (filter #(= n (:name %)) named)))) out))))
   :num-tests 200})

;; =============================================================================
;; diff-forms
;; =============================================================================

;; THEOREM: a name is changed iff it was added, removed, or its body differs;
;; a sig-change is recorded iff it was added, removed, or its signature moved.
(hst/deftrifecta-from-schema diff-forms-names-exactly-the-changes
  wd/diff-forms
  {:in  (cio/in #'wd/diff-forms)
   :out (cio/out #'wd/diff-forms)
   :rel (fn [[old new] {:keys [changed-forms sig-changes]}]
          (let [names (distinct (concat (keys old) (keys new)))
                changed? (fn [n] (let [o (get old n) w (get new n)]
                                   (or (nil? o) (nil? w) (not= (:body-str o) (:body-str w)))))
                sig-moved? (fn [n] (let [o (get old n) w (get new n)]
                                     (or (nil? o) (nil? w)
                                         (and (not= (:body-str o) (:body-str w))
                                              (not= (wd/form->sig o) (wd/form->sig w))))))]
            (and (= changed-forms (vec (filter changed? names)))
                 (= (set (keys sig-changes)) (set (filter sig-moved? names)))
                 (every? (fn [[n {o :old w :new}]]
                           (and (= o (some-> (get old n) wd/form->sig))
                                (= w (some-> (get new n) wd/form->sig))))
                         sig-changes))))
   :golden-path "test/golden/carto/write-diff-diff-forms.edn"
   :n-cases 8
   :num-tests 300})

(deftest diff-forms-reaches-every-branch
  (let [old {"a" {:name "a" :type :defn :arities [] :body-str "(defn a [])"}
             "b" {:name "b" :type :def :body-str "(def b 1)"}
             "c" {:name "c" :type :defn :arities [] :body-str "(defn c [])"}}
        new {"a" {:name "a" :type :defn :arities [{:args ["x"]}] :body-str "(defn a [x] x)"}
             "c" {:name "c" :type :defn :arities [] :body-str "(defn c [])"}
             "d" {:name "d" :type :def :body-str "(def d 2)"}}
        {:keys [changed-forms sig-changes]} (wd/diff-forms old new)]
    (is (= #{"a" "b" "d"} (set changed-forms)) "body change, removal and addition; c is untouched")
    (is (nil? (get-in sig-changes ["b" :new])) "a removal's new side is nil")
    (is (nil? (get-in sig-changes ["d" :old])) "an addition's old side is nil")
    (is (= [{:args ["x"]}] (get-in sig-changes ["a" :new :arities])) "an arity change is a sig change")))

;; =============================================================================
;; Small pure helpers
;; =============================================================================

;; THEOREM: qualify-form-names prefixes each name with ns/ when an ns is
;; known, and leaves them bare otherwise.
(hst/deftrifecta-from-schema qualify-prefixes-with-ns
  wd/qualify-form-names
  {:in  (cio/in #'wd/qualify-form-names)
   :out (cio/out #'wd/qualify-form-names)
   :rel (fn [[ns-name names] out]
          (= out (if ns-name (mapv #(str ns-name "/" %) names) (vec names))))
   :num-tests 200})

;; THEOREM: normalize-hash trims, lower-cases and strips one sha256: prefix
;; from a string, and answers nil for anything else.
(hst/deftrifecta-from-schema normalize-hash-canonicalizes-strings
  wd/normalize-hash
  {:in  [:cat [:or [:string {:gen/elements ["ABC" " sha256:DEF " "sha256:" "x"]}] :int :nil]]
   :out (cio/out #'wd/normalize-hash)
   :rel (fn [[h] out]
          (if (string? h)
            (let [s (.toLowerCase (.trim ^String h))]
              (= out (if (.startsWith s "sha256:") (subs s 7) s)))
            (nil? out)))
   :golden-path "test/golden/carto/write-diff-normalize-hash.edn"
   :n-cases 6
   :num-tests 200})

;; THEOREM: a bare project-id never moves a file: in-scope-checkout answers
;; it unchanged.
(hst/deftrifecta-from-schema bare-project-id-keeps-the-file
  wd/in-scope-checkout
  {:in  [:cat [:maybe [:string {:gen/elements ["hive-carto" "hive-mcp"]}]] [:maybe :string]]
   :out (cio/out #'wd/in-scope-checkout)
   :rel (fn [[_pid file] out] (= out file))
   ;; The output IS the input file on this domain, so every schema mutant of a
   ;; string is caught by the relation alone; the mutation facet adds nothing
   ;; the relation does not already prove.
   :mutation false
   :num-tests 100})

;; =============================================================================
;; Conflict payload + propagation events
;; =============================================================================

;; THEOREM: a conflict payload carries both hashes verbatim, never ok, and a
;; hint; with no file on disk the changed forms are every named old form.
(hst/deftrifecta-from-schema conflict-info-carries-both-hashes
  wd/build-conflict-info
  {:in  [:cat :nil [:maybe :string] [:maybe :string] (cio/out #'wd/structural-outline)]
   :out (cio/out #'wd/build-conflict-info)
   :rel (fn [[_ expected actual old] out]
          (and (= expected (:expected-hash out))
               (= actual (:actual-hash out))
               (= (:changed-forms out)
                  (wd/qualify-form-names (:ns old)
                                         (:changed-forms (wd/diff-forms (wd/forms-by-name (:forms old)) {}))))))
   :num-tests 100})

(deftest propagation-events-are-gated-on-changed-forms
  (testing "no changed forms, no events"
    (is (= [] (wd/build-propagation-events "src/a.clj" [] {} "hive-carto"))))
  (testing "a body-only change still dirties edges"
    (let [evs (wd/build-propagation-events "src/a.clj" ["my.ns/a"] {} "hive-carto")]
      (is (= [:carto/snippet-stale :carto/edges-dirty :carto/impact-warning] (mapv first evs)))
      (is (= {} (:old-sigs (second (second evs)))))
      (is (zero? (:caller-count (second (nth evs 2)))) "no store, no callers")))
  (testing "deleted forms ride the stale event only when present"
    (let [[[_ stale]] (wd/build-propagation-events "src/a.clj" ["my.ns/a"] {} "p" [{:name "a" :line 3}])]
      (is (= [{:name "a" :line 3}] (:deleted-forms stale))))
    (let [[[_ stale]] (wd/build-propagation-events "src/a.clj" ["my.ns/a"] {} "p" [])]
      (is (not (contains? stale :deleted-forms)))))
  (testing "sig changes split into old/new sides"
    (let [sig {:name "a" :type :defn :arities []}
          evs (wd/build-propagation-events "f" ["a"] {"a" {:old nil :new sig}} "p")]
      (is (= {"a" sig} (:new-sigs (second (second evs)))))
      (is (= {} (:old-sigs (second (second evs))))))))

;; =============================================================================
;; KG + file readers, pinned on the no-store / absent-file path
;; =============================================================================

(deftest readers-answer-nil-or-zero-without-a-store-or-file
  (is (nil? (wd/read-file-content "/tmp/carto-write-diff-absent.clj")))
  (is (nil? (wd/structural-outline "/tmp/carto-write-diff-absent.clj")))
  (is (nil? (wd/extract-form "/tmp/carto-write-diff-absent.clj" "a")))
  (is (nil? (wd/extract-form "src/hive_carto/carto_editing/dedup.clj" "no-such-form"))
      "a missing name answers nil, never a throw")
  (is (zero? (wd/query-callers "no-such-entry")))
  (is (= [] (wd/query-caller-details "no-such-entry" 5)))
  (let [miss (wd/resolve-fn-name-to-location* "no.such/fn" nil)]
    (is (= :resolved/qn-not-indexed (:resolved/miss miss)))
    (is (string? (get-in miss [:resolved/data :hint])))
    (is (nil? (wd/resolve-fn-name-to-location "no.such/fn" nil)))))

(deftest structural-readers-see-a-real-file
  (let [f "src/hive_carto/carto_editing/dedup.clj"
        o (wd/structural-outline f)]
    (is (= "hive-carto.carto-editing.dedup" (:ns o)))
    (is (contains? (wd/forms-by-name (:forms o)) "dedup-by-max-confidence"))
    (is (= "dedup-by-max-confidence" (:name (wd/extract-form f "dedup-by-max-confidence"))))
    (is (string? (wd/read-file-content f)))))

;; =============================================================================
;; The gate
;; =============================================================================

(deftest-contract-coverage every-write-diff-fn-is-contracted
  {:paths  ["src/hive_carto/carto_editing/write_diff.clj"]
   :exempt {}})
