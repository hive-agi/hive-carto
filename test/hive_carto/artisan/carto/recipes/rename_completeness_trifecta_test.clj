;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.recipes.rename-completeness-trifecta-test
  "Trifecta contract for the rename completeness oracle
   (hive-carto.artisan.carto.recipes.rename/rename-complete?).

   CARTO-RENAME-DANGLING-CALLER: `rename-symbol` renamed the defn, left its
   callers on the old name, and reported `verified? true`. A verifier that
   cannot fail is worse than none — it converts a broken file into a green run.

   The oracle is deliberately the substitution itself: re-running the rename
   must be a no-op. That construction is what makes the oracle unable to
   disagree with the matcher, so it inherits the matcher's handling of strings,
   comments, keywords and namespace-qualified heads for free. A hand-rolled
   substring or regex check would have to re-derive all of it, and would drift.

   Facets:
   - golden: pinned verdicts across the reference classes
   - property: agreement — complete? holds exactly when the rename is a no-op
   - mutation: the shipped always-true verifier and the naive substring
     matcher MUST be caught

   Complements the golden-case suite in rename-completeness-test; this file
   adds the property and mutation teeth."
  (:require [clojure.string :as str]
            [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.carto.recipes.rename :as rename]))

(def ^:private old-name "old-fn")
(def ^:private new-name "new-fn")

;; ---------------------------------------------------------------------------
;; One source per reference class. `:half-renamed` is the exact shape that
;; shipped an uncompilable file.
;; ---------------------------------------------------------------------------

(def ^:private cases
  {:half-renamed   "(ns my.app.core)\n\n(defn new-fn [x] (inc x))\n\n(defn caller [y] (old-fn y))\n"
   :untouched      "(ns my.app.core)\n\n(defn old-fn [x] (inc x))\n\n(defn caller [y] (old-fn y))\n"
   :fully-renamed  "(ns my.app.core)\n\n(defn new-fn [x] (inc x))\n\n(defn caller [y] (new-fn y))\n"
   :never-mentions "(ns other)\n(defn f [] 1)\n"
   :aliased-call   "(ns a)\n(defn f [] (al/old-fn 1))\n"
   :qualified-call "(ns a)\n(defn f [] (my.other/old-fn 1))\n"
   :in-string      "(ns a)\n(def s \"old-fn in a string\")\n"
   :in-comment     "(ns a)\n;; old-fn in a comment\n(defn f [] 1)\n"
   :as-keyword     "(ns a)\n(def k :old-fn)\n"})

(defn- raw-complete
  "Plain projection. Mutants reference this, never the subject var."
  [content]
  {:complete? (rename/rename-complete? content old-name new-name)})

(defn run-rename-complete-contract
  "Deterministic rename-complete? over one source string, wrapped in a map so
   the golden snapshot is readable and the mutation facet has a key to attack."
  [content]
  (raw-complete content))

(defn- agrees-with-substitution?
  "The oracle's defining property: complete? <=> renaming changes nothing."
  [content]
  (= (:complete? (raw-complete content))
     (= content (rename/rename-all-in-text content old-name new-name nil))))

(def ^:private gen-source
  "Sources assembled from reference-bearing and decoy fragments, so a generated
   case mixes real call sites with the strings/comments/keywords that a naive
   matcher trips on."
  (gen/fmap
   (fn [fragments] (str "(ns a)\n" (str/join "\n" fragments) "\n"))
   (gen/vector
    (gen/elements
     ["(defn old-fn [x] x)"
      "(defn new-fn [x] x)"
      "(defn caller [y] (old-fn y))"
      "(defn caller2 [y] (new-fn y))"
      "(def s \"old-fn\")"
      ";; old-fn"
      "(def k :old-fn)"
      "(defn f [] (al/old-fn 1))"
      "(defn g [] (my.other/old-fn 1))"
      "(defn h [] 1)"])
    0 6)))

(defn- assert-rename-complete-cases
  []
  ;; THE shipped defect: a surviving call site is NOT a complete rename.
  (is (= {:complete? false} (run-rename-complete-contract (:half-renamed cases)))
      "a surviving caller must fail the verifier")
  (is (= {:complete? false} (run-rename-complete-contract (:untouched cases))))
  (is (= {:complete? false} (run-rename-complete-contract (:aliased-call cases)))
      "an aliased reference is still a reference")
  (is (= {:complete? false} (run-rename-complete-contract (:qualified-call cases)))
      "a fully-qualified reference is still a reference")
  ;; Fully renamed, or never mentioned, is complete.
  (is (= {:complete? true} (run-rename-complete-contract (:fully-renamed cases))))
  (is (= {:complete? true} (run-rename-complete-contract (:never-mentions cases))))
  ;; Decoys are not references — this is what the substring mutant gets wrong.
  (is (= {:complete? true} (run-rename-complete-contract (:in-string cases))))
  (is (= {:complete? true} (run-rename-complete-contract (:in-comment cases))))
  (is (= {:complete? true} (run-rename-complete-contract (:as-keyword cases))))
  ;; INVARIANT: the oracle agrees with the substitution on every case.
  (is (every? agrees-with-substitution? (vals cases))
      "complete? is exactly 'the rename is a no-op'")
  ;; INVARIANT: renaming is idempotent, so a renamed source is always complete.
  (is (every? (fn [c]
                (:complete? (raw-complete (rename/rename-all-in-text c old-name new-name nil))))
              (vals cases))
      "after renaming, the verifier must pass"))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta rename-complete-contract
  hive-carto.artisan.carto.recipes.rename-completeness-trifecta-test/run-rename-complete-contract
  {:golden-path "test/golden/artisan/carto/recipes/rename-complete.edn"
   :cases       cases
   :gen         gen-source
   :pred        (fn [out] (boolean? (:complete? out)))
   :property-type :pred
   :num-tests   300
   :mutations
   [["always-complete"
     ;; THE shipped defect: rename-symbol reported verified? true regardless.
     (fn [_] {:complete? true})]
    ["substring-match"
     ;; The naive alternative: fires on strings, comments and keywords, so it
     ;; calls a clean file incomplete and blocks a correct rename.
     (fn [c] {:complete? (not (str/includes? c old-name))})]
    ["bare-symbols-only"
     ;; Misses namespace-qualified and aliased heads — the dangling-caller
     ;; shape that survives a same-file rename.
     (fn [c] {:complete? (not (re-find (re-pattern (str "(?<![/\\w-])" old-name "(?![\\w-])")) c))})]
    ["always-incomplete"
     ;; The opposite failure: no rename can ever be certified done.
     (fn [_] {:complete? false})]]
   :assert assert-rename-complete-cases})

(comment
  (clojure.test/run-tests 'hive-carto.artisan.carto.recipes.rename-completeness-trifecta-test))
