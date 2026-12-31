;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.divergence-test
  "Contract for the index-vs-disk divergence probe.

   Four layers, each with the control that keeps it from reporting on its own
   blindness: example (the reported cases), property (laws over generated
   input), golden (the measured reproduction, frozen), and a mutation-style
   pair asserting the detector FIRES on a known-bad and stays SILENT on a
   known-good."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.divergence :as dv]))

;; ---------------------------------------------------------------------------
;; Layer 1 - example
;; ---------------------------------------------------------------------------

(deftest agreement-is-the-negative-report-not-absence
  (let [m {"a/x" 10 "a/y" 20}
        r (dv/compare-lines m m)]
    (is (false? (:diverged? r)))
    (is (= 2 (:checked r)))
    (is (= 2 (:agreed r)))
    (testing "a clean report names no category at all"
      (is (nil? (:drifted r)))
      (is (nil? (:missing r)))
      (is (nil? (:orphaned r))))))

(deftest a-drifted-line-is-reported-with-its-delta
  (let [r (dv/compare-lines {"a/x" 262} {"a/x" 309})]
    (is (true? (:diverged? r)))
    (is (= 1 (:checked r)))
    (is (zero? (:agreed r)))
    (is (= [{:qn "a/x" :indexed 262 :actual 309 :delta 47}] (:drifted r)))))

(deftest a-form-on-disk-with-no-row-is-missing-not-drifted
  (testing "the qn-collision shape: 15 defmethods share one qn, one row survives"
    (let [r (dv/compare-lines {"a/f" 57}
                              {"a/f" 57 "a/f::k/one" 63 "a/f::k/two" 72})]
      (is (true? (:diverged? r)))
      (is (= ["a/f::k/one" "a/f::k/two"] (:missing r)))
      (is (nil? (:drifted r)) "the shared qn itself still agrees")
      (is (= 1 (:checked r)) "only qns present in BOTH are checked"))))

(deftest a-row-with-no-form-on-disk-is-reported-but-does-not-set-diverged
  (let [r (dv/compare-lines {"a/gone" 10 "a/x" 20} {"a/x" 20})]
    (is (= ["a/gone"] (:orphaned r)))
    (is (= 1 (:checked r)))
    (testing "an orphan is hygiene, not a reason to distrust a line"
      (is (false? (:diverged? r))
          "a PROJECT macro's generated var has a row and no top-level form;
           firing on that would make the signal noise"))))

(deftest the-named-lists-are-capped-and-the-remainder-counted
  (let [n       (+ dv/max-named-divergences 5)
        indexed (into {} (for [i (range n)] [(str "a/f" i) 1]))
        actual  (into {} (for [i (range n)] [(str "a/f" i) 2]))
        r       (dv/compare-lines indexed actual)]
    (is (= dv/max-named-divergences (count (:drifted r))))
    (is (= 5 (:drifted-truncated r)))
    (is (= n (:checked r)))
    (is (zero? (:agreed r)))))

(deftest worst-drift-is-named-first
  (let [r (dv/compare-lines {"a/small" 100 "a/big" 100 "a/mid" 100}
                            {"a/small" 101 "a/big" 200 "a/mid" 150})]
    (is (= ["a/big" "a/mid" "a/small"] (mapv :qn (:drifted r)))
        "a caller reading only the capped list must see the worst offenders")))

(deftest drifted-lines-is-the-uncapped-repair-set
  (let [n       (+ dv/max-named-divergences 5)
        indexed (into {} (for [i (range n)] [(str "a/f" i) 1]))
        actual  (into {} (for [i (range n)] [(str "a/f" i) 2]))
        drift   (dv/drifted-lines indexed actual)]
    (is (= n (count drift)) "every drifted qn, not only the named head")
    (is (= (take dv/max-named-divergences drift)
           (:drifted (dv/compare-lines indexed actual)))
        "the report's :drifted is exactly the head of the repair set")
    (is (every? #(= 1 (:delta %)) drift))
    (testing "a qn on one side only is neither drifted nor an error"
      (is (= [] (dv/drifted-lines {"a/x" 1} {"a/y" 1}))))
    (testing "agreement is the empty repair set"
      (is (= [] (dv/drifted-lines actual actual))))))

;; ---------------------------------------------------------------------------
;; Layer 2 - property
;; ---------------------------------------------------------------------------

(def ^:private gen-qn
  (gen/fmap #(str "ns/" %) (gen/not-empty gen/string-alphanumeric)))

(def ^:private gen-line-map
  (gen/map gen-qn (gen/choose 1 5000) {:max-elements 25}))

(defspec comparing-a-map-to-itself-never-diverges 200
  (prop/for-all [m gen-line-map]
    (let [r (dv/compare-lines m m)]
      (and (false? (:diverged? r))
           (= (count m) (:checked r))
           (= (count m) (:agreed r))))))

(defspec checked-is-exactly-the-intersection 200
  (prop/for-all [a gen-line-map
                 b gen-line-map]
    (= (count (filter #(contains? b %) (keys a)))
       (:checked (dv/compare-lines a b)))))

(defspec every-checked-qn-is-either-agreed-or-drifted 200
  (prop/for-all [a gen-line-map
                 b gen-line-map]
    (let [r (dv/compare-lines a b)]
      (= (:checked r)
         (+ (:agreed r)
            (count (:drifted r []))
            (:drifted-truncated r 0))))))

(defspec any-single-perturbed-line-is-detected 200
  (prop/for-all [m (gen/not-empty gen-line-map)
                 d (gen/such-that (complement zero?) (gen/choose -50 50))]
    (let [k (first (keys m))
          r (dv/compare-lines m (update m k + d))]
      (and (true? (:diverged? r))
           (some #(= k (:qn %)) (:drifted r))))))

(defspec the-report-is-total 300
  (testing "no input shape makes the comparison throw"
    (prop/for-all [a gen-line-map
                   b gen-line-map]
      (map? (dv/compare-lines a b)))))

(defspec the-reports-drift-is-the-head-of-the-repair-set 200
  (prop/for-all [a gen-line-map
                 b gen-line-map]
    (let [drift (dv/drifted-lines a b)
          r     (dv/compare-lines a b)]
      (and (= (vec (take dv/max-named-divergences drift)) (vec (:drifted r [])))
           (= (count drift) (+ (count (:drifted r [])) (:drifted-truncated r 0)))))))

;; ---------------------------------------------------------------------------
;; Layer 2b - the projections that feed it
;; ---------------------------------------------------------------------------

(deftest rows-missing-a-qn-or-a-line-are-dropped-not-guessed
  (is (= {"a/x" 5}
         (dv/indexed-lines [{:qn "a/x" :line 5}
                            {:qn "a/y"}
                            {:qn nil :line 9}
                            {:qn "  " :line 9}
                            {:qn "a/z" :line nil}]))))

(deftest outline-forms-are-addressed-by-the-indexers-own-constructor
  (testing "a plain form takes ns/name"
    (is (= {"acme.f/plain" 62}
           (dv/outline-lines 'acme.f [{:name "plain" :type :defn :line 62}]))))
  (testing "a form with no line or a blank name contributes nothing"
    (is (= {} (dv/outline-lines 'acme.f [{:name "x" :type :defn}
                                         {:name nil :type :other :line 3}])))))

(deftest authoritative-rows-selects-by-canonical-identity
  (let [tag-of (fn [p tags] (some #(when (clojure.string/starts-with? % p)
                                     (subs % (count p))) tags))
        ;; identity is (qn, project-id): the same qn under a DIFFERENT scope
        ;; spelling mints a different id, which is how a mis-keyed fossil
        ;; survives beside the canonical row.
        id-fn  (fn [qn pid] (str qn "@" pid))
        row    (fn [qn pid line & tags]
                 {:id (id-fn qn pid)
                  :tags (into [(str "qn:" qn) (str "line:" line)] tags)})]

    (testing "the canonical row wins and the path-keyed fossil is dropped"
      (is (= [{:qn "a/x" :line 309}]
             (dv/authoritative-rows
              [(row "a/x" "/abs/path/proj" 262)
               (row "a/x" "proj" 309)]
              tag-of id-fn "proj"))))

    (testing "selection does not depend on arrival order"
      (is (= (dv/authoritative-rows [(row "a/x" "proj" 309)
                                     (row "a/x" "/abs/path/proj" 262)]
                                    tag-of id-fn "proj")
             (dv/authoritative-rows [(row "a/x" "/abs/path/proj" 262)
                                     (row "a/x" "proj" 309)]
                                    tag-of id-fn "proj"))
          "the earlier last-wins/first-wins tie-breaks are what let two
           readers disagree about one form"))

    (testing "a macro-generated row is dropped even when canonically keyed"
      (is (= [] (dv/authoritative-rows
                 [(row "a/map->Rec" "proj" 120 "macro-generated")]
                 tag-of id-fn "proj"))))

    (testing "a row with no qn tag is dropped"
      (is (= [] (dv/authoritative-rows [{:id "x" :tags ["line:1"]}]
                                       tag-of id-fn "proj"))))

    (testing "a canonical row with no line survives, carrying nil"
      (is (= [{:qn "a/x" :line nil}]
             (dv/authoritative-rows [{:id (id-fn "a/x" "proj") :tags ["qn:a/x"]}]
                                    tag-of id-fn "proj"))))

    (testing "NEGATIVE control - when NOTHING is canonical the result is empty,
              which the probe reads as UNKNOWN rather than as agreement"
      (is (= [] (dv/authoritative-rows [(row "a/x" "/abs/path/proj" 262)]
                                       tag-of id-fn "proj"))))))

(deftest authoritative-entries-keeps-the-canonical-row-whole
  (let [tag-of (fn [p tags] (some #(when (clojure.string/starts-with? % p)
                                     (subs % (count p))) tags))
        id-fn  (fn [qn pid] (str qn "@" pid))
        row    (fn [qn pid line & tags]
                 {:id (id-fn qn pid)
                  :tags (into [(str "qn:" qn) (str "line:" line)] tags)})
        es     [(row "a/x" "/abs/path/proj" 262)
                (row "a/x" "proj" 309)
                (row "a/map->Rec" "proj" 120 "macro-generated")]]
    (testing "the entry comes back as stored, id and tags intact, so a repair can write it"
      (is (= [(row "a/x" "proj" 309)]
             (dv/authoritative-entries es tag-of id-fn "proj"))))
    (testing "authoritative-rows is exactly its {:qn :line} projection"
      (is (= (dv/authoritative-rows es tag-of id-fn "proj")
             (mapv (fn [e] {:qn (tag-of "qn:" (:tags e))
                            :line (some-> (tag-of "line:" (:tags e)) parse-long)})
                   (dv/authoritative-entries es tag-of id-fn "proj")))))))

;; ---------------------------------------------------------------------------
;; Layer 3 - golden: the measured reproduction, frozen
;; ---------------------------------------------------------------------------

(def ^:private emit-clj-golden
  "Measured 2026-08-23 on hive-carto/src/.../formulas/emit.clj while carto
   reported {stale? false, files-changed 0}. Indexed lines are what
   `carto search` returned; actual lines are the disk form heads."
  {:indexed {"…emit/safe-target"         262
             "…emit/resolve-require-ns"  297
             "…emit/render-stages"       385
             "…emit/emitted-forms"       331
             "…emit/parse-error"         381
             "…emit/emit-form"           57}
   :actual  {"…emit/safe-target"         309
             "…emit/resolve-require-ns"  355
             "…emit/render-stages"       407
             "…emit/emitted-forms"       331
             "…emit/parse-error"         381
             "…emit/emit-form"           57
             "…emit/emit-form::cppb/hoisted-boundary-fn" 63
             "…emit/emit-form::poly/defmethod-default"   72
             "…emit/emit-form::schema/register-all"      84}})

(deftest golden-the-emit-clj-reproduction
  (let [{:keys [indexed actual]} emit-clj-golden
        r (dv/compare-lines indexed actual)]
    (testing "the frozen record of what carto's index looked like that day"
      (is (true? (:diverged? r)))
      (is (= 6 (:checked r)))
      (is (= 3 (:agreed r)))
      (is (= [{:qn "…emit/resolve-require-ns" :indexed 297 :actual 355 :delta 58}
              {:qn "…emit/safe-target"        :indexed 262 :actual 309 :delta 47}
              {:qn "…emit/render-stages"      :indexed 385 :actual 407 :delta 22}]
             (:drifted r)))
      (is (= ["…emit/emit-form::cppb/hoisted-boundary-fn"
              "…emit/emit-form::poly/defmethod-default"
              "…emit/emit-form::schema/register-all"]
             (:missing r))
          "the defmethods that collapsed onto the defmulti's qn"))))

;; ---------------------------------------------------------------------------
;; Layer 4 - non-vacuity controls
;; ---------------------------------------------------------------------------

(deftest the-detector-discriminates
  (testing "POSITIVE control - it FIRES on the known-bad"
    (is (true? (:diverged? (dv/compare-lines {"a/x" 262} {"a/x" 309})))))
  (testing "NEGATIVE control - it stays SILENT on the known-good"
    (is (false? (:diverged? (dv/compare-lines {"a/x" 309} {"a/x" 309})))))
  (testing "and it is not merely answering 'true' for every non-identical input"
    (is (false? (:diverged? (dv/compare-lines {} {})))
        "two empty views agree; UNKNOWN is the probe's job, not compare-lines'")))

;; ---------------------------------------------------------------------------
;; The DIP seam
;; ---------------------------------------------------------------------------

(defn- probe-with [rows forms ns-name]
  (dv/->OutlineDivergenceProbe
   (fn [_] rows)
   (fn [_] {:forms forms})
   (fn [_] ns-name)))

(deftest the-probe-reports-through-its-injected-collaborators
  (let [p (probe-with [{:qn "acme.f/plain" :line 10}]
                      [{:name "plain" :type :defn :line 62}]
                      'acme.f)
        r (dv/divergence p "/tmp/a.clj")]
    (is (true? (:diverged? r)))
    (is (= "/tmp/a.clj" (:file r)))
    (is (= [{:qn "acme.f/plain" :indexed 10 :actual 62 :delta 52}] (:drifted r)))))

(deftest unknown-is-nil-and-is-never-agreement
  (testing "no rows for the file"
    (is (nil? (dv/divergence (probe-with [] [{:name "p" :type :defn :line 1}] 'a.b)
                             "/tmp/a.clj"))))
  (testing "the outline cannot read the file"
    (is (nil? (dv/divergence (probe-with [{:qn "a.b/p" :line 1}] [] 'a.b)
                             "/tmp/a.clj"))))
  (testing "no resolvable namespace"
    (is (nil? (dv/divergence (probe-with [{:qn "a.b/p" :line 1}]
                                         [{:name "p" :type :defn :line 1}] nil)
                             "/tmp/a.clj"))))
  (testing "no file"
    (is (nil? (dv/divergence (probe-with [{:qn "a.b/p" :line 1}]
                                         [{:name "p" :type :defn :line 1}] 'a.b)
                             nil)))))

(deftest the-probe-never-throws
  (testing "a collaborator that blows up yields UNKNOWN, never an escaping error"
    (let [boom (dv/->OutlineDivergenceProbe
                (fn [_] (throw (ex-info "store down" {})))
                (fn [_] {:forms [{:name "p" :type :defn :line 1}]})
                (fn [_] 'a.b))]
      (is (nil? (dv/divergence boom "/tmp/a.clj")))))
  (testing "and a probe with no collaborators at all is UNKNOWN"
    (is (nil? (dv/divergence (dv/->OutlineDivergenceProbe nil nil nil) "/tmp/a.clj")))))

(deftest the-default-probe-is-constructible-and-safe
  (testing "building it must not throw even when nothing resolves"
    (is (some? (dv/default-divergence-probe)))
    (is (some? (dv/default-divergence-probe "hive-carto"))))
  (testing "it exposes the three injected collaborators as record fields, so a
            caller can substitute any one of them without a new constructor"
    (let [p (dv/default-divergence-probe "hive-carto")]
      (is (contains? p :rows-fn))
      (is (contains? p :outline-fn))
      (is (contains? p :ns-fn)))))
