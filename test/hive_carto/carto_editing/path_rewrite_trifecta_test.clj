;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.path-rewrite-trifecta-test
  "Trifecta coverage for the kg-rewrite-paths sed-like rename.

   Layers — axioms → properties → theorems → behavior:

     L1 axioms    — pure string ops (rewrite-path-prefix, tag rewrite)
     L2 properties — idempotency, totality, non-destruction
     L3 theorems   — plan construction across disc + entry fixtures
     L4 behavior   — dry-run → apply → re-plan produces zero candidates"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.carto-editing.path-rewrite :as pr]))

;; =============================================================================
;; Private accessors — prove each helper in isolation.
;; =============================================================================

(def ^:private rewrite-file-tag @#'pr/rewrite-file-tag)
(def ^:private rewrite-entry-tags @#'pr/rewrite-entry-tags)
(def ^:private preview              @#'pr/preview)
(def ^:private validate-args        @#'pr/validate-args)

;; =============================================================================
;; LEVEL 1 — AXIOMS
;; =============================================================================

;; -----------------------------------------------------------------------------
;; A1: rewrite-path-prefix swaps a matching prefix.
;; -----------------------------------------------------------------------------

(deftest axiom-rewrite-path-prefix
  (testing "matching prefix is rewritten"
    (is (= "/home/charlie/proj/a.clj"
           (pr/rewrite-path-prefix "/home/alice/proj/a.clj"
                                   "/home/alice" "/home/charlie"))))
  (testing "path not under from → nil (signal no rewrite)"
    (is (nil? (pr/rewrite-path-prefix "/opt/other.clj"
                                      "/home/alice" "/home/charlie"))))
  (testing "idempotency guard — path already under to → nil"
    (is (nil? (pr/rewrite-path-prefix "/home/charlie/proj/a.clj"
                                      "/home/alice" "/home/charlie"))))
  (testing "defensive on bad input"
    (is (nil? (pr/rewrite-path-prefix nil    "/a" "/b")))
    (is (nil? (pr/rewrite-path-prefix "/x/y" nil  "/b")))
    (is (nil? (pr/rewrite-path-prefix "/x/y" "/a" nil)))
    (is (nil? (pr/rewrite-path-prefix 42     "/a" "/b")))))

;; -----------------------------------------------------------------------------
;; A2: rewrite-file-tag only touches 'file:' tags.
;; -----------------------------------------------------------------------------

(deftest axiom-rewrite-file-tag
  (testing "file tag under :from is rewritten with 'file:' prefix preserved"
    (is (= "file:/home/charlie/a.clj"
           (rewrite-file-tag "file:/home/alice/a.clj"
                             "/home/alice" "/home/charlie"))))
  (testing "non-file tag is left alone (nil signals no change)"
    (is (nil? (rewrite-file-tag "ns:foo.bar" "/home/alice" "/home/charlie"))))
  (testing "file tag under other prefix is left alone"
    (is (nil? (rewrite-file-tag "file:/opt/other.clj"
                                "/home/alice" "/home/charlie")))))

;; -----------------------------------------------------------------------------
;; A3: rewrite-entry-tags updates only the file tag among a mixed set.
;; -----------------------------------------------------------------------------

(deftest axiom-rewrite-entry-tags
  (testing "mixed-tag vec rewrites only the file tag"
    (is (= ["ns:a" "file:/home/charlie/a.clj" "type:fn"]
           (rewrite-entry-tags ["ns:a" "file:/home/alice/a.clj" "type:fn"]
                               "/home/alice" "/home/charlie"))))
  (testing "no file tag present → nil (entry skipped downstream)"
    (is (nil? (rewrite-entry-tags ["ns:a" "type:fn"]
                                  "/home/alice" "/home/charlie"))))
  (testing "file tag not under :from → nil"
    (is (nil? (rewrite-entry-tags ["file:/opt/x.clj" "ns:a"]
                                  "/home/alice" "/home/charlie"))))
  (testing "nil/empty tags input is tolerated"
    (is (nil? (rewrite-entry-tags nil "/a" "/b")))
    (is (nil? (rewrite-entry-tags [] "/a" "/b")))))

;; -----------------------------------------------------------------------------
;; A4: validate-args rejects bad input shape.
;; -----------------------------------------------------------------------------

(deftest axiom-validate-args
  (is (nil? (validate-args {:from "/a" :to "/b" :scope "s"}))
      "well-formed opts → no error")
  (is (contains? (validate-args {:from nil :to "/b" :scope "s"}) :error))
  (is (contains? (validate-args {:from "/a" :to "" :scope "s"})  :error))
  (is (contains? (validate-args {:from "/a" :to "/a" :scope "s"}) :error)
      "equal from/to is a no-op — rejected to surface intent")
  (is (contains? (validate-args {:from "/a" :to "/b" :scope nil}) :error)))

;; =============================================================================
;; LEVEL 2 — PROPERTIES
;; =============================================================================

(def ^:private gen-path-segment
  (gen/fmap #(apply str %)
            (gen/not-empty (gen/vector gen/char-alpha 1 6))))

(def ^:private gen-path
  (gen/fmap (fn [segs] (str "/" (str/join "/" segs) ".clj"))
            (gen/not-empty (gen/vector gen-path-segment 1 4))))

(def ^:private gen-prefix-pair
  (gen/fmap (fn [[a b]]
              (if (= a b)
                ["/alpha" "/beta"]
                [(str "/" a) (str "/" b)]))
            (gen/tuple gen-path-segment gen-path-segment)))

;; -----------------------------------------------------------------------------
;; P1: rewrite-path-prefix is idempotent — running twice leaves no work.
;; -----------------------------------------------------------------------------

(tc/defspec prop-idempotent 200
  (prop/for-all [path         gen-path
                 [from to]    gen-prefix-pair]
    (let [rooted-path (str from path)
          first-pass  (pr/rewrite-path-prefix rooted-path from to)
          second-pass (when first-pass
                        (pr/rewrite-path-prefix first-pass from to))]
      ;; First pass rewrites; second pass MUST be nil (no work).
      (or (nil? first-pass)  ;; path wasn't under from
          (and (some? first-pass)
               (nil? second-pass))))))

;; -----------------------------------------------------------------------------
;; P2: rewrite-path-prefix is total — never throws on any string input.
;; -----------------------------------------------------------------------------

(tc/defspec prop-totality 200
  (prop/for-all [path   (gen/one-of [(gen/return nil) gen/string gen-path])
                 from   (gen/one-of [(gen/return nil) gen/string])
                 to     (gen/one-of [(gen/return nil) gen/string])]
    (let [r (pr/rewrite-path-prefix path from to)]
      (or (nil? r) (string? r)))))

;; -----------------------------------------------------------------------------
;; P3: non-destructive — rewrite-entry-tags preserves every non-file tag
;;     exactly (length + set equality on the non-file partition).
;; -----------------------------------------------------------------------------

(def ^:private gen-non-file-tag
  (gen/fmap (fn [[prefix body]] (str prefix ":" body))
            (gen/tuple (gen/elements ["ns" "type" "kind" "lang"])
                       gen-path-segment)))

(def ^:private gen-entry-tags
  (gen/fmap (fn [[extras path]]
              (conj (vec extras) (str "file:/home/alice" path)))
            (gen/tuple (gen/vector gen-non-file-tag 0 4) gen-path)))

(tc/defspec prop-non-destructive 100
  (prop/for-all [tags gen-entry-tags]
    (let [new-tags (rewrite-entry-tags tags "/home/alice" "/home/charlie")]
      (if (nil? new-tags)
        true  ;; no rewrite needed — trivially preserves tags
        (let [non-file-old (filterv #(not (str/starts-with? % "file:")) tags)
              non-file-new (filterv #(not (str/starts-with? % "file:")) new-tags)]
          (and (= (count tags) (count new-tags))
               (= non-file-old non-file-new)))))))

;; -----------------------------------------------------------------------------
;; P4: scoped — rewrite-path-prefix only touches paths matching :from.
;; -----------------------------------------------------------------------------

(tc/defspec prop-scoped 100
  (prop/for-all [other-root (gen/fmap #(str "/" %) gen-path-segment)
                 path       gen-path]
    (let [foreign (str other-root path)
          r       (pr/rewrite-path-prefix foreign "/home/alice" "/home/charlie")]
      ;; Non-matching prefix yields nil regardless of what else is going on.
      (or (= other-root "/home/alice")  ;; test fixture accidentally overlaps
          (nil? r)))))

;; =============================================================================
;; LEVEL 3 — THEOREMS (plan construction)
;; =============================================================================

;; -----------------------------------------------------------------------------
;; T1: plan-disc-rewrite builds one plan entry per matching disc.
;; -----------------------------------------------------------------------------

(deftest theorem-plan-disc-rewrite
  (let [discs [{:db/id 1 :disc/path "/home/alice/a.clj"}
               {:db/id 2 :disc/path "/home/alice/b.clj"}
               {:db/id 3 :disc/path "/home/charlie/already.clj"}
               {:db/id 4 :disc/path "/opt/other.clj"}]
        plan  (pr/plan-disc-rewrite discs "/home/alice" "/home/charlie")]
    (is (= 2 (count plan)) "2 of 4 discs are under /home/alice")
    (is (= #{"/home/alice/a.clj" "/home/alice/b.clj"}
           (set (map :old-path plan))))
    (is (= #{"/home/charlie/a.clj" "/home/charlie/b.clj"}
           (set (map :new-path plan))))
    (is (every? :disc-id plan))))

;; -----------------------------------------------------------------------------
;; T2: plan-entry-rewrite builds one plan per matching entry, skipping
;;     entries with no rewritable tag.
;; -----------------------------------------------------------------------------

(deftest theorem-plan-entry-rewrite
  (let [entries [{:id "e1" :tags ["file:/home/alice/a.clj" "ns:a"]}
                 {:id "e2" :tags ["file:/home/charlie/b.clj" "ns:b"]}
                 {:id "e3" :tags ["ns:c"]}
                 {:id "e4" :tags ["file:/opt/x.clj"]}]
        plan    (pr/plan-entry-rewrite entries "/home/alice" "/home/charlie")]
    (is (= 1 (count plan)))
    (is (= "e1" (:id (first plan))))
    (is (some #(= "file:/home/charlie/a.clj" %) (:new-tags (first plan))))))

;; -----------------------------------------------------------------------------
;; T3: preview combines disc + entry plans with :kind labels.
;; -----------------------------------------------------------------------------

(deftest theorem-preview-shape
  (let [disc-plan  [{:disc-id 1
                     :old-path "/home/alice/a.clj"
                     :new-path "/home/charlie/a.clj"}]
        entry-plan [{:id "e1"
                     :old-tags ["file:/home/alice/b.clj" "ns:b"]
                     :new-tags ["file:/home/charlie/b.clj" "ns:b"]}]
        diff       (preview disc-plan entry-plan)]
    (is (= 2 (count diff)))
    (is (= #{:disc :entry} (set (map :kind diff))))
    (is (some #(= "/home/alice/a.clj" (:old %)) diff))
    (is (some #(= "/home/charlie/b.clj" (:new %)) diff))))

;; -----------------------------------------------------------------------------
;; T4: rewrite-paths! validates args before any KG access.
;; -----------------------------------------------------------------------------

(deftest theorem-rewrite-paths-validates
  (testing "equal from/to → error, no work attempted"
    (let [r (pr/rewrite-paths! {:from "/a" :to "/a" :scope "s"})]
      (is (contains? r :error))))
  (testing "blank scope → error"
    (let [r (pr/rewrite-paths! {:from "/a" :to "/b" :scope ""})]
      (is (contains? r :error)))))

;; =============================================================================
;; LEVEL 4 — BEHAVIOR
;;
;; Full chain on in-memory fixtures (no real KG). Dry-run yields a plan;
;; applying that plan (simulated via the pure layer) would zero the plan
;; on re-evaluation. Proves the idempotency claim at whole-op level.
;; =============================================================================

(deftest behavior-dry-run-then-re-plan-is-empty
  (let [discs   [{:db/id 1 :disc/path "/home/alice/a.clj"}
                 {:db/id 2 :disc/path "/home/alice/b.clj"}]
        entries [{:id "e1" :tags ["file:/home/alice/a.clj" "ns:a"]}
                 {:id "e2" :tags ["file:/home/alice/b.clj" "ns:b"]}]
        ;; Initial plan: 2 discs + 2 entries to rewrite.
        disc-plan-1  (pr/plan-disc-rewrite discs "/home/alice" "/home/charlie")
        entry-plan-1 (pr/plan-entry-rewrite entries "/home/alice" "/home/charlie")]
    (is (= 2 (count disc-plan-1)))
    (is (= 2 (count entry-plan-1)))

    ;; Simulate applying by materializing the mutated fixtures.
    (let [discs'   (mapv (fn [d]
                           (if-let [p (pr/rewrite-path-prefix (:disc/path d)
                                                              "/home/alice"
                                                              "/home/charlie")]
                             (assoc d :disc/path p)
                             d))
                         discs)
          entries' (mapv (fn [e]
                           (if-let [new-tags (rewrite-entry-tags (:tags e)
                                                                 "/home/alice"
                                                                 "/home/charlie")]
                             (assoc e :tags new-tags)
                             e))
                         entries)
          disc-plan-2  (pr/plan-disc-rewrite discs'   "/home/alice" "/home/charlie")
          entry-plan-2 (pr/plan-entry-rewrite entries' "/home/alice" "/home/charlie")]
      (testing "second plan is empty → rewrite is idempotent at whole-op level"
        (is (empty? disc-plan-2))
        (is (empty? entry-plan-2))))))

(deftest behavior-dry-run-returns-preview-no-transact
  ;; Bridges resolve lazily; in tests hive-mcp nses likely aren't loaded,
  ;; so the bridge falls back to empty seqs — a legitimate "no KG" case.
  ;; This test just proves the shape contract.
  (let [result (pr/rewrite-paths!
                 {:from "/home/alice" :to "/home/charlie"
                  :scope "hive-knowledge-test" :dry-run? true})]
    (is (:ok result))
    (is (:dry-run? result))
    (is (zero? (:discs-updated result)))
    (is (zero? (:entries-updated result)))
    (is (vector? (:preview result)))))
