;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.ns-context-test
  "One builder for {:ns-name :aliases :refers}, and a gate that keeps it one.

   Three copies existed ([CARTO-NIH]). A divergence between them produces WRONG
   EDGES rather than missing ones, so the gate is a DIFFERENTIAL: every
   source-based builder must agree on a corpus, and the inventory is DERIVED by
   walking (all-ns) rather than transcribed — a transcribed list stops firing
   the moment someone adds the copy it was written to prevent."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.ns-context :as nsctx]
            [hive-carto.cartography.scan.render.recognize :as recognize]
            [hive-carto.candidate.mallify.static.resolve :as mresolve]
            [hive-carto.cartography.scan.alias-edge :as alias-edge]))

;; ---------------------------------------------------------------------------
;; Corpus — the cases the three copies disagreed on, plus the ordinary one.
;; ---------------------------------------------------------------------------

(def ^:private corpus
  {:ordinary
   "(ns acme.core (:require [clojure.string :as str] [acme.dep :refer [f g]]))"

   :alias-and-refer-together
   "(ns acme.core (:require [acme.dep :as d :refer [f]]))"

   :no-alias
   "(ns acme.core (:require [acme.dep]))"

   :prefix-list
   "(ns acme.core (:require [acme [one :as o] [two :as t]]))"

   :no-ns-form
   "(defn orphan [] 1)"

   :unparseable
   "(ns acme.core (:require [broken"

   :empty
   ""})

;; ---------------------------------------------------------------------------
;; Inventory — DERIVED, not transcribed
;; ---------------------------------------------------------------------------

(def ^:private exempt
  "Builders that legitimately are NOT projections of cartography.ns-context,
   each with the reason. An exemption without a reason rots into a skip list.

   EMPTY since [CARTO-NIH] item 3 folded the last one. Its exemption claimed
   `scan.alias-edge/forms->ns-context` could not be folded because it took
   already-read forms and because it handled :as-alias where the source path did
   not. Both were measured false: `source->def-aliases` had `source` in scope all
   along, and `hive-shape.parse.meta/parse-require-dep` reads :as-alias into the
   same `:as` slot. Folding it also FIXED a prefix-list miss — see
   `alias-edge-resolves-prefix-list-aliases` below."
  {})

(defn- source-ns-context-vars
  "Every hive-carto var named `ns-context`, found by walking the loaded
   namespaces. Derived so a NEW copy shows up here without anyone updating a
   list."
  []
  (->> (all-ns)
       (filter #(clojure.string/starts-with? (str (ns-name %)) "hive-carto."))
       (mapcat (fn [n] (map (fn [[sym v]] [(symbol (str (ns-name n)) (str sym)) v])
                            (ns-publics n))))
       (filter (fn [[sym _]] (= "ns-context" (name sym))))
       (into {})))

(deftest every-source-builder-is-accounted-for
  (let [found (set (keys (source-ns-context-vars)))]
    (testing "the two known projections are present — non-vacuity: an empty
              inventory would make the differential below assert nothing"
      (is (contains? found 'hive-carto.cartography.scan.render.recognize/ns-context))
      (is (contains? found 'hive-carto.candidate.mallify.static.resolve/ns-context))
      (is (contains? found 'hive-carto.cartography.ns-context/ns-context)))
    (testing "and nothing else defines one without declaring why"
      (let [undeclared (remove (set (keys exempt)) found)
            known      '#{hive-carto.cartography.ns-context/ns-context
                          hive-carto.cartography.scan.render.recognize/ns-context
                          hive-carto.candidate.mallify.static.resolve/ns-context}]
        (is (empty? (remove known undeclared))
            (str "a new ns-context builder appeared: "
                 (pr-str (remove known undeclared))
                 " — make it a projection of cartography.ns-context, or add it "
                 "to `exempt` with the reason it cannot be"))))))

(deftest exemptions-name-something-real
  ;; The other direction: an exemption for a var that no longer exists is a
  ;; ghost, and ghosts make the list unreadable. requiring-resolve, not
  ;; resolve — the exempt var is private and its ns is not otherwise loaded
  ;; here, so plain resolve reports a live var as missing.
  (doseq [[sym reason] exempt]
    (is (some? (requiring-resolve sym))
        (str "exempt names a missing var: " sym))
    (is (seq reason) (str "exemption without a reason: " sym))))

(deftest alias-edge-resolves-prefix-list-aliases
  (testing "folding scan.alias-edge onto the one builder GAINED prefix-list
            resolution — its private require-spec reader saw (prefix [a :as x])
            as nothing, so a re-export through such an alias emitted no edge at
            all. This is the behaviour the dedup bought, not merely code removed."
    (let [source (str "(ns acme.core (:require (clojure [string :as s])))\n"
                      "(def upper s/upper-case)")]
      (is (= [{:from-qn "acme.core/upper" :to-qn "clojure.string/upper-case"}]
             (mapv #(select-keys % [:from-qn :to-qn])
                   (alias-edge/source->def-aliases source 'acme.core))))))

  (testing "and :as-alias still resolves, which the old exemption claimed the
            source path could not do"
    (let [source (str "(ns acme.core (:require [other.ns :as-alias o]))\n"
                      "(def re-export o/thing)")]
      (is (= [{:from-qn "acme.core/re-export" :to-qn "other.ns/thing"}]
             (mapv #(select-keys % [:from-qn :to-qn])
                   (alias-edge/source->def-aliases source 'acme.core)))))))

;; ---------------------------------------------------------------------------
;; Differential — the load-bearing gate
;; ---------------------------------------------------------------------------

(deftest all-source-builders-agree-on-the-corpus
  (doseq [[label source] corpus]
    (let [canonical (nsctx/ns-context source)]
      (is (= canonical (recognize/ns-context source))
          (str "recognize diverged on " label))
      (is (= canonical (mresolve/ns-context source))
          (str "mallify.static.resolve diverged on " label)))))

;; ---------------------------------------------------------------------------
;; The contract itself
;; ---------------------------------------------------------------------------

(deftest it-is-total
  (testing "no ns form, unparseable source, and empty all yield the empty shape
            rather than throwing — a scan must not die on one odd file"
    (doseq [k [:no-ns-form :unparseable :empty]]
      (is (= {:ns-name nil :aliases {} :refers {}}
             (nsctx/ns-context (corpus k)))
          (str k " must degrade, not throw"))))
  (testing "nil source"
    (is (= {:ns-name nil :aliases {} :refers {}} (nsctx/ns-context nil)))))

(deftest aliases-and-refers-are-both-carried
  ;; hive-shape's own ns-alias-map drops :refers, which is why every consumer
  ;; re-derived this. Losing them again would silently drop refer-edges.
  ;;
  ;; Both maps are keyed by STRING. Every docstring in the three original
  ;; copies said {sym->ns}; measured via `carto understand`, it is
  ;; {"f" "acme.dep"}. The wrong docstring is what this assertion pins.
  (let [{:keys [ns-name aliases refers]} (nsctx/ns-context (corpus :ordinary))]
    (is (= "acme.core" ns-name))
    (is (= "clojure.string" (get aliases "str")))
    (is (= "acme.dep" (get refers "f")))
    (is (= "acme.dep" (get refers "g")))
    (testing "and NOT keyed by symbol — the shape the docstrings claimed"
      (is (nil? (get refers 'f))))))

(deftest a-blank-alias-is-not-an-alias
  ;; The one real divergence between the two originals: `(:as req)` truthiness
  ;; accepts "" and records {"" -> ns}; `(seq as)` rejects it. The stricter
  ;; reading won, so a malformed require cannot mint an empty-string alias.
  (let [ctx (nsctx/ns-context "(ns acme.core (:require [acme.dep :as d]))")]
    (is (= "acme.dep" (get (:aliases ctx) "d")))
    (is (not (contains? (:aliases ctx) "")))))
