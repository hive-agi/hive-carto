;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.cbm-vocabulary-test
  "Vocabulary accounting for the codebase-memory adapter.

   Cards 20261127230955-31fed9e8 (node labels) and 20261127230955-34a8ff4b
   (relationship types). The prior cross-backend audit
   (.dev/carto-polyglot-4-differential.md) found the adapter's fetch list was
   narrower than the engine's live vocabulary and that the difference was
   recorded NOWHERE: five labels (`Folder` `Project` `Branch` `Field`
   `Decorator`) and four edge types (`IMPLEMENTS` `OVERRIDE` `DECORATES`
   `CALL_REFERENCE`) were emitted by the engine and appeared in neither the
   ingestion tables nor the refusal tables. An edge type in that gap was
   dropped by `stamp-rel` with no `:skipped` entry at all — the dangerous
   failure mode, where a whole relation class disappears silently.

   The fixture is a RECORDED `get_graph_schema` answer (see its own header),
   so these are laws over real engine output rather than over a list someone
   maintained by hand. The assertions are written as LAWS, not as frozen
   enumerations: `every-live-label-is-classified` iterates the fixture, so a
   new engine label fails the suite instead of vanishing.

   The IMPLEMENTS semantics are pinned against upstream source, not guessed —
   see `implements-is-not-inherits`."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.promote :as promote]
            [hive-carto.cartography.scan.polyglot.schema :as schema]))

(def fixture
  (-> (io/resource "carto/polyglot/cbm-graph-schema-clojurewasm.edn")
      slurp
      edn/read-string))

(def live-labels (mapv first (:node-labels fixture)))
(def live-edge-types (mapv first (:edge-types fixture)))

;; ---------------------------------------------------------------------------
;; 4a — every node label the engine emits is accounted for
;; ---------------------------------------------------------------------------

(deftest every-live-label-is-classified
  (testing "no live label may fall outside fetched / alias / documented-skip"
    (is (= #{} (cbm/unclassified-labels live-labels))
        "an unclassified label is invisible to carto with no audit trail — that
         is exactly what `Field` and `Decorator` were before this card"))
  (testing "and the fixture is not empty, so the law cannot pass vacuously"
    (is (<= 10 (count live-labels)))))

(deftest every-canonical-label-is-classified
  (testing "the engine's DECLARED vocabulary, not just one project's output"
    ;; A recorded fixture can only exercise members that ONE project emitted.
    ;; ClojureWasm never produced `Package` or `Resource`, so the fixture law
    ;; above could not see them and returned #{} while upstream names them.
    ;; This law reads the canonical list instead, so a member carto does not
    ;; account for fails here even when no fixture on this host emits it.
    (is (= #{} (cbm/unclassified-labels cbm/canonical-node-labels))
        "an unclassified canonical label is invisible to carto with no audit trail"))
  (testing "and the canonical list is wider than the recorded fixture, or this
            law would be the fixture law wearing a different name"
    (is (seq (remove (set live-labels) cbm/canonical-node-labels))
        "canonical must name labels the fixture cannot")))

(deftest every-canonical-edge-type-is-classified
  (testing "every relationship the engine DECLARES is ingested or a stated refusal"
    (is (= #{} (cbm/unclassified-edge-types cbm/canonical-edge-types))
        "`stamp-rel` answers nil for an unlisted type, so it reaches neither
         :rows nor :skipped — no audit trail at all"))
  (testing "and the canonical list reaches past the fixture"
    (is (seq (remove (set live-edge-types) cbm/canonical-edge-types))))
  (testing "the four DIV-3 types stay ingested, not merely documented"
    (doseq [t ["IMPLEMENTS" "OVERRIDE" "DECORATES" "CALL_REFERENCE"]]
      (is (contains? cbm/rel-by-type t) (str t " must be ingested")))))

(deftest canonical-vocabulary-is-sourced-from-upstream
  (testing "the canonical lists are the engine's own, at the pinned version"
    (is (= "0.10.8" cbm/canonical-vocabulary-version))
    (is (seq cbm/canonical-node-labels))
    (is (seq cbm/canonical-edge-types)))
  (testing "IMPLEMENTS and INHERITS are both canonical and both distinct"
    (is (contains? cbm/rel-by-type "IMPLEMENTS"))
    (is (contains? cbm/rel-by-type "INHERITS"))
    (is (not= (cbm/rel-by-type "IMPLEMENTS") (cbm/rel-by-type "INHERITS")))))

(deftest each-class-names-its-members
  (testing "fetched — the labels row-spec's :label->kind declares"
    (is (= :fetched (cbm/label-classification "Function")))
    (is (= :fetched (cbm/label-classification "Method"))))
  (testing "alias — File resolves onto its Module form, never promoted"
    (is (= :alias (cbm/label-classification "File")))
    (is (not (contains? (:label->kind cbm/row-spec) "File"))
        "an alias must not also be an ingested kind or one file mints two forms"))
  (testing "skipped — emitted, refused, and the reason is readable"
    (doseq [l ["Folder" "Project" "Branch" "Field" "Decorator"]]
      (is (= :skipped (cbm/label-classification l)) (str l " must be a documented skip"))
      (is (string? (get cbm/skipped-labels l)) (str l " must carry a reason")))
    (is (= :skipped (cbm/label-classification "Field"))
        "Field is live AND was named in the card: 6 nodes on ClojureWasm")
    (is (= :skipped (cbm/label-classification "Decorator"))))
  (testing "a label nothing names is nil, never a default"
    (is (nil? (cbm/label-classification "NotALabel")))))

(deftest skipped-labels-are-shaped-like-skipped-edge-types
  (testing "the node side gets the same {name reason} table the edge side has"
    (is (map? cbm/skipped-labels))
    (is (every? string? (keys cbm/skipped-labels)))
    (is (every? #(and (string? %) (seq %)) (vals cbm/skipped-labels)))
    (testing "and the two tables are disjoint — a label is not a relation"
      (is (empty? (filter (set (keys cbm/skipped-edge-types))
                          (keys cbm/skipped-labels)))))))

(deftest alias-label-reasons-cover-the-alias-set
  (testing "every :alias-labels member has a stated reason"
    (is (every? #(contains? cbm/alias-label-reasons %) (:alias-labels cbm/row-spec))))
  (testing "and no skip reason is stated for something actually fetched"
    (is (empty? (filter (set cbm/fetched-labels) (keys cbm/skipped-labels))))))

(deftest fetched-labels-are-exactly-the-mapped-plus-alias
  (testing "the fetch list is derived, so it cannot drift from the mapping"
    (is (= (set cbm/fetched-labels)
           (into (set (keys (:label->kind cbm/row-spec)))
                 (:alias-labels cbm/row-spec))))
    (testing "and nothing documented as skipped is ever fetched"
      (is (empty? (filter (set cbm/fetched-labels) (keys cbm/skipped-labels)))))
    (testing "while the live labels we DO index are all fetched"
      (is (every? (set cbm/fetched-labels)
                  (filter #(= :fetched (cbm/label-classification %)) live-labels))))))

;; ---------------------------------------------------------------------------
;; 4b — every relationship type the engine emits is accounted for
;; ---------------------------------------------------------------------------

(deftest every-live-edge-type-is-classified
  (testing "no live relation may be neither ingested nor a documented refusal"
    (is (= #{} (cbm/unclassified-edge-types live-edge-types))
        "`stamp-rel` answers nil for these, so they never reach :rows AND never
         reach :skipped — no audit trail at all, which is DIV-3"))
  (testing "and the fixture carries the four the card named"
    (is (every? (set live-edge-types)
                ["IMPLEMENTS" "OVERRIDE" "DECORATES" "CALL_REFERENCE"]))))

(deftest the-four-named-types-are-ingested-not-just-documented
  (testing "each now reaches a normalized :rel"
    (doseq [[type rel] [["IMPLEMENTS" :implements]
                        ["OVERRIDE" :override]
                        ["DECORATES" :decorates]
                        ["CALL_REFERENCE" :call-reference]]]
      (is (= rel (get cbm/rel-by-type type)) (str type " must decode to " rel))
      (is (contains? (set schema/edge-relations) rel)
          (str rel " must be a member of the closed edge-relations set"))))
  (testing "and stamp-rel reads them off a row rather than dropping them"
    (doseq [[type rel] [["IMPLEMENTS" :implements] ["OVERRIDE" :override]
                        ["DECORATES" :decorates] ["CALL_REFERENCE" :call-reference]]]
      (is (= rel (:rel (cbm/stamp-rel {"type(c)" type})))))))

(deftest ingested-and-skipped-cannot-overlap
  (testing "a type in both tables would be fetched and declared unreadable"
    (is (empty? (filter (set (keys cbm/skipped-edge-types))
                        cbm/ingested-type-names))))
  (testing "and rel-by-type stays a bijection with the ordered fetch list"
    (is (= (count cbm/ingested-edge-types) (count cbm/rel-by-type)))
    (is (= (set cbm/ingested-type-names) (set (keys cbm/rel-by-type))))))

;; ---------------------------------------------------------------------------
;; IMPLEMENTS semantics — confirmed against upstream, not guessed
;; ---------------------------------------------------------------------------

(deftest implements-is-not-inherits
  (testing "upstream: cbm_semantic_base_edge_type (src/pipeline/pass_semantic.c)
            returns IMPLEMENTS only when the TARGET node is labelled Interface,
            else INHERITS. So they are two relations, not two spellings of one."
    (is (= :implements (get cbm/rel-by-type "IMPLEMENTS")))
    (is (= :inherits (get cbm/rel-by-type "INHERITS")))
    (is (not= (get cbm/rel-by-type "IMPLEMENTS") (get cbm/rel-by-type "INHERITS"))
        "collapsing these would erase the distinction the engine makes"))
  (testing "both widen onto carto's :implements, the native tier's own relation"
    (is (= :implements (get promote/rel->carto-relation :implements)))
    (is (= :implements (get promote/rel->carto-relation :inherits)))))

(deftest usage-is-never-widened-into-implements
  ;; EVIDENCE 20261127232137-5544a4ff / 20261127232250-5dfc78b4: on the raw
  ;; CBM Clojure fixture the Struct -> Interface relationships are emitted as
  ;; USAGE, NOT as IMPLEMENTS. Two duties follow, and this test is both:
  ;;
  ;;   1. an EXPLICIT IMPLEMENTS must be preserved with its own identity — it
  ;;      is what `cbm_semantic_base_edge_type` emits for an Interface base;
  ;;   2. an arbitrary USAGE must NOT be widened into :implements. USAGE is the
  ;;      engine's weakest signal (an identifier NAME match, see
  ;;      `promote/default-confidence`), so re-reading it as a hierarchy claim
  ;;      would invent hierarchy edges out of name collisions. Carto would report
  ;;      protocol implementations that do not exist.
  ;;
  ;; The Clojure Struct->Interface case is therefore correctly a `:usage`
  ;; relationship on this fixture rather than an `:implements` one; whether the
  ;; Python lowercase-label flattening that suppresses IMPLEMENTS is a separate
  ;; tier concern, deliberately out of scope here.
  (testing "USAGE keeps its own rel and its own carto relation"
    (is (= :usage (get cbm/rel-by-type "USAGE"))
        "removing USAGE from the fetch list would drop the widest real signal")
    (is (= :depends-on (get promote/rel->carto-relation :usage))
        "USAGE must NOT widen onto :implements")
    (is (not= :implements (get promote/rel->carto-relation :usage))))
  (testing "an explicit IMPLEMENTS survives as its own rel"
    (is (= :implements (get cbm/rel-by-type "IMPLEMENTS")))
    (is (= :implements (get promote/rel->carto-relation :implements)))
    (is (not= (get cbm/rel-by-type "USAGE") (get cbm/rel-by-type "IMPLEMENTS"))
        "the two must stay distinguishable so a consumer can filter"))
  (testing "stamp-rel never renames a USAGE row into an IMPLEMENTS one"
    (is (= :usage (:rel (cbm/stamp-rel {"type(c)" "USAGE"}))))
    (is (= :implements (:rel (cbm/stamp-rel {"type(c)" "IMPLEMENTS"})))))
  (testing "and only :inherits/:implements/:override reach the :implements relation"
    (is (= #{:inherits :implements :override}
           (into #{} (keep (fn [[rel carto]] (when (= :implements carto) rel)))
                 promote/rel->carto-relation))
        "a wider set means something was folded in that the engine did not say")))

(deftest every-relation-in-the-closed-set-has-a-carto-target
  (testing "rel->carto-relation is total over edge-relations; an unlisted rel
            would fall through to the :depends-on default at the call site and
            be indistinguishable from a deliberate one"
    (doseq [rel schema/edge-relations]
      (is (contains? promote/rel->carto-relation rel)
          (str rel " has no stated carto relation"))))
  (testing "and every ingested provider type decodes to a member of that set"
    (doseq [rel (vals cbm/rel-by-type)]
      (is (contains? (set schema/edge-relations) rel)
          (str rel " is not in edge-relations")))))

;; ---------------------------------------------------------------------------
;; fetch-edges names what it could not read
;; ---------------------------------------------------------------------------

(deftest an-unreadable-type-is-named-in-the-skip-not-just-counted
  (testing "a row whose kind no table knows is recorded, and the skip says
            WHICH kind so the gap is auditable from the scan report alone"
    (let [rows [{"a.qualified_name" "a" "b.qualified_name" "b"
                 "type(c)" "NOT_A_REAL_TYPE"}]
          {:keys [rows skipped]} (cbm/fetch-edges (constantly rows) "Function"
                                                 ["CALLS"] {:rows [] :skipped []})
          s (first skipped)]
      (is (empty? rows))
      (is (= 1 (count skipped)))
      (is (= "Function" (:label s)))
      (is (re-find #"NOT_A_REAL_TYPE|no readable relation type" (:reason s))
          "the reason must let a reader identify the unread kind"))))
