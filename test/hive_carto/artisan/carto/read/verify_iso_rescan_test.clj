;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.verify-iso-rescan-test
  "Two ways verify-isomorphism used to answer a question it had not asked.

   1. RESCAN SILENCE. `rescan-changed-files!` swallowed every failure into a
      `log/debug` and returned nil, which was also what it returned on success
      and on 'no files to scan'. When the rescan did not happen the KG never
      moved, so post-pairs == pre-pairs, the diff found nothing, and the run
      returned (r/ok {:isomorphic? true}) for a comparison it never made. The
      failure of the index to refresh was indistinguishable from a clean graph.

   2. FABRICATED BASELINE. Branch mode takes its pre-refactor baseline from the
      stored KG. An anchor the index never held has no baseline at all — yet
      every edge leaving it showed up in the post graph and was charged as
      `:iso/new-edge`, a defect report against an edge that may have been in
      the source all along.

   Both now answer with a typed refusal the caller CANNOT fold into success:
   :iso/index-not-refreshed and :iso/baseline-incomplete are r/err values
   carrying `:isomorphic? :unverified` — never true, never a confirmed
   :iso/not-isomorphic."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.verify-iso :as verify-iso]))

;; =============================================================================
;; Harness
;; =============================================================================

(defmacro ^:private with-iso-mocks
  "Bind the cold KG + rescan seams `verify-isomorphism` reaches through.

   qn->id-sym   — map qn -> entry id. A qn ABSENT from it does not resolve,
                  which is exactly 'the index holds no entry for this anchor'.
   stages-sym   — vec of `[from to]` pair-sets handed to `collect-post-edges`
                  in call order. Branch mode calls it twice (baseline, then
                  post-rescan rebuild), legacy mode once.
   requires-sym — map caller-ns -> #{required-ns}.
   scan-sym     — the fn `try-resolve` hands back for
                  `cartography.scan/scan-files!`; nil models an unresolvable
                  scan entry point."
  [qn->id-sym stages-sym requires-sym scan-sym & body]
  `(let [qn->id#   ~qn->id-sym
         stages#   (vec ~stages-sym)
         requires# ~requires-sym
         scan#     ~scan-sym
         calls#    (atom -1)]
     (with-redefs
       [hive-carto.artisan.carto.read.resolve/run-budgeted
        (fn [_stage# thunk# _timeout#] (thunk#))

        hive-carto.artisan.carto.read.resolve/resolve-qn-raw
        (fn [qn# _proj#]
          (when-let [eid# (get qn->id# qn#)]
            {:qn qn# :entry-id eid#}))

        hive-carto.artisan.carto.read.resolve/try-resolve
        (fn [sym#]
          (when (= sym# 'hive-carto.cartography.scan/scan-files!) scan#))

        hive-carto.artisan.carto.read.verify-iso/collect-post-edges
        (fn [_qns# _proj#]
          (nth stages# (min (swap! calls# inc) (dec (count stages#)))))

        hive-carto.artisan.carto.read.verify-iso/read-file-requires
        (fn [ns# _proj#] (get requires# ns#))]
       ~@body)))

(def ^:private ok-scan
  "A `scan-files!` that indexed the file it was handed."
  (fn [_] {:snippets 3 :edges 5 :updated-files 1 :errors [] :warnings []}))

;; shop.orders/a -> shop.orders/b and -> shop.util/log, every require in place.
(def ^:private qn->id
  {"shop.orders/a" "id-a"
   "shop.orders/b" "id-b"
   "shop.orders/c" "id-c"
   "shop.util/log" "id-util"})

(def ^:private identity-pairs
  #{["shop.orders/a" "shop.orders/b"]
    ["shop.orders/a" "shop.util/log"]})

(def ^:private identity-pre-graph
  [{:from "shop.orders/a" :to "shop.orders/b"}
   {:from "shop.orders/a" :to "shop.util/log"}])

(def ^:private full-requires
  {"shop.orders" #{"shop.util"}
   "shop.util"   #{}
   "shop.new"    #{"shop.orders"}})

(defn- verify-with-scan
  "Legacy pre-graph run whose pre and post edge sets are IDENTICAL. Absent the
   rescan gate this is the textbook clean compare: (r/ok {:isomorphic? true}).
   Whatever it returns is therefore attributable to the rescan alone."
  [scan-fn opts]
  (with-iso-mocks qn->id [identity-pairs] full-requires scan-fn
    (verify-iso/verify-isomorphism
     (merge {:pre-graph     identity-pre-graph
             :changed-files ["/tmp/shop/orders.clj"]
             :scope         "test"}
            opts))))

;; =============================================================================
;; 1. A rescan that did not run is not a clean graph
;; =============================================================================

(deftest a-rescan-that-threw-refuses-instead-of-passing
  (testing "scan-files! throws: pre-fix the exception went to log/debug, the
            identical pre/post sets diffed clean and the caller was handed
            (r/ok {:isomorphic? true}) for a graph nobody rebuilt"
    (let [r (verify-with-scan (fn [_] (throw (ex-info "kondo died" {}))) {})]
      (is (not (contains? r :ok))
          "the caller must not be able to read this as an ok Result")
      (is (= :iso/index-not-refreshed (:error r)))
      (is (= :unverified (:isomorphic? r))
          "never true (nothing was compared) and never false (nothing is broken)")
      (is (true? (:verify-inconclusive? r)))
      (is (= :failed (get-in r [:rescan :status])))
      (is (= :scan-threw (get-in r [:rescan :reason])))
      (is (= "kondo died" (get-in r [:rescan :message])))
      (is (string? (:warning r)) "the report states the index was not refreshed"))))

(deftest an-unresolvable-scan-entry-point-refuses
  (testing "no cartography.scan/scan-files! on the classpath: the run cannot
            refresh the index, so it cannot certify one"
    (let [r (verify-with-scan nil {})]
      (is (not (contains? r :ok)))
      (is (= :iso/index-not-refreshed (:error r)))
      (is (= :unavailable (get-in r [:rescan :status])))
      (is (= :scan-entry-point-unresolved (get-in r [:rescan :reason]))))))

(deftest a-scan-reporting-errors-refuses
  (testing "scan-files! returns its documented {:errors [...]} shape: a scan
            that reported errors did not index the files"
    (let [r (verify-with-scan
             (fn [_] {:snippets 0 :edges 0 :updated-files 0
                      :errors ["lsp sidecar unavailable"] :warnings []})
             {})]
      (is (not (contains? r :ok)))
      (is (= :iso/index-not-refreshed (:error r)))
      (is (= :failed (get-in r [:rescan :status])))
      (is (= :scan-errors (get-in r [:rescan :reason])))
      (is (= ["lsp sidecar unavailable"] (get-in r [:rescan :errors]))))))

(deftest an-unrecognised-scan-result-refuses
  (testing "scan-files! answers something that is not its result map (nil from
            a stub, a future, a changed contract): UNKNOWN is the strict
            branch — it is never read as a scan that worked"
    (let [r (verify-with-scan (fn [_] nil) {})]
      (is (not (contains? r :ok)))
      (is (= :iso/index-not-refreshed (:error r)))
      (is (= :failed (get-in r [:rescan :status])))
      (is (= :unrecognized-scan-result (get-in r [:rescan :reason]))))))

(deftest a-clean-rescan-lets-the-diff-stand
  (testing "the rescan gate only fires on a rescan that did not run — a clean
            one still yields the ordinary verdict, with the scan's own numbers
            attached as provenance"
    (let [r (verify-with-scan ok-scan {})]
      (is (contains? r :ok))
      (is (true? (get-in r [:ok :isomorphic?])))
      (is (= :ok (get-in r [:ok :rescan :status])))
      (is (= 1 (get-in r [:ok :rescan :updated-files]))))))

(deftest a-rescan-that-indexed-nothing-refuses
  (testing "scan-files! reports success having collected ZERO snippets for the
            files it was handed: discovery attributed none of them, so the edge
            sweep retracted nothing and the post graph is still the pre graph.
            A success's shape is not a success."
    (let [r (verify-with-scan
             (fn [_] {:snippets 0 :edges 0 :updated-files 0
                      :errors [] :warnings []})
             {})]
      (is (not (contains? r :ok)))
      (is (= :iso/index-not-refreshed (:error r)))
      (is (= :failed (get-in r [:rescan :status])))
      (is (= :zero-work-rescan (get-in r [:rescan :reason])))))
  (testing "a scan that updated files is clean even with no new snippets —
            an edit that changes no form still refreshes the index"
    (let [r (verify-with-scan
             (fn [_] {:snippets 0 :edges 0 :updated-files 2
                      :errors [] :warnings []})
             {})]
      (is (contains? r :ok))
      (is (= :ok (get-in r [:ok :rescan :status])))))
  (testing "a scan result that reports no counts at all is not charged as
            zero-work — only an explicit zero is evidence of doing nothing"
    (let [r (verify-with-scan (fn [_] {}) {})]
      (is (contains? r :ok))
      (is (= :ok (get-in r [:ok :rescan :status]))))))

(deftest no-changed-files-is-not-a-failed-rescan
  (testing "nothing changed on disk, so the stored index IS the current one:
            :not-requested, not :failed"
    (with-iso-mocks qn->id [identity-pairs] full-requires nil
      (let [r (verify-iso/verify-isomorphism
               {:pre-graph     identity-pre-graph
                :changed-files []
                :scope         "test"})]
        (is (contains? r :ok))
        (is (true? (get-in r [:ok :isomorphic?])))
        (is (= :not-requested (get-in r [:ok :rescan :status])))))))

(deftest the-skip-rescan-opt-out-survives-but-is-named
  (testing ":skip-rescan? is the caller's documented assertion that they
            already rescanned — honored, and never spelled the same way as a
            scan this run performed"
    (let [r (verify-with-scan (fn [_] (throw (ex-info "never called" {})))
                              {:skip-rescan? true})]
      (is (contains? r :ok))
      (is (true? (get-in r [:ok :isomorphic?])))
      (is (= :skipped-by-caller (get-in r [:ok :rescan :status]))))))

;; =============================================================================
;; 2. An anchor with no baseline cannot be shown to have gained an edge
;; =============================================================================

(def ^:private indexed-only
  "shop.new/helper is deliberately absent: the index never held it, so it has
   no pre-refactor baseline."
  {"shop.orders/a" "id-a"
   "shop.orders/b" "id-b"
   "shop.util/log" "id-util"})

(deftest an-edge-from-an-unindexed-anchor-is-not-charged-as-new
  (testing "the anchor carried no KG entry before the rescan, so 'this edge is
            new' is unprovable — pre-fix it was reported as a confirmed
            :iso/not-isomorphic with the edge in :new-edges"
    (with-iso-mocks indexed-only
      [#{["shop.orders/a" "shop.orders/b"]}
       #{["shop.orders/a" "shop.orders/b"]
         ["shop.new/helper" "shop.orders/b"]}]
      full-requires ok-scan
      (let [r (verify-iso/verify-isomorphism
               {:anchor-qns    #{"shop.orders/a" "shop.new/helper"}
                :changed-files ["/tmp/shop/new.clj"]
                :scope         "test"})]
        (is (= :iso/baseline-incomplete (:error r))
            "an abstention category, not a confirmed structural fault")
        (is (not (contains? r :ok))
            "unprovable is still not verified — the gate must stay shut")
        (is (= :unverified (:isomorphic? r)))
        (is (true? (:verify-inconclusive? r)))
        (is (= ["shop.new/helper"] (:unindexed-anchors r))
            "the report names the anchor whose baseline was fabricated")
        (is (= [{:caller "shop.new/helper" :callee "shop.orders/b"}]
               (:unprovable-new-edges r)))
        (is (empty? (:new-edges r))
            "the phantom is never charged as a defect the caller introduced")))))

(deftest an-edge-from-an-indexed-anchor-is-still-a-confirmed-fault
  (testing "the guard is scoped to anchors with no baseline: a real undeclared
            edge from an anchor the index DID hold still fails as
            :iso/not-isomorphic"
    (with-iso-mocks qn->id
      [#{["shop.orders/a" "shop.orders/b"]}
       #{["shop.orders/a" "shop.orders/b"]
         ["shop.orders/c" "shop.orders/b"]}]
      full-requires ok-scan
      (let [r (verify-iso/verify-isomorphism
               {:anchor-qns    #{"shop.orders/a" "shop.orders/c"}
                :changed-files ["/tmp/shop/orders.clj"]
                :scope         "test"})]
        (is (= :iso/not-isomorphic (:error r)))
        (is (false? (:isomorphic? r)))
        (is (= [{:caller "shop.orders/c" :callee "shop.orders/b"}]
               (:new-edges r)))
        (is (empty? (:unprovable-new-edges r)))
        (is (empty? (:unindexed-anchors r)))))))

(deftest a-phantom-never-dilutes-a-real-fault
  (testing "one provable new edge + one missing require + one phantom: the run
            stays a CONFIRMED :iso/not-isomorphic, and the phantom sits in
            :unprovable-new-edges instead of padding the fault list"
    (with-iso-mocks indexed-only
      [#{["shop.orders/a" "shop.orders/b"]}
       #{["shop.orders/a" "shop.orders/b"]
         ["shop.orders/a" "shop.util/log"]
         ["shop.new/helper" "shop.orders/b"]}]
      {"shop.orders" #{}                ;; does NOT require shop.util -> fault
       "shop.util"   #{}
       "shop.new"    #{"shop.orders"}}
      ok-scan
      (let [r (verify-iso/verify-isomorphism
               {:anchor-qns    #{"shop.orders/a" "shop.new/helper"}
                :changed-files ["/tmp/shop/orders.clj"]
                :scope         "test"})]
        (is (= :iso/not-isomorphic (:error r))
            "a real fault is present, so the verdict is confirmed, not abstained")
        (is (false? (:isomorphic? r)))
        (is (= [{:caller "shop.orders/a" :callee "shop.util/log"}]
               (:new-edges r))
            "only the provable addition is charged")
        (is (= [{:caller "shop.new/helper" :callee "shop.orders/b"}]
               (:unprovable-new-edges r)))
        (is (some #(and (= "shop.orders" (:ns %)) (= "shop.util" (:needs %)))
                  (:missing-requires r)))))))

(deftest a-failed-rescan-outranks-the-baseline-verdict
  (testing "when the index was never refreshed there is no post graph to
            partition at all: the run says so rather than reporting faults it
            cannot justify"
    (with-iso-mocks indexed-only
      [#{["shop.orders/a" "shop.orders/b"]}
       #{["shop.orders/a" "shop.orders/b"]
         ["shop.new/helper" "shop.orders/b"]}]
      full-requires (fn [_] {:errors ["edge write failed"]})
      (let [r (verify-iso/verify-isomorphism
               {:anchor-qns    #{"shop.orders/a" "shop.new/helper"}
                :changed-files ["/tmp/shop/new.clj"]
                :scope         "test"})]
        (is (= :iso/index-not-refreshed (:error r)))
        (is (= :unverified (:isomorphic? r)))
        (is (nil? (:new-edges r))
            "no fault bags at all — none of them would be attributable")))))
