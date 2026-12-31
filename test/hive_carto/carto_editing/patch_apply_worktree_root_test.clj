;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.patch-apply-worktree-root-test
  "[CARTO-WORKTREE-APPLY] An explicit `:root` RE-ANCHORS containment. It never
   turns containment off.

   A structural edit aimed at a detached git worktree used to be refused
   :patch/outside-scope, because containment anchored on the SCOPE's canonical
   project root and a worktree path never lives under it. `:root` swaps the
   anchor -- and the swap is only sound if all six of these hold together:

     W1 a path under the supplied :root applies
     W2 the SAME path with NO :root is still refused :patch/outside-scope
     W3 a path outside the supplied :root -- even one legal under the scope --
        is still refused :patch/outside-scope
     W4 a qn-only op under a :root is refused :patch/file-missing: its file
        would be resolved through the SCOPED index, i.e. back inside the
        canonical project the worktree exists to stay out of
     W5 a :root naming no directory is REFUSED, never quietly downgraded to
        scope containment
     W6 the isomorphism gate abstains and SAYS so -- :verify-skipped, and no
        :verified? key at all, because a PRESENT :verified? is what
        operation-events reads as 'this check ran'."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.java.io :as io]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as pa]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(defn- temp-dir
  "Fresh canonical temp directory carrying a src/ child."
  [prefix]
  (let [d (java.io.File/createTempFile prefix "")]
    (.delete d)
    (.mkdirs (io/file d "src"))
    (.getCanonicalFile d)))

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(defn- create-patch
  "A :patch/create-file op aimed at `target`."
  [^java.io.File target]
  (patch/carto-patch :patch/create-file
                     {:file (.getPath target)
                      :ns-form "(ns worktree.demo)\n"}))

;; =============================================================================
;; W1 / W2 / W3 -- the anchor swap, and what it must NOT loosen
;; =============================================================================

(deftest apply-under-an-explicit-root-succeeds
  (testing "the supplied root, not the scope's project dir, anchors containment"
    (let [canonical (temp-dir "carto-canonical")
          worktree  (temp-dir "carto-worktree")
          target    (io/file worktree "src/inside.clj")]
      (try
        (let [res (pa/apply-patch! (create-patch target)
                                   {:scope (.getPath canonical)
                                    :root  (.getPath worktree)})]
          (is (r/ok? res) (str "expected ok, got " (pr-str res)))
          (is (.isFile target) "the worktree file was actually written"))
        (finally
          (delete-tree! canonical)
          (delete-tree! worktree))))))

(deftest the-same-path-without-a-root-is-still-refused
  (testing "an absent :root behaves exactly as before -- scope is the anchor"
    (let [canonical (temp-dir "carto-canonical")
          worktree  (temp-dir "carto-worktree")
          target    (io/file worktree "src/inside.clj")]
      (try
        (let [res (pa/apply-patch! (create-patch target)
                                   {:scope (.getPath canonical)})]
          (is (r/err? res) (str "expected err, got " (pr-str res)))
          (is (= :patch/outside-scope (:error res)))
          (is (not (.exists target))
              "refused BEFORE any filesystem effect"))
        (finally
          (delete-tree! canonical)
          (delete-tree! worktree))))))

(deftest a-path-outside-the-supplied-root-is-still-refused
  (testing "a path legal under the SCOPE is illegal once :root re-anchors"
    (let [canonical (temp-dir "carto-canonical")
          worktree  (temp-dir "carto-worktree")
          target    (io/file canonical "src/stray.clj")]
      (try
        (let [res (pa/apply-patch! (create-patch target)
                                   {:scope (.getPath canonical)
                                    :root  (.getPath worktree)})]
          (is (r/err? res) (str "expected err, got " (pr-str res)))
          (is (= :patch/outside-scope (:error res)))
          (is (not (.exists target))
              ":root re-anchors containment, it does not disable it"))
        (finally
          (delete-tree! canonical)
          (delete-tree! worktree))))))

;; =============================================================================
;; W4 / W5 -- the two refusals the anchor swap forces
;; =============================================================================

(deftest a-qn-only-op-under-a-root-is-refused
  (testing "a nameless file resolves through the SCOPED index -- refuse it"
    (let [canonical (temp-dir "carto-canonical")
          worktree  (temp-dir "carto-worktree")]
      (try
        (let [p   (patch/carto-patch :patch/replace-form
                                     {:qn "worktree.demo/f"
                                      :address nil
                                      :file nil
                                      :target nil
                                      :new-body "(defn f [] 1)"})
              res (pa/apply-patch! p {:scope (.getPath canonical)
                                      :root  (.getPath worktree)})]
          (is (r/err? res) (str "expected err, got " (pr-str res)))
          (is (= :patch/file-missing (:error res))
              "an op that names no file must not silently resolve elsewhere"))
        (finally
          (delete-tree! canonical)
          (delete-tree! worktree))))))

(deftest an-unresolvable-root-is-refused-not-downgraded
  (testing "a :root naming no directory must not fall back to scope containment"
    (let [canonical (temp-dir "carto-canonical")
          target    (io/file canonical "src/inside.clj")
          ghost     (.getPath (io/file canonical "no-such-worktree"))]
      (try
        (let [res (pa/apply-patch! (create-patch target)
                                   {:scope (.getPath canonical)
                                    :root  ghost})]
          (is (r/err? res) (str "expected err, got " (pr-str res)))
          (is (= :patch/unresolvable-root (:error res)))
          (is (= ghost (:root res)))
          (is (not (.exists target))
              "the target is LEGAL under the scope -- a silent downgrade would
               have written it"))
        (finally (delete-tree! canonical))))))

;; =============================================================================
;; W6 -- the abstention is reported, and cannot be read as a pass
;; =============================================================================

(deftest the-isomorphism-gate-abstains-and-says-so
  (testing "a worktree apply reports :verify-skipped and NO :verified? key"
    (let [canonical (temp-dir "carto-canonical")
          worktree  (temp-dir "carto-worktree")
          target    (io/file worktree "src/inside.clj")]
      (try
        (let [res  (pa/apply-patch! (create-patch target)
                                    {:scope (.getPath canonical)
                                     :root  (.getPath worktree)})
              data (:ok res)]
          (is (r/ok? res) (str "expected ok, got " (pr-str res)))
          (is (= :worktree-root (:verify-skipped data))
              "the abstention names its reason")
          (is (not (contains? data :verified?))
              "absent, not false: operation-events treats a PRESENT :verified?
               as a check that ran"))
        (finally
          (delete-tree! canonical)
          (delete-tree! worktree))))))

(deftest worktree-root-reads-only-a-usable-root
  (testing "blank, whitespace, non-string and absent all mean 'no root'"
    (is (nil? (pa/worktree-root {})))
    (is (nil? (pa/worktree-root {:root nil})))
    (is (nil? (pa/worktree-root {:root ""})))
    (is (nil? (pa/worktree-root {:root "   "})))
    (is (nil? (pa/worktree-root {:root :not-a-string}))))
  (testing "a non-blank string is the anchor, verbatim"
    (is (= "/tmp/wt" (pa/worktree-root {:root "/tmp/wt"})))))
