;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.search-phantom-forms-test
  "A deleted file's forms must not come back as live code (CARTO-PHANTOM-FORMS).

   Measured on the live index: `carto search :ns-pattern \"*shell*\" :scope
   hive-universe` returned 12 hits for a tree deleted weeks ago in e2a9a83,
   every one with `:file nil`. `carto scan :force true` did not clear them.

   THE MECHANISM. The writer mints canonical ids — UUID v5 over (qn,
   project-id). A pre-canonical row sits at a TIMESTAMP id
, which a rescan never ADDRESSES, so it is not a
   row the reaper missed: it is a row the writer cannot reach. Once its file is
   deleted no canonical row is ever written, the fossil is alone in its
   (qn, scope) group, and the old first-seen fallback returned it.

   THE DISCRIMINATOR, and why the obvious one is wrong. Filtering on a null
   `:file` looks equivalent and is not: every foreign `defmacro` carto indexes
   for macro-semantics ALSO has no file in this scope. Measured on one
   200-entry hive-universe sample, the 15 null-file rows were 3 fossils and 12
   legitimate macros (`clojure.core/binding`, `clojure.test/deftest`, …).
   Those macros ARE canonical, because the current scanner wrote them.

   The store boundary is stubbed — no qdrant, no file IO."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.artisan.carto.read.search-locations :as locations]
            [hive-carto.cartography.identity :as cid]))

;; Roots are data, not the checkout's location (see search-locations).
(use-fixtures :each locations/hermetic-locations)

(def ^:private pid "acme-orders")

(defn- entry
  "A stored row. `id` decides its fate: canonical, or a pre-canonical fossil."
  [qn id tags]
  {:id id :project-id pid
   :tags (into ["carto" "vis:public" "lang:clj"
                (str "ns:" (subs qn 0 (.indexOf ^String qn "/")))
                (str "qn:" qn)
                (str "name:" (subs qn (inc (.indexOf ^String qn "/"))))]
               tags)})

(defn- canonical [qn] (str (cid/canonical-id-for qn pid)))

(def ^:private pool
  [;; LIVE: canonical id, file on disk.
   (entry "acme.orders.core/handle" (canonical "acme.orders.core/handle")
          ["form:defn" "file:/r/src/acme/orders/core.clj" "line:12"])

   ;; PHANTOM: pre-canonical timestamp id, file deleted so no file: tag and no
   ;; canonical twin was ever written. This is the row that must not surface.
   (entry "acme.orders.shell/on-key-fn" "20260715230914-0a5c7299"
          ["form:defn-"])

   ;; FOREIGN MACRO: no file in this scope and never had one — but CANONICAL,
   ;; because the current scanner indexed it for macro-semantics.
   (entry "clojure.core/binding" (canonical "clojure.core/binding")
          ["form:defmacro"])

   ;; A fossil that still HAS a file: non-canonical, but openable. Kept —
   ;; the rule is "a hit nobody can open is not a result", not "delete
   ;; everything the old indexer wrote".
   (entry "acme.orders.legacy/still-here" "20260701120000-deadbeef"
          ["form:defn" "file:/r/src/acme/orders/legacy.clj" "line:3"])])

(defn- rows []
  (with-redefs [resolve/query-memory
                (fn [tags _pid & {:keys [limit] :or {limit 200}}]
                  (let [ts (set tags)]
                    (into [] (comp (filter #(every? (set (:tags %)) ts)) (take limit)) pool)))
                resolve/resolve-scope
                (constantly {:pid pid :scopes [pid]})]
    (into {} (map (juxt :qn identity))
          (search/carto-search {:scope pid :ns-pattern "" :limit 50}))))

(deftest a-deleted-files-form-is-not-returned-as-live-code
  (let [r (rows)]
    (testing "the phantom is GONE from the results, not merely ranked lower"
      (is (nil? (get r "acme.orders.shell/on-key-fn"))
          "a fossil with no canonical twin and no file is deleted code; an
           agent told to prefer carto over grep cannot tell it apart from a
           live hit, because the only signal is a null :file"))
    (testing "and live code is untouched"
      (is (some? (get r "acme.orders.core/handle")))
      (is (= "/r/src/acme/orders/core.clj" (:file (get r "acme.orders.core/handle")))))))

(deftest the-filter-is-canonical-id-NOT-a-null-file
  (let [r (rows)]
    (testing "a foreign macro has no file in this scope and MUST survive"
      (is (some? (get r "clojure.core/binding"))
          "filtering on a null :file would delete the whole macro-semantics
           corpus — measured 12 of 15 null-file rows in one sample")
      (is (nil? (:file (get r "clojure.core/binding")))
          "and it still has no file: the null is not what disqualifies a row"))

    (testing "a non-canonical row that IS openable survives on its file"
      (is (some? (get r "acme.orders.legacy/still-here")))
      (is (= "/r/src/acme/orders/legacy.clj"
             (:file (get r "acme.orders.legacy/still-here")))))))

(deftest the-row-shape-stays-pinned
  (testing ":entry-id resolves the group and must never reach a consumer"
    (doseq [[qn row] (rows)]
      (is (not (contains? row :entry-id)) (str qn " leaked :entry-id")))))
