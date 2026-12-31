;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.search-extent-test
  "`carto search` projects the EXTENT the index already holds.

   `carto definition` on a Go qn prints `store.go:21-32` while search dropped
   the end line, so a Go write tier asking search where a declaration ENDS was
   reconstructing by brace matching what the index could have handed it. That
   reconstruction is exact only because gofmt guarantees a column-zero closing
   brace, which is a property of the formatter and not of the language.

   The store boundary is stubbed — `resolve/query-memory` and
   `resolve/resolve-scope` are injected, so no qdrant and no file IO."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.artisan.carto.read.search-locations :as locations]))

;; Roots are data, not the checkout's location (see search-locations).
(use-fixtures :each locations/hermetic-locations)

(defn- entry [qn extra]
  {:id qn :project-id "acme-go"
   :tags (into ["carto" "ns:internal.store" "vis:public" "lang:go"
                "form:method"
                (str "qn:" qn)
                (str "name:" (subs qn (inc (.indexOf ^String qn "/"))))
                "file:/r/internal/store/postgres.go"]
               extra)})

(def ^:private pool
  [;; scanned by a server that mints end-line:
   (entry "internal.store/Save" ["line:19" "end-line:25"])
   ;; scanned before the tag existed: same shape otherwise
   (entry "internal.store/Get" ["line:31"])
   ;; a malformed tag is not a number, and must not become one
   (entry "internal.store/List" ["line:40" "end-line:not-a-number"])])

(defn- rows []
  (with-redefs [resolve/query-memory
                (fn [tags _pid & {:keys [limit] :or {limit 200}}]
                  (let [ts (set tags)]
                    (into [] (comp (filter #(every? (set (:tags %)) ts)) (take limit)) pool)))
                resolve/resolve-scope
                (constantly {:pid "acme-go" :scopes ["acme-go"]})]
    (into {} (map (juxt :qn identity))
          (search/carto-search {:scope "acme-go" :ns-pattern "" :limit 50}))))

(deftest a-row-names-where-its-declaration-ends
  (let [r (rows)]
    (testing "the recorded extent is projected, so nothing downstream re-derives it"
      (is (= 19 (:line (get r "internal.store/Save"))))
      (is (= 25 (:end-line (get r "internal.store/Save")))))

    (testing "a row indexed before the tag existed keeps its EXACT shape"
      ;; The complement of the projection: an unconditional key would put
      ;; :end-line nil on every historical row, and a consumer cannot tell a
      ;; nil that means "not recorded" from one that means "not applicable".
      (is (= #{:qn :file :line :type :visibility}
             (set (keys (get r "internal.store/Get"))))))

    (testing "a tag that is not a number yields no end line rather than a bad one"
      (is (= #{:qn :file :line :type :visibility}
             (set (keys (get r "internal.store/List"))))))))
