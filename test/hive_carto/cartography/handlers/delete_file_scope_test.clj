;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.delete-file-scope-test
  "Scope canonicalization for delete-file.

   `resolve-scope-or-pwd` returns the PRE-canonical anchor and passes an
   absolute path through verbatim; `resolve-scan-scope` turns either spelling
   into the canonical project-id that carto entries are actually keyed by.
   A handler that queries the store with the pre-canonical value finds nothing
   for a path-spelled scope and reaps nothing while reporting ok."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.delete-file :as delete-file]
            [hive-carto.cartography.handlers.form-ops :as form-ops]))

(def ^:private checkout
  "The absolute path of this project's checkout: the path spelling of the
   active scan scope on whatever machine runs the suite."
  (.getCanonicalPath (java.io.File. (System/getProperty "user.dir"))))

(def ^:private checkout-scope
  "The project-id for the active checkout. Worktrees are intentionally
   branch-qualified, so tests must not hardcode the main checkout id."
  (:project-id (config/resolve-scan-scope checkout)))

(defn- scopes-seen
  "The :scope value handle-delete-file hands the reaper, once per spelling."
  [& scope-spellings]
  (let [seen (atom [])]
    (with-redefs [delete-file/delete-file!
                  (fn [params] (swap! seen conj (:scope params)) {:dry-run? true})]
      (doseq [s scope-spellings]
        (form-ops/handle-delete-file {:file "/tmp/nowhere/x.clj" :scope s})))
    @seen))

(deftest both-scope-spellings-name-one-index
  (testing "a project-id and the absolute path of that same project must reach
            the same entries — otherwise the path spelling silently previews 0
            and applies 0, which reads as 'nothing to reap' rather than as a
            scope miss"
    (let [seen (scopes-seen checkout-scope checkout)]
      (is (= 2 (count seen)))
      (is (apply = seen)
          (str "both spellings must resolve to one project-id, got " (pr-str seen))))))

(deftest the-reaper-is-handed-a-project-id-never-a-path
  (testing "the store query is keyed by the canonical project-id; an absolute
            path matches no entry's project-id at all"
    (doseq [s (scopes-seen "hive-carto" checkout)]
      (is (not (str/starts-with? s "/"))
          (str "expected a project-id, got a path: " s)))))

(deftest a-blank-file-is-refused-before-any-scope-work
  (testing "the guard fires first — a delete with no target never reaches the
            reaper, whatever the scope says"
    (let [fired (atom 0)]
      (with-redefs [delete-file/delete-file!
                    (fn [_] (swap! fired inc) {:dry-run? true})]
        (form-ops/handle-delete-file {:file "" :scope "hive-carto"}))
      (is (zero? @fired)))))
