;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.structural-path-source-trifecta-test
  "Trifecta (golden + property + mutation) for the structural-search/grep
   `path-source` classifier — the pure decision that FIXED the server-cwd walk
   hang.

   The bug: handle-structural-search/grep defaulted :paths to [\".\"] and ignored
   :scope, so a bare call walked the MCP server cwd (incl. data/ konserve stores)
   and hung 3m+. The fix routes path selection through `path-source`, which
   classifies an empty/scope-less command as :none = REFUSE (never a walkable
   default). The killer mutant here is the original bug itself ('always default
   to a path').

   Subject: hive-carto.cartography.handlers.structural/path-source — pure,
   no IO, so golden is deterministic and mutation is clean."
  (:require [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.search-paths]))

(def ^:private valid-sources #{:file :paths :scope :none})

(defn- valid-source? [out] (contains? valid-sources out))

(def ^:private param-gen
  "Generates realistic handler param maps: any of :file/:paths/:scope/:directory
   present or absent, with blank-string edge cases that must NOT count as a
   usable path/scope."
  (gen/let [file  (gen/one-of [(gen/return nil) (gen/return "") gen/string-alphanumeric])
            paths (gen/one-of [(gen/return nil) gen/string-alphanumeric
                               (gen/vector gen/string-alphanumeric 0 3)])
            scope (gen/one-of [(gen/return nil) (gen/return "") gen/string-alphanumeric])
            dir   (gen/one-of [(gen/return nil) gen/string-alphanumeric])]
    (cond-> {}
      (some? file)  (assoc :file file)
      (some? paths) (assoc :paths paths)
      (some? scope) (assoc :scope scope)
      (some? dir)   (assoc :directory dir))))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta path-source-contract
  hive-carto.cartography.search-paths/path-source
  {;; --- golden facet: pin the exact classification of each shape ---
   :golden-path "test/golden/cartography/structural_path_source.edn"
   :cases {:file        {:file "x.clj"}
           :file-wins   {:file "x.clj" :paths ["a"] :scope "s"}
           :blank-file  {:file ""}
           :paths-vec   {:paths ["a" "b"]}
           :paths-str   {:paths "a"}
           :paths-empty {:paths []}
           :scope       {:scope "hive-workflows"}
           :directory   {:directory "/tmp/proj"}
           :blank-scope {:scope ""}
           :nil-scope   {:scope nil}
           :empty       {}}
   ;; --- property facet: total over any param map -> always a valid source ---
   :gen        param-gen
   :pred       valid-source?
   :num-tests  300
   ;; --- mutation facet (golden-derived): each broken impl must be caught ---
   :mutations  [["original-bug: always a path (silently default to '.')"
                 (fn [_] :paths)]
                ["never-refuse: :else guesses :scope instead of :none"
                 (fn [{:keys [file paths]}]
                   (cond (and (string? file) (seq file)) :file
                         (or (string? paths) (vector? paths) (seq? paths)) :paths
                         :else :scope))]
                ["blank-file-counts: drops the (seq file) guard"
                 (fn [{:keys [file paths scope directory]}]
                   (cond (string? file) :file
                         (or (string? paths) (vector? paths) (seq? paths)) :paths
                         (seq (str (or directory scope))) :scope
                         :else :none))]
                ["scope-over-file: wrong precedence"
                 (fn [{:keys [file paths scope directory]}]
                   (cond (seq (str (or directory scope))) :scope
                         (and (string? file) (seq file)) :file
                         (or (string? paths) (vector? paths) (seq? paths)) :paths
                         :else :none))]]})
