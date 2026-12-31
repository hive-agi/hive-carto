;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.entry
  "Pure entry promoters for the scan pipeline: materialise prepared entries,
   partition into hits/misses, and build the {qname -> id} map. All IO
   (hashing, id-gen, scope tagging, existence lookup) is injected. No state."
  (:require [clojure.set :as set]
            [malli.core :as m]
            [clojure.string :as str]))

(def ^:const batch-chunk-size
  "Max entries per batch embedding call. Public: used by scan."
  200)

(defn prepare-entries
  "Materialise a seq of [qname entry] pairs into full entry maps ready for
   indexing. Pure — hash-fn / gen-id-fn / scope-fn are injected. gen-id-fn is
   (fn [qname project-id] -> deterministic id-string)."
  [entries-by-name hash-fn gen-id-fn scope-fn project-id]
  (mapv (fn [[qname entry]]
          (let [tags   (scope-fn (:tags entry) project-id)
                c-hash (when hash-fn (hash-fn (:content entry)))]
            (cond-> (assoc entry
                           :id         (gen-id-fn qname project-id)
                           :tags       tags
                           :project-id project-id
                           :_qname     qname)
              c-hash (assoc :content-hash c-hash))))
        entries-by-name))

(defn split-hits-misses
  "Partition prepared entries into {:hits [...] :misses [...] :stale #{qname}},
   keyed on the canonical id. HIT = existing snippet with equal content-hash
   and a tag-superset; MISS otherwise (hash drift, tag drift, or absent).
   `:stale` names the misses that DID have an existing row (an update, not an
   insert), so a caller can report inserted and updated forms apart. Pure —
   find-existing-fn is injected."
  [prepared find-existing-fn _project-id]
  (reduce
    (fn [acc entry]
      (let [existing      (find-existing-fn (:id entry))
            content-same? (and existing
                               (some? (:content-hash entry))
                               (= (:content-hash existing) (:content-hash entry)))
            tags-cover?   (and existing
                               (let [existing-tags (set (:tags existing))
                                     new-tags      (set (:tags entry))]
                                 (set/subset? new-tags existing-tags)))
            same?         (and content-same? tags-cover?)]
        (cond
          same?    (update acc :hits conj entry)
          existing (-> acc
                       (update :misses conj entry)
                       (update :stale conj (:_qname entry)))
          :else    (update acc :misses conj entry))))
    {:hits [] :misses [] :stale #{}}
    prepared))

(defn sans-position
  "The set of `tags` without their `line:` position tags."
  [tags]
  (into #{} (remove #(str/starts-with? (str %) "line:")) tags))

(defn delta-class
  "How `entry` differs from the `existing` row at its id. :absent, no row.
   :same, equal content and tags a subset of the row's. :moved, equal
   content and tags a subset of the row's once `line:` tags are set aside
   on both sides, so only the position differs. :changed otherwise.

   Content is compared EXACTLY when the row carries :content. The stored
   content-hash collapses whitespace, so it decides only for a row without
   :content, and only when `require-content?` is not set; with it set, such
   a row is :changed. An entry without a content-hash is never equal by hash."
  ([entry existing] (delta-class entry existing nil))
  ([entry existing {:keys [require-content?]}]
   (let [new-tags      (set (:tags entry))
         old-tags      (set (:tags existing))
         same-content? (if (some? (:content existing))
                         (= (:content existing) (:content entry))
                         (and (not require-content?)
                              (some? (:content-hash entry))
                              (= (:content-hash existing) (:content-hash entry))))]
     (cond
       (nil? existing)                                                 :absent
       (not same-content?)                                             :changed
       (set/subset? new-tags old-tags)                                 :same
       (set/subset? (sans-position new-tags) (sans-position old-tags)) :moved
       :else                                                           :changed))))

(defn split-by-delta
  "Partition prepared entries by `delta-class` against `existing-by-id`
   (id -> row): {:hits [...] :moved [...] :misses [...] :stale #{qname}}.
   :hits, :misses and :stale mean what they mean in `split-hits-misses`. A
   :moved entry is in neither: only its position tags need writing."
  [prepared existing-by-id]
  (reduce
    (fn [acc entry]
      (case (delta-class entry (get existing-by-id (:id entry)))
        :same    (update acc :hits conj entry)
        :moved   (update acc :moved conj entry)
        :changed (-> acc
                     (update :misses conj entry)
                     (update :stale conj (:_qname entry)))
        :absent  (update acc :misses conj entry)))
    {:hits [] :moved [] :misses [] :stale #{}}
    prepared))

(defn position-update
  "The metadata write that moves `existing`, the row of `entry`, to the
   entry's position: {:id :project-id :tags}. The tags are the row's own
   with its `line:` tags replaced by the entry's, so a move never drops a
   tag the row carries (a scope tag another writer added stays)."
  ([entry] (position-update entry nil))
  ([entry existing]
   {:id         (:id entry)
    :project-id (:project-id entry)
    :tags       (if existing
                  (-> []
                      (into (remove #(str/starts-with? (str %) "line:")) (:tags existing))
                      (into (filter #(str/starts-with? (str %) "line:")) (:tags entry))
                      distinct
                      vec)
                  (vec (:tags entry)))}))

(defn miss-counts
  "{:inserted N :updated N} over the misses that LANDED: a miss whose qname is
   in `:stale` replaced an existing row (updated), any other created one
   (inserted). `dropped-qnames` never landed and count as neither. Pure."
  [{:keys [misses stale]} dropped-qnames]
  (let [dropped (set dropped-qnames)
        landed  (remove #(contains? dropped (:_qname %)) misses)
        updated (count (filter #(contains? (or stale #{}) (:_qname %)) landed))]
    {:inserted (- (count landed) updated)
     :updated  updated}))

(defn merge-hit-miss-ids
  "Build {qname -> id} across hits + misses (hits reuse existing id, misses
   carry their fresh id). Pure."
  [hits misses]
  (into {}
        (map (fn [e] [(:_qname e) (:id e)]))
        (concat hits misses)))

(def ScanEntry
  "Collected snippet entry as produced by the scan collectors (open boundary map)."
  [:map
   [:content :string]
   [:tags [:sequential :string]]])

(def PreparedEntry
  "Entry materialised by prepare-entries; open — carries collector keys through."
  [:map
   [:id :string]
   [:content :string]
   [:tags [:sequential :string]]
   [:project-id :string]
   [:_qname :string]
   [:content-hash {:optional true} :string]])

(def ExistingEntry
  "Stored snippet returned by find-existing-fn (open boundary map)."
  [:map
   [:content-hash {:optional true} [:maybe :string]]
   [:tags {:optional true} [:maybe [:sequential :string]]]])

(def EntriesByName
  "{qname -> entry} map, or a seq of [qname entry] pairs."
  [:or
   [:map-of :string ScanEntry]
   [:sequential [:tuple :string ScanEntry]]])

(def HashFn
  "(fn [content] -> hex-string)."
  [:=> [:cat :string] :string])

(def GenIdFn
  "(fn [qname project-id] -> deterministic id-string)."
  [:=> [:cat :string :string] :string])

(def ScopeFn
  "(fn [tags project-id] -> tags')."
  [:=> [:cat [:maybe [:sequential :string]] :string] [:sequential :string]])

(def FindExistingFn
  "(fn [id] -> existing-entry | nil)."
  [:=> [:cat :string] [:maybe ExistingEntry]])

(def HitsMisses
  "Partition of prepared entries keyed on canonical id. :stale names the
   misses that replaced an existing row."
  [:map {:closed true}
   [:hits [:vector PreparedEntry]]
   [:misses [:vector PreparedEntry]]
   [:stale {:optional true} [:set :string]]])

(def DeltaSplit
  "Partition of prepared entries by `delta-class`."
  [:map {:closed true}
   [:hits [:vector PreparedEntry]]
   [:moved [:vector PreparedEntry]]
   [:misses [:vector PreparedEntry]]
   [:stale [:set :string]]])

(m/=> sans-position [:=> [:cat [:maybe [:sequential :any]]] [:set :any]])

(m/=> delta-class [:function
                   [:=> [:cat :map [:maybe :map]] [:enum :absent :same :moved :changed]]
                   [:=> [:cat :map [:maybe :map] [:maybe [:map [:require-content? {:optional true} :boolean]]]]
                    [:enum :absent :same :moved :changed]]])

(m/=> split-by-delta [:=> [:cat [:sequential PreparedEntry] [:map-of :string :map]] DeltaSplit])

(m/=> position-update [:function
                       [:=> [:cat :map]
                        [:map [:id :string] [:project-id :any] [:tags [:vector :string]]]]
                       [:=> [:cat :map [:maybe :map]]
                        [:map [:id :string] [:project-id :any] [:tags [:vector :string]]]]])

(m/=> prepare-entries [:=> [:cat EntriesByName [:maybe HashFn] GenIdFn ScopeFn :string] [:vector PreparedEntry]])

(m/=> split-hits-misses [:=> [:cat [:sequential PreparedEntry] FindExistingFn :string] HitsMisses])

(m/=> merge-hit-miss-ids [:=> [:cat [:sequential PreparedEntry] [:sequential PreparedEntry]] [:map-of :string :string]])
