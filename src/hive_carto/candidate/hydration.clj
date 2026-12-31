;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.hydration
  "Exact-source boundary from Carto proposals to operable Clojure data.

   Qdrant/Carto hit payloads are proposal coordinates only. The canonical body
   is always re-read through `IExactSourceStore` at the WorldRef's source
   snapshot, then parsed with Hive Shape's rewrite-clj substrate. Source and CST
   stay beside the sexpr so structural edits never depend on lossy printing."
  (:require [clojure.string :as str]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [hive-shape.parse.anchor :as anchor]
            [hive-shape.parse.forms :as shape-forms]
            [hive-shape.rewrite.zip-forms :as zforms]
            [malli.core :as m]
            [rewrite-clj.zip :as z])
  (:import (java.io File)
           (java.util.concurrent TimeUnit)))

(def ExactSource
  "Envelope returned by an exact historical source adapter."
  [:map {:closed true}
   [:source/qn [:string {:min 1}]]
   [:source/snapshot world/SnapshotRef]
   [:source/text :string]
   [:source/content-hash world/Sha256]])

(def HydratedForm
  "A single exact form represented simultaneously as source, CST and sexpr."
  [:map {:closed true}
   [:hydration/qn [:string {:min 1}]]
   [:hydration/world-hash world/Sha256]
   [:hydration/source-ref world/SnapshotRef]
   [:form/source :string]
   [:form/content-hash world/Sha256]
   [:form/cst :any]
   [:form/sexpr :any]
   [:form/rendered :string]
   [:proposal/canonical? {:optional true} :boolean]
   [:proposal/value {:optional true} :any]])

(def ^:private exact-source-valid? (m/validator ExactSource))
(def ^:private hydrated-form-valid? (m/validator HydratedForm))

(defprotocol IExactSourceStore
  "Read one qualified form at an immutable source snapshot.

   Implementations return Result<ExactSource>. A Git adapter, for example,
   resolves `:snapshot/as-of` with `git show`, then extracts the qn using Hive
   Shape. The protocol deliberately does not expose current-working-tree reads."
  (read-exact-source [store source-ref qn]))

(defrecord FnExactSourceStore [read-fn]
  IExactSourceStore
  (read-exact-source [_ source-ref qn]
    (read-fn source-ref qn)))

(def ^:private git-as-of-pattern
  #"^[0-9A-Za-z][0-9A-Za-z._/@{}~^:+-]*$")

(defn- safe-relative-path?
  [path]
  (and (string? path)
       (not (str/blank? path))
       (not (.isAbsolute (File. path)))
       (not-any? #{".." "." ""} (str/split path #"/"))))

(defn- run-git
  [repository args timeout-ms]
  (try
    (let [command (into ["git" "-C" repository] args)
          builder (doto (ProcessBuilder.
                         ^"[Ljava.lang.String;"
                         (into-array String command))
                    (.redirectErrorStream true))
          process (.start builder)
          output (future (slurp (.getInputStream process)
                                :encoding "UTF-8"))
          finished? (.waitFor process (long timeout-ms)
                              TimeUnit/MILLISECONDS)]
      (if-not finished?
        (do
          (.destroyForcibly process)
          (r/err :hydration/git-timeout
                 {:repository repository
                  :timeout-ms timeout-ms}))
        (let [exit (.exitValue process)
              text (deref output 1000 "")]
          (if (zero? exit)
            (r/ok text)
            (r/err :hydration/git-read-failed
                   {:repository repository
                    :exit exit
                    :detail (str/trim text)})))))
    (catch Throwable t
      (r/err :hydration/git-exception
             {:repository repository
              :exception-class (.getName (class t))
              :message (.getMessage t)}))))

(defn- qn-parts
  "[namespace short-name] of a qualified qn, or nil when it names no namespace.

   Parsed through the hive-shape anchor grammar so the `::dispatch` suffix —
   which may itself contain a slash — never leaks into either part."
  [qn]
  (when-let [a (anchor/parse-anchor qn)]
    (when-let [ns-part (anchor/anchor->ns a)]
      [ns-part (anchor/anchor->short-name a)])))

(defn- extract-qn-source
  [file-source qn]
  (try
    (let [[expected-ns] (qn-parts qn)
          outline (shape-forms/file-outline file-source)
          actual-ns (:ns outline)]
      (cond
        (nil? expected-ns)
        (r/err :hydration/invalid-qn {:qn qn})

        (nil? outline)
        (r/err :hydration/unreadable-file
               {:qn qn :reason :blank-source-file})

        (not= expected-ns actual-ns)
        (r/err :hydration/namespace-mismatch
               {:qn qn :expected expected-ns :actual actual-ns})

        :else
        (if-let [form (shape-forms/extract-form-by-name file-source qn)]
          (r/ok (:form-str form))
          (r/err :hydration/qn-not-found
                 {:qn qn :namespace actual-ns}))))
    (catch Throwable t
      (r/err :hydration/unreadable-file
             {:qn qn
              :reason :parse-failure
              :message (.getMessage t)}))))

(defn exact-source
  "Construct the exact-source envelope an adapter should return."
  [source-ref qn source]
  {:source/qn qn
   :source/snapshot source-ref
   :source/text source
   :source/content-hash (world/sha256 source)})

(defrecord GitExactSourceStore [repository path-by-qn timeout-ms]
  IExactSourceStore
  (read-exact-source [_ source-ref qn]
    (let [path (get path-by-qn qn)
          as-of (:snapshot/as-of source-ref)]
      (cond
        (not= :git (:snapshot/system source-ref))
        (r/err :hydration/not-git-snapshot
               {:snapshot source-ref})

        (or (not (string? repository))
            (str/blank? repository)
            (not (.isDirectory (File. repository))))
        (r/err :hydration/invalid-git-repository
               {:repository repository})

        (not (re-matches git-as-of-pattern (or as-of "")))
        (r/err :hydration/unsafe-git-as-of {:as-of as-of})

        (not (safe-relative-path? path))
        (r/err :hydration/unsafe-source-path
               {:qn qn :path path})

        :else
        (r/let-ok [file-source
                   (run-git repository
                            ["cat-file" "blob" (str as-of ":" path)]
                            timeout-ms)
                   form-source (extract-qn-source file-source qn)]
          (r/ok (exact-source source-ref qn form-source)))))))

(defn git-exact-source-store
  "Concrete immutable Git adapter for `IExactSourceStore`.

   `path-by-qn` must come from the Carto projection bound to the same WorldRef;
   no current-working-tree discovery and no vector-hit body is consulted.
   Source is read with `git cat-file blob <as-of>:<path>`, then the requested
   qualified form is extracted through Hive Shape."
  ([repository path-by-qn]
   (git-exact-source-store repository path-by-qn 30000))
  ([repository path-by-qn timeout-ms]
   (->GitExactSourceStore repository path-by-qn timeout-ms)))

(defn- all-zlocs
  [root]
  (->> (iterate z/next root)
       (take-while #(and % (not (z/end? %))))))

(defn- contains-reader-conditional?
  [root]
  (boolean
   (some (fn [loc]
           (and (= :reader-macro (z/tag loc))
                (str/starts-with? (z/string loc) "#?")))
         (all-zlocs root))))

(defn- top-level-zlocs
  [root]
  (->> (iterate z/right root)
       (take-while some?)
       vec))

(defn source->data
  "Parse one exact source form to an immutable, operable sexpr.

   `nil` is a valid sexpr and therefore never doubles as failure. Unreadable
   source, multiple top-level forms and reader conditionals have distinct
   Result categories with their source/CST evidence attached."
  [source]
  (cond
    (not (string? source))
    (r/err :hydration/non-canonical-payload
           {:outcome :non-canonical-payload
            :payload-type (some-> source class .getName)})

    (str/blank? source)
    (r/err :hydration/unreadable
           {:outcome :unreadable
            :source source
            :reason :blank-source})

    :else
    (try
      (let [root  (z/of-string source {:track-position? true})
            forms (top-level-zlocs root)]
        (cond
          (contains-reader-conditional? root)
          (r/err :hydration/reader-conditional
                 {:outcome :reader-conditional
                  :source source
                  :cst (z/node root)})

          (not= 1 (count forms))
          (r/err :hydration/multi-form
                 {:outcome :multi-form
                  :source source
                  :form-count (count forms)
                  :forms (mapv (fn [loc]
                                 {:source (z/string loc)
                                  :cst (z/node loc)
                                  :sexpr (zforms/safe-sexpr loc)})
                               forms)})

          :else
          (let [form     (first forms)
                sexpr    (z/sexpr form)
                hydrated {:form/source source
                          :form/content-hash (world/sha256 source)
                          :form/cst (z/node form)
                          :form/sexpr sexpr
                          :form/rendered (z/string form)}]
            (r/ok hydrated))))
      (catch Exception e
        (r/err :hydration/unreadable
               {:outcome :unreadable
                :source source
                :reason :parse-failure
                :message (.getMessage e)})))))

(defn data->source
  "Recover the byte-preserving source carried by a hydrated form.

   This intentionally does not `pr-str` the sexpr: comments, metadata, reader
   spelling and whitespace belong to the retained CST/source representation."
  [hydrated]
  (if (and (map? hydrated) (string? (:form/source hydrated)))
    (r/ok (:form/source hydrated))
    (r/err :hydration/not-hydrated {:value hydrated})))

(defn- validate-envelope
  [source-ref qn envelope]
  (cond
    (not (exact-source-valid? envelope))
    (r/err :hydration/invalid-source-envelope
           {:explain (m/explain ExactSource envelope)
            :envelope envelope})

    (not= qn (:source/qn envelope))
    (r/err :hydration/qn-mismatch
           {:requested qn :returned (:source/qn envelope)})

    (not= source-ref (:source/snapshot envelope))
    (r/err :hydration/snapshot-mismatch
           {:requested source-ref :returned (:source/snapshot envelope)})

    (not= (world/sha256 (:source/text envelope))
          (:source/content-hash envelope))
    (r/err :hydration/content-hash-mismatch
           {:expected (world/sha256 (:source/text envelope))
            :actual (:source/content-hash envelope)})

    :else
    (r/ok envelope)))

(defn hydrate-qn
  "Hydrate `qn` from the exact source snapshot named by `world-ref`."
  [store world-ref qn]
  (r/let-ok [verified (world/verify-world world-ref)
             envelope (let [result (read-exact-source
                                    store (:world/source verified) qn)]
                        (if (or (r/ok? result) (r/err? result))
                          result
                          (r/err :hydration/non-result-source-store
                                 {:returned result :qn qn})))
             exact (validate-envelope (:world/source verified) qn envelope)
             parsed (source->data (:source/text exact))]
    (let [hydrated
          (merge parsed
                 {:hydration/qn qn
                  :hydration/world-hash (:world/hash verified)
                  :hydration/source-ref (:world/source verified)})]
      (if (hydrated-form-valid? hydrated)
        (r/ok hydrated)
        (r/err :hydration/invalid-result
               {:explain (m/explain HydratedForm hydrated)
                :hydrated hydrated})))))

(defn hydrate-hit
  "Hydrate a Carto/vector hit without trusting its stored snippet as source.

   If the hit carries `:projection/basis-hash`, staleness is checked before the
   exact read. `:content` is retained only as proposal evidence and explicitly
   marked non-canonical—even when it happens to equal the exact body."
  [store world-ref hit]
  (let [qn (or (:qn hit) (:_qname hit) (:qualified-name hit))
        hit-basis (:projection/basis-hash hit)]
    (cond
      (not (and (string? qn) (not (str/blank? qn))))
      (r/err :hydration/missing-qn {:hit hit})

      (and hit-basis (not= hit-basis (:world/basis-hash world-ref)))
      (r/err :hydration/stale-projection
             {:expected (:world/basis-hash world-ref)
              :actual hit-basis
              :qn qn})

      :else
      (r/map-ok (hydrate-qn store world-ref qn)
                #(assoc % :proposal/canonical? false
                          :proposal/value (:content hit))))))
