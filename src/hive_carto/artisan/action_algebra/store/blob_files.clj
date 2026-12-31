;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.store.blob-files
  "Content-addressed gzip files for ActionCommit snapshot blobs.

   A snapshot body inlined as a `:blob/content` datom sits in the index
   leaves, and every later transaction path-copies those leaves: 100KB+
   strings rewritten on every commit (incident 20261125132658-7db58723). So
   a FILE store keeps each body once, as `<root>/<h0h1>/<hash>.gz`, and the
   datom keeps only `:blob/hash` + `:blob/byte-count`. Same layout as
   hive-agent's chat-point blob store.

   A blob is written to a temp file in its shard directory and moved into
   place atomically, so a reader never sees half a blob. A body already on
   disk is not rewritten, only touched, so a sweep racing a commit that
   reuses it sees a fresh file. This ns only reads, lists and deletes files:
   which blobs are dead is decided by the store (`blob-sweep-plan`)."
  (:require [clojure.java.io :as io]
            [hive-dsl.result :as r]
            [malli.core :as m])
  (:import [java.io File]
           [java.nio.charset StandardCharsets]
           [java.nio.file CopyOption Files StandardCopyOption]
           [java.util.zip GZIPInputStream GZIPOutputStream]))

(defn blobs-root
  "The blob directory of the datahike file store at `db-path`. It sits
   BESIDE the datahike directory, never inside it."
  ^File [db-path]
  (io/file (str db-path ".blobs")))

(m/=> blobs-root [:=> [:cat [:string {:min 1}]] [:fn #(instance? File %)]])

(defn blob-file
  "The file holding the body with `hash` under `root`."
  ^File [root ^String hash]
  (io/file root (subs hash 0 2) (str hash ".gz")))

(m/=> blob-file [:=> [:cat :any [:string {:min 2}]] [:fn #(instance? File %)]])

(defn write-blob!
  "Store `content` under `hash` in `root`, once. -> true when it wrote the
   file, false when the body was already on disk."
  [root ^String hash ^String content]
  (let [f (blob-file root hash)]
    (if (.exists f)
      (do (.setLastModified f (System/currentTimeMillis)) false)
      (let [dir (doto (.getParentFile f) (.mkdirs))
            tmp (File/createTempFile "blob" ".tmp" dir)]
        (try
          (with-open [out (GZIPOutputStream. (io/output-stream tmp))]
            (.write out (.getBytes content StandardCharsets/UTF_8)))
          (Files/move (.toPath tmp) (.toPath f)
                      (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE
                                              StandardCopyOption/REPLACE_EXISTING]))
          true
          (finally (.delete tmp)))))))

(m/=> write-blob! [:=> [:cat :any [:string {:min 2}] :string] :boolean])

(defn read-blob
  "The body stored under `hash` in `root`, as a Result: (ok body), (ok nil)
   when there is no such file, (err :blob/unreadable) when the file is
   corrupt (a truncated or damaged gzip)."
  [root ^String hash]
  (let [f (blob-file root hash)]
    (if (.exists f)
      (r/try-effect* :blob/unreadable
        (with-open [in (GZIPInputStream. (io/input-stream f))]
          (slurp in :encoding "UTF-8")))
      (r/ok nil))))

(defn file-hash
  "The content hash a blob file name encodes (`<hash>.gz`), nil for any other
   name (a leftover temp file)."
  [^String file-name]
  (when (.endsWith file-name ".gz")
    (subs file-name 0 (- (count file-name) 3))))

(m/=> file-hash [:=> [:cat :string] [:maybe :string]])

(def BlobEntry
  "One file under a blob root, as `list-blobs` reads it. `:hash` is nil for a
   file that is not a `<hash>.gz` body."
  [:map [:path :string] [:hash [:maybe :string]] [:mtime-ms :int]])

(defn list-blobs
  "Every file under `root` as a `BlobEntry`; empty when `root` is absent."
  [root]
  (into []
        (comp (filter #(.isFile ^File %))
              (map (fn [^File f]
                     {:path     (.getPath f)
                      :hash     (file-hash (.getName f))
                      :mtime-ms (.lastModified f)})))
        (file-seq (io/file root))))

(m/=> list-blobs [:=> [:cat :any] [:vector BlobEntry]])

(defn delete-blob!
  "Delete the blob file at `path`. -> true when it is gone."
  [^String path]
  (let [f (io/file path)]
    (or (.delete f) (not (.exists f)))))

(m/=> delete-blob! [:=> [:cat :string] :boolean])

(m/=> read-blob [:=> [:cat :any [:string {:min 2}]]
                 [:or [:map [:ok [:maybe :string]]] [:map [:error :keyword]]]])
