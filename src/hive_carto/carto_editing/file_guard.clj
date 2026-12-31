;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.file-guard
  "Concurrency guard for the carto mutation path: per-file locks, atomic
   replacement, content hashes and a per-transaction write journal.

   Locks: the stripes of `stripe-lock`, indexed by the canonical path, each
   owned by a holder record rather than a thread. `with-file-locks*` acquires
   the stripes of every path in ascending stripe order, so two transactions
   naming overlapping files in any order cannot deadlock. Each acquire waits
   at most `*lock-timeout-ms*`, reclaiming a stripe from a dead or abandoned
   holder on the way; a timeout releases what was taken and throws ex-info
   whose data carries `:error :carto/file-locked`, the `:file`, the `:stripe`
   and the `:holder`. Locks are reentrant per thread, so a nested transaction
   on the same thread re-enters instead of waiting on itself. A write inside
   a transaction whose lock was reclaimed throws `:carto/lock-revoked`.

   Writes: `atomic-write!` writes a sibling temp file and renames it over the
   target (ATOMIC_MOVE, falling back to REPLACE_EXISTING), so a reader never
   observes a partially written file. An existing target's POSIX permissions
   are copied to the replacement. The temp file is removed on every exit path.

   Journal: while `*journal*` is bound to an atom, every guarded write or
   delete records `{canonical-path post-image-hash}` into it (nil hash for a
   deleted file). Rollback compares disk against that post-image to decide
   whether a file still holds this transaction's write.

   `with-guarded-writes` binds the journal and, when hive-shape's filesystem
   port still holds its default JVM adapter, swaps in `atomic-filesystem` so
   hive-shape.fs.ops writes are atomic and journaled too. A caller-installed
   adapter (an in-memory test filesystem) is left in place."
  (:require [clojure.java.io :as io]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.carto-editing.stripe-lock :as sl]
            [hive-shape.fs.port :as fs-port]
            [clojure.string :as str]
            [malli.core :as m])
  (:import [java.io File IOException]
           [java.nio.charset StandardCharsets]
           [java.nio.file AtomicMoveNotSupportedException CopyOption Files
            LinkOption OpenOption Path StandardCopyOption StandardOpenOption]))

;; =============================================================================
;; Paths and hashes
;; =============================================================================

(defn canonical-path
  "Canonical absolute path string of `path`. Works for a path that does not
   exist yet (the existing prefix is resolved). Falls back to the absolute
   path when canonicalization throws."
  ^String [path]
  (let [f (io/file (str path))]
    (try
      (.getCanonicalPath f)
      (catch IOException _
        (.getAbsolutePath f)))))

(defn content-hash
  "SHA-256 hex of `content`, or nil for nil content."
  [content]
  (when (some? content)
    (digest/sha256 content)))

(defn file-hash
  "SHA-256 hex of the file at `path`, or nil when it does not exist."
  [path]
  (let [f (io/file (str path))]
    (when (.isFile f)
      (content-hash (slurp f)))))

(defn normalize-hash
  "Lower-case hex of a caller-supplied hash, with any sha256: prefix removed.
   nil for nil or blank input."
  [h]
  (let [s (some-> h str str/trim str/lower-case)]
    (when-not (str/blank? s)
      (str/replace s #"^sha-?256:" ""))))

;; =============================================================================
;; Striped locks
;; =============================================================================

(def stripe-count
  "Number of lock stripes; see `stripe-lock/stripe-count`."
  sl/stripe-count)

(def ^:dynamic *lock-timeout-ms*
  "Upper bound on the wait for any single file lock."
  30000)

(def stripe-index
  "Stripe of a canonical path string; see `stripe-lock/stripe-index`."
  #'sl/stripe-index)

(defn lock-plan
  "Acquisition plan for `paths`: a vector of {:stripe i :files [canonical ...]}
   in ascending stripe order, one entry per distinct stripe. Blank and nil
   paths are ignored."
  [paths]
  (->> paths
       (keep (fn [p] (when-not (or (nil? p) (= "" (str p))) (canonical-path p))))
       distinct
       (group-by stripe-index)
       (sort-by key)
       (mapv (fn [[i fs]] {:stripe i :files (vec (sort fs))}))))

(defn with-file-locks*
  "Call `f` while holding the lock of every path in `paths`, released in
   reverse order on every exit path. Throws `stripe-lock/lock-timeout-error`
   when a lock is not acquired within `*lock-timeout-ms*`; nothing stays held
   in that case."
  [paths f]
  (sl/with-stripes* (lock-plan paths) *lock-timeout-ms* f))

(defmacro with-file-locks
  "Evaluate `body` holding the lock of every path in `paths`.
   See `with-file-locks*`."
  [paths & body]
  `(with-file-locks* ~paths (fn [] ~@body)))

(defn locked-error?
  "True when `t` is the lock-timeout ex-info."
  [t]
  (= :carto/file-locked (:error (ex-data t))))

;; =============================================================================
;; Write journal
;; =============================================================================

(def ^:dynamic *journal*
  "Atom of {canonical-path post-image-hash} for the running transaction, or nil."
  nil)

(defn new-journal
  "A fresh, empty write journal."
  []
  (atom {}))

(defn- record!
  [^String canonical hash]
  (when-let [j *journal*]
    (swap! j assoc canonical hash)))

;; =============================================================================
;; Atomic write / delete
;; =============================================================================

(defn- temp-sibling
  ^Path [^Path target]
  (.resolveSibling target
                   (str "." (.getFileName target) ".carto-"
                        (java.util.UUID/randomUUID) ".tmp")))

(defn- write-temp!
  "Write `content` as UTF-8 to the new file `tmp`."
  [^Path tmp ^String content]
  (with-open [out (Files/newOutputStream
                   tmp (into-array OpenOption [StandardOpenOption/CREATE_NEW
                                               StandardOpenOption/WRITE]))]
    (.write out (.getBytes content StandardCharsets/UTF_8))))

(defn- copy-permissions!
  [^Path from ^Path to]
  (when (Files/exists from (make-array LinkOption 0))
    (try
      (Files/setPosixFilePermissions
       to (Files/getPosixFilePermissions from (make-array LinkOption 0)))
      (catch UnsupportedOperationException _ nil))))

(defn- move-into-place!
  [^Path tmp ^Path target]
  (try
    (Files/move tmp target (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE
                                                   StandardCopyOption/REPLACE_EXISTING]))
    (catch AtomicMoveNotSupportedException _
      (Files/move tmp target (into-array CopyOption [StandardCopyOption/REPLACE_EXISTING])))))

(defn atomic-write!
  "Replace the file at `path` with `content` (UTF-8) atomically: temp sibling,
   then rename. The parent directory must exist, as with spit. Records the
   post-image in `*journal*`. Returns nil; throws on IO failure, leaving the
   target untouched and no temp file behind, and throws `:carto/lock-revoked`
   before writing when the enclosing transaction's lock was reclaimed."
  [path ^String content]
  (sl/check-fence!)
  (let [canonical (canonical-path path)
        target    (.toPath (File. canonical))
        tmp       (temp-sibling target)]
    (try
      (write-temp! tmp content)
      (copy-permissions! target tmp)
      (sl/check-fence!)
      (move-into-place! tmp target)
      (record! canonical (content-hash content))
      nil
      (finally
        (Files/deleteIfExists tmp)))))

(defn delete-file!
  "Delete the file at `path` if present. Records a nil post-image in
   `*journal*`. Returns true when the file is absent afterwards. Throws
   `:carto/lock-revoked` before deleting when the enclosing transaction's lock
   was reclaimed."
  [path]
  (sl/check-fence!)
  (let [canonical (canonical-path path)
        f         (File. canonical)]
    (when (.exists f) (.delete f))
    (record! canonical nil)
    (not (.exists f))))

;; =============================================================================
;; Guarded single-file edits
;; =============================================================================

(defn write-conflict-error
  "The ex-info thrown when a file no longer holds the content an edit was
   planned against."
  [path expected actual]
  (ex-info (str "carto write refused: " path " changed since the edit was"
                " planned. Re-read it and plan again.")
           {:error         :carto/write-conflict
            :file          (str path)
            :expected-hash expected
            :actual-hash   actual}))

(defn conflict-error?
  "True when `t` is a write conflict, a lock timeout or a revoked lock: a
   refusal to report, not a failure to rethrow."
  [t]
  (contains? #{:carto/write-conflict :carto/file-locked :carto/lock-revoked}
             (:error (ex-data t))))

(defn guarded-write!
  "Replace `path` with `content` holding its lock, atomically. With
   `expected-hash` (the hash of the content the edit was computed from) the
   write is refused with `write-conflict-error` unless the file still holds
   exactly that content. Returns nil."
  ([path content] (guarded-write! path content nil))
  ([path content expected-hash]
   (with-file-locks [path]
     (when-let [expected (normalize-hash expected-hash)]
       (let [actual (file-hash path)]
         (when (not= expected actual)
           (throw (write-conflict-error path expected actual)))))
     (atomic-write! path content))))

(defn guarded-delete!
  "Delete `path` holding its lock. Returns true when it is absent afterwards."
  [path]
  (with-file-locks [path]
    (delete-file! path)))

(defn update-file!
  "Read, transform and write `path` as ONE step under its lock, so no other
   carto edit can land between the read and the write. `f` receives the
   current content (nil when the file is absent) and returns the new content,
   or nil to leave the file as it is.
   -> {:old content :new content :written? bool}"
  [path f]
  (with-file-locks [path]
    (let [file (io/file (str path))
          old  (when (.isFile file) (slurp file))
          new  (f old)]
      (if (and (some? new) (not= new old))
        (do (atomic-write! path new)
            {:old old :new new :written? true})
        {:old old :new old :written? false}))))

(defn restore-if-unchanged!
  "Roll one file back to `backup` (nil = the file did not exist) only while it
   still holds `post-hash`, the content this transaction wrote. A file someone
   else changed since is left alone.
   -> :restored | :conflict"
  [path backup post-hash]
  (with-file-locks [path]
    (if (= (normalize-hash post-hash) (file-hash path))
      (do (if (some? backup)
            (atomic-write! path backup)
            (delete-file! path))
          :restored)
      :conflict)))

;; =============================================================================
;; hive-shape filesystem port adapter
;; =============================================================================

(defrecord AtomicFilesystem []
  fs-port/IFilesystem
  (-read [_ path] (slurp path))
  (-write! [_ path content] (atomic-write! path content) nil)
  (-exists? [_ path] (.exists (io/file path))))

(def atomic-filesystem
  "IFilesystem adapter whose writes go through `atomic-write!`."
  (->AtomicFilesystem))

(defn guarded-filesystem
  "The adapter to install for a guarded transaction: `atomic-filesystem` in
   place of hive-shape's default JVM adapter, otherwise the current one.
   Matched by class name so a reloaded hive-shape.fs.port still matches."
  [current]
  (if (= "hive_shape.fs.port.JvmFilesystem" (some-> current class .getName))
    atomic-filesystem
    current))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Sha256Hex
  "Lower-case SHA-256 hex digest."
  [:re {:gen/fmap (fn [s] (digest/sha256 (str s)))} #"^[0-9a-f]{64}$"])

(def PathLike
  "A file path as callers pass it: a string, or a java.io.File."
  [:or [:string {:gen/elements ["/tmp/carto-fg-a.clj" "/tmp/carto-fg-b.clj" "rel/x.clj" "/tmp/../tmp/c.clj"]}]
   [:fn {:gen/elements [(File. "/tmp/carto-fg-f.clj")]} #(instance? File %)]])

(def HashInput
  "A caller-supplied hash: hex, optionally sha256:-prefixed, any case, or absent."
  [:or :nil
   [:enum "" "  " "SHA256:ABCDEF" "sha-256:00ff" "deadBEEF"]
   :string])

(def LockPlan
  "Ascending-stripe acquisition plan."
  [:vector [:map {:closed true}
            [:stripe nat-int?]
            [:files [:vector {:min 1} :string]]]])

(def UpdateOutcome
  "What `update-file!` answers."
  [:map {:closed true} [:old [:maybe :string]] [:new [:maybe :string]] [:written? :boolean]])

(m/=> canonical-path [:=> [:cat [:or PathLike :string]] [:and :string [:fn #(str/starts-with? % "/")]]])
(m/=> content-hash [:=> [:cat [:maybe :string]] [:maybe Sha256Hex]])
(m/=> file-hash [:=> [:cat PathLike] [:maybe Sha256Hex]])
(m/=> normalize-hash [:=> [:cat HashInput] [:maybe [:string {:min 1}]]])
(m/=> lock-plan [:=> [:cat [:sequential [:or :nil PathLike]]] LockPlan])
(m/=> with-file-locks* [:=> [:cat [:sequential [:or :nil PathLike]] [:=> [:cat] :any]] :any])
(m/=> locked-error? [:=> [:cat :any] :boolean])
(m/=> new-journal [:=> [:cat] [:fn #(and (instance? clojure.lang.Atom %) (= {} @%))]])
(m/=> atomic-write! [:=> [:cat PathLike :string] :nil])
(m/=> delete-file! [:=> [:cat PathLike] :boolean])
(m/=> write-conflict-error [:=> [:cat PathLike [:maybe :string] [:maybe :string]]
                            [:fn #(= :carto/write-conflict (:error (ex-data %)))]])
(m/=> conflict-error? [:=> [:cat :any] :boolean])
(m/=> guarded-write! [:function
                      [:=> [:cat PathLike :string] :nil]
                      [:=> [:cat PathLike :string HashInput] :nil]])
(m/=> guarded-delete! [:=> [:cat PathLike] :boolean])
(m/=> update-file! [:=> [:cat PathLike [:=> [:cat [:maybe :string]] [:maybe :string]]] UpdateOutcome])
(m/=> restore-if-unchanged! [:=> [:cat PathLike [:maybe :string] HashInput] [:enum :restored :conflict]])
(m/=> guarded-filesystem [:=> [:cat :any] :any])

(defmacro with-guarded-writes
  "Evaluate `body` with `*journal*` bound to `journal` and hive-shape's
   filesystem port routed through `atomic-write!` (see `guarded-filesystem`)."
  [journal & body]
  `(binding [*journal*     ~journal
             fs-port/*fs* (guarded-filesystem fs-port/*fs*)]
     ~@body))
