;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.cutoff
  "Early cutoff for `scan-files!` (CWF-2, design 20261217161513-1c5b1c7b
   items 1 and 3). A pass whose every file still holds the bytes, the project
   configuration and the projection code its last CERTIFIED pass projected
   has nothing to project: it answers a skipped report, with no kondo run, no
   embed and no edge transact, and still certifies its files so the commit
   settles.

   What a pass vouches for is a checkpoint entry {:sha :stamp} per file. The
   stamp names everything else the projection depends on (`scan` builds it:
   the project config hash `scope-roots/config-hash`, the projection-code
   epoch and the macro-grammar registry generation), so a deps.edn change, a
   hot reload of the projection code or a grammar-registry reset each make
   the unchanged bytes project again.

   The checkpoint is a port (`ICheckpoint`) on the scan's ports under
   `:projection-checkpoint`. The production one (`default-checkpoint`) is a
   `lifetime-checkpoint` over the live :carto KG store: its entries live
   exactly as long as the store they vouch for, so a KG reset, restore or
   reopen (a new store) reprojects every file. The wholesale deleters that
   keep the store but empty it of a project (`scan-project!`, `purge-scope!`,
   `reset-scope`) drop that project's entries (`forget-project!`). The
   persisted hash rows cannot serve: the post-write re-projection, the path
   this cutoff exists for, never writes them. A request with `:force? true`
   (the repair path: the user-facing scan-files and sync) is never cut off.

   A caller that injects its own ports and no checkpoint gets no cutoff, so a
   test store is never skipped against a checkpoint another store earned.
   Pure decision: `cutoff?`."
  (:import [java.security MessageDigest])
  (:require [hive-carto.cartography.slots :as slots]
            [malli.core :as m]))

(defprotocol ICheckpoint
  (-projected [this project-id file]
    "The {:sha :stamp} the last certified pass of FILE recorded and that is
     still vouched for, or nil.")
  (-record! [this project-id file->entry]
    "Merge FILE -> {:sha :stamp} for the files a pass certified; a nil entry
     drops the file.")
  (-forget! [this project-id]
    "Drop every checkpoint of PROJECT-ID.")
  (-forget-files! [this files]
    "Drop the checkpoints of FILES under every project."))

(defn- merge-entries [cur file->entry]
  (reduce-kv (fn [acc f e] (if e (assoc acc f e) (dissoc acc f)))
             (or cur {})
             file->entry))

(defn- drop-files
  "{pid {file entry}} without FILES under any pid. Pure."
  [by-pid files]
  (let [gone (set files)]
    (into {} (map (fn [[pid m]] [pid (into {} (remove (comp gone key)) m)])) by-pid)))

(defn memory-checkpoint
  "An in-memory ICheckpoint: what this process recorded, vouched for by
   nothing else. A test port; production uses `lifetime-checkpoint`."
  []
  (let [state (atom {})]
    (reify ICheckpoint
      (-projected [_ project-id file] (get-in @state [(str project-id) file]))
      (-record! [_ project-id file->entry]
        (swap! state update (str project-id) merge-entries file->entry))
      (-forget! [_ project-id] (swap! state dissoc (str project-id)))
      (-forget-files! [_ files] (swap! state drop-files files)))))

(defn lifetime-checkpoint
  "An ICheckpoint that shares the lifetime of the store LIFETIME-FN names:
   (lifetime-fn) answers a token for the KG store the projection writes to
   (its identity), or nil when there is none. An entry recorded under one
   token vouches for nothing under another, so a KG that was reset, restored
   or reopened reprojects every file; on a token change the old entries are
   dropped. No token, or a token read that throws, vouches for nothing.
   STATE (default a fresh atom) holds plain data, {:token t :entries {pid
   {file entry}}}, so it survives a reload of this namespace."
  ([lifetime-fn] (lifetime-checkpoint lifetime-fn (atom {})))
  ([lifetime-fn state]
   (let [token   (fn [] (try (lifetime-fn) (catch Throwable _ nil)))
         current (fn [t] (swap! state (fn [s] (if (= t (:token s)) s {:token t :entries {}}))))]
     (reify ICheckpoint
       (-projected [_ project-id file]
         (when-let [t (token)]
           (get-in (current t) [:entries (str project-id) file])))
       (-record! [_ project-id file->entry]
         (when-let [t (token)]
           (current t)
           (swap! state update-in [:entries (str project-id)] merge-entries file->entry)))
       (-forget! [_ project-id]
         (swap! state update :entries dissoc (str project-id)))
       (-forget-files! [_ files]
         (swap! state update :entries drop-files files))))))

(defn- carto-store-token
  "Identity of the live :carto KG store, the store the projection writes its
   edges to, or nil when no host provides one."
  []
  (when-let [store (slots/slot-fn :store)]
    (some-> (store :carto) System/identityHashCode)))

(defonce ^:private default-state (atom {}))

(def default-checkpoint
  "The production checkpoint: the live :carto store's lifetime. A `def` over
   a `defonce` state, so a reload of this namespace rebuilds it against the
   current protocol and keeps what it recorded (a reload also moves the
   projection stamp, so nothing it kept cuts a pass off)."
  (lifetime-checkpoint carto-store-token default-state))

(defn forget-project!
  "Drop PROJECT-ID's entries from the production checkpoint: the next pass of
   any of its files projects in full. Returns nil."
  [project-id]
  (when (some? project-id) (-forget! default-checkpoint project-id))
  nil)

(defn forget-files!
  "Drop the production checkpoints of FILES, under every project (a deleter
   need not name the scan's project id): the next pass of any of them
   projects in full, so a file whose rows a single-file deleter removed is
   never cut off against the projection it removed. Non-string members are
   ignored. Returns nil."
  [files]
  (when-let [fs (seq (filter string? files))]
    (-forget-files! default-checkpoint fs))
  nil)

(m/=> forget-files! [:=> [:cat [:or [:sequential any?] [:set any?]]] :nil])

(defn file-hash
  "SHA-256 hex of FILE's bytes, or nil when it cannot be read. The same
   digest the persisted hash rows hold."
  [file]
  (try
    (let [bytes (java.nio.file.Files/readAllBytes
                 (.toPath (java.io.File. ^String file)))
          d     (.digest (MessageDigest/getInstance "SHA-256") bytes)]
      (apply str (map #(format "%02x" (bit-and % 0xff)) d)))
    (catch Exception _ nil)))

(defn cutoff?
  "Pure: true when every file of HASHES (file -> hash) has a hash, and
   PROJECTED (file -> {:sha :stamp}) holds that hash under STAMP."
  [hashes projected stamp]
  (boolean (and (seq hashes)
                (every? (fn [[f h]]
                          (let [e (get projected f)]
                            (and h (= h (:sha e)) (= stamp (:stamp e)))))
                        hashes))))

(defn plan
  "{:hashes {file hash} :cutoff? bool} for FILES against CHECKPOINT under
   :stamp (nil checkpoint = no cutoff, hashes still read; :force? = no
   cutoff). A pass that is not cut off first drops its files' checkpoints,
   so a pass that then fails can never leave one naming bytes the KG does
   not hold."
  [checkpoint project-id files {:keys [stamp force?]}]
  (let [hashes (into {} (map (juxt identity file-hash)) files)
        cut?   (boolean
                (and checkpoint (not force?)
                     (cutoff? hashes
                              (into {} (map (fn [f] [f (-projected checkpoint project-id f)]))
                                    files)
                              stamp)))]
    (when (and checkpoint (not cut?) (seq files))
      (-record! checkpoint project-id (zipmap files (repeat nil))))
    {:hashes hashes :cutoff? cut?}))

(defn skipped-response
  "The report of a pass cut off before analysis, or nil when it was not."
  [{:keys [cutoff files]}]
  (when (:cutoff? cutoff)
    {:snippets 0 :edges 0 :updated-files 0 :errors [] :warnings []
     :certified-files (set files) :collect-errors [] :retracted 0
     :skipped :unchanged}))

(defn settle!
  "Record the checkpoint of every file RESPONSE certified, at the hash the
   pass read before analysis and under STAMP (read after the pass's prep, so
   a grammar install the pass made is part of it). A pass that was cut off,
   or answered errors, records nothing. Returns RESPONSE."
  [{:keys [cutoff project-id ports]} stamp response]
  (let [checkpoint (:projection-checkpoint ports)
        certified  (:certified-files response)]
    (when (and checkpoint (not (:cutoff? cutoff)) (seq certified)
               (empty? (:errors response)))
      (-record! checkpoint project-id
                (into {} (keep (fn [f] (when-let [h (get (:hashes cutoff) f)]
                                         [f {:sha h :stamp stamp}])))
                      certified))))
  response)
