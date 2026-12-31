;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.stripe-lock
  "The striped lock table behind file-guard's per-file locks.

   A stripe is a one-permit Semaphore plus a HOLDER RECORD
   {:id :op :thread :thread-name :acquired-at :depth :files :abandoned?}, so
   ownership is data rather than thread identity and any thread can release a
   stripe on the holder's behalf.

   `with-stripes*` takes a plan of stripes in ascending order, each within a
   timeout, and releases them in reverse on every exit path. The thread that
   holds a stripe re-enters it. A wait that cannot finish throws
   `lock-timeout-error`, naming the stripe, the holder and the next step.

   Stale holders: while waiting, an acquire reclaims a stripe whose holder
   thread is dead, or whose caller abandoned it (`*holder-context*`
   :abandoned?) at least `*abandoned-grace-ms*` ago. `reclaim-stripe!` does
   the same on demand, and with force also takes a stripe from a live holder.
   A reclaimed holder is REVOKED: `check-fence!` throws `:carto/lock-revoked`
   inside its transaction and its own release frees nothing.

   `held-stripes` lists every held stripe with its holder's liveness."
  (:require [clojure.string :as str])
  (:import [java.util.concurrent Semaphore TimeUnit]))

(def stripe-count
  "Number of lock stripes. Two distinct files share a stripe with probability
   1/stripe-count; sharing only serializes them, it never breaks exclusion."
  1024)

(defonce ^:private stripe-table
  (vec (repeatedly stripe-count
                   (fn [] {:permit (Semaphore. 1) :holder (atom nil)}))))

(def ^:dynamic *holder-context*
  "Description of the work about to take stripes, or nil: {:op string naming
   the operation, :abandoned? 0-arg fn that turns true once the operation's
   caller has given up on it}. Captured into every holder record taken while
   bound."
  nil)

(def ^:dynamic *abandoned-grace-ms*
  "How long a waiter leaves a stripe with an abandoned holder (caller gave up,
   thread still running) before reclaiming it."
  5000)

(def ^:dynamic *reclaim-poll-ms*
  "Longest slice of a stripe wait between two stale-holder checks."
  100)

(def ^:dynamic ^:private *held-ids*
  "Holder ids taken by the enclosing `with-stripes*` calls of this thread."
  #{})

(defonce ^:private revoked
  ;; {holder-id {:reason kw :at ms :stripe i :thread Thread}}
  (atom {}))

(defn stripe-index
  "Stripe of a canonical path string."
  [^String canonical]
  (Math/floorMod (.hashCode canonical) (int stripe-count)))

(defn- now-ms ^long [] (System/currentTimeMillis))

;; =============================================================================
;; Holder records
;; =============================================================================

(defn- thread-label
  "Printable identity of thread `t`: its id, its name when it has one, and
   whether it is virtual."
  [^Thread t]
  (let [n (.getName t)]
    (str "id " (.getId t)
         (when-not (str/blank? n) (str " " n))
         (when (.isVirtual t) " (virtual)"))))

(defn- caller-abandoned?
  "True when holder `h` carries an :abandoned? probe that answers true."
  [h]
  (boolean (when-let [f (:abandoned? h)]
             (try (f)
                  (catch Exception _probe-failure-reads-as-not-abandoned false)))))

(defn holder-liveness
  "Liveness of holder record `h`: :dead when its thread has terminated,
   :abandoned when its caller gave up while the thread still runs, else :live."
  [h]
  (cond
    (not (.isAlive ^Thread (:thread h))) :dead
    (caller-abandoned? h)                :abandoned
    :else                                :live))

(defn holder-view
  "Printable view of holder record `h` at wall clock `now`, or nil for nil:
   {:holder-id :op :thread :liveness :acquired-at :held-ms :depth :files}."
  [h now]
  (when h
    {:holder-id   (:id h)
     :op          (:op h)
     :thread      (:thread-name h)
     :liveness    (holder-liveness h)
     :acquired-at (:acquired-at h)
     :held-ms     (- (long now) (long (:acquired-at h)))
     :depth       (:depth h)
     :files       (:files h)}))

(defn- new-holder
  "A fresh holder record for the current thread taking a stripe for `files`."
  [files]
  (let [t   (Thread/currentThread)
        ctx *holder-context*]
    {:id          (str (java.util.UUID/randomUUID))
     :op          (:op ctx)
     :abandoned?  (:abandoned? ctx)
     :thread      t
     :thread-name (thread-label t)
     :acquired-at (now-ms)
     :depth       1
     :files       (vec files)}))

;; =============================================================================
;; Reclaim and fencing
;; =============================================================================

(defn- revoke!
  "Record holder `old` of stripe `i` as revoked for `reason`, dropping entries
   whose thread can no longer write (dead) or that are older than an hour."
  [i old reason]
  (let [now (now-ms)]
    (swap! revoked
           (fn [m]
             (assoc (into {}
                          (filter (fn [[_ v]]
                                    (and (.isAlive ^Thread (:thread v))
                                         (< (- now (long (:at v))) 3600000))))
                          m)
                    (:id old) {:reason reason :at now :stripe i :thread (:thread old)})))))

(defn- reclaim-holder!
  "Take stripe `i` away from holder `id` and revoke that holder.
   -> the reclaimed holder record, or nil when `id` no longer holds `i`."
  [i id reason]
  (let [{:keys [^Semaphore permit holder]} (nth stripe-table i)
        [old _] (swap-vals! holder (fn [h] (if (= id (:id h)) nil h)))]
    (when (= id (:id old))
      (revoke! i old reason)
      (.release permit)
      old)))

(defn- mark-abandoned-seen!
  "Stamp the first time a waiter saw holder `id` of `holder-atom` abandoned.
   -> that stamp, or nil when `id` no longer holds the stripe."
  [holder-atom id]
  (let [h (swap! holder-atom
                 (fn [x] (if (and x (= id (:id x)) (nil? (:abandoned-seen-at x)))
                           (assoc x :abandoned-seen-at (now-ms))
                           x)))]
    (when (= id (:id h)) (:abandoned-seen-at h))))

(defn- reclaim-if-stale!
  "Reclaim stripe `i` when its holder's thread is dead, or its caller has been
   seen abandoning it for at least `*abandoned-grace-ms*`.
   -> the reclaimed holder record, or nil."
  [i]
  (let [holder-atom (:holder (nth stripe-table i))]
    (when-let [h @holder-atom]
      (case (holder-liveness h)
        :dead      (reclaim-holder! i (:id h) :dead)
        :abandoned (when-let [seen (mark-abandoned-seen! holder-atom (:id h))]
                     (when (>= (- (now-ms) (long seen)) (long *abandoned-grace-ms*))
                       (reclaim-holder! i (:id h) :abandoned)))
        nil))))

(defn check-fence!
  "Throw `:carto/lock-revoked` when a stripe this thread's enclosing
   `with-stripes*` holds has been reclaimed from it; a no-op otherwise."
  []
  (when (seq *held-ids*)
    (let [r @revoked]
      (when-let [id (some (fn [held] (when (contains? r held) held)) *held-ids*)]
        (let [{:keys [reason stripe]} (get r id)]
          (throw (ex-info (str "carto write refused: the file lock this edit held (stripe "
                               stripe ") was reclaimed from it (" (name reason)
                               "), so another edit may own the file now. Re-read the"
                               " file and plan the edit again.")
                          {:error     :carto/lock-revoked
                           :holder-id id
                           :stripe    stripe
                           :reason    reason})))))))

;; =============================================================================
;; Lock-timeout error
;; =============================================================================

(defn- reclaim-hint
  "Caller-facing next step for a lock on `stripe` held by holder `view`."
  [stripe view]
  (let [release (str "code command=\"carto guard-release\" stripe=" stripe)]
    (case (:liveness view)
      :dead      (str "Its thread is dead; reclaim it with " release ".")
      :abandoned (str "Its caller gave up on it; a waiter reclaims it after "
                      *abandoned-grace-ms* " ms, or reclaim it now with " release ".")
      :live      (str "Retry once that edit finishes. If it is stuck, reclaim it with "
                      release " force=true (its later writes are then refused).")
      "The holder released it as the wait ended; retry.")))

(defn- holder-clause
  "One clause naming holder `view`, for the lock-timeout message."
  [view]
  (if view
    (str "held by " (or (:op view) "an unnamed carto edit")
         " (holder " (:holder-id view) ", thread " (:thread view) ", "
         (name (:liveness view)) ", held "
         (format "%.1f" (/ (double (:held-ms view)) 1000.0)) " s)")
    "held by an edit that released it as the wait ended"))

(defn lock-timeout-error
  "The ex-info thrown when stripe `stripe` (covering `files`) cannot be taken
   within `timeout-ms`; `holder` is the stripe's holder record at that moment.
   Data: :error :carto/file-locked, :file, :files, :stripe, :timeout-ms,
   :holder (see `holder-view`) and :reclaim (the next step, as text)."
  [stripe files timeout-ms holder]
  (let [view (holder-view holder (now-ms))
        hint (reclaim-hint stripe view)]
    (ex-info (str "carto edit refused: " (first files) " is locked (stripe " stripe "), "
                  (holder-clause view) ". Waited " timeout-ms " ms. " hint)
             {:error      :carto/file-locked
              :file       (first files)
              :files      files
              :stripe     stripe
              :timeout-ms timeout-ms
              :holder     view
              :reclaim    hint})))

;; =============================================================================
;; Acquire / release
;; =============================================================================

(defn- reenter!
  "Deepen stripe `i` when thread `t` already holds it. -> the holder id, or nil."
  [i ^Thread t]
  (let [holder  (:holder (nth stripe-table i))
        [old _] (swap-vals! holder (fn [h] (if (and h (identical? t (:thread h)))
                                             (update h :depth inc)
                                             h)))]
    (when (and old (identical? t (:thread old)))
      (:id old))))

(defn- acquire-stripe!
  "Take stripe `i` for `files` within `timeout-ms`, reclaiming it from a stale
   holder while waiting. -> the holder id. Throws `lock-timeout-error`."
  [i files timeout-ms]
  (or (reenter! i (Thread/currentThread))
      (let [{:keys [^Semaphore permit holder]} (nth stripe-table i)
            deadline (+ (now-ms) (long timeout-ms))]
        (loop []
          (let [slice (max 0 (min (long *reclaim-poll-ms*) (- deadline (now-ms))))]
            (cond
              (.tryAcquire permit slice TimeUnit/MILLISECONDS)
              (let [h (new-holder files)]
                (reset! holder h)
                (:id h))

              (reclaim-if-stale! i) (recur)

              (< (now-ms) deadline) (recur)

              :else (throw (lock-timeout-error i files timeout-ms @holder))))))))

(defn- release-stripe!
  "Undo one acquire of stripe `i` by holder `id`. A holder the stripe was
   reclaimed from frees nothing."
  [i id]
  (let [{:keys [^Semaphore permit holder]} (nth stripe-table i)
        [old new] (swap-vals! holder (fn [h] (if (= id (:id h))
                                               (when (> (long (:depth h)) 1)
                                                 (update h :depth dec))
                                               h)))]
    (when (and (= id (:id old)) (nil? new))
      (.release permit))))

(defn with-stripes*
  "Call `f` holding every stripe of `plan` ({:stripe i :files [...]} entries in
   ascending stripe order), each taken within `timeout-ms`, and release them
   in reverse order on every exit path. Throws `lock-timeout-error` when a
   stripe is not taken in time; nothing stays held in that case."
  [plan timeout-ms f]
  (let [held (java.util.ArrayDeque.)]
    (try
      (doseq [{:keys [stripe files]} plan]
        (.push held [stripe (acquire-stripe! stripe files timeout-ms)]))
      (binding [*held-ids* (into *held-ids* (map second) held)]
        (f))
      (finally
        (while (not (.isEmpty held))
          (let [[i id] (.pop held)]
            (release-stripe! i id)))))))

;; =============================================================================
;; Inspection and on-demand reclaim
;; =============================================================================

(defn held-stripes
  "Every stripe held now, in stripe order: (holder-view + :stripe) maps."
  []
  (let [now (now-ms)]
    (into []
          (keep-indexed (fn [i {:keys [holder]}]
                          (when-let [h @holder]
                            (assoc (holder-view h now) :stripe i))))
          stripe-table)))

(defn reclaim-stripe!
  "Take stripe `i` from its holder and revoke that holder. Without `force?`
   only a :dead or :abandoned holder is reclaimed.
   -> {:stripe i :released? bool :reason kw :holder view-or-nil}; :reason is
   :not-held, :live-holder, :released-meanwhile, or the holder's liveness
   (:forced when a live holder was taken by force)."
  [i force?]
  (let [h    @(:holder (nth stripe-table i))
        view (holder-view h (now-ms))
        live (:liveness view)]
    (cond
      (nil? h)
      {:stripe i :released? false :reason :not-held :holder nil}

      (and (= :live live) (not force?))
      {:stripe i :released? false :reason :live-holder :holder view}

      :else
      (let [reason (if (= :live live) :forced live)]
        (if (reclaim-holder! i (:id h) reason)
          {:stripe i :released? true :reason reason :holder view}
          {:stripe i :released? false :reason :released-meanwhile :holder view})))))
