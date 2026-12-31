;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.contract-registry
  "Subject-scoped removal from malli's LIVE function-schema registry: the seam
   an applied `:action/install-contract` inverse goes through so the running
   image stops reporting a contract whose source is gone.

   malli's registry is ADDITIVE — reloading a file that no longer declares
   `m/=>` leaves the earlier registration standing.

   Pinned to malli 0.20.1, which exposes no subject-scoped deregistration:
   `malli.core/-deregister-function-schemas!` clears a whole MODE key. The
   private `malli.core/-function-schemas*` atom — shape
   `{mode {ns-sym {name-sym {:schema .. :ns .. :name ..}}}}` — is reached in
   `deregister!` and `restore!`, and nowhere else in this codebase.

   EFFECTFUL. The pure contract vocabulary is
   `hive-carto.artisan.action-algebra.contract`."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def ^:private default-mode
  :clj)

(defn subject-of
  "`[ns-sym name-sym]` for qualified name `qn` (string or symbol), or nil when
   `qn` names no subject. PURE."
  [qn]
  (when-let [s (cond
                 (symbol? qn) qn
                 (and (string? qn) (not (str/blank? qn))) (symbol qn)
                 :else nil)]
    (when-let [ns-part (namespace s)]
      [(symbol ns-part) (symbol (name s))])))

(defn forget
  "`registry` without the entry at `[mode ns-sym name-sym]`. A namespace left
   with no entries is dropped. Total: an absent subject returns `registry`
   identically. PURE."
  [registry mode ns-sym name-sym]
  (let [entries (get-in registry [mode ns-sym])]
    (if (contains? entries name-sym)
      (let [remaining (dissoc entries name-sym)]
        (if (seq remaining)
          (assoc-in registry [mode ns-sym] remaining)
          (update registry mode dissoc ns-sym)))
      registry)))

(defn registered?
  "True when the live registry under `mode` (default :clj) holds a function
   schema for subject `qn`."
  ([qn] (registered? qn default-mode))
  ([qn mode]
   (boolean
    (when-let [[ns-sym name-sym] (subject-of qn)]
      (contains? (get (m/function-schemas mode) ns-sym) name-sym)))))

(defn deregister!
  "Remove subject `qn`'s function schema from malli's live registry under
   `mode` (default :clj), leaving every other subject — siblings in the same
   namespace included — registered.

   Returns true when an entry was removed, false when there was none or `qn`
   is not a qualified name. Idempotent; never throws on an unknown subject."
  ([qn] (deregister! qn default-mode))
  ([qn mode]
   (if-let [[ns-sym name-sym] (subject-of qn)]
     (let [[before _] (swap-vals! @#'m/-function-schemas*
                                  forget mode ns-sym name-sym)]
       (contains? (get-in before [mode ns-sym]) name-sym))
     false)))

(defn capture
  "`{[ns-sym name-sym] entry}` for every qn in `qns` the live registry under
   `mode` (default :clj) currently holds. A qn with no live entry, and a qn
   that names no subject, are both omitted. Reads the registry; mutates
   nothing."
  ([qns] (capture qns default-mode))
  ([qns mode]
   (let [reg (m/function-schemas mode)]
     (reduce (fn [acc qn]
               (if-let [[ns-sym name-sym] (subject-of qn)]
                 (if-let [entry (get-in reg [ns-sym name-sym])]
                   (assoc acc [ns-sym name-sym] entry)
                   acc)
                 acc))
             {}
             qns))))

(defn restore!
  "Re-insert every entry `capture` recorded into the live registry under `mode`
   (default :clj). Subjects not in `captured` are left alone; a subject still
   present is overwritten with the identical entry. Returns the number of
   subjects re-inserted."
  ([captured] (restore! captured default-mode))
  ([captured mode]
   (when (seq captured)
     (swap! @#'m/-function-schemas*
            (fn [registry]
              (reduce (fn [reg [[ns-sym name-sym] entry]]
                        (assoc-in reg [mode ns-sym name-sym] entry))
                      registry
                      captured))))
   (count captured)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Qn
  "A subject named by qualified name, as a string or a symbol; anything else
   names no subject and is tolerated."
  [:or :string :symbol :nil])

(def ^:private Registry
  "malli's function-schema registry shape: mode -> ns -> name -> entry."
  [:map-of :keyword [:map-of :symbol [:map-of :symbol :any]]])

(def ^:private Captured
  "`capture`'s answer: `[ns-sym name-sym]` -> registry entry."
  [:map-of [:tuple :symbol :symbol] :any])

(m/=> subject-of [:=> [:cat :any] [:maybe [:tuple :symbol :symbol]]])
(m/=> forget [:=> [:cat Registry :keyword :symbol :symbol] Registry])
(m/=> registered? [:function [:=> [:cat Qn] :boolean] [:=> [:cat Qn :keyword] :boolean]])
(m/=> deregister! [:function [:=> [:cat Qn] :boolean] [:=> [:cat Qn :keyword] :boolean]])
(m/=> capture [:function
               [:=> [:cat [:sequential Qn]] Captured]
               [:=> [:cat [:sequential Qn] :keyword] Captured]])
(m/=> restore! [:function
                [:=> [:cat [:maybe Captured]] [:int {:min 0}]]
                [:=> [:cat [:maybe Captured] :keyword] [:int {:min 0}]]])
