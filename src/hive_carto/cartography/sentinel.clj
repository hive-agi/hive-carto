;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.sentinel
  "Backend sentinel for the carto store. Records which backend owns
   the carto collection so split-brain (last write to backend X,
   current alias to Y) surfaces as an explicit Result :err on session
   start instead of a silent rescan. All public fns return Results."
  (:require [clojure.edn :as edn]
            [hive-dsl.result :as r :refer [rescue]]
            [malli.core :as m])
  (:import [java.io File]
           [java.net InetAddress]
           [java.nio.file CopyOption Files Path Paths StandardCopyOption]
           [java.nio.file.attribute FileAttribute]))

(def sentinel-shape
  "Malli schema for the on-disk sentinel payload."
  [:map {:closed true}
   [:slot       [:= :carto]] [:backend    :keyword]
   [:collection :string]     [:written-at :int]
   [:hostname   :string]])

(def ^:private validator (m/validator sentinel-shape))

(defn- ->path ^Path [p] (Paths/get (str p) (into-array String [])))
(defn- hostname [] (r/rescue "unknown" (.getHostName (InetAddress/getLocalHost))))

(defn make-payload
  "Sentinel map. 1-arity auto-fills :written-at + :hostname (the effect
   boundary); the 3-arity is pure — caller injects them."
  ([m] (make-payload m (System/currentTimeMillis) (hostname)))
  ([{:keys [backend collection]} written-at host]
   {:slot :carto :backend backend :collection collection
    :written-at written-at :hostname host}))

(defn read!
  "Read sentinel. :ok map | :err :sentinel-missing | :err :sentinel-corrupt."
  [path]
  (let [^File f (File. (str path))]
    (if-not (.exists f)
      (r/err :sentinel-missing {:path (str path)})
      (let [parsed (rescue :?_current-ns_?/x
                     (edn/read-string (slurp f)))]
        (cond
          (= ::x parsed)           (r/err :sentinel-corrupt {:path (str path) :reason :edn-parse})
          (not (validator parsed)) (r/err :sentinel-corrupt {:path (str path) :reason :shape-invalid})
          :else                    (r/ok parsed))))))

(defn write!
  "Atomic write via temp + Files/move ATOMIC_MOVE. Creates parent dir.
   :ok path-str | :err :sentinel-write-failed."
  [path m]
  (r/try-effect* :sentinel-write-failed
    (let [^File tgt    (File. (str path))
          ^File parent (.getParentFile tgt)
          _            (when parent (.mkdirs parent))
          ^Path tp     (.toPath tgt)
          ^Path tmp    (Files/createTempFile (.toPath parent) ".sentinel-" ".tmp"
                                             (into-array FileAttribute []))]
      (spit (.toFile tmp) (pr-str m))
      (Files/move tmp tp (into-array CopyOption
                                     [StandardCopyOption/ATOMIC_MOVE
                                      StandardCopyOption/REPLACE_EXISTING]))
      (str tp))))

(defn verify!
  "Compare on-disk sentinel against `expected-backend`. :ok sentinel-map
   on match. :err :backend-mismatch carries both. read! errors propagate."
  [path expected-backend]
  (r/bind (read! path)
          (fn [{:keys [backend] :as s}]
            (if (= backend expected-backend)
              (r/ok s)
              (r/err :backend-mismatch
                     {:path (str path) :expected expected-backend
                      :actual backend  :sentinel s})))))

(defn clear!
  "Delete sentinel. Idempotent. :ok :cleared | :err :sentinel-clear-failed."
  [path]
  (r/try-effect* :sentinel-clear-failed
    (Files/deleteIfExists (->path path))
    :cleared))
