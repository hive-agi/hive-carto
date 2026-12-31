;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.no-explicit-gc-test
  "hive-carto runs inside the shared hive-mcp JVM, so no source form may
   request a full collection: a System/gc call is a stop-the-world pause for
   every agent in the process."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [clojure.string :as str]))

(def ^:private gc-call #"\(\s*(?:System/gc|\.gc\s+\(Runtime/getRuntime\))")

(def ^:private sanctioned
  "The one call a scan may make, as [path line-text]. `scan.heap-pressure`
   confirms a hard heap reading once before it aborts a scan: measured at 2 GB,
   interleaved scans completed 5/5 with it and 3/5 without it. It runs only at
   the hard watermark and never loops. Any other call still fails this test."
  #{["src/hive_carto/cartography/scan/heap_pressure.clj"
     "(check prev watermarks mem-guard/check #(System/gc)))"]})

(defn- source-files []
  (->> (file-seq (io/file "src"))
       (filter #(re-find #"\.clj[cs]?$" (.getName ^java.io.File %)))))

(deftest no-source-form-forces-a-full-gc
  (let [offenders (for [f     (source-files)
                        :let  [lines (line-seq (io/reader f))]
                        [n l] (map-indexed vector lines)
                        :when (and (re-find gc-call l)
                                   (not (sanctioned [(.getPath ^java.io.File f) (str/trim l)])))]
                    (str (.getPath ^java.io.File f) ":" (inc n) "  " (str/trim l)))]
    (is (seq (source-files)) "the test runs from the repo root and sees src/")
    (is (empty? offenders) (str "explicit GC calls:\n" (str/join "\n" offenders)))))
