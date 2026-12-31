(ns hive-carto.cartography.scan.render.parser
  "The hiccup render parser as a pluggable ICartoParser adapter (adapter #1).
   Boundary layer: reads .cljs/.cljc source, selects a dialect, delegates to the
   pure recognizer. A HiccupParser carries its dialect set, so the recognised
   dialects are per-instance data (extensible). `current-parser` is the active
   parser scan consults (the addon's swap seam). Rationale: an earlier design decision."
  (:require [clojure.string :as str]
            [hive-carto.cartography.scan.render.dialect :as dialect]
            [hive-carto.cartography.scan.render.protocol :as p]
            [hive-carto.cartography.scan.render.recognize :as recognize]
            [hive-carto.cartography.scan.reload-fallback :as fallback]
            [hive-spi.log.ports :as log]))

(defn- hiccup-candidate?
  "Only .cljs/.cljc files can carry a client-side hiccup dialect."
  [file]
  (and (string? file)
       (or (str/ends-with? file ".cljs") (str/ends-with? file ".cljc"))))

(defrecord HiccupParser [dialects]
  p/ICartoParser
  (-parse-render [_ file->ns]
    (into []
          (keep (fn [[file _ns]]
                  (when (hiccup-candidate? file)
                    (let [src (try (slurp file) (catch Exception _ nil))
                          d   (when src (dialect/select-dialect dialects src))]
                      (when d
                        (let [tree (recognize/recognize-source src d)]
                          (when (seq (:refs tree)) tree)))))))
          file->ns)))

(def default-parser
  "Built-in hiccup parser over the default dialect set."
  (->HiccupParser dialect/default-dialects))

(defonce ^:private active (atom default-parser))

(defn current-parser
  "The active ICartoParser scan consults (default = built-in hiccup parser).
   A stored parser that no longer satisfies the current ICartoParser (its
   protocol was reloaded after it was built) is replaced by `default-parser`.
   The replacement warns once through the hive-spi log port, naming the
   dropped instance's class; only the caller whose compare-and-set! wins
   logs, so concurrent readers never repeat it."
  []
  (let [p @active]
    (if (satisfies? p/ICartoParser p)
      p
      (do (when (compare-and-set! active p default-parser)
            (log/warn (fallback/drop-warning :render-parser "ICartoParser" p)))
          default-parser))))

(defn set-parser!
  "Swap the active render parser (the addon's config seam). Returns it."
  [parser]
  (reset! active parser))

(defn parse-render
  "Parse `file-ns` {abs-path -> ns} with the active parser -> seq of RenderTree."
  [file-ns]
  (p/-parse-render (current-parser) file-ns))
