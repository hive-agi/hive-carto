(ns conformance.clj-marker
  "Dialect conformance marker for .clj — see ../../README.md.")

(defn clj-marker
  "Present so a scan of this corpus can prove .clj is indexed."
  [x]
  (inc x))
