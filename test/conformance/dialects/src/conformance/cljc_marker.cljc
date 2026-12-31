(ns conformance.cljc-marker
  "Dialect conformance marker for .cljc — see ../../README.md.")

(defn cljc-marker
  "Present so a scan of this corpus can prove .cljc is indexed."
  [x]
  (inc x))
