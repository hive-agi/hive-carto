(ns conformance.cljs-marker
  "Dialect conformance marker for .cljs — see ../../README.md.")

(defn cljs-marker
  "Present so a scan of this corpus can prove .cljs is indexed."
  [x]
  (inc x))
