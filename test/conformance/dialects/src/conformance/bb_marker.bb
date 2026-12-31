(ns conformance.bb-marker
  "Dialect conformance marker for .bb — see ../../README.md.")

(defn bb-marker
  "Present so a scan of this corpus can prove .bb is indexed."
  [x]
  (inc x))
