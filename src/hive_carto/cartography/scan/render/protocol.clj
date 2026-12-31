(ns hive-carto.cartography.scan.render.protocol
  "SOLID seams for the hiccup render subsystem.

   - IHiccupDialect : one dialect's identity, detection markers, syntactic family,
     and head-classification policy. Implemented by records in render.dialect.
   - IFormRecognizer : strategy for walking ONE syntactic family and classifying
     its hiccup forms. Implemented by records in render.recognize.

   The pluggable-parser PORT (ICartoParser) lives in scan.ports beside
   ICljelAnalysisSource; dialects + recognizers are the hiccup parser's internals.
   Rationale: an earlier design decision.")

(defprotocol IHiccupDialect
  "A hiccup dialect as a first-class object (Strategy). One record per dialect;
   adding a dialect = a new record + a registry entry (OCP)."
  (dialect-key [this] "Keyword id of this dialect.")
  (family [this] "Syntactic family keyword: :vector-hiccup | :dollar-macro.")
  (ns-markers [this] "Set of namespace-name substrings that identify this dialect in a file.")
  (macro-heads [this] "Set of macro-head strings for :dollar-macro dialects (e.g. #{\"$\"}); nil for :vector-hiccup.")
  (interop-tag [this] "Keyword element that wraps a component (e.g. :>), or nil.")
  (component-symbol? [this sym] "True if a symbol head names a component in this dialect."))

(defprotocol IFormRecognizer
  "Strategy for classifying one already-inner node of a given syntactic family."
  (recognize-form [this node ctx owner acc]
    "Classify `node` under ctx {:dialect <IHiccupDialect> :ns-name :aliases :refers}
     for component `owner`, updating acc {:refs :element-usages}. Non-recursive —
     the walker owns descent. Returns acc."))

(defprotocol ICartoParser
  "The pluggable source-parser PORT: a concrete adapter to carto's scan
   indexer/writer (DIP), contributing extra KG structure a scan would otherwise
   miss. Sibling seam to scan.ports/ICljelAnalysisSource; implemented by
   render.parser/HiccupParser (adapter #1 — hiccup :renders edges)."
  (-parse-render [this file->ns]
    "Given file->ns {abs-path -> ns-string}, return a seq of RenderTree
     {:ns-name :refs :element-usages} for files in a recognised dialect. Never
     throws; empty when no dialect files are present."))
