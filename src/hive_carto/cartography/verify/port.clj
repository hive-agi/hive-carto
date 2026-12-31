(ns ^:typed.clojure hive-carto.cartography.verify.port
  "ICompileVerifier — the port for one CARTO-VERIFY ladder rung. Implement
   with a record carrying per-rung config; register in
   hive-carto.cartography.verify.rungs for uniform dispatch.")

(defprotocol ICompileVerifier
  (report [this]
    "Self-description: VerifierInfo map (rung, key, label, :available on
     the current classpath, required symbols).")
  (verify [this target]
    "Execute this rung against a VerifyTarget map. Returns a VerifyReport;
     never throws — failures land in {:status :fail}, inapplicability in
     {:status :skip}."))

(defprotocol IVerifierIdentity
  (identity-info [this]
    "Static self-description WITHOUT probing the classpath: {:rung :key :label
     :requires}. The ladder sorts, filters and configures verifiers through this,
     so registering or dispatching a rung never loads its checker. `report`
     (which answers :available, and so may resolve the checker) is for health
     and diagnostics only."))

(defn info-of
  "Static identity of `verifier`: `identity-info` when it implements
   IVerifierIdentity, else its full `report` (third-party verifiers)."
  [verifier]
  (if (satisfies? IVerifierIdentity verifier)
    (identity-info verifier)
    (report verifier)))
