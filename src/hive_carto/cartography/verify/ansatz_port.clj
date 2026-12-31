(ns hive-carto.cartography.verify.ansatz-port
  "The :proof rung — ansatz, and only ansatz.

   DIP: the prover is reached through `requiring-resolve`, never a hard require,
   so hive-knowledge still loads (and the rung honestly SKIPS) when ansatz is
   absent from the classpath. Add the :ansatz alias to make it real.

   Lean is NOT a proof source here. It corroborates (laws/lean-corroborated?);
   only a kernel-checked ansatz artifact mints a :proof-tier certificate.

   Not opted into rung 3; an earlier design decision."
  (:require
   [clojure.java.io :as io]
   [hive-carto.cartography.verify.proofs :as proofs]
   [hive-carto.runtime.ports :as ports]
   [malli.core :as m]))

(def law->theorem
  "Law id -> the ansatz theorem name that discharges it.
   Only laws whose Lean model is direction-faithful appear here; a law absent
   from this map can never reach tier :proof."
  '{:monoid/identity-left               pconcat_nil_left
    :monoid/identity-right              pconcat_nil_right
    :monoid/associativity               pconcat_assoc
    :cancellation/add-remove-require    cancel_pair_scancel
    :idempotence/simplify               scancel_idem
    :composition/simplify-homomorphism  scancel_pconcat_norm
    :composition/preserves-concat       scancel_pconcat_nil})

(def proof-source
  "The classpath resource whose elaboration + kernel-check IS the proof.
   Its SHA-256 content-addresses every witness this rung mints: the same source
   re-run under the same kernel yields the same theorems.

   MUST track the proofs/ source root. A path that io/resource cannot find
   degrades the witness to \"ansatz:unknown-source\" AND collapses the proof
   memo key to :unknown-source (a constant that never invalidates)."
  "hive_carto/proofs/patch_algebra.clj")

(defn available?
  "True iff the ansatz kernel AND the patch-algebra proof module are on the
   classpath. False => the :proof rung skips and the tier is capped."
  []
  (boolean
   (try (and (requiring-resolve 'ansatz.core/init!)
             (requiring-resolve 'hive-carto.proofs.patch-algebra/verify!))
        (catch Throwable _ false))))

(defn digest
  "SHA-256 of anything io/input-stream accepts (File, URL, path). nil when the
   source cannot be read."
  [src]
  (try
    (let [md (java.security.MessageDigest/getInstance "SHA-256")]
      (with-open [in (io/input-stream src)]
        (let [buf (byte-array 8192)]
          (loop []
            (let [n (.read in buf)]
              (when (pos? n) (.update md buf 0 n) (recur))))))
      (apply str (map #(format "%02x" %) (.digest md))))
    (catch Throwable _ nil)))

(defn source-digest
  "SHA-256 of the proof module actually on the classpath."
  []
  (some-> (io/resource proof-source) digest))

(defn artifact-ref
  "The content-addressed name of this rung's witness.

   It names the PROOF SOURCE, not a serialized env blob: the theorems are
   re-derived by the kernel from exactly this text, so the digest is a claim
   anyone can reproduce. A ref is minted only when the source is readable."
  []
  (if-let [sha (source-digest)]
    (str "ansatz:sha256:" sha)
    "ansatz:unknown-source"))

(defonce ^:private verified*
  ;; source-digest -> kernel result. The kernel is deterministic in the proof
  ;; source, so one run per source per JVM is all the evidence there is to get.
  (atom {}))

(defn- run-kernel!
  []
  (try
    (let [init!    (requiring-resolve 'ansatz.core/init!)
          install! (requiring-resolve 'hive-carto.proofs.patch-algebra/install!)
          verify!  (requiring-resolve 'hive-carto.proofs.patch-algebra/verify!)]
      (init!)
      (install!)
      (assoc (verify!) :replayed false))
    (catch Throwable e
      {:all-verified false :results {} :reason :prover-threw
       :error (ex-message e)})))

(defn verify-laws!
  "Install + KERNEL-CHECK the patch-algebra theorems in a live ansatz env.
   Returns {:all-verified bool :results {theorem-name bool} :replayed bool}, or
   {:all-verified false :results {} :reason :dependency-missing} when ansatz is
   absent. Never throws — a prover that explodes is a :fail, not a crash.

   Memoized on the proof source's digest: the first call in a JVM pays the
   kernel; later calls replay that result (:replayed true). Pass {:force? true}
   to re-check regardless. A result is NEVER cached across a source change —
   the digest is the key, so editing the proofs invalidates it."
  ([] (verify-laws! {}))
  ([{:keys [force?]}]
   (if-not (available?)
     {:all-verified false :results {} :reason :dependency-missing}
     (let [key (or (source-digest) :unknown-source)]
       (if-let [cached (and (not force?) (get @verified* key))]
         (assoc cached :replayed true)
         (let [res (run-kernel!)]
           (when-not (:reason res)
             (swap! verified* assoc key res))
           res))))))

(defn results->artifacts
  "Kernel-check results -> ArtifactRefs, for the laws that actually verified.
   A theorem that did not verify yields NOTHING: an unproven law must never
   reach the proof index."
  [{:keys [results]} artifact-ref]
  (into []
        (keep (fn [[law-id theorem]]
                (when (true? (get results (str theorem)))
                  {:law-id   law-id
                   :theorem  theorem
                   :artifact artifact-ref
                   :prover   :ansatz})))
        law->theorem))

(defn install-proofs!
  "Run the prover, then register every KERNEL-VERIFIED law into the proof index.
   This is the only path by which a law reaches :proof tier. Returns
   {:registered [law-id ...] :all-verified bool :artifact ref :replayed bool
    :results {...}}."
  []
  (let [res  (verify-laws!)
        ref  (artifact-ref)
        arts (results->artifacts res ref)]
    (run! proofs/register! arts)
    {:registered   (mapv :law-id arts)
     :all-verified (boolean (:all-verified res))
     :artifact     ref
     :replayed     (boolean (:replayed res))
     :results      (:results res)
     :reason       (:reason res)}))

(defn csimp-status
  "Map an injected `define-csimp` fn + a target's :csimp obligation to a verify
   status — the ansatz define-csimp path by which an equivalence-refactor reaches
   :proof. A `:csimp` obligation is {:eq-name sym :params vec :prop form :tactics
   vec}: the kernel proves `f = g` and records the compiled rewrite f->g (ansatz
   @[csimp]) — the PROOF is the refactor licence. A nil `define-csimp` (ansatz
   absent) SKIPS: an unavailable kernel never passes. A clean run is :ok
   (equivalence proved, f->g licensed); a thrown rejection is :fail carrying the
   kernel message. Pure in `define-csimp` — a fake makes this rung testable
   without a live kernel (DIP), mirroring the :model-check rung's injected runner."
  [define-csimp target]
  (if-not define-csimp
    {:status :skip :details {:reason :dependency-missing
                             :hint "ansatz absent — run under the :ansatz alias"}}
    (let [{:keys [eq-name params prop tactics]} (:csimp target)]
      (try
        (define-csimp eq-name params prop tactics)
        {:status :ok :details {:eq-name eq-name :prop prop :licensed true
                               :prover :ansatz}}
        (catch Throwable e
          {:status :fail :details {:eq-name eq-name :reason :not-kernel-verified
                                   :message (str "csimp rejected — "
                                                 (.getMessage e))}})))))

(m/=> csimp-status [:=> [:cat [:maybe [:fn ports/invokable?]] :map] :map])

(defn prover
  "The injectable `:prover` for rungs/AnsatzProofVerifier:
   (fn [target] -> {:status :ok|:fail|:skip :details map}).

   Dispatches on the proof OBLIGATION the target carries — OCP at the ladder's
   top rung, extended without touching the rungs below:
     :csimp  prove f=g in the kernel, licensing the compiled rewrite f->g
             (an equivalence-refactor reaches :proof) — see `csimp-status`.
     :law    the patch-algebra theorem that discharges THAT law only; the goal
             text of a failed proof is surfaced in :details.
     neither answers for the whole algebra."
  [target]
  (if (:csimp target)
    (csimp-status (try (requiring-resolve 'ansatz.core/define-csimp)
                       (catch Throwable _ nil))
                  target)
    (let [{:keys [results all-verified reason error]} (verify-laws!)
          law     (:law target)
          theorem (get law->theorem law)]
      (cond
        (= :dependency-missing reason)
        {:status :skip :details {:reason :dependency-missing
                                 :hint "ansatz absent — run under the :ansatz alias"}}

        (= :prover-threw reason)
        {:status :fail :details {:reason :prover-threw :error error}}

        ;; asked about one specific law
        law
        (if-not theorem
          {:status :skip :details {:reason :no-theorem-for-law :law law}}
          (if (true? (get results (str theorem)))
            {:status :ok :details {:law law :theorem theorem :prover :ansatz}}
            {:status :fail :details {:law law :theorem theorem
                                     :reason :not-kernel-verified}}))

        ;; asked about the whole algebra
        :else
        {:status  (if all-verified :ok :fail)
         :details {:results results :prover :ansatz}}))))

(defn proof-verifier
  "An AnsatzProofVerifier with the real prover injected — the :proof rung, armed.

   `(rungs/verifiers)` without this yields the default AnsatzProofVerifier, whose
   config carries NO :prover and therefore always skips. Register this one to
   turn the top rung on."
  []
  (let [->verifier (requiring-resolve
                    'hive-carto.cartography.verify.rungs/->AnsatzProofVerifier)]
    (->verifier {:prover prover})))

(m/=> available? [:=> [:cat] :boolean])
(m/=> results->artifacts [:=> [:cat :map :string] [:vector proofs/ArtifactRef]])