(ns ^:typed.clojure hive-carto.cartography.verify.typed
  "The :typed rung — static type PRESERVATION across a refactor.

   Two obligations, and the cheap one runs first:

   1. SIGNATURE PRESERVATION. The `m/=>` function schema of every anchor the
      patch touches must be UNCHANGED. A refactor that silently moves a fn's
      contract has changed its behaviour by definition, and no type-checker is
      needed to say so — this fails even when typed.clojure is absent.

   2. TYPE CHECKING. The transformed namespace still checks under
      typed.clojure. This needs the checker on the classpath (the :typed alias);
      without it the rung SKIPS, which caps the certificate tier at :malli. It
      never passes by default."
  (:require
   [malli.core :as m]
   [hive-carto.cartography.verify.schema :as vschema]))

(def rung 3)

(defn capture-signatures
  "qn -> malli function-schema form, for every `m/=>`-annotated fn in `ns-sym`.
   Take this BEFORE a patch is applied; compare with `signature-diff` after."
  [ns-sym]
  (into {}
        (map (fn [[sym schema]]
               [(str ns-sym "/" sym) (m/form (:schema schema))]))
        (get (m/function-schemas) ns-sym)))

(defn signature-diff
  "What the patch did to the contracts: which qns had their m/=> schema
   :changed, which were :removed, which are :added. Empty maps => preserved."
  [before after]
  {:changed (into #{} (keep (fn [[qn s]]
                              (when-let [s' (get after qn)]
                                (when (not= s s') qn))))
                  before)
   :removed (into #{} (remove #(contains? after %)) (keys before))
   :added   (into #{} (remove #(contains? before %)) (keys after))})

(defn signatures-preserved?
  "True iff no contract was changed or removed. ADDING a contract is allowed —
   annotating a previously-unannotated fn strengthens the spine, it does not
   move an existing contract."
  [diff]
  (and (empty? (:changed diff)) (empty? (:removed diff))))

(def checker-probe-sym
  "The symbol whose resolution PROVES the Typed Clojure checker artifact is here.

   It must come from org.typedclojure/typed.clj.checker, which lives only in the
   :typed alias. Probing the public entry point instead is too weak: that var is
   in typed.clj.runtime, which is on the classpath WITHOUT the alias — so the
   rung would report itself available and then fail on a missing checker rather
   than skipping. Measured 2026-08-29."
  'typed.clj.checker.check-ns/check-ns-info)

(def checker-entry-sym
  "The supported entry point to CALL once the checker is known present.

   Not the same var as the probe, and deliberately so: `check-ns-info` is an
   internal 3-arity taking a seeded opts map, while `check-ns-clj` is the public
   API. It signals type errors by THROWING, with ex-data
   {:type-error kw :errors [{:message :env :form :data} ...]}."
  'typed.clojure/check-ns-clj)

(defn checker-available?
  "True iff the Typed Clojure CHECKER is on the classpath (the :typed alias).

   One definition. A second spelling is not a duplicate but a DISAGREEMENT:
   verify.rungs probed `typed.clj.checker/check-ns-info` — a namespace that does
   not exist, missing a dot — and so reported the rung unavailable while this
   namespace said the checker was present. The whole :typed rung skipped for as
   long as the two differed. an earlier design decision."
  []
  (some? (try (requiring-resolve checker-probe-sym)
              (catch Throwable _ nil))))

(defn check-ns
  "Run typed.clojure over `ns-sym`. Returns :ok / :fail / :skip. Never throws."
  [ns-sym]
  (if-not (checker-available?)
    :skip
    (if-let [check (try (requiring-resolve checker-entry-sym)
                        (catch Throwable _ nil))]
      (try (check ns-sym) :ok
           (catch Throwable _ :fail))
      :skip)))

(defn verify
  "The :typed rung. `before-signatures` is the pre-patch capture.

   A moved contract FAILS outright — that verdict does not depend on the checker
   being present. Only when the contracts are intact do we ask typed.clojure,
   and if it is absent the rung SKIPS (capping the tier) rather than passing."
  [{:keys [ns before-signatures]}]
  (let [after (capture-signatures ns)
        diff  (signature-diff (or before-signatures {}) after)]
    (if-not (signatures-preserved? diff)
      {:rung rung :key :typed :status :fail :target ns
       :details (assoc diff :reason "m/=> contract moved — the refactor changed a fn's declared behaviour")}
      (let [status (check-ns ns)]
        {:rung rung :key :typed :status status :target ns
         :details (cond-> {:signatures-preserved? true
                           :checked (count after)}
                    (= :skip status) (assoc :reason :dependency-missing
                                            :hint "typed.clojure absent — run under the :typed alias"))}))))

(m/=> capture-signatures [:=> [:cat :symbol] [:map-of :string :any]])
(m/=> signatures-preserved? [:=> [:cat :map] :boolean])
(m/=> check-ns [:=> [:cat :symbol] vschema/VerifyStatus])
(m/=> verify [:=> [:cat :map] vschema/VerifyReport])
