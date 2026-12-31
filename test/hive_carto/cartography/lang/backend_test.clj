(ns hive-carto.cartography.lang.backend-test
  "The capability declaration and its one gate.

   - Conformance : a declaration is held to the ports its tier satisfies, for
                   the stub tiers and (when on the classpath) the Go tier.
   - Gate        : a read-only backend runs detect and is refused every write
                   verb, by a message naming the backend and the capability.
   - Boundary    : the real `foreign-ops` / `foreign-tx` handlers consult the
                   same gate, driven through `IWorkspace` doubles.
   - Synth       : `refusal` against its own contract; no analyser mentions a
                   language."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-schemas.test :as st]
            [hive-carto.cartography.handlers.foreign-ops :as fops]
            [hive-carto.cartography.handlers.foreign-tx :as ftx]
            [hive-carto.cartography.lang.backend :as backend]
            [hive-carto.cartography.lang.descriptor-tier :as dt]
            [hive-carto.cartography.lang.go :as go]
            [hive-carto.cartography.lang.stub-tier :as stub]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]))

(defn- clean-registry [f]
  (try (f)
       (finally (doseq [{:keys [id]} (backend/backends)]
                  (backend/unregister! id)))))

(use-fixtures :each clean-registry)

(def ^:private read-only {:read? true :write? false})

(defn- toy-backend
  [caps]
  {:id :toy :name "toy" :capabilities caps :ctor stub/toy-tier})

;; =============================================================================
;; Registry
;; =============================================================================

(deftest a-backend-registers-as-data-and-a-malformed-one-throws
  (let [e (backend/register! (toy-backend read-only))]
    (is (= e (backend/backend :toy)))
    (is (= e (backend/backend "toy")))
    (is (= [e] (backend/backends))))
  (testing ":name defaults to the id's name"
    (is (= "x" (:name (backend/register! {:id :x :capabilities {} :ctor stub/toy-tier})))))
  (testing "an undeclared capability key is refused: the vocabulary is closed"
    (is (thrown? clojure.lang.ExceptionInfo
                 (backend/register! (toy-backend {:teleport? true})))))
  (testing "a capability that is not a boolean is refused"
    (is (thrown? clojure.lang.ExceptionInfo
                 (backend/register! (toy-backend {:write? "yes"})))))
  (testing "unregister removes"
    (backend/unregister! :toy)
    (is (nil? (backend/backend :toy)))))

;; =============================================================================
;; Conformance: the declaration against the ports
;; =============================================================================

(deftest derived-capabilities-are-read-off-the-ports
  (is (= {:read? false :resolve? false :search? false :write? true}
         (backend/derived-capabilities (stub/toy-tier)))
      "the toy tier edits and nothing else")
  (is (= {:read? true :resolve? false :search? false :write? false}
         (backend/derived-capabilities (stub/indexing-tier :toy "toy" nil)))
      "an indexing tier is a read-only backend")
  (is (= {:read? false :resolve? false :search? false :write? true}
         (backend/derived-capabilities (stub/edit-only-tier)))))

(deftest a-declaration-may-claim-less-than-the-tier-but-never-more
  (let [tier (stub/toy-tier)]
    (is (empty? (backend/conformance-violations (toy-backend {:write? true}) tier)))
    (is (empty? (backend/conformance-violations (toy-backend {:write? false}) tier))
        "a read-only mount of a writable tier is honest")
    (is (= [:read? :search?]
           (backend/conformance-violations
            (toy-backend {:read? true :search? true :write? true}) tier))
        "claiming ports the tier does not satisfy is named, in vocabulary order")))

(deftest the-go-descriptor-declares-what-its-ports-prove
  (when-let [t (dt/->tier (go/descriptor))]
    (let [entry (backend/entry-for-tier t)]
      (is (true? (:derived? entry)))
      (is (empty? (backend/conformance-violations entry t))))))

(deftest a-registered-declaration-governs-over-the-derived-one
  (let [tier (stub/toy-tier)]
    (is (true? (:derived? (backend/entry-for-tier tier))))
    (backend/register! (toy-backend read-only))
    (let [entry (backend/entry-for-tier tier)]
      (is (nil? (:derived? entry)))
      (is (false? (backend/declared? entry :write?))))))

;; =============================================================================
;; The gate
;; =============================================================================

(deftest a-read-only-backend-runs-detect-and-is-refused-every-write-verb
  (let [entry (toy-backend read-only)]
    (is (nil? (backend/refusal :detect entry)) "dead-code and every detector run")
    (is (nil? (backend/refusal :read-form entry)) "a verb with no requirement is never refused")
    (doseq [op [:write-form :insert-form :delete-form :refactor-tx]]
      (let [r (backend/refusal op entry)]
        (is (= :capability-missing (:reason r)) (str op))
        (is (= :toy (:backend r)))
        (is (= :write? (:capability r)))
        (is (str/includes? (:error r) ":toy") "names the backend")
        (is (str/includes? (:error r) ":write?") "names the missing capability")
        (is (str/includes? (:error r) (name op)) "names the verb")))))

(deftest an-absent-key-reads-as-not-declared
  (let [entry (toy-backend {})]
    (is (some? (backend/refusal :detect entry)))
    (is (some? (backend/refusal :write-form entry)))))

(deftest a-non-tier-is-refused-with-a-typed-outcome-not-a-protocol-throw
  (testing "a value satisfying NO capability port is a legitimate argument: a
            polyglot analyzer is exactly that"
    (let [analyzer (cbm/make-analyzer {})]
      (is (not (satisfies? ports/ILangDialect analyzer))
          "premise: the cbm analyzer is not a lang tier")
      (is (not (satisfies? ports/ILangIndex analyzer)))
      (testing "entry-for-tier is TOTAL: it answers an entry rather than throwing"
        (let [entry (backend/entry-for-tier analyzer)]
          (is (false? (:tier? entry)) "marked as not a tier")
          (is (true? (:derived? entry)))
          (is (= (keyword (.getSimpleName (class analyzer))) (:id entry))
              "keyed by the class the caller actually passed")
          (is (= {:read? false :resolve? false :search? false :write? false}
                 (:capabilities entry)))
          (is (str/includes? (:name entry) "not a lang tier"))))
      (testing "tier-refusal :detect answers the typed Failure naming :read?"
        (let [r (backend/tier-refusal :detect analyzer)]
          (is (= :capability-missing (:reason r)))
          (is (= :read? (:capability r)))
          (is (= (keyword (.getSimpleName (class analyzer))) (:backend r)))
          (is (str/includes? (:error r) ":read?") "names the missing capability")
          (is (str/includes? (:error r) "detect") "names the verb")))
      (testing "every capability-gated verb is REFUSED, none throws"
        (doseq [op (keys backend/required-capability)]
          (let [r (backend/tier-refusal op analyzer)]
            (is (map? r) (str op " answers a Failure"))
            (is (= :capability-missing (:reason r)) (str op))
            (is (= (get backend/required-capability op) (:capability r)) (str op)))))
      (testing "a verb with no requirement is still never refused"
        (is (nil? (backend/tier-refusal :read-form analyzer))))))
  (testing "a NON-tier gets the SAME machine-readable answer the registered path did:
            one refusal SHAPE for both, because the GATE refuses, not the type"
    (let [from-tier     (backend/tier-refusal :detect (cbm/make-analyzer {}))
          from-registry (backend/refusal :detect {:id           (:backend from-tier)
                                                  :name         "codebase-memory-mcp"
                                                  :capabilities {:read? false}})]
      (is (= :capability-missing (:reason from-tier)))
      (is (= (select-keys from-tier [:reason :backend :capability])
             (select-keys from-registry [:reason :backend :capability]))
          "identical reason/backend/capability; only the human NAME differs, and
           the non-tier's name says what it actually is")
      (is (str/includes? (:error from-tier) "does not declare capability")
          "both prose forms are the gate's own sentence"))))

(deftest the-gate-mentions-no-language
  (let [src (slurp "src/hive_carto/cartography/lang/backend.clj")
        code (->> (str/split-lines src)
                  (remove #(str/starts-with? (str/triml %) ";;"))
                  (str/join "\n"))]
    (doseq [lang ["go" "rust" "zig" "toy"]]
      (is (not (re-find (re-pattern (str "(?i)[^a-z]" lang "[^a-z]")) code))
          (str "the gate names no language: " lang)))))

(defn- refuse [[op entry]] (backend/refusal op entry))

(st/deftrifecta-from-schema refusal-synth
  #'refuse
  {:in  [:tuple [:enum :detect :write-form :insert-form :delete-form :refactor-tx :read-form]
         [:map [:id :keyword] [:name :string]
          [:capabilities [:map [:read? :boolean] [:write? :boolean]]]]]
   :out [:maybe [:map [:error :string] [:reason :keyword]]]
   :rel (fn [[op entry] out]
          (let [need (get backend/required-capability op)]
            (if (and need (not (true? (get-in entry [:capabilities need]))))
              (and (= :capability-missing (:reason out))
                   (str/includes? (:error out) (pr-str (:id entry))))
              (nil? out))))})

;; =============================================================================
;; Boundary: the real handlers consult the same gate
;; =============================================================================

(def ^:private file "/x/a.toy")

(def ^:private source
  (str/join "\n" ["decl alpha end" "" "decl beta end" "" "decl gamma end" ""]))

(defn- payload [result]
  (when-let [text (:text result)]
    (or (when-let [read-str (try (requiring-resolve 'clojure.data.json/read-str)
                                 (catch Throwable _ nil))]
          (read-str text :key-fn keyword))
        (edn/read-string text))))

(defn- locate [_qn _scope]
  {:qn "toy/beta" :file file :line 3 :end-line 3
   :tier (stub/toy-tier) :scope "toy-scope"})

(defn- drive [handler params ws]
  (binding [fops/*workspace* ws
            fops/*locate*    locate]
    (payload (handler params))))

(deftest write-form-on-a-read-only-backend-is-refused-naming-both
  (backend/register! (toy-backend read-only))
  (doseq [[label handler params]
          [["write-form"  fops/write-form  {:qn "toy/beta" :new-body "decl b2 end" :scope "s"}]
           ["insert-form" fops/insert-form {:after "toy/beta" :new-body "decl b2 end" :scope "s"}]
           ["delete-form" fops/delete-form {:qn "toy/beta" :scope "s"}]]]
    (let [ws (stub/workspace {file source})
          r  (drive handler params ws)]
      (is (some? (:error r)) label)
      (is (str/includes? (:error r) ":toy") (str label " names the backend"))
      (is (str/includes? (:error r) ":write?") (str label " names the capability"))
      (is (empty? @(:writes ws)) (str label " wrote nothing"))
      (is (empty? @(:reindexes ws)) (str label " reindexed nothing"))
      (is (= source (get @(:files ws) file))))))

(deftest a-preview-on-a-read-only-backend-is-refused-too
  (backend/register! (toy-backend read-only))
  (let [ws (stub/workspace {file source})
        r  (drive fops/write-form
                  {:qn "toy/beta" :new-body "decl b2 end" :preview? true :scope "s"} ws)]
    (is (str/includes? (:error r) ":write?"))
    (is (nil? (:new-content r)))))

(deftest read-form-still-works-on-a-read-only-backend
  (backend/register! (toy-backend read-only))
  (let [ws (stub/workspace {file source})
        r  (drive fops/read-form {:qn "toy/beta" :scope "s"} ws)]
    (is (= "decl beta end" (:content r)))))

(deftest a-writable-backend-still-writes
  (backend/register! (toy-backend {:read? true :write? true}))
  (let [ws (stub/workspace {file source})
        r  (drive fops/write-form {:qn "toy/beta" :new-body "decl b2 end" :scope "s"} ws)]
    (is (true? (:ok r)))
    (is (= [file] @(:writes ws)))))

(deftest an-unregistered-tier-is-governed-by-the-ports-it-satisfies
  (let [ws (stub/workspace {file source})
        r  (drive fops/write-form {:qn "toy/beta" :new-body "decl b2 end" :scope "s"} ws)]
    (is (true? (:ok r)) "ILangEdit is satisfied, so write is derived true")))

(deftest refactor-tx-on-a-read-only-backend-is-refused
  (backend/register! (toy-backend read-only))
  (let [ws (stub/workspace {file source})]
    (binding [fops/*workspace* ws
              fops/*locate*    locate
              ftx/*root-of*    (constantly "/x")]
      (let [r (payload (ftx/refactor-tx
                        {:scope "s"
                         :ops [{:op :write-form :qn "toy/beta" :new-body "decl b2 end"}]}))]
        (is (str/includes? (:error r) ":toy"))
        (is (str/includes? (:error r) ":write?"))
        (is (empty? @(:writes ws)))))))
