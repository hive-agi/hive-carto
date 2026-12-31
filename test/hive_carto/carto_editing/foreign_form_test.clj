(ns hive-carto.carto-editing.foreign-form-test
  "The Collect → Promote → Pipeline strata of a foreign-tier edit.

   - Golden     : locate / body-text / extent / plan on the toy tier.
   - Contract   : one CONFORMANCE suite, run against the stub always and
                  against the real Go tier whenever hive-shape-go is on the
                  classpath. A double is a claim about a port; this is the
                  claim being discharged.
   - Negative   : every refusal the pipeline can produce is named, not thrown."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.carto-editing.foreign-form :as ff]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.stub-tier :as stub]
            [hive-carto.cartography.lang.tier :as tier]))

(def ^:private toy-source
  (str/join "\n" ["decl alpha end"
                  ""
                  "decl beta end"
                  ""
                  "decl gamma end"
                  ""]))

;; =============================================================================
;; Collect
;; =============================================================================

(def ^:private open-gate
  "`locate`'s gate answers from the AMBIENT classpath, so a test that leaves it
   at its default asserts something different depending on whether a tier
   library happens to be present. Every test that injects its own sources pins
   the gate open; `the-gate-closes-when-no-tier-is-reachable` is the one test
   that exercises the real one."
  (constantly true))

(deftest locate-answers-nil-for-everything-that-is-not-foreign
  (let [resolve-fn (stub/resolver {"a/b" {:file "/x/core.clj" :line 3}
                                   "c/d" {:file "/x/thing.go" :line 9 :end-line 15}})]
    (is (nil? (ff/locate "a/b" "scope" {:resolve-fn resolve-fn :gate? open-gate}))
        "a Clojure file has no foreign tier")
    (is (nil? (ff/locate "missing/qn" "scope" {:resolve-fn resolve-fn :gate? open-gate}))
        "an unresolvable qn is not an error, it is a fall-through")
    (is (nil? (ff/locate "c/d" "scope"
                         {:gate? open-gate
                          :resolve-fn (fn [& _] (throw (ex-info "store down" {})))}))
        "a resolver that throws does not take the caller down with it")))

(deftest the-gate-closes-when-no-tier-is-reachable
  (testing "a closed gate answers nil WITHOUT resolving the qn"
    (let [resolved (atom 0)
          counting (fn [qn scope] (swap! resolved inc)
                     ((stub/resolver {"a/b" {:file "/x/a.toy" :line 1}}) qn scope))]
      (is (nil? (ff/locate "a/b" "scope" {:gate? (constantly false)
                                          :resolve-fn counting
                                          :sources [(stub/tier-source (stub/toy-tier))]})))
      (is (zero? @resolved)
          "the index was never queried, which is the whole point of the gate"))))

(deftest locate-carries-the-indexed-extent-only-when-there-is-one
  (let [t    (stub/toy-tier)
        opts {:gate?      open-gate
              :sources    [(stub/tier-source t true)]
              :resolve-fn (stub/resolver
                           {"with/end" {:file "/x/a.toy" :line 1 :end-line 4}
                            "no/end"   {:file "/x/a.toy" :line 1}
                            "clojure/q" {:file "/x/a.clj" :line 1}})}]
    (is (= 4 (:end-line (ff/locate "with/end" nil opts))))
    (is (= :toy (ports/language (:tier (ff/locate "with/end" nil opts)))))
    (is (not (contains? (ff/locate "no/end" nil opts) :end-line))
        "absent, never nil — `not recorded` stays distinguishable from `not applicable`")
    (is (nil? (ff/locate "clojure/q" nil opts))
        "a plug that does not claim the extension declines")))

;; =============================================================================
;; Promote
;; =============================================================================

(deftest body-text-renders-form-data-and-splices-anything-else
  (let [t (stub/toy-tier)]
    (testing "form data the tier accepts is RENDERED"
      (let [b (ff/body-text t (pr-str {:toy/kind :toy/decl :name "delta"}))]
        (is (true? (:rendered? b)))
        (is (= "decl delta end" (:text b)))))
    (testing "source text is spliced verbatim"
      (let [b (ff/body-text t "decl delta end")]
        (is (false? (:rendered? b)))
        (is (= "decl delta end" (:text b)))))
    (testing "text that merely READS as EDN is still text"
      (let [b (ff/body-text t "{:not \"a toy node\"}")]
        (is (false? (:rendered? b)))))
    (testing "a node the tier cannot render is a named refusal"
      (let [b (ff/body-text t (pr-str {:toy/kind :toy/nope}))]
        (is (= :render-failed (:reason b)))))))

(deftest a-tier-that-cannot-render-treats-every-body-as-text
  (let [t (stub/edit-only-tier)]
    (is (false? (satisfies? ports/ILangRender t)))
    (let [b (ff/body-text t (pr-str {:toy/kind :toy/decl :name "delta"}))]
      (is (false? (:rendered? b)))
      (is (str/starts-with? (:text b) "{:toy/kind")))))

(deftest the-extent-names-which-authority-answered
  (let [t (stub/toy-tier)]
    (is (= {:start-line 3 :end-line 3 :extent-source :scan}
           (ff/extent t toy-source 3 nil)))
    (is (= {:start-line 3 :end-line 3 :extent-source :index}
           (ff/extent t toy-source 3 3))
        "an index end line that AGREES is still reported as the index's")
    (is (= :invalid-address (:reason (ff/extent t toy-source 3 99))))
    (is (= :invalid-address (:reason (ff/extent t toy-source 99 nil))))))

;; =============================================================================
;; Pipeline
;; =============================================================================

(deftest plan-replaces-and-inserts-without-writing
  (let [t (stub/toy-tier)]
    (testing "replace"
      (let [p (ff/plan t :replace toy-source 3 3 "decl beta2 end")]
        (is (true? (:ok p)))
        (is (= [3 3] (:replaced-lines p)))
        (is (true? (:verified? p)))
        (is (str/includes? (:new-content p) "decl beta2 end"))
        (is (not (str/includes? (:new-content p) "decl beta end")))
        (is (str/includes? (:new-content p) "decl alpha end")
            "everything outside the declaration survives")))
    (testing "insert-after, from form data"
      (let [p (ff/plan t :insert-after toy-source 3 3
                       (pr-str {:toy/kind :toy/decl :name "beta-prime"}))]
        (is (true? (:ok p)))
        (is (true? (:rendered? p)))
        (is (str/includes? (:new-content p) "decl beta end"))
        (is (str/includes? (:new-content p) "decl beta-prime end"))))))

(defn- recording-tier
  "The toy tier behind an input-aware gate that records the opts it was told,
   so a test can see what the pipeline hands the tier's postcondition."
  [seen]
  (let [inner (stub/toy-tier)]
    (reify
      ports/ILangEdit
      (declaration-extent [_ s l o] (ports/declaration-extent inner s l o))
      (edit-declaration [_ op s l nt o] (ports/edit-declaration inner op s l nt o))
      (verify-source [_ s] (ports/verify-source inner s))
      ports/ILangVerifyInput
      (verify-source-input [_ s o] (reset! seen o) (ports/verify-source inner s)))))

(deftest the-gate-is-told-the-file-it-measures
  (testing "a plan for a file hands the gate its :path, so a tier resolves that file's project config"
    (let [seen (atom nil)
          p    (ff/plan (recording-tier seen) :replace toy-source 3 3 "decl beta2 end"
                        {:path "/crate/src/lib.toy"})]
      (is (true? (:ok p)))
      (is (= "/crate/src/lib.toy" (:path @seen)))
      (is (= toy-source (:input @seen)) "the pre-edit input still rides along")))
  (testing "insert-before forwards it too"
    (let [seen (atom nil)]
      (ff/plan-insert-before (recording-tier seen) toy-source 3 3 "decl beta0 end"
                             {:path "/crate/src/lib.toy"})
      (is (= "/crate/src/lib.toy" (:path @seen)))))
  (testing "without a path the gate opts carry none (snippet semantics unchanged)"
    (let [seen (atom nil)]
      (ff/plan (recording-tier seen) :replace toy-source 3 3 "decl beta2 end")
      (is (not (contains? @seen :path))))))

(defn- recording-edit-tier
  "The toy tier behind an edit port that records the opts it was handed, so a
   test can see what the pipeline tells the EDIT (not only the gate)."
  [seen]
  (let [inner (stub/toy-tier)]
    (reify
      ports/ILangEdit
      (declaration-extent [_ s l o] (ports/declaration-extent inner s l o))
      (edit-declaration [_ op s l nt o]
        (reset! seen o)
        (ports/edit-declaration inner op s l nt o))
      (verify-source [_ s] (ports/verify-source inner s)))))

(deftest the-edit-is-told-the-file-it-edits
  (testing "a plan for a file hands the edit its :path, so a tier resolves that file's project config while it renders"
    (let [seen (atom nil)
          p    (ff/plan (recording-edit-tier seen) :replace toy-source 3 3 "decl beta2 end"
                        {:path "/crate/src/lib.toy"})]
      (is (true? (:ok p)))
      (is (= "/crate/src/lib.toy" (:path @seen)))
      (is (= 3 (:end-line @seen)) "the extent the caller resolved still rides along")))
  (testing "insert-before forwards it too"
    (let [seen (atom nil)]
      (ff/plan-insert-before (recording-edit-tier seen) toy-source 3 3 "decl beta0 end"
                             {:path "/crate/src/lib.toy"})
      (is (= "/crate/src/lib.toy" (:path @seen)))))
  (testing "without a path the edit opts carry none (snippet semantics unchanged)"
    (let [seen (atom nil)]
      (ff/plan (recording-edit-tier seen) :replace toy-source 3 3 "decl beta2 end")
      (is (some? @seen) "the edit still ran")
      (is (not (contains? @seen :path))))))

(deftest the-gate-refuses-an-edit-and-hands-back-what-it-refused
  (let [t (stub/toy-tier)
        p (ff/plan t :replace toy-source 3 3 "decl BAD end")]
    (is (= :parse-error (:reason p)))
    (is (str/includes? (:rejected-content p) "BAD")
        "the refused candidate is returned, not discarded")))

(deftest a-tier-with-no-verifier-reports-the-edit-as-unverified
  (let [p (ff/plan (stub/unverified-toy-tier) :replace toy-source 3 3 "decl BAD end")]
    (is (true? (:ok p)))
    (is (false? (:verified? p))
        "no gate ran, and the plan says so rather than claiming one did")))

(deftest a-failing-stage-short-circuits-the-rest
  (let [t (stub/toy-tier)]
    (is (= :render-failed (:reason (ff/plan t :replace toy-source 3 3
                                            (pr-str {:toy/kind :toy/nope}))))
        "body first")
    (is (= :invalid-address (:reason (ff/plan t :replace toy-source 99 nil "x")))
        "then extent")
    (is (= :unknown-op (:reason (ff/plan t :teleport toy-source 3 3 "x")))
        "then the edit itself")))

(deftest read-declaration-cuts-at-the-resolved-extent
  (let [r (ff/read-declaration (stub/toy-tier) toy-source 3 3)]
    (is (= "decl beta end" (:text r)))
    (is (= [3 3] [(:start-line r) (:end-line r)]))))

(deftest read-declaration-answers-form-data-when-the-tier-parses
  (testing "the text is still there; the form data is ADDED, never a swap"
    (let [r (ff/read-declaration (stub/toy-tier) toy-source 3 3)]
      (is (= "decl beta end" (:text r)))
      (is (= {:toy/kind :toy/decl :name "beta"} (:form-data r)))
      (is (not (contains? r :parse-error)))))
  (testing "a tier that cannot parse still reads, and adds nothing"
    (let [r (ff/read-declaration (stub/edit-only-tier) toy-source 3 3)]
      (is (= "decl beta end" (:text r)))
      (is (not (contains? r :form-data)))
      (is (not (contains? r :parse-error))
          "not parsing is a capability fact, not an error to report")))
  (testing "a tier that parses and cannot promote THIS text says why"
    (let [source "not a declaration at all\n"
          r (ff/read-declaration (stub/toy-tier) source 1 1)]
      (is (= "not a declaration at all" (:text r)))
      (is (not (contains? r :form-data)))
      (is (= :parse-error (:parse-error r))))))

(deftest form-data-round-trips-through-the-render-port
  (testing "what read gives back is what write accepts"
    (let [t (stub/toy-tier)
          r (ff/read-declaration t toy-source 3 3)
          b (ff/body-text t (pr-str (:form-data r)))]
      (is (true? (:rendered? b)))
      (is (= (:text r) (:text b))
          "read then write with no edit is the identity, in form data as it
           already was in text"))))

;; =============================================================================
;; Contract — the same cases against every tier on this classpath
;; =============================================================================

(defn- conformance
  "The port contract, as cases any ILangEdit tier must satisfy.
   `fixture` supplies a source, a declaration line, its true end line, a
   replacement body, and a body the tier's verifier must refuse (or nil when
   it declares none)."
  [label tier {:keys [source line end-line good bad]}]
  (testing label
    (testing "the two extent authorities agree on a correct index end line"
      (let [scanned (ff/extent tier source line nil)
            indexed (ff/extent tier source line end-line)]
        (is (= (:end-line scanned) (:end-line indexed)))
        (is (= :scan (:extent-source scanned)))
        (is (= :index (:extent-source indexed)))))
    (testing "an out-of-range index end line is refused, never used"
      (is (= :invalid-address
             (:reason (ff/extent tier source line (+ 10000 end-line))))))
    (testing "an operation the tier does not have is named, not guessed at"
      (is (= :unknown-op
             (:reason (ff/plan tier :teleport source line end-line good)))))
    (testing "a replace round-trips the declaration's own text"
      (let [r (ff/read-declaration tier source line end-line)
            p (ff/plan tier :replace source line end-line (:text r))]
        (is (true? (:ok p)))
        (is (= source (:new-content p))
            "replacing a declaration with itself changes no byte")))
    (testing "a good replacement plans and passes the gate"
      (let [p (ff/plan tier :replace source line end-line good)]
        (is (true? (:ok p)))
        (is (str/includes? (:new-content p) (first (str/split-lines good))))))
    (testing "an insert leaves the anchor in place"
      (let [p (ff/plan tier :insert-after source line end-line good)]
        (is (true? (:ok p)))
        (is (str/includes? (:new-content p)
                           (:text (ff/read-declaration tier source line end-line))))))
    (when bad
      (testing "the tier's own gate refuses a candidate it cannot accept"
        (let [p (ff/plan tier :replace source line end-line bad)]
          (is (some? (:error p)))
          (is (some? (:rejected-content p))))))
    ;; The parse role is optional, so it is probed rather than assumed. What
    ;; it must satisfy is the round trip the render law already owes in the
    ;; other direction: form data read out of a declaration renders back to
    ;; the bytes it was cut from.
    (when (satisfies? ports/ILangParse tier)
      (testing "form data recovered from a declaration renders back to it"
        (let [r (ff/read-declaration tier source line end-line)]
          (is (some? (:form-data r))
              (str "the tier parses but answered no form data: "
                   (pr-str (:parse-error r))))
          (when (:form-data r)
            (let [b (ff/body-text tier (pr-str (:form-data r)))]
              (is (true? (:rendered? b))
                  "what the tier PARSED, the tier must recognise as form data")
              (is (= (:text r) (:text b))
                  "read then write with no edit must change no byte")))))
      (testing "a replace driven by the parsed form data is still the identity"
        (let [r (ff/read-declaration tier source line end-line)]
          (when (:form-data r)
            (let [p (ff/plan tier :replace source line end-line
                             (pr-str (:form-data r)))]
              (is (true? (:ok p)))
              (is (true? (:rendered? p)))
              (is (= source (:new-content p))
                  "the whole read-transform-write loop, with an empty
                   transform, is the identity on the file"))))))))

(deftest tiers-conform-to-the-edit-port
  (let [go (tier/tier-for-path "/x/a.go")]
    ;; A skip in a green log is indistinguishable from a pass, so say which
    ;; arms ran. The Go arm's absence is a genuine classpath fact: the cold
    ;; gate runs WITHOUT hive-shape-go on purpose, to prove carto degrades.
    (println "conformance arms:"
             (cond-> ["toy (stub)"] go (conj "go (hive-shape-go)")))
    (conformance "toy tier (stub)"
                 (stub/toy-tier)
                 {:source toy-source :line 3 :end-line 3
                  :good "decl beta2 end" :bad "decl BAD end"})
    (when go
      (conformance "go tier (hive-shape-go)"
                   go
                   {:source (str "package p\n\n"
                                 "// Alpha does a thing.\n"
                                 "func Alpha(n int) int {\n\treturn n + 1\n}\n\n"
                                 "func Beta() {}\n")
                    :line 4 :end-line 6
                    :good "// Alpha does a thing.\nfunc Alpha(n int) int {\n\treturn n + 2\n}"
                    :bad "func Alpha(n int) int { not go at all"}))))
