(ns hive-carto.cartography.handlers.rewrite-test
  "Closed scoping-contract for `rewrite`: the handler REFUSES an unscoped run
   and REJECTS the :path/:file/:file_path footgun, so a mis-named selector
   cannot silently degrade to a whole-tree walk.

   The scoping decision is factored into pure predicates
   (footgun-param? / scoped? / all-files-opt-in?), covered here with the
   hive-test `deftrifecta` macro — one declaration generates golden
   (truth-table snapshot), property (totality over random param maps), and
   mutation (broken impls the cases must kill). A plain integration deftest
   pins handle-rewrite's wiring of the predicates."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.handlers.rewrite :as rw]
            [hive-carto.carto-editing.rewrite :as engine]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.param-guard :as pg]))

;; Public wrappers delegate to the private predicates (delegation bypasses
;; privacy). deftrifecta's mutation facet rebinds THESE vars, so the target
;; must be a public, redefinable var.
(defn footgun-param?    [params] (#'rw/footgun-param? params))
(defn scoped?           [params] (boolean (#'rw/scoped? params)))
(defn all-files-opt-in? [params] (#'rw/all-files-opt-in? params))

(def ^:private gen-val
  (gen/one-of [(gen/return nil) (gen/return "") (gen/return "  ")
               gen/string-ascii (gen/return []) (gen/vector gen/string-ascii)
               (gen/return true) (gen/return false)]))

(def ^:private gen-params
  (gen/map (gen/elements [:path :file :file_path :paths :in-file
                          :all-files? :all_files :all_files? :pattern :to])
           gen-val))

;; =============================================================================
;; footgun-param? — true iff a non-selector path key is meaningfully present
;; =============================================================================

(deftrifecta footgun-param? footgun-param?
  {:golden-path "test/golden/hive-carto/rewrite-footgun-param.edn"
   :cases       {:path-set       {:path "/a.clj"}
                 :file-set       {:file "/a.clj"}
                 :file_path-set  {:file_path "/a.clj"}
                 :path-blank     {:path "  "}
                 :paths-only     {:paths ["/a.clj"]}
                 :empty          {}}
   :gen         gen-params
   :pred        boolean?
   :mutations   [["always-false"  (fn [_] false)]
                 ["always-true"   (fn [_] true)]
                 ["only-:path-key" (fn [p] (contains? p :path))]]})

;; =============================================================================
;; scoped? — true iff :paths (non-empty) or :in-file (non-blank) bounds the walk
;; =============================================================================

(deftrifecta scoped? scoped?
  {:golden-path "test/golden/hive-carto/rewrite-scoped.edn"
   :cases       {:paths-vec   {:paths ["/a.clj"]}
                 :glob        {:in-file "*.clj"}
                 :empty-paths {:paths []}
                 :blank-glob  {:in-file "  "}
                 :none        {}}
   :gen         gen-params
   :pred        boolean?
   :mutations   [["always-true"  (fn [_] true)]
                 ["always-false" (fn [_] false)]
                 ["ignores-emptiness"
                  (fn [p] (boolean (or (contains? p :paths) (contains? p :in-file))))]]})

;; =============================================================================
;; all-files-opt-in? — true iff an explicit whole-tree opt-in key is set
;; =============================================================================

(deftrifecta all-files-opt-in? all-files-opt-in?
  {:golden-path "test/golden/hive-carto/rewrite-all-files-opt-in.edn"
   :cases       {:dash    {:all-files? true}
                 :snake   {:all_files true}
                 :snake?  {:all_files? true}
                 :falsey  {:all_files false}
                 :none    {}}
   :gen         gen-params
   :pred        boolean?
   :mutations   [["always-true"  (fn [_] true)]
                 ["always-false" (fn [_] false)]
                 ["only-dash-key" (fn [p] (boolean (:all-files? p)))]]})

;; =============================================================================
;; handle-rewrite — contract enforced before any disk walk
;; =============================================================================

(defn- result-text [result] (or (:text result) (pr-str result)))

(deftest handle-rewrite-enforces-scoping-contract
  (testing "footgun :path is rejected, naming the valid selectors"
    (is (str/includes? (result-text (rw/handle-rewrite {:pattern "(true? ?x)" :to "?x" :path "/a.cljs"}))
                       "valid file selectors")))
  (testing "missing selector is refused"
    (is (str/includes? (result-text (rw/handle-rewrite {:pattern "(true? ?x)" :to "?x"}))
                       "refuses to run unscoped")))
  (testing "a correctly-scoped preview call passes the contract"
    (let [txt (result-text (rw/handle-rewrite {:pattern  "(zzz ?x)" :to "?x"
                                               :paths    ["/nonexistent/none.clj"]
                                               :preview? true}))]
      (is (not (str/includes? txt "refuses to run unscoped")))
      (is (str/includes? txt "rewrite")))))

;; =============================================================================
;; Iso-gate params — declared call-graph changes and the explicit opt-out
;; =============================================================================

(defn iso-gate-opts
  "The iso-gate passthrough is PUBLIC in handlers.common now — rewrite `:refer`s
   it rather than owning a private copy, and a referred var is not interned in
   the referring ns, so `#'rw/iso-gate-opts` no longer resolves."
  [params]
  (common/iso-gate-opts params))

(deftest iso-gate-opts-forwards-only-declared-controls
  (testing "nothing declared → nothing forwarded, so the gate keeps its default"
    (is (= {} (iso-gate-opts {})))
    (is (= {} (iso-gate-opts {:allowed-new-edges [] :verify? true}))))
  (testing "declared edges pass through as a vec, realized or EDN source"
    (is (= {:allowed-new-edges [{:from "a/b" :to "c/d"}]}
           (iso-gate-opts {:allowed-new-edges [{:from "a/b" :to "c/d"}]})))
    (is (= {:allowed-new-edges [{:from "a/b" :to "c/d"}]}
           (iso-gate-opts {:allowed_new_edges "[{:from \"a/b\" :to \"c/d\"}]"}))))
  (testing "missing-require waivers pass through"
    (is (= {:allowed-missing-requires [{:ns "a" :needs "b"}]}
           (iso-gate-opts {:allowed-missing-requires [{:ns "a" :needs "b"}]}))))
  (testing "either opt-out spelling disarms the gate, in both wire shapes"
    (is (= {:skip-verify? true} (iso-gate-opts {:skip-verify? true})))
    (is (= {:skip-verify? true} (iso-gate-opts {:skip_verify "true"})))
    (is (= {:verify? false}     (iso-gate-opts {:verify? false})))
    (is (= {:verify? false}     (iso-gate-opts {:verify_ "false"})))))

(deftest handle-rewrite-threads-iso-gate-opts-to-the-engine
  (let [captured (atom ::none)]
    (with-redefs [engine/apply-edit-script! (fn [_spec opts]
                                              (reset! captured opts)
                                              {:patch patch/empty-patch})]
      (rw/handle-rewrite {:pattern           "(zzz ?x)"
                          :to                "?x"
                          :paths             ["/nonexistent/none.clj"]
                          :scope             "hive-carto"
                          :skip-verify?      true
                          :allowed-new-edges [{:from "a/b" :to "c/d"}]}))
    (is (= {:scope             "hive-carto"
            :preview?          false
            :explain?          false
            :skip-verify?      true
            :allowed-new-edges [{:from "a/b" :to "c/d"}]}
           @captured))))

;; =============================================================================
;; Dry-run aliases and closed params
;; =============================================================================

(deftest dry-run-aliases-reach-preview-mode
  (doseq [k [:dry-run? :dry-run :dry_run :preview?]]
    (let [captured (atom ::none)]
      (with-redefs [engine/apply-edit-script! (fn [_spec opts]
                                                (reset! captured opts)
                                                {:patch patch/empty-patch})]
        (rw/handle-rewrite {:pattern "(zzz ?x)" :to "?x"
                            :paths   ["/nonexistent/none.clj"]
                            k        true}))
      (is (true? (:preview? @captured)) (str k " must reach preview mode")))))

(deftest dry-run-writes-nothing
  (let [f (java.io.File/createTempFile "rewrite-dry-run-" ".clj")
        src "(ns tmp.dry-run)\n\n(defn g [] (foo 1))\n"]
    (.deleteOnExit f)
    (spit f src)
    (rw/handle-rewrite {:pattern "(foo ?x)" :to "(bar ?x)"
                        :paths   [(.getAbsolutePath f)]
                        :dry-run? true})
    (is (= src (slurp f)))))

(deftest misspelled-dry-run-key-is-refused
  (let [{:keys [error unknown]}
        (pg/guard-command "rewrite" {:pattern "(foo ?x)" :to "(bar ?x)"
                                     :paths ["/a.clj"] :dryrun_ true})]
    (is (string? error))
    (is (= ["dryrun_"] unknown))
    (is (str/includes? error "Nothing was written"))))

(deftest every-param-rewrite-reads-is-accepted
  ;; :path / :file / :file_path are NOT here: rewrite's file selectors are
  ;; :paths and :in-file, and the singular keys are refused at the boundary
  ;; (param-guard-test/rewrite-accepted-list-does-not-advertise-refused-file-selectors).
  (is (:ok (pg/guard-command
            "rewrite"
            {:pattern "(foo ?x)" :to "?x" :scope "hive-carto" :directory "/x"
             :preview_ true :dry_run true :dry-run_ true :in-file "*.clj"
             :paths ["/a.clj"] :ns-in ["a"] :ns_not_in ["b"] :skip_qns ["a/b"]
             :ensure-require ["c"] :all_files true :all_files_ true :all-files? true
             :skip-verify_ true :skip_verify true :verify_ false :guard "{}"
             :allowed_new_edges [] :allowed-missing-requires []
             :lang "go" :qn "x"}))))
