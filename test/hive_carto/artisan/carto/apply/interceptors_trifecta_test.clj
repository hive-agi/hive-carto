(ns hive-carto.artisan.carto.apply.interceptors-trifecta-test
  "Trifecta tests for carto-editing interceptors.

   Tests the four interceptors from interceptors.clj with golden snapshots,
   property-based tests, and mutation tests. All KG/memory interactions are
   mocked via with-redefs on the private bridge functions (with-redefs uses
   the `var` special form which bypasses private access checks).

   Interceptors under test:
   1. carto-freshness-interceptor  (:before, read-path)  — fresh/stale/no-carto
   2. carto-enrich-interceptor     (:after,  read-path)  — KG edge enrichment
   3. carto-resolve-interceptor    (:before, write-path) — fn-name resolution
   4. carto-propagate-interceptor  (:after,  write-path) — change propagation

   Each interceptor gets the trifecta:
   - Golden:    pin output shapes for known inputs
   - Property:  totality (never throws) + structural invariants
   - Mutation:  broken implementations must be detected"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.golden :as golden]
            [hive-carto.artisan.carto.apply.interceptors :as interceptors]))

;; =============================================================================
;; Mock Data
;; =============================================================================

(def ^:private mock-snippet-fresh
  {:id      "snp-001"
   :content "(defn greet [name] (str \"Hello \" name))"
   :tags    ["carto" "ns:my.app.core" "qn:my.app.core/greet"
             "form:defn" "vis:public" "scope:hive-mcp"]})

(def ^:private mock-snippet-helper
  {:id      "snp-002"
   :content "(defn- internal-fn [x] (* x 2))"
   :tags    ["carto" "ns:my.app.core" "qn:my.app.core/internal-fn"
             "form:defn-" "vis:private" "scope:hive-mcp"]})

(def ^:private mock-edge-caller
  {:kg-edge/from "snp-999"
   :kg-edge/to   "snp-001"
   :kg-edge/relation :depends-on
   :kg-edge/confidence 0.92})

(def ^:private mock-edge-callee
  {:kg-edge/from "snp-001"
   :kg-edge/to   "snp-003"
   :kg-edge/relation :depends-on
   :kg-edge/confidence 0.85})

(def ^:private mock-edge-implements
  {:kg-edge/from "snp-001"
   :kg-edge/to   "proto-001"
   :kg-edge/relation :implements
   :kg-edge/confidence 0.99})

(def ^:private mock-full-entry
  {:id              "snp-001"
   :content         "(defn greet [name] (str \"Hello \" name))"
   :tags            ["carto" "ns:my.app.core" "qn:my.app.core/greet"]
   :staleness-alpha 2
   :staleness-beta  8
   :grounded-at     "2026-04-01T12:00:00Z"})

;; =============================================================================
;; Helper: call the :before or :after fn on an interceptor
;; =============================================================================

(defn- run-before
  "Create interceptor and run its :before fn on ctx."
  [interceptor-ctor ctx]
  (let [interceptor (interceptor-ctor)
        before-fn   (:before interceptor)]
    (before-fn ctx)))

(defn- run-after
  "Create interceptor and run its :after fn on ctx."
  [interceptor-ctor ctx]
  (let [interceptor (interceptor-ctor)
        after-fn    (:after interceptor)]
    (after-fn ctx)))

;; =============================================================================
;; Helper: build interceptor context maps
;; =============================================================================

(defn- mk-read-ctx
  "Build a minimal :file/read event context."
  [file-path & {:keys [scope] :or {scope "hive-mcp"}}]
  {:coeffects {:event [:file/read {:file file-path :scope scope}]}})

(defn- mk-write-ctx
  "Build a minimal :file/write event context."
  [params]
  {:coeffects {:event [:file/write params]}})

;; =============================================================================
;; Mock wiring helpers
;; =============================================================================

(defn- with-fresh-mocks
  "Run f with mocks that simulate FRESH carto state."
  [f]
  (with-redefs [;; find-carto-snippets-for-file returns mock snippets
                hive-carto.artisan.carto.apply.interceptors/find-carto-snippets-for-file
                (fn [_file-path _project-id]
                  [mock-snippet-fresh mock-snippet-helper])
                ;; check-freshness returns :fresh
                hive-carto.artisan.carto.apply.interceptors/check-freshness
                (fn [_file-path _snippets] :fresh)]
    (f)))

(defn- with-stale-mocks
  "Run f with mocks that simulate STALE carto state."
  [f]
  (with-redefs [hive-carto.artisan.carto.apply.interceptors/find-carto-snippets-for-file
                (fn [_file-path _project-id]
                  [mock-snippet-fresh mock-snippet-helper])
                hive-carto.artisan.carto.apply.interceptors/check-freshness
                (fn [_file-path _snippets] :stale)]
    (f)))

(defn- with-no-carto-mocks
  "Run f with mocks that simulate NO carto data."
  [f]
  (with-redefs [hive-carto.artisan.carto.apply.interceptors/find-carto-snippets-for-file
                (fn [_file-path _project-id] nil)
                hive-carto.artisan.carto.apply.interceptors/check-freshness
                (fn [_file-path _snippets] :no-carto)]
    (f)))

(defn- with-enrich-mocks
  "Run f with mocks for KG edge lookup and entry retrieval."
  [f]
  (with-redefs [hive-carto.artisan.carto.apply.interceptors/find-carto-snippets-for-file
                (fn [_file-path _project-id]
                  [mock-snippet-fresh mock-snippet-helper])
                hive-carto.artisan.carto.apply.interceptors/get-entry
                (fn [id]
                  (when (= id "snp-001") mock-full-entry))
                hive-carto.artisan.carto.apply.interceptors/get-edges-to
                (fn [id]
                  (when (= id "snp-001") [mock-edge-caller]))
                hive-carto.artisan.carto.apply.interceptors/get-edges-from
                (fn [id]
                  (when (= id "snp-001")
                    [mock-edge-callee mock-edge-implements]))
                hive-carto.artisan.carto.apply.interceptors/dispatch-event!
                (fn [_event] nil)]
    (f)))

(defn- with-resolve-mocks
  "Run f with mocks for write-path resolve (fn-name -> location)."
  [f]
  (with-redefs [hive-carto.artisan.carto.apply.interceptors/resolve-fn-name-to-location
                (fn [fn-name _project-id]
                  (when (= fn-name "my.app.core/greet")
                    {:file      "/project/src/my/app/core.clj"
                     :line      10
                     :col       1
                     :form-text "(defn greet [name] (str \"Hello \" name))"
                     :entry-id  "snp-001"}))
                hive-carto.artisan.carto.apply.interceptors/read-file-content
                (fn [_path] "(ns my.app.core)\n\n(defn greet [name] (str \"Hello \" name))\n")
                hive-carto.artisan.carto.apply.interceptors/structural-outline
                (fn [_path]
                  {:ns    "my.app.core"
                   :forms [{:name "greet" :type :defn :arities [["name"]]
                            :body-str "(defn greet [name] (str \"Hello \" name))"}]
                   :summary {:total-forms 1}})]
    (f)))

(defn- with-propagate-mocks-changed
  "Run f with mocks for write-path propagate (content changed, forms changed)."
  [f]
  (with-redefs [hive-carto.artisan.carto.apply.interceptors/read-file-content
                (fn [_path]
                  ;; Post-write content: body changed + new fn added
                  "(ns my.app.core)\n\n(defn greet [name] (str \"Hi \" name))\n\n(defn farewell [name] (str \"Bye \" name))\n")
                hive-carto.artisan.carto.apply.interceptors/structural-outline
                (fn [_path]
                  {:ns    "my.app.core"
                   :forms [{:name "greet" :type :defn :arities [["name"]]
                            :body-str "(defn greet [name] (str \"Hi \" name))"}
                           {:name "farewell" :type :defn :arities [["name"]]
                            :body-str "(defn farewell [name] (str \"Bye \" name))"}]
                   :summary {:total-forms 2}})
                hive-carto.artisan.carto.apply.interceptors/query-memory
                (fn [_tags _pid & _opts] [])
                hive-carto.artisan.carto.apply.interceptors/get-edges-to
                (fn [_id] [])]
    (f)))

(defn- with-propagate-mocks-unchanged
  "Run f with mocks for write-path propagate (content unchanged)."
  [f]
  (with-redefs [hive-carto.artisan.carto.apply.interceptors/read-file-content
                (fn [_path]
                  "(ns my.app.core)\n\n(defn greet [name] (str \"Hello \" name))\n")
                hive-carto.artisan.carto.apply.interceptors/structural-outline
                (fn [_path]
                  {:ns    "my.app.core"
                   :forms [{:name "greet" :type :defn :arities [["name"]]
                            :body-str "(defn greet [name] (str \"Hello \" name))"}]
                   :summary {:total-forms 1}})]
    (f)))

;; =============================================================================
;; Testable wrapper functions (interceptors are constructor fns returning maps,
;; so we wrap the :before/:after invocations as pure functions for trifecta)
;; =============================================================================

(defn freshness-before-fresh
  "Run freshness interceptor :before with fresh mocks. Returns coeffects."
  [ctx]
  (with-fresh-mocks
    #(get (run-before interceptors/carto-freshness-interceptor ctx) :coeffects)))

(defn freshness-before-stale
  "Run freshness interceptor :before with stale mocks. Returns coeffects."
  [ctx]
  (with-stale-mocks
    #(get (run-before interceptors/carto-freshness-interceptor ctx) :coeffects)))

(defn freshness-before-no-carto
  "Run freshness interceptor :before with no-carto mocks. Returns coeffects."
  [ctx]
  (with-no-carto-mocks
    #(get (run-before interceptors/carto-freshness-interceptor ctx) :coeffects)))

(defn enrich-after
  "Run enrich interceptor :after with KG edge mocks. Returns effects."
  [ctx]
  (with-enrich-mocks
    #(get (run-after interceptors/carto-enrich-interceptor ctx) :effects)))

(defn resolve-before-fn-name
  "Run resolve interceptor :before with fn-name mocks. Returns coeffects."
  [ctx]
  (with-resolve-mocks
    #(get (run-before interceptors/carto-resolve-interceptor ctx) :coeffects)))

(defn resolve-before-plain-path
  "Run resolve interceptor :before with plain path mocks. Returns coeffects."
  [ctx]
  (with-resolve-mocks
    #(get (run-before interceptors/carto-resolve-interceptor ctx) :coeffects)))

(defn propagate-after-changed
  "Run propagate interceptor :after with changed-content mocks. Returns effects."
  [ctx]
  (with-propagate-mocks-changed
    #(get (run-after interceptors/carto-propagate-interceptor ctx) :effects)))

(defn propagate-after-unchanged
  "Run propagate interceptor :after with unchanged-content mocks. Returns effects."
  [ctx]
  (with-propagate-mocks-unchanged
    #(get (run-after interceptors/carto-propagate-interceptor ctx) :effects)))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-clj-path
  "Generator for plausible Clojure source file paths."
  (gen/let [segments (gen/vector gen/string-alphanumeric 1 4)
            ext      (gen/elements [".clj" ".cljc" ".cljs"])]
    (str "/project/src/" (str/join "/" segments) ext)))

(def gen-non-clj-path
  "Generator for non-Clojure file paths."
  (gen/let [segments (gen/vector gen/string-alphanumeric 1 3)
            ext      (gen/elements [".md" ".json" ".edn" ".txt" ".yaml"])]
    (str "/project/" (str/join "/" segments) ext)))

(def gen-file-path
  "Generator for any file path (Clojure or non-Clojure)."
  (gen/one-of [gen-clj-path gen-non-clj-path]))

(def gen-scope
  "Generator for project scope strings."
  (gen/elements ["hive-mcp" "hive-knowledge" "hive-test" "bookstore"]))

(def gen-read-ctx
  "Generator for :file/read interceptor context maps."
  (gen/let [path  gen-file-path
            scope gen-scope]
    {:coeffects {:event [:file/read {:file path :scope scope}]}}))

(def gen-write-ctx
  "Generator for :file/write interceptor context maps (plain path)."
  (gen/let [path  gen-file-path
            scope gen-scope]
    {:coeffects {:event [:file/write {:path path :scope scope}]}}))

(def gen-write-ctx-fn-name
  "Generator for :file/write context maps with fn-name."
  (gen/let [ns-part  (gen/elements ["my.app.core" "some.ns" "foo.bar"])
            fn-part  (gen/elements ["greet" "process" "handle" "init"])
            scope    gen-scope]
    {:coeffects {:event [:file/write {:fn-name (str ns-part "/" fn-part)
                                      :scope   scope}]}}))

(def gen-arbitrary-ctx
  "Generator for arbitrary context maps (stress-testing interceptor totality)."
  (gen/one-of
    [(gen/return {})
     (gen/return {:coeffects {}})
     (gen/return {:coeffects {:event []}})
     (gen/return {:coeffects {:event [:file/read nil]}})
     (gen/return {:coeffects {:event [:file/read ""]}})
     (gen/return {:coeffects {:event [:file/read 42]}})
     gen-read-ctx
     gen-write-ctx]))

;; =============================================================================
;; Shared event keyword set for property validation
;; =============================================================================

(def ^:private valid-event-keywords
  #{:carto/snippet-stale :carto/edges-dirty :carto/impact-warning :carto/re-scan})

;; =============================================================================
;; 1. carto-freshness-interceptor — Golden Tests
;; =============================================================================

(deftest carto-freshness-golden
  (testing "Golden: fresh carto — coeffects contain :carto-fresh? and :carto-context"
    (with-fresh-mocks
      #(golden/assert-golden
         "test/golden/carto-editing/freshness-fresh.edn"
         (let [ctx    (mk-read-ctx "/project/src/my/app/core.clj")
               result (run-before interceptors/carto-freshness-interceptor ctx)
               coeff  (:coeffects result)]
           {:has-carto-fresh?   (boolean (:carto-fresh? coeff))
            :has-carto-context? (boolean (:carto-context coeff))
            :context-keys       (when (:carto-context coeff)
                                  (vec (sort (keys (:carto-context coeff)))))
            :snippet-count      (count (get-in coeff [:carto-context :snippets]))
            :outline-keys       (when (get-in coeff [:carto-context :outline])
                                  (vec (sort (keys (get-in coeff [:carto-context :outline])))))}))))

  (testing "Golden: stale carto — coeffects contain :carto-stale?"
    (with-stale-mocks
      #(golden/assert-golden
         "test/golden/carto-editing/freshness-stale.edn"
         (let [ctx    (mk-read-ctx "/project/src/my/app/core.clj")
               result (run-before interceptors/carto-freshness-interceptor ctx)
               coeff  (:coeffects result)]
           {:has-carto-stale?      (boolean (:carto-stale? coeff))
            :has-carto-stale-forms (boolean (seq (:carto-stale-forms coeff)))
            :stale-form-count      (count (:carto-stale-forms coeff))}))))

  (testing "Golden: no carto — coeffects unchanged"
    (with-no-carto-mocks
      #(golden/assert-golden
         "test/golden/carto-editing/freshness-no-carto.edn"
         (let [ctx    (mk-read-ctx "/project/src/my/app/core.clj")
               result (run-before interceptors/carto-freshness-interceptor ctx)
               coeff  (:coeffects result)]
           {:has-carto-fresh?  (contains? coeff :carto-fresh?)
            :has-carto-stale?  (contains? coeff :carto-stale?)
            :has-carto-context (contains? coeff :carto-context)
            :keys-unchanged    (= (set (keys (:coeffects ctx)))
                                  (set (keys coeff)))})))))

;; =============================================================================
;; 1. carto-freshness-interceptor — Property Tests
;; =============================================================================

(tc/defspec freshness-never-throws 200
  (prop/for-all [ctx gen-arbitrary-ctx]
    (with-no-carto-mocks
      #(do (run-before interceptors/carto-freshness-interceptor ctx) true))))

(tc/defspec freshness-always-returns-map 200
  (prop/for-all [ctx gen-read-ctx]
    (with-fresh-mocks
      #(map? (run-before interceptors/carto-freshness-interceptor ctx)))))

(tc/defspec freshness-preserves-original-event 100
  (prop/for-all [ctx gen-read-ctx]
    (with-fresh-mocks
      #(let [result (run-before interceptors/carto-freshness-interceptor ctx)]
         (= (get-in ctx [:coeffects :event])
            (get-in result [:coeffects :event]))))))

;; =============================================================================
;; 1. carto-freshness-interceptor — Mutation Tests
;; =============================================================================

(defn always-fresh-mutant
  "Mutant freshness interceptor that always returns :carto-fresh? true,
   even for stale files."
  []
  {:id     :carto-freshness
   :before (fn [ctx]
             (update-in ctx [:coeffects] merge
                        {:carto-fresh?  true
                         :carto-context {:file     "fake"
                                         :snippets []
                                         :outline  {}}}))})

(deftest carto-freshness-mutation-always-fresh
  (testing "Mutant that always returns fresh should fail golden for stale case"
    ;; Phase 1: original passes
    (with-stale-mocks
      #(let [ctx    (mk-read-ctx "/project/src/my/app/core.clj")
             result (run-before interceptors/carto-freshness-interceptor ctx)
             coeff  (:coeffects result)]
         (is (true? (:carto-stale? coeff))
             "Original: stale file should have :carto-stale?")))

    ;; Phase 2: mutant should be detected (produces :carto-fresh? instead of :carto-stale?)
    (let [mutant-interceptor (always-fresh-mutant)
          ctx                (mk-read-ctx "/project/src/my/app/core.clj")
          result             ((:before mutant-interceptor) ctx)
          coeff              (:coeffects result)]
      (is (not (true? (:carto-stale? coeff)))
          "Mutant: should NOT have :carto-stale? — proving mutation is detectable")
      (is (true? (:carto-fresh? coeff))
          "Mutant: incorrectly returns :carto-fresh?"))))

;; =============================================================================
;; 2. carto-enrich-interceptor — Golden Tests
;; =============================================================================

(deftest carto-enrich-golden
  (testing "Golden: enriched output shape contains :callers, :callees, :implements, :staleness-score"
    (with-enrich-mocks
      #(golden/assert-golden
         "test/golden/carto-editing/enrich-shape.edn"
         (let [ctx    (mk-read-ctx "/project/src/my/app/core.clj")
               result (run-after interceptors/carto-enrich-interceptor ctx)
               enrich (get-in result [:effects :carto-enrichment])]
           {:has-enrichment (boolean enrich)
            :file           (:file enrich)
            :form-count     (:form-count enrich)
            :stale?         (:stale? enrich)
            :first-form-keys (when-let [f (first (:forms enrich))]
                               (vec (sort (keys f))))})))))

;; =============================================================================
;; 2. carto-enrich-interceptor — Property Tests
;; =============================================================================

(tc/defspec enrich-never-throws 200
  (prop/for-all [ctx gen-arbitrary-ctx]
    (with-enrich-mocks
      #(do (run-after interceptors/carto-enrich-interceptor ctx) true))))

(tc/defspec enrich-callers-callees-always-vectors 100
  (prop/for-all [ctx gen-read-ctx]
    (with-enrich-mocks
      #(let [result (run-after interceptors/carto-enrich-interceptor ctx)
             enrich (get-in result [:effects :carto-enrichment])
             forms  (:forms enrich)]
         (if (seq forms)
           (every? (fn [form]
                     (and (vector? (get form :callers []))
                          (vector? (get form :callees []))
                          (vector? (get form :implements []))))
                   forms)
           true)))))

(tc/defspec enrich-staleness-score-bounded 100
  (prop/for-all [ctx gen-read-ctx]
    (with-enrich-mocks
      #(let [result (run-after interceptors/carto-enrich-interceptor ctx)
             enrich (get-in result [:effects :carto-enrichment])
             forms  (:forms enrich)]
         (if (seq forms)
           (every? (fn [form]
                     (if-let [score (:staleness-score form)]
                       (and (number? score) (<= 0.0 score 1.0))
                       true))
                   forms)
           true)))))

;; =============================================================================
;; 2. carto-enrich-interceptor — Mutation Tests
;; =============================================================================

(defn enrich-skip-kg-mutant
  "Mutant enrich interceptor that skips KG lookup (empty enrichment)."
  []
  {:id    :carto-enrich
   :after (fn [ctx] ctx)})  ;; No-op: never enriches

(deftest carto-enrich-mutation-skip-kg
  (testing "Mutant that skips KG lookup should fail golden (no enrichment)"
    ;; :after reads snippets stashed by :before at [:coeffects :carto-context
    ;; :snippets]; seed them so the original interceptor can enrich.
    (let [seed-ctx (fn [] (assoc-in (mk-read-ctx "/project/src/my/app/core.clj")
                                    [:coeffects :carto-context :snippets]
                                    [mock-snippet-fresh mock-snippet-helper]))]
      ;; Phase 1: original produces enrichment
      (with-enrich-mocks
        #(let [result (run-after interceptors/carto-enrich-interceptor (seed-ctx))
               enrich (get-in result [:effects :carto-enrichment])]
           (is (some? enrich)
               "Original: should produce :carto-enrichment")))

      ;; Phase 2: mutant produces no enrichment even with snippets present
      (let [mutant (enrich-skip-kg-mutant)
            result ((:after mutant) (seed-ctx))
            enrich (get-in result [:effects :carto-enrichment])]
        (is (nil? enrich)
            "Mutant: should NOT produce :carto-enrichment — proving mutation is detectable")))))

;; =============================================================================
;; 3. carto-resolve-interceptor — Golden Tests
;; =============================================================================

(deftest carto-resolve-golden
  (testing "Golden: fn-name provided — coeffects contain :carto-resolved with :file, :line"
    (with-resolve-mocks
      #(golden/assert-golden
         "test/golden/carto-editing/resolve-fn-name.edn"
         (let [ctx    (mk-write-ctx {:fn-name "my.app.core/greet" :scope "hive-mcp"})
               result (run-before interceptors/carto-resolve-interceptor ctx)
               coeff  (:coeffects result)]
           {:has-carto-resolved  (boolean (:carto-resolved coeff))
            :resolved-keys       (when (:carto-resolved coeff)
                                   (vec (sort (keys (:carto-resolved coeff)))))
            :has-old-content     (boolean (:carto-old-content coeff))
            :has-old-hash        (boolean (:carto-old-hash coeff))
            :has-old-outline     (boolean (:carto-old-outline coeff))
            :has-project-id      (boolean (:carto-project-id coeff))}))))

  (testing "Golden: plain path (no fn-name) — coeffects have old-content but no :carto-resolved"
    (with-resolve-mocks
      #(golden/assert-golden
         "test/golden/carto-editing/resolve-plain-path.edn"
         (let [ctx    (mk-write-ctx {:path "/project/src/my/app/core.clj" :scope "hive-mcp"})
               result (run-before interceptors/carto-resolve-interceptor ctx)
               coeff  (:coeffects result)]
           {:has-carto-resolved  (contains? coeff :carto-resolved)
            :has-old-content     (boolean (:carto-old-content coeff))
            :has-old-hash        (boolean (:carto-old-hash coeff))
            :has-old-outline     (boolean (:carto-old-outline coeff))
            :has-project-id      (boolean (:carto-project-id coeff))})))))

;; =============================================================================
;; 3. carto-resolve-interceptor — Property Tests
;; =============================================================================

(tc/defspec resolve-never-throws 200
  (prop/for-all [ctx gen-arbitrary-ctx]
    (with-resolve-mocks
      #(do (run-before interceptors/carto-resolve-interceptor ctx) true))))

(tc/defspec resolve-fn-name-always-has-file-line 100
  (prop/for-all [ctx gen-write-ctx-fn-name]
    (with-redefs [hive-carto.artisan.carto.apply.interceptors/resolve-fn-name-to-location
                  (fn [_fn-name _pid]
                    {:file "/project/src/some/ns.clj" :line 42 :col 1
                     :form-text "(defn x [] nil)" :entry-id "e-1"})
                  hive-carto.artisan.carto.apply.interceptors/read-file-content
                  (fn [_] "(ns some.ns)\n(defn x [] nil)")
                  hive-carto.artisan.carto.apply.interceptors/structural-outline
                  (fn [_] {:ns "some.ns" :forms [] :summary {}})]
      #(let [result  (run-before interceptors/carto-resolve-interceptor ctx)
             resolved (get-in result [:coeffects :carto-resolved])]
         (and (contains? resolved :file)
              (contains? resolved :line))))))

;; =============================================================================
;; 3. carto-resolve-interceptor — Mutation Tests
;; =============================================================================

(deftest carto-resolve-mutation-no-resolve
  (testing "Mutant that never resolves fn-name should fail golden (no :carto-resolved)"
    ;; Phase 1: original resolves
    (with-resolve-mocks
      #(let [ctx    (mk-write-ctx {:fn-name "my.app.core/greet" :scope "hive-mcp"})
             result (run-before interceptors/carto-resolve-interceptor ctx)
             coeff  (:coeffects result)]
         (is (some? (:carto-resolved coeff))
             "Original: should have :carto-resolved")))

    ;; Phase 2: mutant with broken resolve
    (with-redefs [hive-carto.artisan.carto.apply.interceptors/resolve-fn-name-to-location
                  (fn [_fn-name _pid] nil)]  ;; Always fails resolution
      (let [ctx    (mk-write-ctx {:fn-name "my.app.core/greet" :scope "hive-mcp"})
            result (run-before interceptors/carto-resolve-interceptor ctx)
            coeff  (:coeffects result)]
        (is (nil? (:carto-resolved coeff))
            "Mutant: should NOT have :carto-resolved — proving mutation is detectable")))))

;; =============================================================================
;; 4. carto-propagate-interceptor — Golden Tests
;; =============================================================================

(defn- old-content-str []
  "(ns my.app.core)\n\n(defn greet [name] (str \"Hello \" name))\n")

(defn- mk-propagate-ctx-with-old
  "Build a write context with pre-captured old state (as carto-resolve would)."
  [file-path]
  (let [content   (old-content-str)
        sha-bytes (.digest (java.security.MessageDigest/getInstance "SHA-256")
                           (.getBytes ^String content "UTF-8"))
        hash-str  (apply str (map #(format "%02x" %) sha-bytes))]
    {:coeffects {:event            [:file/write {:path file-path :scope "hive-mcp"}]
                 :carto-old-content content
                 :carto-old-hash    hash-str
                 :carto-old-outline {:ns    "my.app.core"
                                     :forms [{:name "greet" :type :defn
                                              :arities [["name"]]
                                              :body-str "(defn greet [name] (str \"Hello \" name))"}]
                                     :summary {:total-forms 1}}
                 :carto-project-id  "hive-mcp"}}))

(deftest carto-propagate-golden
  (testing "Golden: changed forms — emits propagation events"
    (with-propagate-mocks-changed
      #(golden/assert-golden
         "test/golden/carto-editing/propagate-changed.edn"
         (let [ctx    (mk-propagate-ctx-with-old "/project/src/my/app/core.clj")
               result (run-after interceptors/carto-propagate-interceptor ctx)
               events (get-in result [:effects :dispatch-n])]
           {:has-events       (boolean (seq events))
            :event-count      (count events)
            :event-types      (vec (sort (map first events)))}))))

  (testing "Golden: unchanged content — no events emitted"
    (with-propagate-mocks-unchanged
      #(golden/assert-golden
         "test/golden/carto-editing/propagate-unchanged.edn"
         (let [ctx    (mk-propagate-ctx-with-old "/project/src/my/app/core.clj")
               result (run-after interceptors/carto-propagate-interceptor ctx)
               events (get-in result [:effects :dispatch-n])]
           {:has-events  (boolean (seq events))
            :event-count (count events)})))))

;; =============================================================================
;; 4. carto-propagate-interceptor — Property Tests
;; =============================================================================

(tc/defspec propagate-never-throws 200
  (prop/for-all [ctx gen-arbitrary-ctx]
    (with-propagate-mocks-unchanged
      #(do (run-after interceptors/carto-propagate-interceptor ctx) true))))

(tc/defspec propagate-events-contain-valid-keywords 100
  (prop/for-all [path gen-clj-path]
    (with-propagate-mocks-changed
      #(let [ctx    (mk-propagate-ctx-with-old path)
             result (run-after interceptors/carto-propagate-interceptor ctx)
             events (get-in result [:effects :dispatch-n])]
         (if (seq events)
           (every? (fn [event-vec]
                     (and (vector? event-vec)
                          (keyword? (first event-vec))
                          (contains? valid-event-keywords (first event-vec))))
                   events)
           true)))))

(tc/defspec propagate-no-old-content-passthrough 100
  (prop/for-all [ctx gen-write-ctx]
    (with-propagate-mocks-changed
      ;; Without old content in coeffects, propagate should pass through
      #(let [result (run-after interceptors/carto-propagate-interceptor ctx)]
         (nil? (get-in result [:effects :dispatch-n]))))))

;; =============================================================================
;; 4. carto-propagate-interceptor — Mutation Tests
;; =============================================================================

(defn propagate-no-events-mutant
  "Mutant propagate interceptor that never emits events."
  []
  {:id    :carto-propagate
   :after (fn [ctx] ctx)})  ;; No-op: never propagates

(deftest carto-propagate-mutation-no-events
  (testing "Mutant that never emits events should fail golden for changed-forms case"
    ;; Phase 1: original emits events
    (with-propagate-mocks-changed
      #(let [ctx    (mk-propagate-ctx-with-old "/project/src/my/app/core.clj")
             result (run-after interceptors/carto-propagate-interceptor ctx)
             events (get-in result [:effects :dispatch-n])]
         (is (seq events)
             "Original: should emit propagation events")))

    ;; Phase 2: mutant emits no events
    (let [mutant (propagate-no-events-mutant)
          ctx    (mk-propagate-ctx-with-old "/project/src/my/app/core.clj")
          result ((:after mutant) ctx)
          events (get-in result [:effects :dispatch-n])]
      (is (nil? events)
          "Mutant: should NOT emit events — proving mutation is detectable"))))
