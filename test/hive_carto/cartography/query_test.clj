(ns hive-carto.cartography.query-test
  "Unit tests for query-namespace, query-function, query-stale.

   Mocks private fns (query-memory, query-kg, resolve-node-name) and
   public scan/file-content-hash so tests stay pure — no Chroma, KG, or disk IO.

   Uses with-redefs-fn with explicit var refs for private var mocking."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.scan :as scan]))

;; --- Private var refs (for calling + mocking) ---

(def ^:private query-memory-var
  #'hive-carto.cartography.query/query-memory)

(def ^:private query-kg-var
  #'hive-carto.cartography.query/query-kg)

(def ^:private resolve-node-name-var
  #'hive-carto.cartography.query/resolve-node-name)

(def ^:private extract-tag-var
  #'hive-carto.cartography.query/extract-tag)

;; =============================================================================
;; extract-tag (pure helper — no mocking needed)
;; =============================================================================

(deftest extract-tag-test
  (testing "Extracts value after prefix"
    (is (= "my.ns" (extract-tag-var "ns:" ["carto" "ns:my.ns" "form:defn"]))))

  (testing "Returns nil when prefix not found"
    (is (nil? (extract-tag-var "qn:" ["carto" "ns:my.ns"]))))

  (testing "Returns first match when multiple present"
    (is (= "first" (extract-tag-var "x:" ["x:first" "x:second"])))))

(deftest query-kg-routes-to-tools-kg-primitives
  (testing "traverse resolves the hive-mcp.tools.kg primitive, not the retired consolidated ns"
    (is (= 'hive-mcp.tools.kg/handle-kg-traverse
           (get @#'hive-carto.cartography.query/kg-handler-syms "traverse")))
    (is (not-any? #(re-find #"consolidated" (str %))
                  (vals @#'hive-carto.cartography.query/kg-handler-syms))))
  (testing "an unmapped command answers nil, never throws"
    (is (nil? (query-kg-var {:command "no-such-command"})))))

;; =============================================================================
;; Test Fixtures
;; =============================================================================

(def ^:private defn-entry-1
  {:id      "entry-1"
   :content "(defn foo [x] (+ x 1))"
   :tags    ["carto" "ns:my.core" "form:defn" "vis:public" "qn:my.core/foo"]})

(def ^:private defn-entry-2
  {:id      "entry-2"
   :content "(defn bar [a b] (+ a b))"
   :tags    ["carto" "ns:my.core" "form:defn" "vis:public" "qn:my.core/bar"]})

(def ^:private private-entry
  {:id      "entry-3"
   :content "(defn- helper [x] x)"
   :tags    ["carto" "ns:my.core" "form:defn-" "vis:private" "qn:my.core/helper"]})

(def ^:private def-entry
  {:id      "entry-4"
   :content "(def max-retries 3)"
   :tags    ["carto" "ns:my.core" "form:def" "vis:public" "qn:my.core/max-retries"]})

(def ^:private protocol-entry
  {:id      "entry-5"
   :content "(defprotocol IPlugin (init! [this]))"
   :tags    ["carto" "ns:my.core" "form:defprotocol" "vis:public" "qn:my.core/IPlugin"]})

;; =============================================================================
;; Helpers — with-redefs-fn wrappers for private vars
;; =============================================================================

(defmacro with-query-mocks
  "Redef private vars in query ns. Accepts a map of keyword->fn:
     :memory  -> query-memory mock
     :kg      -> query-kg mock
     :resolve -> resolve-node-name mock"
  [mocks & body]
  `(with-redefs-fn
     (cond-> {}
       (:memory ~mocks)  (assoc query-memory-var (:memory ~mocks))
       (:kg ~mocks)      (assoc query-kg-var (:kg ~mocks))
       (:resolve ~mocks) (assoc resolve-node-name-var (:resolve ~mocks)))
     (fn [] ~@body)))

;; =============================================================================
;; query-namespace
;; =============================================================================

(deftest query-namespace-no-entries
  (testing "Returns form-count 0 when memory is empty"
    (with-query-mocks {:memory (fn [_tags _pid & _] [])}
      (let [result (query/query-namespace "no.such.ns" {:scope "test-proj"})]
        (is (= "no.such.ns" (:namespace result)))
        (is (= 0 (:form-count result)))
        (is (str/includes? (:markdown result) "No cartography data"))
        (is (str/includes? (:markdown result) "no.such.ns"))))))

(deftest query-namespace-single-defn
  (testing "Returns one entry with correct form-count and markdown"
    (with-query-mocks {:memory (fn [_tags _pid & _] [defn-entry-1])}
      (let [result (query/query-namespace "my.core" {:scope "test-proj"})]
        (is (= "my.core" (:namespace result)))
        (is (= 1 (:form-count result)))
        (is (str/includes? (:markdown result) "## my.core"))
        (is (str/includes? (:markdown result) "1 forms"))
        (is (str/includes? (:markdown result) "(defn foo [x] (+ x 1))"))))))

(deftest query-namespace-groups-by-type
  (testing "Groups forms: protocols before defns before defs"
    (with-query-mocks {:memory (fn [_tags _pid & _]
                                 [defn-entry-1 def-entry protocol-entry])}
      (let [result (query/query-namespace "my.core" {:scope "test-proj"})
            md     (:markdown result)]
        (is (= 3 (:form-count result)))
        ;; Protocol should appear before defn in markdown
        (let [proto-idx (str/index-of md "defprotocol IPlugin")
              defn-idx  (str/index-of md "(defn foo")
              def-idx   (str/index-of md "(def max-retries")]
          (is (some? proto-idx) "Protocol should be in markdown")
          (is (some? defn-idx) "defn should be in markdown")
          (is (some? def-idx) "def should be in markdown")
          (when (and proto-idx defn-idx def-idx)
            (is (< proto-idx defn-idx) "Protocol before defn")
            (is (< defn-idx def-idx) "defn before def")))))))

(deftest query-namespace-private-visibility
  (testing "Private forms get ^:private marker"
    (with-query-mocks {:memory (fn [_tags _pid & _] [private-entry])}
      (let [result (query/query-namespace "my.core" {:scope "test-proj"})
            md     (:markdown result)]
        (is (str/includes? md "^:private"))))))

(deftest query-namespace-nil-scope-throws
  (testing "Nil scope throws :carto/missing-scope (no silent hive-mcp default).
            Regression: previously (or scope \"hive-mcp\") silently mis-attributed
            queries to the hive-mcp project — see plan
            carto-persistence-fix step-7 / fm-5-nil-scope."
    (let [ex (try (query/query-namespace "any.ns" {})
                  (catch clojure.lang.ExceptionInfo e e))]
      (is (instance? clojure.lang.ExceptionInfo ex))
      (is (= :carto/missing-scope (:tag (ex-data ex))))
      (is (= 'query-namespace (:caller (ex-data ex)))))))

(deftest query-namespace-type-summary
  (testing "Markdown includes type summary with counts"
    (with-query-mocks {:memory (fn [_tags _pid & _]
                                 [defn-entry-1 defn-entry-2 def-entry])}
      (let [result (query/query-namespace "my.core" {:scope "test"})
            md     (:markdown result)]
        ;; Should contain "3 forms" and mention "defn" and "def"
        (is (str/includes? md "3 forms"))
        (is (str/includes? md "defn"))
        (is (str/includes? md "def"))))))

(deftest query-namespace-dedupes-stale-rescans
  (testing "Multiple physical entries for the same qn: collapse into one
            (regression: an earlier bug report — heavy namespaces
            report form-count that matches their true form count, not the
            inflated raw-entry count left behind by non-cleaning rescans)"
    (with-query-mocks
      {:memory (fn [_tags _pid & _]
                 ;; Three physical entries, two share qn:my.core/foo
                 [defn-entry-1
                  (assoc defn-entry-1 :id "entry-1-rescan")
                  defn-entry-2])}
      (let [result (query/query-namespace "my.core" {:scope "test"})]
        ;; 3 raw rows but only 2 distinct qns
        (is (= 2 (:form-count result))
            "form-count must reflect distinct qualified names")))))

;; =============================================================================
;; query-memory routing (regression: an earlier bug report)
;;
;; Scan writes every snippet via hive-carto.cartography.vectordb-facade
;; (the :carto slot). query-namespace MUST read from the same slot —
;; routing through the default vectordb.facade silently undercounts
;; because the default store only holds a few coincidental
;; provenance/structural-diff entries that share an `ns:` tag.
;; =============================================================================

(deftest query-memory-routes-through-carto-facade
  (testing "query-memory resolves hive-carto.cartography.vectordb-facade/query-entries,
            requests content, never the default vectordb.facade"
    (let [seen     (atom [])
          fake-fn  (fn [& {:keys [tags] :as args}]
                     (swap! seen conj args)
                     [{:id "x" :tags tags :content "stub"}])]
      (with-redefs-fn
        {#'hive-carto.cartography.query/resolve-fn
         (fn [sym]
           (swap! seen conj {:resolved sym})
           (when (= sym 'hive-carto.cartography.vectordb-facade/query-entries)
             fake-fn))}
        (fn []
          (let [result (query/query-namespace "any.ns" {:scope "pid"})
                opts   (first (filter :tags @seen))]
            (is (contains? (set (keep :resolved @seen))
                           'hive-carto.cartography.vectordb-facade/query-entries)
                "must route via carto-facade/query-entries")
            (is (not (contains? (set (keep :resolved @seen))
                                'hive-mcp.vectordb.facade/query-entries))
                "must NOT fall back to the default vectordb.facade")
            (is (true? (:include-content? opts))
                "query-function/query-namespace need snippet content for markdown output")
            (is (some? result))))))))

;; =============================================================================
;; query-function
;; =============================================================================

(deftest query-function-not-found
  (testing "Returns fallback when no memory entry for function"
    (with-query-mocks {:memory (fn [_tags _pid & _opts] [])}
      (let [result (query/query-function "no.ns/no-fn" {:scope "test-proj"})]
        (is (= "no.ns/no-fn" (:function result)))
        (is (= 0 (:callers result)))
        (is (= 0 (:callees result)))
        (is (str/includes? (:markdown result) "No cartography data"))
        (is (str/includes? (:markdown result) "no.ns/no-fn"))))))

(deftest query-function-basic-entry
  (testing "Returns function info with no callers/callees"
    (with-query-mocks {:memory  (fn [_tags _pid & _opts] [defn-entry-1])
                       :kg      (fn [_params] nil)
                       :resolve (fn [nid] nid)}
      (let [result (query/query-function "my.core/foo" {:scope "test-proj"})]
        (is (= "my.core/foo" (:function result)))
        (is (= "entry-1" (:entry-id result)))
        (is (= 0 (:callers result)))
        (is (= 0 (:callees result)))
        ;; Markdown contains the code block
        (is (str/includes? (:markdown result) "(defn foo [x] (+ x 1))"))))))

(deftest query-function-with-callers-and-callees
  (testing "Returns callers and callees from KG traversal"
    (with-query-mocks
      {:memory  (fn [_tags _pid & _opts] [defn-entry-1])
       :kg      (fn [params]
                  (case (:direction params)
                    "incoming" {:results [{:node-id "caller-1"}
                                          {:node-id "caller-2"}]}
                    "outgoing" {:results [{:node-id "callee-1"}]}
                    nil))
       :resolve (fn [nid]
                  ({"caller-1" "my.core/bar"
                    "caller-2" "my.util/baz"
                    "callee-1" "clojure.core/+"} nid))}
      (let [result (query/query-function "my.core/foo" {:scope "test-proj"})
            md     (:markdown result)]
        (is (= 2 (:callers result)))
        (is (= 1 (:callees result)))
        (is (str/includes? md "### Callers (2)"))
        (is (str/includes? md "my.core/bar"))
        (is (str/includes? md "my.util/baz"))
        (is (str/includes? md "### Callees (1)"))
        (is (str/includes? md "clojure.core/+"))))))

(deftest query-function-deduplicates-callers
  (testing "Duplicate node-ids in KG results are deduplicated"
    (with-query-mocks
      {:memory  (fn [_tags _pid & _opts] [defn-entry-1])
       :kg      (fn [params]
                  (case (:direction params)
                    "incoming" {:results [{:node-id "dup-1"}
                                          {:node-id "dup-1"}
                                          {:node-id "dup-1"}]}
                    "outgoing" {:results []}
                    nil))
       :resolve (fn [nid] nid)}
      (let [result (query/query-function "my.core/foo" {:scope "test"})]
        (is (= 1 (:callers result)) "Duplicate node-ids should be deduped")))))

(deftest query-function-nil-scope-throws
  (testing "Nil scope throws :carto/missing-scope (caller = query-function)."
    (let [ex (try (query/query-function "any/fn" {})
                  (catch clojure.lang.ExceptionInfo e e))]
      (is (instance? clojure.lang.ExceptionInfo ex))
      (is (= :carto/missing-scope (:tag (ex-data ex))))
      (is (= 'query-function (:caller (ex-data ex)))))))

(deftest query-impact-nil-scope-throws
  (testing "Nil scope throws :carto/missing-scope (caller = query-impact)."
    (let [ex (try (query/query-impact "any/fn" {})
                  (catch clojure.lang.ExceptionInfo e e))]
      (is (instance? clojure.lang.ExceptionInfo ex))
      (is (= :carto/missing-scope (:tag (ex-data ex))))
      (is (= 'query-impact (:caller (ex-data ex)))))))

(deftest query-function-with-implementations
  (testing "Shows protocol implementations section when present"
    (with-query-mocks
      {:memory  (fn [_tags _pid & _opts] [protocol-entry])
       :kg      (fn [params]
                  (case [(:direction params)
                         (first (:relations params))]
                    ;; callers (depends-on incoming)
                    ["incoming" "depends-on"] {:results []}
                    ;; callees (depends-on outgoing)
                    ["outgoing" "depends-on"] {:results []}
                    ;; implementations (implements incoming)
                    ["incoming" "implements"] {:results [{:node-id "impl-1"}]}
                    nil))
       :resolve (fn [nid]
                  ({"impl-1" "my.impl/PluginImpl"} nid))}
      (let [result (query/query-function "my.core/IPlugin" {:scope "test"})
            md     (:markdown result)]
        (is (str/includes? md "### Implementations (1)"))
        (is (str/includes? md "my.impl/PluginImpl"))))))

;; =============================================================================
;; query-stale
;; =============================================================================

(deftest query-stale-no-hashes
  (testing "Returns empty results when no stored hashes exist"
    (with-query-mocks {:memory (fn [_tags _pid & _opts] [])}
      (let [result (query/query-stale {:scope "test-proj"})]
        (is (= [] (:stale-files result)))
        (is (= {} (:stored-hashes result)))
        (is (= 0 (:total-tracked result)))
        (is (= 0 (:changed-count result)))
        (is (= :no-baseline (:added-detection result))
            "with no baseline NOTHING is computed — :changed-count 0 is unknown, not clean")
        (is (some? (:message result)) "Should include guidance message")))))

(deftest query-stale-no-changes
  (testing "All files unchanged — no stale files reported"
    (with-redefs-fn
      {query-memory-var      (fn [_tags _pid & _opts]
                               [{:id      "hash-entry"
                                 :content (pr-str {"/src/a.clj" "aaa111"
                                                   "/src/b.clj" "bbb222"})}])
       #'scan/file-content-hash (fn [path]
                                  ({"/src/a.clj" "aaa111"
                                    "/src/b.clj" "bbb222"} path))}
      (fn []
        (let [result (query/query-stale {:scope "test-proj"})]
          (is (= [] (:stale-files result)))
          (is (= 2 (:total-tracked result)))
          (is (= 0 (:changed-count result))))))))

(deftest query-stale-detects-modified
  (testing "File with different hash is reported as :modified"
    (with-redefs-fn
      {query-memory-var        (fn [_tags _pid & _opts]
                                 [{:id      "hash-entry"
                                   :content (pr-str {"/src/a.clj" "old-hash"})}])
       #'scan/file-content-hash (fn [_path] "new-hash")}
      (fn []
        (let [result (query/query-stale {:scope "test-proj"})]
          (is (= 1 (:changed-count result)))
          (is (= :modified (-> result :stale-files first :change)))
          (is (= "/src/a.clj" (-> result :stale-files first :file))))))))

(deftest query-stale-detects-deleted
  (testing "File returning nil hash is reported as :deleted"
    (with-redefs-fn
      {query-memory-var        (fn [_tags _pid & _opts]
                                 [{:id      "hash-entry"
                                   :content (pr-str {"/src/gone.clj" "some-hash"})}])
       #'scan/file-content-hash (fn [_path] nil)}
      (fn []
        (let [result (query/query-stale {:scope "test-proj"})]
          (is (= 1 (:changed-count result)))
          (is (= :deleted (-> result :stale-files first :change)))
          (is (= "/src/gone.clj" (-> result :stale-files first :file))))))))

(deftest query-stale-mixed-changes
  (testing "Handles mix of unchanged, modified, and deleted files"
    (with-redefs-fn
      {query-memory-var        (fn [_tags _pid & _opts]
                                 [{:id      "hash-entry"
                                   :content (pr-str {"/src/unchanged.clj" "hash-u"
                                                     "/src/modified.clj"  "hash-old"
                                                     "/src/deleted.clj"   "hash-d"})}])
       #'scan/file-content-hash (fn [path]
                                  ({"/src/unchanged.clj" "hash-u"
                                    "/src/modified.clj"  "hash-new"} path))}
      (fn []
        (let [result  (query/query-stale {:scope "test-proj"})
              changes (:stale-files result)
              by-file (into {} (map (juxt :file :change) changes))]
          (is (= 3 (:total-tracked result)))
          (is (= 2 (:changed-count result)))
          (is (= :modified (get by-file "/src/modified.clj")))
          (is (= :deleted (get by-file "/src/deleted.clj")))
          (is (nil? (get by-file "/src/unchanged.clj"))
              "Unchanged file should not appear in stale list"))))))

(deftest query-stale-nil-scope-throws
  (testing "Nil scope throws :carto/missing-scope via get-stored-hashes."
    (let [ex (try (query/query-stale {})
                  (catch clojure.lang.ExceptionInfo e e))]
      (is (instance? clojure.lang.ExceptionInfo ex))
      (is (= :carto/missing-scope (:tag (ex-data ex))))
      (is (= 'get-stored-hashes (:caller (ex-data ex)))))))
