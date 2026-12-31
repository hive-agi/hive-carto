;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.pipeline-test
  "Trifecta for the polyglot CPPB pipeline and the codebase-memory adapter.

   Every test here injects a STUB analyzer or a STUB shell: nothing in this
   namespace requires the engine binary, a network, or an indexed project.
   The pipeline depends on the IPolyglotAnalyzer port; so do its tests.

   Hand-written below what a schema cannot state:
     - the CPPB roles are what they claim to be (collector/promoter/pipeline)
     - a provider read that fails degrades to an EMPTY scan carrying the
       reason, and never throws through the boundary
     - the adapter decodes the engine's wire shape: columns+rows arrays into
       row maps, `[\"Function\"]` into `\"Function\"`, `<python-builtins>` into
       a rejected path
     - a non-zero exit or unparseable stdout becomes an error map, not a throw

   Regression anchor: the engine's Cypher collapses a relationship query to a
   single column when `AS` aliases are used, and ignores LIMIT there. The
   adapter therefore keys edge rows by the BARE projections
   (`a.qualified_name`), and reads the relation kind back off the `type(c)`
   column so one query anchored on a source label can carry every ingested
   type at once. `edge-row-keys-are-bare-projections` pins that so an 'obvious'
   tidy-up to aliased columns fails loudly here instead of silently returning
   one column of garbage."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-cppb.core :as cppb]
            [hive-dsl.result :as r]
            [hive-carto.cartography.scan.polyglot.ports :as ports]
            [hive-carto.cartography.scan.polyglot.schema :as schema]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.pipeline :as pipeline]
            [hive-carto.cartography.scan.polyglot.timing :as timing]
            [clojure.string :as str]
            [hive-carto.cartography.scan.polyglot.promote :as promote]
            [clojure.data.json]))

(def node-rows
  [{"label" "Function" "name" "greet" "qn" "p.src.app.main.greet"
    "file" "src/app/main.py" "line" "3" "end_line" "5"
    "exported" "true" "test" "false" "doc" "Return a greeting."}
   {"label" "Function" "name" "main" "qn" "p.src.app.main.main"
    "file" "src/app/main.py" "line" "10" "end_line" "12"
    "exported" "true" "test" "false" "doc" ""}
   {"label" "Function" "name" "double" "qn" "p.src.app.util.double"
    "file" "src/app/util.py" "line" "1" "end_line" "2"
    "exported" "true" "test" "false" "doc" ""}])

(def edge-rows
  [{"a.qualified_name" "p.src.app.main.main" "b.qualified_name" "p.src.app.main.greet"
    "c.line" "11" "c.confidence" "0.95" :rel :calls}
   {"a.qualified_name" "p.src.app.main.main" "b.qualified_name" "builtins.print"
    "c.line" "11" "c.confidence" "0.92" :rel :calls}])

(defrecord StubAnalyzer [nodes edges]
  ports/IPolyglotAnalyzer
  (-provider-id [_] :stub)
  (-available? [_] true)
  (-row-spec [_] cbm/row-spec)
  (-ensure-index! [_ dir _] {:handle (str "stub:" dir) :indexed? true})
  (-nodes [_ _] nodes)
  (-edges [_ _] edges))

(defn- stub [& {:keys [nodes edges] :or {nodes node-rows edges edge-rows}}]
  (->StubAnalyzer nodes edges))

(deftest cppb-roles-are-declared
  (is (cppb/collector? #'pipeline/collect-context))
  (is (cppb/collector? #'pipeline/collect-nodes))
  (is (cppb/collector? #'pipeline/collect-edges))
  (is (cppb/promoter? #'pipeline/promote-outlines))
  (is (cppb/promoter? #'pipeline/promote-entries))
  (is (cppb/promoter? #'pipeline/promote-edges))
  (is (cppb/promoter? #'pipeline/promote-scan))
  (is (cppb/pipeline? #'pipeline/analyze))
  (is (cppb/boundary? #'pipeline/->scan)))

(deftest analyze-project-produces-a-valid-scan
  (let [res  (pipeline/analyze-project! (stub) "/repo" {})
        scan (pipeline/->scan res)]
    (is (r/ok? res))
    (is (schema/valid-scan? scan))
    (is (= :stub (:provider scan)))
    (is (= #{:py} (:languages scan)))
    (is (= ["src/app/main.py" "src/app/util.py"] (mapv :file (:outlines scan))))
    (is (= #{"src.app.main/greet" "src.app.main/main" "src.app.util/double"}
           (set (keys (:entries scan)))))
    (testing "the builtin call is dropped; the resolvable one survives"
      (is (= [{:from "src.app.main/main" :to "src.app.main/greet"
               :rel :calls :file "/repo/src/app/main.py" :line 11 :confidence 0.95}]
             (:edges scan))))
    (testing "carto edge maps need the id map the scan produces later"
      (is (= [{:from "id-main" :to "id-greet" :relation :depends-on
               :source-type :stub-static :confidence 0.95
               :file "/repo/src/app/main.py" :line 11}]
             (pipeline/carto-edges scan {"src.app.main/main"  "id-main"
                                         "src.app.main/greet" "id-greet"}))))))

(deftest provider-status-is-minted-from-what-the-read-produced
  ;; The success arm of `provider-statuses`, decided where the read is richest.
  ;; :crashed is minted only on the degrade path (its own test above).
  (testing ":ok — a provider that produced forms with no refused read"
    (let [scan (pipeline/->scan (pipeline/analyze-project! (stub) "/repo" {}))]
      (is (= :ok (:status scan)))))
  (testing ":absent — the provider answered but the scope held no source for it"
    ;; -ensure-index! reports no node count, so an empty read is a genuinely
    ;; empty scope, NOT a blind one — that distinction is the whole point.
    (let [scan (pipeline/->scan (pipeline/analyze-project! (stub :nodes []) "/repo" {}))]
      (is (= :absent (:status scan)))
      (is (= [] (:outlines scan)))))
  (testing ":refused — the provider indexed forms but declined part of the edge read"
    (let [scan (pipeline/->scan
                (pipeline/analyze-project!
                 (stub :edges {:rows []
                               :skipped [{:type "INHERITS" :label "Base" :reason "result exceeded 100k rows"}]})
                 "/repo" {}))]
      (is (= :refused (:status scan)))
      (is (seq (:outlines scan)) "forms still landed — refusal is partial, not blind")
      (is (some #(re-find #"not read" %) (:warnings scan))
          "the refused relation is also still a warning naming what was missed"))))

(deftest a-failed-provider-read-degrades-it-does-not-throw
  (doseq [[what a] [["nodes" (stub :nodes {:error :cbm/nonzero-exit :message "exit 1"})]
                    ["edges" (stub :edges {:error :cbm/unparseable :message "bad json"})]]]
    (testing (str what " read failed")
      (let [res  (pipeline/analyze-project! a "/repo" {})
            scan (pipeline/->scan res)]
        (is (r/err? res))
        (is (= [] (:outlines scan)))
        (is (= {} (:entries scan)))
        (is (= 1 (count (:warnings scan))))
        (testing "the crash is a FIRST-CLASS status, not only a warning string"
          (is (= :crashed (:status scan))
              "a crashed provider carries :crashed so the index path never re-derives it from a nil provider")
          (is (nil? (:provider scan)))
          (is (string? (:reason scan))
              "the provider's error VALUE survives under :reason, not only pr-str'd into :warnings"))))))

(deftest a-failed-index-never-reaches-the-pipeline
  (let [a (reify ports/IPolyglotAnalyzer
            (-provider-id [_] :stub)
            (-available? [_] false)
            (-row-spec [_] cbm/row-spec)
            (-ensure-index! [_ _ _] {:error :cbm/nonzero-exit :message "no such binary"})
            (-nodes [_ _] (throw (ex-info "must not be reached" {})))
            (-edges [_ _] (throw (ex-info "must not be reached" {}))))
        res (pipeline/analyze-project! a "/repo" {})]
    (is (r/err? res))
    (is (empty? (:entries (pipeline/->scan res))))))

(deftest adapter-decodes-the-engine-wire-shape
  (testing "columns + row arrays -> row maps"
    (is (= [{"name" "greet" "line" "3"} {"name" "main" "line" "10"}]
           (cbm/columns+rows->maps {:columns ["name" "line"]
                                    :rows    [["greet" "3"] ["main" "10"]]}))))
  (testing "labels(n) arrives as a JSON array rendered into a string"
    (is (= "Function" (cbm/parse-label "[\"Function\"]")))
    (is (= "Variable" (cbm/parse-label "[\"Variable\"]")))
    (is (= "Function" (cbm/parse-label "Function"))))
  (testing "builtins live at an angle-bracketed pseudo-path"
    (is (cbm/synthetic-path? "<python-builtins>"))
    (is (not (cbm/synthetic-path? "src/app/main.py")))))

(deftest edge-row-keys-are-bare-projections
  (testing "aliasing a relationship projection silently returns one column"
    (is (= {:from "a.qualified_name" :to "b.qualified_name"
            :type "type(c)"
            :line "c.line" :confidence "c.confidence"}
           (:edge cbm/row-spec)))
    (doseq [label cbm/fetched-labels]
      (let [q (cbm/edge-query label cbm/ingested-type-names)]
        (is (not (re-find #"(?i)\sAS\s" q))
            (str "edge query must not alias its projection: " q))
        (is (str/includes? q cbm/edge-projection)))))
  (testing "the relation kind is READ off the row, not stamped from the query"
    ;; Stated as a LAW against the type table, not as a frozen list: a list
    ;; would have to be edited in step with every relation added, and a test
    ;; that must be edited to stay green is not asserting anything.
    (is (every? #(contains? cbm/rel-by-type %) cbm/ingested-type-names)
        "a type fetched under a name nothing can decode is silently dropped")
    (is (= (count cbm/ingested-edge-types) (count cbm/rel-by-type))
        "two engine types sharing a name would collapse to one decodable rel")
    (is (every? (set schema/edge-relations) (vals cbm/rel-by-type))
        "every ingested relation must be a member of the closed edge-relations set"))
  (testing "a row naming a type carto does not ingest yields no row at all"
    (is (= :calls (:rel (cbm/stamp-rel {"type(c)" "CALLS"}))))
    (is (nil? (cbm/stamp-rel {"type(c)" "SOMETHING_CARTO_NEVER_ASKED_FOR"})))))

(deftest the-engines-two-response-shapes-both-decode
  ;; REGRESSION. The engine answers a small result bare and a large one inside
  ;; the MCP content envelope, the table re-encoded as a JSON string. Reading
  ;; "columns" off the envelope yields nil, which decodes to ZERO ROWS — so a
  ;; fully indexed repository read as an empty one, with no error anywhere.
  ;; Measured on a 3.8k-file TypeScript repo: a 85,442-row node answer became
  ;; 0 forms, 0 entries, and every edge dropped as unresolvable.
  (let [read   #(clojure.data.json/read-str %)
        table  {"columns" ["name"] "rows" [["greet"]] "total" 1}
        bare   table
        envelope {"content" [{"type" "text"
                              "text" (clojure.data.json/write-str table)}]
                  "isError" false}]
    (testing "a bare columnar answer passes through untouched"
      (is (= bare (cbm/unwrap-payload read bare))))
    (testing "an enveloped answer decodes to the SAME table"
      (is (= table (cbm/unwrap-payload read envelope))))
    (testing "so both shapes yield the same rows"
      (is (= (cbm/columns+rows->maps {:columns (get bare "columns")
                                      :rows    (get bare "rows")})
             (cbm/columns+rows->maps
              (let [p (cbm/unwrap-payload read envelope)]
                {:columns (get p "columns") :rows (get p "rows")})))))
    (testing "a non-columnar payload is still unwrapped, not mistaken for an error"
      (is (= {"project" "p" "status" "indexed"}
             (cbm/unwrap-payload
              read {"content" [{"type" "text"
                                "text" (clojure.data.json/write-str
                                        {"project" "p" "status" "indexed"})}]}))))
    (testing "an isError envelope becomes an error, never an empty table"
      (let [out (cbm/unwrap-payload read {"content" [{"type" "text" "text" "boom"}]
                                          "isError" true})]
        (is (ports/error? out))
        (is (= "boom" (:message out)))))
    (testing "an envelope carrying no JSON is an error, not silent emptiness"
      (is (ports/error? (cbm/unwrap-payload
                         (fn [_] (throw (ex-info "nope" {})))
                         {"content" [{"type" "text" "text" "not json"}]}))))))

(deftest a-refused-read-is-bisected-then-recorded
  ;; The engine caps a result at 100k rows. That cap is a function of the
  ;; REPOSITORY, so which read trips it is not knowable when the query list is
  ;; written — hence bisection rather than a table of expected sizes. Aborting
  ;; on the first refusal would surrender every OTHER relation to that one.
  (let [ceiling  {:error :cbm/nonzero-exit
                  :message "exit 1: result exceeded 100k rows — use narrower filters"}
        dead     {:error :cbm/nonzero-exit :message "exit 1: no such project"}
        one-type #(second (re-find #"\[c:([A-Z_]+)\]" %))
        row      (fn [t] {"a.qualified_name" "a" "b.qualified_name" "b" "type(c)" t})
        ;; Only a read narrowed to ONE type is small enough for this engine.
        narrow   (fn [q] (if-let [t (one-type q)] [(row t)] ceiling))
        fetch    #(cbm/fetch-edges % "Function" cbm/ingested-type-names
                                   {:rows [] :skipped []})]
    (testing "the ceiling refusal is told apart from a genuine failure"
      (is (cbm/row-ceiling? ceiling))
      (is (not (cbm/row-ceiling? dead)))
      (is (not (cbm/row-ceiling? nil))))

    (testing "one query per source label, carrying every ingested type at once"
      (let [q (cbm/edge-query "Function" cbm/ingested-type-names)]
        (is (str/includes? q "(a:Function)"))
        (is (str/includes? q (str/join "|" cbm/ingested-type-names)))))

    (testing "a refused type-set is halved until each half is answerable"
      (let [asked (atom [])
            out   (fetch (fn [q] (swap! asked conj q) (narrow q)))]
        (is (empty? (:skipped out)))
        (is (= (count cbm/ingested-type-names) (count (:rows out))))
        (is (= (set (vals cbm/rel-by-type)) (set (map :rel (:rows out))))
            "every relation must survive the bisection with its kind intact")
        (is (< (count cbm/ingested-type-names) (count @asked))
            "bisection must cost extra reads — equality here means it never ran")))

    (testing "a SINGLE type still refused is recorded, and every other one lands"
      (let [out (fetch (fn [q] (if (= "CALLS" (one-type q)) ceiling (narrow q))))
            s   (first (:skipped out))]
        (is (= 1 (count (:skipped out))))
        (is (= {:type "CALLS" :label "Function" :rel :calls} (dissoc s :reason)))
        (is (= (dec (count cbm/ingested-type-names)) (count (:rows out))))))

    (testing "a non-ceiling error terminates the read rather than bisecting it"
      (let [n   (atom 0)
            out (fetch (fn [_] (swap! n inc) dead))]
        (is (= 1 @n) "a genuine failure must not be halved")
        (is (= 1 (count (:skipped out))))
        (is (nil? (:rel (first (:skipped out))))
            "a multi-type read names no single rel")))

    (testing "every fetched label is asked for as a node query too"
      (is (= (vec cbm/fetched-labels) (mapv :label cbm/node-queries))))
    (testing "alias labels are fetched but never promoted to forms"
      (is (some #{"File"} cbm/fetched-labels))
      (is (not (contains? (:label->kind cbm/row-spec) "File"))))))

(deftest a-slow-phase-is-attributed-to-the-phase-not-to-the-total
  ;; A single opaque number names no layer and so justifies no fix. The gate is
  ;; that the phase which was slow is the phase that reads slow.
  (let [slow (reify ports/IPolyglotAnalyzer
               (-provider-id [_] :stub)
               (-available? [_] true)
               (-row-spec [_] cbm/row-spec)
               (-ensure-index! [_ dir _] {:handle (str "stub:" dir) :indexed? true})
               (-nodes [_ _] (Thread/sleep 60) node-rows)
               (-edges [_ _] edge-rows))
        scan (pipeline/->scan (pipeline/analyze-project! slow "/repo" {}))
        t    (:timings scan)]
    (is (schema/valid-scan? scan))
    (testing "every port read is measured"
      (is (every? number? (map t [:index-ms :nodes-ms :edges-ms :analyze-ms]))))
    (testing "the slow phase is the one that was slow"
      (is (<= 55 (:nodes-ms t)))
      (is (< (:index-ms t) (:nodes-ms t)))
      (is (< (:edges-ms t) (:nodes-ms t))))
    (testing "the whole-pipeline number contains the reads it is made of"
      (is (<= (:nodes-ms t) (:analyze-ms t))))))

(deftest two-sibling-clones-never-share-an-engine-handle
  ;; The measured defect: a directory with no .hive-project.edn of its own
  ;; resolves to its ANCESTOR's project-id, so naming the engine project by
  ;; project-id gave clones-ref/kimi-code and clones-ref/ClojureWasm ONE
  ;; handle. The second scan overwrote the first's engine index, and every
  ;; later query for either resolved against whichever ran last.
  (let [kimi "/home/x/PP/hive/clones-ref/kimi-code"
        cljw "/home/x/PP/hive/clones-ref/ClojureWasm"]
    (testing "the handle is a function of the DIRECTORY the engine walked"
      (is (not= (cbm/engine-project-name kimi) (cbm/engine-project-name cljw))
          "one handle for two repositories is the whole defect"))
    (testing "and it stays readable — the basename survives"
      (is (str/starts-with? (cbm/engine-project-name kimi) "kimi-code-"))
      (is (str/starts-with? (cbm/engine-project-name cljw) "ClojureWasm-")))
    (testing "stable across calls, so a re-scan finds its own index"
      (is (= (cbm/engine-project-name kimi) (cbm/engine-project-name kimi))))
    (testing "two clones sharing a BASENAME are still distinct"
      (is (not= (cbm/engine-project-name "/a/proj") (cbm/engine-project-name "/b/proj"))))
    (testing "a trailing slash is the same directory, not a second index"
      (is (= (cbm/engine-project-name kimi) (cbm/engine-project-name (str kimi "/")))))
    (testing "no path separator reaches the engine as an identifier"
      (is (not (str/includes? (cbm/engine-project-name kimi) "/"))))
    (testing "a non-path answers nil rather than inventing a handle"
      (is (nil? (cbm/engine-project-name nil))))))

(deftest the-engine-name-is-derived-not-accepted-from-the-caller
  ;; A caller cannot reintroduce the collision by passing :name — the provider
  ;; derives it, so the wrong value has nowhere to enter.
  (let [seen (atom nil)
        a    (cbm/make-analyzer
              {:binary "fake"
               :args-file-fn (fn [_] "/tmp/unused.json")
               :exec-fn (fn [_ _]
                          (r/ok {:exit 0 :stderr ""
                                 :stdout "{\"project\":\"h\",\"status\":\"indexed\",\"nodes\":1}"}))
               :json-read (fn [s] (clojure.data.json/read-str s))})]
    (with-redefs [cbm/run-cli (fn [_ tool args] (reset! seen [tool args])
                                {"project" "h" "status" "indexed" "nodes" 1})]
      (ports/-ensure-index! a "/repos/alpha" {:name "an-ancestor-project-id"})
      (let [[tool args] @seen]
        (is (= "index_repository" tool))
        (is (= (cbm/engine-project-name "/repos/alpha") (:name args))
            "the caller's :name must not reach the engine")
        (is (not= "an-ancestor-project-id" (:name args)))))))

(deftest timing-decoration-is-idempotent
  (let [a (timing/->timed (stub))]
    (is (ports/analyzer? a) "the decorator must still satisfy the port")
    (is (identical? a (timing/->timed a))
        "re-wrapping would double-count every read below it")
    (is (= {} (timing/snapshot (stub)))
        "an undecorated analyzer reports no timings rather than throwing")))

(deftest a-blind-node-read-is-a-failure-not-an-empty-repository
  ;; The discriminator: zero rows and a full graph are the same value to
  ;; everything downstream. Only the engine's own node count tells them apart.
  (let [scan (fn [reported-nodes]
               (pipeline/->scan
                (pipeline/analyze-project!
                 (reify ports/IPolyglotAnalyzer
                   (-provider-id [_] :stub)
                   (-available? [_] true)
                   (-row-spec [_] cbm/row-spec)
                   (-ensure-index! [_ _ _] {:handle "h" :indexed? true
                                            :nodes reported-nodes})
                   (-nodes [_ _] [])
                   (-edges [_ _] {:rows [] :skipped []}))
                 "/tmp/anywhere" {})))]
    (testing "engine reports definitions but the read returns none -> degraded"
      (let [s (scan 85442)]
        (is (nil? (:provider s)))
        (is (seq (:warnings s)))
        (is (str/includes? (first (:warnings s)) "nodes-empty"))))
    (testing "a genuinely empty repository still scans clean"
      (let [s (scan 0)]
        (is (= :stub (:provider s)))
        (is (empty? (:warnings s)))))))

(deftest fileless-definitions-still-get-an-address
  ;; Routes and channels are the SERVICE SURFACE: the engine reports them with
  ;; an empty file_path because they belong to the system, not to a line. They
  ;; are also the endpoints of http-calls / handles / listens-on / emits, so
  ;; dropping them for want of a file drops those relations whole.
  (let [spec cbm/row-spec
        route {"label" "Route" "name" "/api" "qn" "__route__ANY__/api"
               "file" "" "line" "" "end_line" "" "exported" "true"
               "test" "false" "doc" ""}
        chan  {"label" "Channel" "name" "session.archived"
               "qn" "__channel__event_emitter__session.archived"
               "file" "" "line" "" "end_line" "" "exported" "true"
               "test" "false" "doc" ""}
        fn-no-file (assoc route "label" "Function" "name" "orphan" "qn" "x.orphan")]
    (testing "a fileless route and channel become forms under a reserved module"
      (let [r (promote/row->form spec "" route)
            c (promote/row->form spec "" chan)]
        (is (= "__route__//api" (:qn r)))
        (is (= :route (:kind r)))
        (is (= "__channel__/session.archived" (:qn c)))
        (is (= "__channel__" (promote/fileless-module :channel)))))
    (testing "but a fileless FUNCTION is still dropped — only the surface kinds qualify"
      (is (nil? (promote/row->form spec "" fn-no-file))))))

(deftest file-addresses-resolve-onto-the-module-they-describe
  ;; The provider hangs every file-level relation off a per-file node. Carto
  ;; keeps one form per file — the module — so the file address resolves ONTO
  ;; it rather than minting a second form. Joined on the PATH: the provider's
  ;; file address merely RESEMBLES its module address, and on a real repo the
  ;; resemblance broke for 202 of 4,680 files.
  (let [spec     cbm/row-spec
        mod-row  {"label" "Module" "name" "app/main.ts" "qn" "p.app.main"
                  "file" "app/main.ts" "line" "1" "end_line" "1"
                  "exported" "true" "test" "false" "doc" ""}
        file-row {"label" "File" "name" "main.ts" "qn" "p.app.main.__file__"
                  "file" "app/main.ts" "line" "1" "end_line" "1"
                  "exported" "true" "test" "false" "doc" ""}
        outlines (promote/rows->outlines spec "" promote/path->lang [mod-row])
        aliases  (promote/alias-qns spec "" [mod-row file-row] outlines)]
    (testing "the file address maps onto the module form's carto address"
      (is (= {"p.app.main.__file__" "app.main/app/main.ts"} aliases)))
    (testing "an address whose path has no module form is not invented"
      (is (empty? (promote/alias-qns
                   spec ""
                   [(assoc file-row "file" "app/absent.ts")]
                   outlines))))
    (testing "a spec with no alias labels resolves nothing extra"
      (is (empty? (promote/alias-qns (dissoc spec :alias-labels) ""
                                     [mod-row file-row] outlines))))))

(deftest run-cli-turns-failure-into-data
  (let [args-file (fn [_] "/tmp/unused.json")
        analyzer  (fn [exec] (cbm/make-analyzer {:binary "fake" :exec-fn exec
                                                 :args-file-fn args-file}))]
    (testing "non-zero exit"
      (let [a (analyzer (fn [_ _] (r/ok {:exit 1 :stdout "" :stderr "boom"})))]
        (is (= :cbm/nonzero-exit (:error (cbm/run-cli a "query_graph" {}))))))
    (testing "empty stdout"
      (let [a (analyzer (fn [_ _] (r/ok {:exit 0 :stdout "  " :stderr ""})))]
        (is (= :cbm/empty-output (:error (cbm/run-cli a "query_graph" {}))))))
    (testing "unparseable stdout"
      (let [a (analyzer (fn [_ _] (r/ok {:exit 0 :stdout "not json" :stderr ""})))]
        (is (= :cbm/unparseable (:error (cbm/run-cli a "query_graph" {}))))))
    (testing "a shell-level failure"
      (let [a (analyzer (fn [_ _] (r/err :shell/timeout {:cmd "fake"})))]
        (is (= :shell/failed (:error (cbm/run-cli a "query_graph" {}))))))))
