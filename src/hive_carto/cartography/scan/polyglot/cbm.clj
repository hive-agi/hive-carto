;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.cbm
  "codebase-memory-mcp adapter — the sole concretion behind IPolyglotAnalyzer.

   Speaks the engine's one-shot surface: `<bin> cli <tool> --args-file <path>`,
   JSON on stdout, logs on stderr. Every effect is injected (`exec-fn`,
   `args-file-fn`, `json-read`) so the adapter is exercisable without the
   binary. `clojure.data.json` is soft-resolved, matching carto's convention
   for a lib it does not declare."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.scan.polyglot.ports :as ports]
            [malli.core :as m]
            [hive-carto.cartography.scan.polyglot.schema :as schema]))

(def provider-id :cbm)

(def default-binary "codebase-memory-mcp")

(def default-timeout-ms 600000)

(def synthetic-file-re
  "The engine addresses language builtins with an angle-bracketed pseudo-path
   (`<python-builtins>`). Those rows are not project code."
  #"^<.*>$")

(def row-spec
  "Provider shape as data. Node columns are the `AS` aliases of
   `node-projection`; edge columns are the BARE projections of
   `edge-projection` — this engine collapses a relationship query to one
   column when aliases are used.

   `:label->kind` is also the FETCH LIST: `fetched-labels` is derived from its
   keys plus `:alias-labels`, and BOTH reads are driven by it — one node query
   per label, and one relation query per label. A label named in neither is
   never asked for, which is what keeps Folder/Project/Branch from crossing
   the process boundary only to be discarded.

   `Module` earns its place despite carto deriving module addresses from
   paths: a module is what an `IMPORTS` edge POINTS AT, so leaving it
   unmapped drops the entire imports relation as unresolvable, not merely the
   module rows.

   `File` is an ALIAS label, not an ingested one. The engine models a source
   file as its own node and hangs every file-level relation off it — imports,
   defines, listens-on — so the address must resolve; but the file already
   has a `Module` form, so promoting it too would mint a second form for one
   file. It resolves ONTO that module instead, joined on the file path.

   `:edge`'s `:type` names the column the relation KIND arrives in. It exists
   because one query now carries many relation types.

   `:analysis` names the complexity columns. Every one is OPTIONAL in the same
   sense as `:signature`: a spec written without them omits the key, and
   `row->form` attaches only what the provider actually answered."
  {:node         {:label "label" :name "name" :qn "qn" :file "file"
                  :line "line" :end-line "end_line" :exported "exported"
                  :test "test" :doc "doc" :signature "signature"
                  :return-type "return_type" :parent "parent"}
   :analysis     {:complexity            "complexity"
                  :cognitive             "cognitive"
                  :loop-count            "loop_count"
                  :loop-depth            "loop_depth"
                  :transitive-loop-depth "transitive_loop_depth"
                  :linear-scan-in-loop   "linear_scan_in_loop"
                  :alloc-in-loop         "alloc_in_loop"
                  :param-count           "param_count"
                  :max-access-depth      "max_access_depth"}
   :analysis-flags {:recursive           "recursive"
                    :recursion-in-loop   "recursion_in_loop"
                    :unguarded-recursion "unguarded_recursion"}
   :edge         {:from "a.qualified_name" :to "b.qualified_name"
                  :type "type(c)"
                  :line "c.line" :confidence "c.confidence"}
   :label->kind  {"Function"  :function
                  "Method"    :method
                  "Class"     :class
                  "Interface" :interface
                  "Struct"    :type
                  "Enum"      :type
                  "Type"      :type
                  "Variable"  :variable
                  "Constant"  :constant
                  "Module"    :module
                  "Macro"     :macro
                  "Channel"   :channel
                  "Route"     :route
                  "Section"   :section}
   :alias-labels ["File"]
   :default-kind nil})

(def node-projection
  "The `AS` aliases every node query returns, matching `row-spec`'s `:node`.

   One projection for every label. A property a label does not carry comes
   back as an empty string rather than an error, so the callable-only fields
   (`signature`, `return_type`, `parent_class`) cost nothing on a Variable row
   and `row->form` drops them as blank.

   The second group is the engine's own COMPLEXITY analysis, which it computes
   during indexing and which carto asked for nothing of until now. They ride
   the existing per-label node query, so they cost no extra process crossing.

   `complexity` is the cyclomatic number. The engine documents it as
   \"cyclomatic (complexity)\" and there is NO `cyclomatic` property: asking for
   one returns an empty column on every row, silently, forever. Measured
   before this projection was written."
  (str "n.name AS name, n.qualified_name AS qn, n.file_path AS file, "
       "n.start_line AS line, n.end_line AS end_line, "
       "n.is_exported AS exported, n.is_test AS test, n.docstring AS doc, "
       "n.signature AS signature, n.return_type AS return_type, "
       "n.parent_class AS parent, "
       "n.complexity AS complexity, n.cognitive AS cognitive, "
       "n.loop_count AS loop_count, n.loop_depth AS loop_depth, "
       "n.transitive_loop_depth AS transitive_loop_depth, "
       "n.recursive AS recursive, "
       "n.linear_scan_in_loop AS linear_scan_in_loop, "
       "n.alloc_in_loop AS alloc_in_loop, "
       "n.recursion_in_loop AS recursion_in_loop, "
       "n.unguarded_recursion AS unguarded_recursion, "
       "n.param_count AS param_count, "
       "n.max_access_depth AS max_access_depth"))

(def fetched-labels
  "Every provider label carto asks the engine for: the ingested ones from
   `:label->kind` plus the `:alias-labels` read for address resolution.

   One definition, three readers — the node queries, the partitioned-edge
   retry, and any future per-label work. Sorted, so a scan enumerates the
   engine in a deterministic order."
  (vec (sort (distinct (concat (keys (:label->kind row-spec))
                               (:alias-labels row-spec))))))

(def node-queries
  "One node query PER FETCHED LABEL.

   Not one `MATCH (n)` over the whole graph, for three reasons measured on a
   3.8k-file TypeScript repo:

     ceiling   the engine REFUSES a result over 100k rows. `MATCH (n)` scales
               with the whole graph (85k there, and that is not a large repo);
               per label the biggest bucket was 30k, so the query that fails
               is the graph, not the label.
     waste     Folder/Project/Branch rows are never asked for at all.
     provenance the label is known from the query, so it is STAMPED on the row
               rather than parsed back out of a `labels(n)` list literal."
  (mapv (fn [label]
          {:label label
           :query (str "MATCH (n:" label ") RETURN " node-projection)})
        fetched-labels))

(def ingested-edge-types
  "Engine relationship type -> normalized `:rel`. The relations carto ingests.

   Ordered cheapest-signal-last: `:usage` is the engine's widest and least
   precise relation and the one most likely to hit the row ceiling, so a
   partial scan still carries every resolved relation before it."
  [["CALLS"          :calls]
   ["IMPORTS"        :imports]
   ["DEFINES"        :defines]
   ["DEFINES_METHOD" :defines-method]
   ["INHERITS"       :inherits]
   ["WRITES"         :writes]
   ["RAISES"         :raises]
   ["THROWS"         :throws]
   ["HTTP_CALLS"     :http-calls]
   ["LISTENS_ON"     :listens-on]
   ["EMITS"          :emits]
   ["HANDLES"        :handles]
   ["TESTS"          :tests]
   ["CONFIGURES"     :configures]
   ["DATA_FLOWS"     :data-flows]
   ;; IMPLEMENTS (base is an Interface) and INHERITS (base is a Class/Type/Enum)
   ;; are distinct engine kinds and stay distinct as `:rel`.
   ["IMPLEMENTS"     :implements]
   ["OVERRIDE"       :override]
   ["DECORATES"      :decorates]
   ["CALL_REFERENCE" :call-reference]
   ["USAGE"          :usage]])

(def ingested-type-names
  "Just the engine's own names from `ingested-edge-types`, in the same order.
   The type list a relation query asks for; bisected in place when the engine
   refuses the whole of it."
  (mapv first ingested-edge-types))

(def rel-by-type
  "Engine relationship type -> normalized `:rel` — the READ direction of
   `ingested-edge-types`.

   One definition, two directions: the vector orders what is asked for, this
   map turns what came back into a rel. Deriving the second from the first is
   what keeps a relation from being fetched under a name nothing can decode."
  (into {} ingested-edge-types))

(def skipped-edge-types
  "Engine relationships carto deliberately does NOT ingest, each with its
   reason. Stated as data rather than omitted, so the gap between what the
   engine holds and what carto stores is READABLE instead of inferred from
   the absence of a query."
  {"SIMILAR_TO"           "token-similarity analytics, not a relation between definitions"
   "SEMANTICALLY_RELATED" "embedding neighbourhood, not a relation between definitions"
   "FILE_CHANGES_WITH"    "git co-change history, not a relation between definitions"
   "CONTAINS_FILE"        "file-tier containment; carto derives modules from paths"
   "CONTAINS_FOLDER"      "folder-tier containment; carto derives modules from paths"
   "TESTS_FILE"           "file-tier; the definition-level TESTS edge is ingested"
   "HAS_BRANCH"           "repository metadata, not a relation between definitions"
   ;; From the engine's canonical vocabulary (`canonical-edge-types`); absent
   ;; from the ClojureWasm fixture.
   "ASYNC_CALLS"          "cross-service async call, service-tier; resolved per-repo, not per-definition"
   "CONTAINS_PACKAGE"     "package-tier containment; carto derives modules from paths"
   "MEMBER_OF"            "container membership; the CONTAINS/DEFINES pair already carries it"
   "USES_TYPE"            "type-reference annotation, not a call or a dependency direction"})

(def skipped-labels
  "Node labels the engine emits that carto deliberately does NOT fetch, each
   with its reason — the node-label twin of `skipped-edge-types`. `Folder`,
   `Project` and `Branch` are never queried (see `node-queries`); the others
   are emitted and dropped."
  {"Folder"    "directory-tier node; carto derives modules from file paths"
   "Project"   "repository root; not a definition and not a relation endpoint"
   "Branch"    "git worktree metadata, not source structure"
   "Field"     "struct/class member; its parent Class or Struct form carries the address"
   "Decorator" "synthetic stand-in for an external annotation; the DECORATES edge to it is ingested"
   ;; From `canonical-node-labels`; absent from the ClojureWasm fixture.
   "Package"   "package-tier container; its Module and File children carry the address a caller resolves to"
   "Resource"  "non-code asset (i18n/route resource); not a definition and not a relation endpoint"})

(def canonical-vocabulary-version
  "The engine version the canonical lists below were read from."
  "0.10.8")

(def canonical-node-labels
  "Every node label the engine DECLARES, verbatim from README `Graph Data Model`
   at v0.10.8: Project, Package, Folder, File, Module, Class, Function, Method,
   Interface, Enum, Type, Route, Resource. A vector in README order."
  ["Project" "Package" "Folder" "File" "Module" "Class" "Function"
   "Method" "Interface" "Enum" "Type" "Route" "Resource"])

(def canonical-edge-types
  "Every relationship the engine DECLARES, verbatim from README `Graph Data
   Model` at v0.10.8, in README order."
  ["CONTAINS_PACKAGE" "CONTAINS_FOLDER" "CONTAINS_FILE" "DEFINES"
   "DEFINES_METHOD" "IMPORTS" "CALLS" "CALL_REFERENCE" "HTTP_CALLS"
   "ASYNC_CALLS" "IMPLEMENTS" "HANDLES" "USAGE" "CONFIGURES" "WRITES"
   "MEMBER_OF" "TESTS" "USES_TYPE" "FILE_CHANGES_WITH"])

(def alias-label-reasons
  "Labels resolved ONTO another form rather than promoted — the third class a
   recorded label can fall into. `File` is the only member: the engine models a
   source file as its own node and carto resolves it onto that file's `Module`
   form (see `promote/alias-qns`), so promoting it too would mint a second form
   for one file."
  {"File" "resolves onto the Module form for the same file path"})

(defn label-classification
  "Provider node label -> :fetched | :alias | :skipped, or nil when
   UNCLASSIFIED (a gap). Pure. :fetched is read off `row-spec`'s
   `:label->kind`."
  [label]
  (cond
    (contains? (:label->kind row-spec) label)               :fetched
    (contains? (set (:alias-labels row-spec)) label)        :alias
    (contains? skipped-labels label)                        :skipped))

(defn unclassified-labels
  "The labels in `labels` that no class claims. Empty means every label the
   engine reported is accounted for. Pure."
  [labels]
  (into (sorted-set) (remove label-classification) labels))

(defn unclassified-edge-types
  "The engine relationship types in `types` that are neither ingested nor a
   documented refusal — `fetch-edges`'s blind spot as a value. Pure."
  [types]
  (into (sorted-set)
        (remove #(or (contains? rel-by-type %) (contains? skipped-edge-types %)))
        types))

(def edge-projection
  "The BARE projections every relation query returns, matching `row-spec`'s
   `:edge`. The engine answers a property a relationship does not carry with
   an empty string, so `c.line`/`c.confidence` are safe to ask of a relation
   that has neither — one projection keeps the column names valid for all.

   `type(c)` is what lets ONE query carry MANY relation types: the kind comes
   back as a column instead of being implied by the query, so the adapter
   reads the rel off the row rather than stamping it from the query it sent."
  "a.qualified_name, b.qualified_name, type(c), c.line, c.confidence")

(defn edge-query
  "Every relation in `types` LEAVING a source labelled `label`. Pure.

   Two things make this one query instead of many, and both were measured on a
   3.8k-file TypeScript repo (85,442 nodes / 357,413 edges):

     anchor  an UNANCHORED `MATCH (a)-[c:REL]->(b)` costs ~1.8 s whatever it
             returns — the relation with SEVEN rows cost as much as the one
             with 79,243, because the engine walks the whole edge set. Anchored
             on a source label it answers from the label index in 0.01-0.74 s.
     union   `type(c)` returns the kind as a column, so N relation types cost
             ONE traversal rather than N.

   Together: 33.8 s over 31 queries became 9.3 s over 23, same 344,613 rows."
  [label types]
  (str "MATCH (a:" label ")-[c:" (str/join "|" types) "]->(b) RETURN "
       edge-projection))

(defn engine-project-name
  "Absolute project dir -> the name the ENGINE indexes it under. Pure.

   The engine handle must identify the REPOSITORY the engine walked, which is
   not the same thing as carto's scope identity and must not be spelled with
   the same value. A directory with no `.hive-project.edn` of its own resolves
   to its ANCESTOR's project-id, so naming the engine project by project-id
   gives two sibling clones ONE handle — the second scan overwrites the
   first's engine index, and every later query for either resolves against
   whichever ran last.

   `<basename>-<8 hex of sha256(abs path)>`: readable enough to recognise in
   engine output, unique per absolute path so two clones sharing a basename
   stay distinct, stable across runs and machines, and free of path separators
   so the engine can treat it as a plain identifier."
  [project-dir]
  (when (string? project-dir)
    (let [trimmed (str/replace project-dir #"/+$" "")
          base    (or (last (str/split trimmed #"/")) "repo")
          base    (if (str/blank? base) "repo" base)]
      (str base "-" (subs (digest/sha256 trimmed) 0 8)))))

(defn row-ceiling?
  "True when an engine error is its row-count refusal rather than a genuine
   failure. Pure.

   Text-matched because the engine returns one exit code for every refusal;
   the message is the only thing that distinguishes `too big, ask again
   narrower` from `the index is gone`. Wrong in the safe direction: an
   unrecognised failure is recorded as a failure instead of triggering a retry
   that would fail fifteen more times."
  [err]
  (boolean (some-> err :message str str/lower-case (str/includes? "exceeded"))))

(defn stamp-rel
  "Edge row -> the same row carrying its normalized `:rel`, or nil when the
   engine named a relationship type carto does not ingest. Pure.

   The rel is READ off the row's `type(c)` column rather than stamped from the
   query that was sent, which is the whole reason one query can carry many
   relation types. An unknown type answers nil rather than a row with no rel,
   so a relation carto has no vocabulary for cannot reach the promoters."
  [row]
  (when-let [rel (get rel-by-type
                      (some-> (get row (:type (:edge row-spec))) str str/trim))]
    (assoc row :rel rel)))

(defn fetch-edges
  "Read every relation in `types` leaving `label` into `acc`, bisecting the
   type set when the engine refuses the result as too large. Effects only
   through `run-query` (a query string -> rows | error map).

   BISECTION rather than a fixed partition table: the row ceiling is a
   function of the REPOSITORY, so which read is too big is not knowable when
   the query list is written. Halving converges in at most log2(N) refusals
   per label and has no table of expected sizes to go stale.

   A SINGLE type that still exceeds the ceiling is the terminal case: the
   source label is already the finest anchor this adapter has, so the read is
   RECORDED in `:skipped` rather than retried. A non-ceiling error terminates
   the same way — bisecting a genuine failure would only fail twice as often.

   Every type in the query is one carto ingests, so a returned row whose kind
   `stamp-rel` cannot read is a READ failure, not a relation carto chose to
   skip. Those rows are recorded in `:skipped` too: dropping them quietly is
   how a whole call graph once read as zero edges on a healthy scan."
  [run-query label types acc]
  (let [rows (run-query (edge-query label types))]
    (cond
      (not (ports/error? rows))
      (let [stamped    (into [] (keep stamp-rel) rows)
            unreadable (- (count rows) (count stamped))
            ;; The distinct kinds of the rows `stamp-rel` could not read.
            rejected   (into (sorted-set)
                             (keep (fn [r]
                                     (let [t (some-> (get r (:type (:edge row-spec))) str str/trim)]
                                       (when (and (seq t) (not (contains? rel-by-type t))) t))))
                             rows)]
        (cond-> (update acc :rows into stamped)
          (pos? unreadable)
          (update :skipped conj
                  (cond-> {:type   (str/join "|" types)
                           :label  label
                           :reason (str unreadable " of " (count rows)
                                        " rows carried no readable relation type"
                                        (when (seq rejected)
                                          (str " — unreadable: " (str/join ", " rejected))))}
                    (seq rejected) (assoc :unreadable-types (vec rejected))))))

      (and (row-ceiling? rows) (< 1 (count types)))
      (let [half (quot (count types) 2)]
        (->> acc
             (fetch-edges run-query label (subvec types 0 half))
             (fetch-edges run-query label (subvec types half))))

      :else
      (update acc :skipped conj
              (cond-> {:type   (str/join "|" types)
                       :label  label
                       :reason (str (:error rows) ": " (:message rows))}
                (= 1 (count types))
                (assoc :rel (get rel-by-type (first types))))))))

(defn parse-label
  "`\"[\\\"Function\\\"]\"` -> `\"Function\"`. Pure."
  [v]
  (some-> v str (str/replace #"[\[\]\"]" "") str/trim (str/split #",") first))

(defn synthetic-path?
  "True for an engine pseudo-path such as `<python-builtins>`. Pure."
  [p]
  (boolean (and p (re-matches synthetic-file-re (str p)))))

(defn columns+rows->maps
  "`{:columns [c] :rows [[v]]}` -> `[{c v}]`. Pure."
  [{:keys [columns rows]}]
  (let [cols (vec columns)]
    (mapv (fn [row] (zipmap cols row)) rows)))

(def ^:private table-cell-re
  "One rendered cell: a double-quoted run (backslash escapes allowed), or a
   bare run of non-space. The engine quotes exactly those values a bare token
   could not carry, so splitting on whitespace alone tears signatures apart."
  #"\"((?:[^\"\\]|\\.)*)\"|(\S+)")

(defn split-table-row
  "One rendered row -> its column values. A bare `-` is the engine's null and
   answers nil; a quoted run keeps its spaces; anything else is literal. Pure."
  [line]
  (mapv (fn [[_ quoted bare]]
          (cond quoted (str/replace quoted #"\\(.)" "$1")
                (= bare "-") nil
                :else bare))
        (re-seq table-cell-re (str line))))

(defn parse-table
  "The engine's RENDERED answer -> `{\"columns\" [...] \"rows\" [[...]]}`, or
   nil when `s` is not one. Pure.

   codebase-memory-mcp 0.10.8 answers `query_graph` with a text table instead
   of the columnar JSON this adapter was written against:

     rows: 2  (cols: name signature file)
       writeJSON \"(w http.ResponseWriter, status int)\" pay/bank.go
       init () pay/init.go
     total: 2

   There is no flag that restores JSON, and the stdio server returns the same
   text, so this is the tool's output rather than a CLI presentation choice.
   Read as a FALLBACK, never as the primary path: an engine that answers JSON
   again is parsed as JSON and never reaches here.

   The header is required at the START of the body. Finding it anywhere would
   let a JSON payload that merely CONTAINS the word rows be read as a table,
   which is the failure this is meant to end rather than relocate.

   The column list runs to the LAST `)` on the header line, not the first: a
   projection such as `type(c)` carries its own parentheses, and stopping at
   the first one truncated the edge columns to `type(c`, after which every
   edge row lost its relation kind and was dropped."
  [s]
  (let [body (str/triml (str s))]
    (when-let [[_ cols] (re-find #"\Arows:\s+\d+\s+\(cols:[ \t]*([^\n]*)\)[ \t]*(?:\r?\n|\z)" body)]
      (let [columns (if (str/blank? cols) [] (str/split (str/trim cols) #"\s+"))
            rows    (->> (str/split-lines body)
                         (drop 1)
                         (take-while #(not (str/starts-with? (str/trim %) "total:")))
                         (remove str/blank?)
                         (mapv split-table-row))]
        {"columns" (vec columns) "rows" rows}))))

(defn unwrap-payload
  "Normalize the engine's answer shapes to the inner payload. Pure apart from
   the injected `read` (a JSON string -> value fn).

   A small result arrives bare:

     {\"columns\" [...] \"rows\" [...] \"total\" n}

   a large one arrives inside the MCP content envelope, the payload re-encoded
   as a JSON STRING:

     {\"content\" [{\"type\" \"text\" \"text\" \"{\\\"columns\\\":...}\"}] \"isError\" false}

   Same tool, same call - the shape is a function of PAYLOAD SIZE, so it is
   normalized here for EVERY tool rather than at one call site. Reading
   `\"columns\"` off the envelope yields nil, which `columns+rows->maps` turns
   into ZERO ROWS: the engine answers with a full graph and the scan reports
   an empty repository. Measured on a 3.8k-file TypeScript repo, where a
   16.6 MB / 85,442-row node answer read as 0 forms, 0 entries and every edge
   dropped for unresolvable endpoints, with no warning anywhere.

   Since 0.10.8 the envelope may carry a RENDERED TABLE rather than JSON, so
   `parse-table` is tried before the envelope is declared payloadless. See its
   docstring for why that is a fallback and not the primary path.

   An `isError` envelope becomes an error map rather than an empty table, for
   the same reason: a refusal must not be indistinguishable from a repository
   with nothing in it."
  [read parsed]
  (cond
    (not (map? parsed)) parsed

    (true? (get parsed "isError"))
    {:error   :cbm/tool-error
     :message (or (get-in parsed ["content" 0 "text"]) (pr-str parsed))}

    ;; Bare payload: any answer that is not the envelope passes through, so
    ;; non-columnar tools (index_repository) are untouched.
    (nil? (get-in parsed ["content" 0 "text"])) parsed

    :else
    (let [txt   (get-in parsed ["content" 0 "text"])
          inner (try (read txt) (catch Throwable _ nil))]
      (cond
        (map? inner) inner
        (parse-table txt) (parse-table txt)
        :else
        {:error   :cbm/unparseable-envelope
         :message (str "content envelope carried no JSON payload: "
                       (subs (str txt) 0 (min 200 (count (str txt)))))}))))

(defn- json-reader
  "Soft-resolve clojure.data.json/read-str; carto does not declare it."
  []
  (or (try (requiring-resolve 'clojure.data.json/read-str) (catch Throwable _ nil))
      (throw (ex-info "clojure.data.json unavailable — required by the cbm adapter"
                      {:ns 'hive-carto.cartography.scan.polyglot.cbm}))))

(defn- json-writer
  []
  (or (try (requiring-resolve 'clojure.data.json/write-str) (catch Throwable _ nil))
      (throw (ex-info "clojure.data.json unavailable — required by the cbm adapter"
                      {:ns 'hive-carto.cartography.scan.polyglot.cbm}))))

(defn default-args-file!
  "Write `args` as JSON to a temp file; return its path. Effectful."
  [args]
  (let [f (java.io.File/createTempFile "carto-polyglot-" ".json")]
    (.deleteOnExit f)
    (spit f ((json-writer) args))
    (.getAbsolutePath f)))

(defn default-exec!
  "Run a command vector through hive-system's IShell. Returns a Result."
  [cmd opts]
  (let [exec (requiring-resolve 'hive-system.shell.core/exec!)]
    (exec cmd opts)))

(defn- unwrap-exec
  "Result-or-map from an exec-fn -> {:exit :stdout :stderr} | {:error ...}."
  [res]
  (cond
    (and (map? res) (r/ok? res))  (:ok res)
    (and (map? res) (r/err? res)) {:error :shell/failed :message (pr-str res)}
    (map? res)                    res
    :else {:error :shell/unexpected :message (pr-str res)}))

(defn run-cli
  "Invoke one engine tool. -> parsed JSON map | {:error kw :message str}.

   Every answer goes through `unwrap-payload`, so a caller never has to know
   which of the engine's two response shapes it got.

   JSON is tried FIRST and the rendered table only when the body is not JSON,
   so the day the engine answers columnar JSON again this path costs nothing
   and changes nothing."
  [{:keys [binary exec-fn args-file-fn json-read timeout-ms]} tool args]
  (let [path (args-file-fn args)
        out  (unwrap-exec (exec-fn [(or binary default-binary) "cli" tool
                                    "--args-file" path]
                                   {:timeout-ms (or timeout-ms default-timeout-ms)}))]
    (cond
      (:error out) out

      (not (zero? (or (:exit out) 1)))
      {:error :cbm/nonzero-exit
       :message (str "exit " (:exit out) ": " (some-> (:stderr out) str/trim))}

      :else
      (let [body (str/trim (str (:stdout out)))]
        (if (str/blank? body)
          {:error :cbm/empty-output :message (str "no stdout from " tool)}
          (let [read   (json-read)
                parsed (try (read body) (catch Throwable _ ::not-json))]
            (if (= ::not-json parsed)
              (or (parse-table body)
                  {:error   :cbm/unparseable
                   :message (str "neither JSON nor a rendered table from " tool ": "
                                 (subs body 0 (min 200 (count body))))})
              (unwrap-payload read parsed))))))))

(defn- query-rows
  "Run a Cypher query for `handle` through `call` (a `tool args` -> payload |
   error fn: `run-cli` partially applied, or an open session's). ->
   [{col val}] | {:error ...}."
  [call handle query]
  (let [res (call "query_graph" {:project handle :query query})]
    (if (ports/error? res)
      res
      (columns+rows->maps {:columns (get res "columns")
                           :rows    (get res "rows")}))))

(defn index-repository
  "Make the engine's index for `project-dir` current through `call`. ->
   {:handle :indexed? :nodes :edges} | {:error ...}.

   The engine name is DERIVED from project-dir, never taken from the caller.
   It identifies the repository the engine walked; carto's scope identity is
   a different question with a different answer, and a caller that passed the
   latter here gave two sibling clones one handle.

   Transport-free: the CLI adapter and the session adapter both land here, so
   what is asked of the engine is stated once."
  [call project-dir opts]
  (let [res (call "index_repository"
                  (cond-> {:repo_path project-dir
                           :mode      (or (:mode opts) "fast")}
                    (engine-project-name project-dir)
                    (assoc :name (engine-project-name project-dir))))]
    (if (ports/error? res)
      res
      {:handle   (get res "project")
       :indexed? (= "indexed" (get res "status"))
       :nodes    (get res "nodes")
       :edges    (get res "edges")})))

(defn read-nodes
  "Definition rows for `handle` through `call`: one query per label. A label
   the engine does not know answers with an empty table, not an error, so a
   language tier the repo happens not to use costs one cheap query. A label
   that ERRORS ends the read: unlike a relation, a missing definition bucket
   silently unresolves every edge that touches it, so a partial node set must
   not read as a complete one."
  [call handle]
  (reduce
   (fn [acc {:keys [label query]}]
     (let [rows (query-rows call handle query)]
       (if (ports/error? rows)
         (reduced (assoc rows :label label))
         (into acc
               (comp (remove #(synthetic-path? (get % "file")))
                     (map #(assoc % "label" label)))
               rows))))
   []
   node-queries))

(defn read-edges
  "Relation rows for `handle` through `call`: one query per SOURCE LABEL,
   carrying every ingested relation at once and reading the kind back off
   `type(c)`. The label anchor is what makes the read cheap and what bounds
   its size; the type set is bisected when even that is refused. Whatever is
   still refused is RECORDED rather than fatal, because relations are
   independent and aborting the leg would surrender every other relation to
   one read's size."
  [call handle]
  (let [run (fn [query] (query-rows call handle query))]
    (reduce (fn [acc label] (fetch-edges run label ingested-type-names acc))
            {:rows [] :skipped []}
            fetched-labels)))

(defn binary-available?
  "True when `<binary> --version` runs and exits 0 through `exec-fn`. Effects
   only through `exec-fn`; shared by every transport that drives this engine,
   because whether the binary exists is not a transport question."
  [exec-fn binary]
  (let [out (unwrap-exec (exec-fn [(or binary default-binary) "--version"]
                                  {:timeout-ms 15000}))]
    (boolean (and (not (:error out)) (zero? (or (:exit out) 1))))))

(defn spec-for
  "The engine's `row-spec`, carrying the refusal set when `exclude-exts` is
   non-empty. Pure.

   The refusal set rides on the SPEC, so the promoter that reads the spec is
   the one that refuses. The engine itself is never asked to skip a
   language: it indexes what it indexes, and carto keeps what is its own."
  [exclude-exts]
  (cond-> row-spec
    (seq exclude-exts) (assoc :exclude-exts (set exclude-exts))))

(defrecord CbmAnalyzer [binary exec-fn args-file-fn json-read timeout-ms exclude-exts]
  ports/IPolyglotAnalyzer
  (-provider-id [_] provider-id)

  (-available? [_this]
    (binary-available? exec-fn binary))

  (-row-spec [_]
    (spec-for exclude-exts))

  ;; The engine name is DERIVED from project-dir, never taken from the caller.
  ;; It identifies the repository the engine walked; carto's scope identity is
  ;; a different question with a different answer, and a caller that passed the
  ;; latter here gave two sibling clones one handle.
  (-ensure-index! [this project-dir opts]
    (index-repository (partial run-cli this) project-dir opts))

  ;; One query per label. A label the engine does not know answers with an
  ;; empty table, not an error, so a language tier the repo happens not to use
  ;; costs one cheap query. A label that ERRORS ends the read: unlike a
  ;; relation, a missing definition bucket silently unresolves every edge that
  ;; touches it, so a partial node set must not read as a complete one.
  (-nodes [this handle]
    (read-nodes (partial run-cli this) handle))

  ;; One query per SOURCE LABEL, carrying every ingested relation at once and
  ;; reading the kind back off `type(c)`. The label anchor is what makes the
  ;; read cheap and what bounds its size; the type set is bisected when even
  ;; that is refused. Whatever is still refused is RECORDED rather than fatal,
  ;; because relations are independent and aborting the leg would surrender
  ;; every other relation to one read's size.
  (-edges [this handle]
    (read-edges (partial run-cli this) handle)))

(defn make-analyzer
  "Build a CbmAnalyzer. Every effect is overridable:
     :binary        engine executable (default \"codebase-memory-mcp\")
     :exec-fn       (fn [cmd opts] -> Result|map)
     :args-file-fn  (fn [args] -> path)
     :json-read     (fn [] -> (fn [str] -> parsed))
     :timeout-ms    per-invocation cap
     :exclude-exts  extensions a native language tier indexes, which this
                    engine's rows must not claim"
  ([] (make-analyzer {}))
  ([{:keys [binary exec-fn args-file-fn json-read timeout-ms exclude-exts]}]
   (->CbmAnalyzer (or binary default-binary)
                  (or exec-fn default-exec!)
                  (or args-file-fn default-args-file!)
                  (or json-read json-reader)
                  (or timeout-ms default-timeout-ms)
                  (when (seq exclude-exts) (set exclude-exts)))))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(def ColumnarResult
  "The engine's tabular JSON answer, before it is zipped into row maps."
  [:map
   ["columns" {:optional true} [:maybe [:sequential :any]]]
   ["rows"    {:optional true} [:maybe [:sequential [:sequential :any]]]]])

(def ExecResult
  "What an injected `exec-fn` is unwrapped to: a process outcome, or an error
   map naming why there was none."
  [:map
   [:exit    {:optional true} [:maybe :int]]
   [:stdout  {:optional true} [:maybe :string]]
   [:stderr  {:optional true} [:maybe :string]]
   [:error   {:optional true} [:maybe :keyword]]
   [:message {:optional true} [:maybe :string]]])

(m/=> parse-label [:=> [:cat :any] [:maybe :string]])

(m/=> synthetic-path? [:=> [:cat :any] :boolean])

(m/=> columns+rows->maps
      [:=> [:cat ColumnarResult] [:sequential [:map-of :any :any]]])

(m/=> split-table-row [:=> [:cat :any] [:vector [:maybe :string]]])

;; nil is the REFUSAL, and it is load-bearing: `run-cli` reads it as "this was
;; not a rendered table" and reports the body verbatim rather than promoting
;; an empty result, so a zero-row table and an unreadable one stay distinct.
(m/=> parse-table [:=> [:cat :any] [:maybe ColumnarResult]])

(m/=> unwrap-payload [:=> [:cat ifn? :any] :any])

(m/=> row-ceiling? [:=> [:cat [:maybe [:map-of :any :any]]] :boolean])

(m/=> edge-query [:=> [:cat :string [:sequential :string]] :string])

(m/=> stamp-rel [:=> [:cat [:map-of :any :any]] [:maybe [:map-of :any :any]]])

(m/=> label-classification [:=> [:cat :any] [:maybe :keyword]])

(m/=> unclassified-labels [:=> [:cat [:sequential :string]] [:set :string]])

(m/=> unclassified-edge-types [:=> [:cat [:sequential :string]] [:set :string]])

(m/=> fetch-edges
      [:=> [:cat ifn? :string [:vector :string] schema/EdgeFetch] schema/EdgeFetch])

(m/=> json-reader [:=> [:cat] ifn?])

(m/=> json-writer [:=> [:cat] ifn?])

(m/=> default-args-file! [:=> [:cat :any] :string])

(m/=> default-exec! [:=> [:cat [:sequential :string] :map] :any])

(m/=> unwrap-exec [:=> [:cat :any] ExecResult])

(m/=> run-cli [:=> [:cat :map :string :map] [:maybe [:map-of :any :any]]])

(m/=> query-rows [:=> [:cat :any :any :string] :any])

(m/=> make-analyzer
      [:function
       [:=> [:cat] [:fn ports/analyzer?]]
       [:=> [:cat :map] [:fn ports/analyzer?]]])
