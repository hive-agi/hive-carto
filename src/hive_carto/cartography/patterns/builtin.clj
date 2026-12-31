;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.patterns.builtin
  "The shipped pattern library: house rules the ecosystem already states in
   prose, restated as queries the codebase can answer about itself.

   Every entry is DATA. A structural entry is s-expression templates run over
   source; a detector entry is a saved delegation to machinery that already
   exists. Nothing here reimplements an engine — adding a rule is adding a map.

   Requiring this namespace registers the library."
  (:require [hive-carto.cartography.patterns.core :as pcore]
            ;; loaded for its :structural / :detector run-kind methods — the
            ;; library is inert without an engine to answer it
            [hive-carto.cartography.patterns.kinds]))

;; =============================================================================
;; The library
;; =============================================================================

(def builtins
  "Named house rules. `:tags` carry the axiom / attractor each one enforces so a
   caller can ask for a family rather than remembering keys."
  [;; --- structural: shapes in source ------------------------------------
   {:key         :silent-catch
    :description (str "A `try` whose catch clause yields nil — the throwable is swallowed with "
                      "no log, no Result and no rethrow, so the failure becomes an absent value "
                      "somewhere far away. The try-catch-to-hive-dsl recipe rewrites these.")
    :kind        :structural
    :tags        ["error-handling" "hive-dsl"]
    :patterns    ['(try ?&body (catch ?class ?e nil))]}

   {:key         :host-require-in-addon
    :description (str "A `:require` naming hive-mcp. hive-mcp is the HOST, a runtime rather than "
                      "a dependency: what an addon needs from it is a PORT — implement the "
                      "hive-contracts / hive-addon protocol, or soft-resolve at runtime. A "
                      "load-time require is the violation, and ONE of them made hive-ingestor's "
                      "published artifact unloadable from a maven fetch, because hive-mcp is not "
                      "published to maven at all. an earlier design decision, which had no "
                      "enforcement until the matcher could express a prefix. "
                      "Anchored on `:require` deliberately — an unanchored prefix also matched "
                      "an error-message STRING that merely contains the text, and reported the "
                      "host's own internal requires as violations of itself.")
    :kind        :structural
    :tags        ["DIP" "addon-host-boundary" "hive-contracts" "INVIOLABLE"]
    :patterns    ['(:require ?&before [(?re "^hive-mcp[.$]" ?host) ?&opts] ?&after)
                  '(:require ?&before (?re "^hive-mcp[.$]" ?host) ?&after)]}

   {:key         :host-protocol-impl-in-addon
    :description (str "Implementing a hive-mcp protocol by naming it in reify, defrecord, "
                      "deftype, extend, extend-type or extend-protocol. The SIBLING of "
                      "host-require-in-addon, and it catches what that one structurally cannot. "
                      "These forms resolve the protocol symbol at COMPILE time to emit a class, "
                      "so the namespace will not load without the host, exactly like a load-time "
                      ":require. Guarding one behind a runtime resolve does not help: "
                      "`(when (try-resolve 'hive-mcp.addons.terminal/ITerminalAddon) "
                      "(reify hive-mcp.addons.terminal/ITerminalAddon ...))` still fails to "
                      "compile, and it fails as `Syntax error compiling reify*`, naming neither "
                      "hive-mcp nor the axiom. Measured 2026-09-02 in hive-claude.terminal and "
                      "hive-claude.headless.process-backend. A clean host-require-in-addon run "
                      "is therefore NOT evidence that an addon's published artifact is loadable. "
                      "The fix is a protocol that lives in a published contract leaf "
                      "(hive-contracts, hive-spi, hive-addon) both sides depend on, or a seam "
                      "that is not a protocol at all: a map of fns, a registered record, a "
                      "defsoft callback. an earlier design decision, memory "
                      "20260902113327-7875099f.")
    :kind        :structural
    :tags        ["DIP" "addon-host-boundary" "hive-contracts" "compile-time-coupling" "INVIOLABLE"]
    :patterns    ['(reify ?&before (?re "^hive-mcp[.$]" ?host) ?&after)
                  '(defrecord ?&before (?re "^hive-mcp[.$]" ?host) ?&after)
                  '(deftype ?&before (?re "^hive-mcp[.$]" ?host) ?&after)
                  '(extend-type ?&before (?re "^hive-mcp[.$]" ?host) ?&after)
                  '(extend-protocol ?&before (?re "^hive-mcp[.$]" ?host) ?&after)
                  '(extend ?&before (?re "^hive-mcp[.$]" ?host) ?&after)]}

   {:key         :addon-probe-gate
    :description (str "A conditional whose test asks whether a collaborator is up right now and "
                      "whose body registers a capability. The registration then depends on "
                      "start-up order: an addon that loads before its collaborator never "
                      "publishes the capability, and nothing retries. Fixed in hive-emacs "
                      "cd66873. The probe may sit anywhere in the test, including a let-bound "
                      "name such as `bridge-ready?`, and the registration anywhere in the body.")
    :kind        :structural
    :tags        ["addon" "registration" "readiness-probe" "start-order"]
    :patterns    ['((?re "^(when|if|when-let|if-let|when-some|if-some|when-not|if-not)$")
                    (?contains (?re "(?i)(available|healthy|reachable|connected|running|ready|alive|up|responsive|loaded|enabled|configured|online)\\?|ping|probe|health|ensure-loaded|liveness|can-connect|emacs-running" ?probe))
                    _&
                    (?contains ((?re "(?:^|/)(contribute!|contribute-commands|register!|register-tool|register-schema|register-many|register-port|set-port!|set-store!|register-provider|register-backend|register-source|register-strategy|add-tool|install!|attach!)$" ?registers) _&))
                    _&)]}

   {:key         :gated-registration
    :description (str "The addon gate audit (formerly hive-emacs dev addon-gate-audit), as a saved "
                      "pattern: a capability registration that only runs when a readiness probe "
                      "answers yes. Two shapes. DIRECT: the conditional's test names the probe, "
                      "as :addon-probe-gate also finds. ALIASED: a let-style binding vector holds "
                      "the probe and a conditional inside its body tests a bare symbol and "
                      "registers in a branch, which catches `(let [ok (connected? x)] (when ok "
                      "(register! ...)))` where the local name says nothing about readiness. The "
                      "matcher does not unify a capture bound twice, so the aliased shape does "
                      "not prove the tested symbol IS the probe binding; read the hit. The "
                      "registration may sit at any depth in a branch. Run it with "
                      "`carto patterns-run pattern-key gated-registration`.")
    :kind        :structural
    :tags        ["addon" "registration" "readiness-probe" "start-order" "audit"]
    :patterns    ['((?re "^(when|if|when-let|if-let|when-some|if-some|when-not|if-not)$")
                    (?contains (?re "(?i)(available|healthy|reachable|connected|running|ready|alive|up|responsive|loaded|enabled|configured|online)\\?|ping|probe|health|ensure-loaded|liveness|can-connect|emacs-running" ?probe))
                    _&
                    (?contains ((?re "(?:^|/)(contribute!|contribute-commands|register!|register-tool|register-schema|register-many|register-port|set-port!|set-store!|register-provider|register-backend|register-source|register-strategy|add-tool|install!|attach!)!?$" ?registers) _&))
                    _&)
                  '((?re "^(let|let\\*|when-let|if-let|when-some|if-some|binding|loop)$")
                    [_& (?contains (?re "(?i)(available|healthy|reachable|connected|running|ready|alive|up|responsive|loaded|enabled|configured|online)\\?|ping|probe|health|ensure-loaded|liveness|can-connect|emacs-running" ?probe)) _&]
                    _&
                    (?contains ((?re "^(when|if|when-not|if-not)$")
                                (?pred symbol? ?gate)
                                _&
                                (?contains ((?re "(?:^|/)(contribute!|contribute-commands|register!|register-tool|register-schema|register-many|register-port|set-port!|set-store!|register-provider|register-backend|register-source|register-strategy|add-tool|install!|attach!)!?$" ?registers) _&))
                                _&))
                    _&)]}

   {:key         :try-finally
    :description (str "`try`/`finally` cleanup. When the resource is Closeable this is what "
                      "`with-open` says declaratively, and the manual form leaks on any path "
                      "the finally does not cover.")
    :kind        :structural
    :tags        ["resource" "with-open"]
    :patterns    ['(try ?&body (finally ?&cleanup))]}

   {:key         :with-redefs
    :description (str "`with-redefs` standing in for an injected collaborator. Captures nothing "
                      "at all when the target is a macro — the expansion never consults the var — "
                      "and keeps mocking a namespace long after the code stopped calling it.")
    :kind        :structural
    :tags        ["testing" "DIP" "axiom:20260726172005-562432b9"]
    :patterns    ['(with-redefs ?bindings ?&body)]}

   {:key         :datahike-direct-require
    :description (str "A direct reference to datahike.api — the storage concretion the code is "
                      "supposed to reach through a hive-contracts port (kanban [STORE-DIP] "
                      "20260725154542-728d215b).")
    :kind        :structural
    :tags        ["DIP" "storage"]
    :patterns    ['datahike.api]}

   {:key         :timbre-direct-require
    :description (str "A direct reference to taoensso.timbre instead of hive-spi.log.ports — the "
                      "log concretion that keeps a namespace from loading on a non-JVM runtime "
                      "(kanban [CARTO-LOGPORT] 20260818213217-0a8d1fe1).")
    :kind        :structural
    :tags        ["DIP" "logging" "portability"]
    :patterns    ['taoensso.timbre]}

   {:key         :println-debug
    :description (str "A bare `println`. Debug output that survived into the tree, invisible to "
                      "the log port and unroutable by any consumer.")
    :kind        :structural
    :tags        ["logging"]
    :patterns    ['(println ?&args)]}

   ;; --- detector-backed: shapes in the graph ----------------------------
   {:key         :effectful-core
    :description (str "Functions carrying an effect set (:state :io :clock :network) reached by "
                      "BFS from impure roots — the impurity that should have been hoisted to a "
                      "boundary and injected back.")
    :kind        :detector
    :detector    "purity-taint"
    :tags        ["CPPB" "purity"]}

   {:key         :god-fn
    :description (str "Load-bearing functions by centrality — highest blast radius, the ones a "
                      "refactor has to treat as a public contract whether or not it is one.")
    :kind        :detector
    :detector    "keystone"
    :tags        ["coupling" "blast-radius"]}

   {:key         :protocol-impl-gap
    :description "Concrete types missing methods the protocols they implement declare."
    :kind        :detector
    :detector    "protocol-impl-gap"
    :tags        ["SOLID" "LSP"]}

   {:key         :closed-dispatch
    :description (str "A `defn` switching on (dispatch-key subject) through a keyword `case` "
                      "ladder — an open set closed into a closed construct, which the "
                      "multi-dispatch formula reopens as a defmulti.")
    :kind        :detector
    :detector    "case-ladder"
    :tags        ["OCP" "attractor:cardinality-decides-the-construct"]}

   {:key         :missing-default-method
    :description (str "A `defmulti` whose defmethod sites carry no :default — an unrecognised "
                      "dispatch value throws at runtime rather than degrading.")
    :kind        :detector
    :detector    "dyn-dispatch"
    :tags        ["OCP" "robustness"]}

   {:key         :api-bloat
    :description (str "Public defs whose every observed caller is inside their own namespace — "
                      "exported surface nobody outside asked for.")
    :kind        :detector
    :detector    "api-bloat"
    :tags        ["SOLID" "ISP"]}

   {:key         :dead-code
    :description "Defs unreachable from any entry point by BFS over the call graph."
    :kind        :detector
    :detector    "dead-code"
    :tags        ["cleanup"]}

   {:key         :rationale-in-code
    :description (str "Docstrings and comments carrying WHY — trade-offs, bug narrative, design "
                      "argument — that belongs in hive memory, KG-linked, with at most a pointer "
                      "left in the code.")
    :kind        :detector
    :detector    "rationale-in-code"
    :tags        ["axiom:20260709140336-25605fec" "memory"]}

   {:key         :elided-content-read
    :description (str "Parsing source out of :content on a semantic `carto-definition` row. That "
                      "row's :content is a COMPRESSED snippet — a body spanning more than one "
                      "line is replaced by an elision marker — so the parse sees no body and "
                      "reports nothing, which reads as a clean codebase. `carto-source` returns "
                      "verbatim text, and every row states which it handed you via :content-source. "
                      "The expected answer is ZERO. protocol-impl-gap was once excluded because "
                      "carto-source could not resolve a defprotocol; it now resolves, the detector "
                      "reads both halves through carto-source, and no path is excluded.")
    :kind        :structural
    :tags        ["carto" "attractor:single-source-lever"]
    :patterns    ['(-> (cq/carto-definition ?opts) ?&mid :content)
                  '(-> (carto-definition ?opts) ?&mid :content)
                  '(some-> (rescue ?fallback (cq/carto-definition ?opts)) ?&mid :content)]}])

;; =============================================================================
;; Registration
;; =============================================================================

(defn register-builtins!
  "Register every shipped pattern. Idempotent — re-registering replaces."
  []
  (mapv #(pcore/register! (:key %) %) builtins))

(register-builtins!)
