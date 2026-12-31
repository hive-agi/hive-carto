(ns hive-carto.cartography.ratchet-test
  "Every conscious RATCHET the release gate holds, and nothing else.

   A ratchet is a pinned number that must be bumped by hand when a command, a
   builtin pattern, or a shared param lands. It is bookkeeping, not behaviour,
   so it is kept out of the behavioural suite: every deftest here carries
   ^:ratchet, and `.gitea/workflows/release.yml` runs them as their own hard-red
   step (`clojure -M:test -i :ratchet`) and runs the suite with them excluded
   (`-e :ratchet`). A stale ratchet therefore fails the build by name instead
   of reading as one more tolerated failure under MAX_FAILING.

   Every failure message names the pin, the live value and the fix. Check all
   of them at once without running anything:

     clojure -M:dev -e \"(require 'release-gate) (release-gate/report!)\""
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.cartography.op-schemas :as ops]
            [hive-carto.cartography.patterns.builtin :as builtin]
            [hive-carto.cartography.tools :as tools]))

;; =============================================================================
;; Pins — the conscious numbers. Bump them here, with a line saying why.
;; =============================================================================

;; Ratchet bumped 2026-08-20: `scan-polyglot` became dispatchable when the
;; polyglot tier shipped, and its CommandSpec landed with the `auto` two-tier
;; work. The floor is the conscious acknowledgement, not a derived value.
;; 78 since `schema` joined the dispatcher (CARTO-SCHEMA-SEARCHABLE, read-time
;; half). Bumped deliberately: this number is what makes adding a command a
;; conscious act rather than a side effect.
;; 80 since `multi` (f1a661f, N commands in one call, isolated per op) and
;; `types` (6472554, what is TYPED here in any notation) joined it. Both landed
;; without this bump, which is what the floor is for: they also brought the
;; three shared-param collisions (:ops, :strategy from multi, :source from
;; types) that conflict-ceiling then refused, and settling those is what let
;; this number move.
;; 85 since the five fixture commands (fixture-open/-drift/-reset/-close/
;; -list, reproducible acme runs over hive-yggdrasil-storage) joined. They
;; add no wire property: their params ride the existing :directory and :scope.
;; 88 since worktree-enter/-list/-leave (IWorktreePort over a nested repo of a
;; multi-repo workspace) joined. Their params are new wire properties:
;; :workspace :repo :branch :base :worktrees-root :sync? :delete-branch?
;; :discard? :purge?.
;; 89 since carto_implementers (62f3175, incoming :implements edges: who
;; implements a protocol) joined. It adds no wire property: it rides the
;; shared :carto/qn-args (:qn :function :scope).
;; 94 since guard-status and guard-release (inspect and reclaim file-guard
;; lock stripes) joined. They add no wire property: :stripe and :force ride
;; the transport, :file is shared.
;; 95 since scaffold-test (hive-test skeleton for a source ns) joined. It adds
;; no wire property: :ns :qn :mode :scope :preview? are already shared.
;; 96 since ns-dag (f11a9a0, namespace dependency layers, cycles, fan-in and
;; fan-out) joined. It landed without this bump; settled 2026-11-02. It adds no
;; wire property (wire-property-floor holds).
;; 98 since find-replace (exact-text replace in one file of any language) and
;; coll-insert (add one element to a collection literal in a named form)
;; joined (PR #232). Both write through raw-splice. Their new wire properties
;; are :find :replace :expect :element :coll-path :index :name.
;; 99 since refactor-queue (the top hotspot rows planned through formula and
;; action_plan, plan-only) joined on 2026-11-20. Its new wire properties are
;; :deadline-ms :plannable.
;; 100 since mutants (structural mutant generator for mutation testing,
;; read-only) joined beside refactor-queue on 2026-11-20. Its new wire
;; property is :operators.
;; 102 since impact-tests (changed files -> test namespaces, read-only) joined
;; on 2026-12-16; it publishes no new wire property (files, paths, base, head,
;; depth, directory, scope all exist already).
(def ^:private command-floor 102)

(def ^:private wire-property-floor 147)

;; 25 since `multi` and `types` landed. Measured against unmodified origin/main
;; on 2026-09-04: the undescribed set is IDENTICAL there, so this ceiling was
;; already two short before any of it was touched. Raising it records debt that
;; exists rather than admitting new debt.
;;
;; The debt is narrower than 25 suggests. Most of these are the snake_case
;; spelling of a param whose kebab-case sibling IS canonically described
;; (:as-of / :as_of, :return-shape / :return_shape, :samples-by-qn /
;; :samples_by_qn, :skip-qns / :skip_qns, :allow-failures? / :allow_failures).
;; An alias does not inherit its sibling's canonical description, and making it
;; do so would settle roughly half of them at once. See [CARTO-ALIAS-DOCS].
;;
;; 4 since [CARTO-ALIAS-DOCS] landed: op-schemas/inherit-alias-descriptions
;; derives every snake_case alias's text from its described sibling, and the
;; speculate-branches / datalog params gained their own descriptions. The four
;; left (:all-files? :dry-run? :entry-limit :from) are the real debt.
(def ^:private undescribed-ceiling 4)

;; Zero, and it stays zero: a shared param two schemas describe differently
;; must be settled by op-schemas/shared-param-docs or named in
;; divergent-param-waivers, never left for the merge to pick a winner.
(def ^:private conflict-ceiling 0)

;; A conscious count, not a coincidence: bump it when you add a rule, so a
;; library that silently loses one is a failure rather than a quiet gap.
;; 16 since :host-require-in-addon (CARTO-PATTERN-REGEX), the first rule the
;; matcher could express, enforcing an earlier design decision.
;; 17 since :host-protocol-impl-in-addon (d5bce74), its sibling. A require is
;; only one way an addon couples to the host, and an inline protocol impl is
;; the way host-require-in-addon cannot see.
;; 18 since :addon-probe-gate, the first rule needing `(?contains ...)`.
;; 19 since :gated-registration, the addon gate audit moved out of hive-emacs.
(def ^:private builtin-count 19)

;; =============================================================================
;; Live values — what the pins are measured against
;; =============================================================================

(defn- live-handlers []
  (var-get (ns-resolve 'hive-carto.cartography.tools 'handlers)))

(defn- live-command-count
  "Handlers plus the two dispatch branches outside them, `help` and `describe`."
  []
  (+ 2 (count (live-handlers))))

(defn- live-wire-property-count []
  (count (get-in tools/tool-def [:inputSchema :properties])))

;; =============================================================================
;; Messages — pure, so their shape is itself testable
;; =============================================================================

(defn ratchet-message
  "The failure text of one ratchet: which pin, its pinned value, the live value,
   and the edit that settles it."
  [pin pinned live fix]
  (str pin " pinned " pinned ", live " live " -> " fix))

(defn- bump [pin]
  (str "bump " pin " in test/hive_carto/cartography/ratchet_test.clj"))

;; =============================================================================
;; Ratchets
;; =============================================================================

(deftest ^:ratchet ratchet-command-floor
  (let [live (live-command-count)]
    (is (= command-floor live)
        (ratchet-message "command-floor" command-floor live
                         (str (bump "command-floor")
                              " (adding or removing a command is a conscious act)")))))

(deftest ^:ratchet ratchet-wire-property-floor
  (let [live (live-wire-property-count)]
    (is (<= wire-property-floor live)
        (ratchet-message "wire-property-floor" wire-property-floor live
                         "a wire property was dropped; restore it, or lower the floor deliberately"))))

(deftest ^:ratchet ratchet-undescribed-ceiling
  (let [live (count (:undescribed (ops/input-properties*)))]
    (is (<= live undescribed-ceiling)
        (ratchet-message "undescribed-ceiling" undescribed-ceiling live
                         "describe the new param canonically in op-schemas; never raise the ceiling for new debt"))))

(defn- conflict-params
  "The colliding param names of a conflict report, so a red ratchet names them."
  [conflicts]
  (mapv :param conflicts))

(deftest ^:ratchet ratchet-conflict-ceiling
  (let [op-conflicts   (:conflicts (ops/input-properties*))
        wire-conflicts (:conflicts (tools/wire-input-properties*))
        op-live        (count op-conflicts)
        wire-live      (count wire-conflicts)]
    (is (<= op-live conflict-ceiling)
        (ratchet-message "conflict-ceiling (op-schemas)" conflict-ceiling op-live
                         (str "settle the param in op-schemas/shared-param-docs or name it in divergent-param-waivers "
                              (conflict-params op-conflicts))))
    (is (<= wire-live conflict-ceiling)
        (ratchet-message "conflict-ceiling (wire merge)" conflict-ceiling wire-live
                         (str "a detector param overrides a canonical op-schema fragment; settle it deliberately "
                              (conflict-params wire-conflicts))))))

(deftest ^:ratchet ratchet-builtin-count
  (let [live (count builtin/builtins)]
    (is (= builtin-count live)
        (ratchet-message "builtin-count" builtin-count live
                         (str (bump "builtin-count") " (adding or removing a builtin pattern)")))))

;; Not a ratchet: the message contract every ratchet above relies on.
(deftest ratchet-message-names-pin-live-and-fix
  (is (= "command-floor pinned 88, live 89 -> bump it"
         (ratchet-message "command-floor" 88 89 "bump it"))))
