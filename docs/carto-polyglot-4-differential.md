# [CARTO-POLYGLOT-4] Cross-validate the two backends on the same Clojure repo

Card: 20260820005117-28b2aeea · repo: `/home/alice/PP/hive/hive-carto` · head `419f4cb1`
Date measured: 2026-11-28 · Local only, no production writes.

## 0. Verdict up front

**The differential was run, and the two backends never both execute on a Clojure file.**
That is not a defect — it is a deliberate two-tier exclusion — but it means the card's
premise ("run both over the same repo and diff") cannot be satisfied as written, and the
consequences are sharper than a diff would have been.

What IS measurable, and was measured:
- both engines' **real** node/edge counts on one Clojure repository (ClojureWasm),
- the adapter's label/edge **mapping tables** against the engine's **live** emitted
  vocabulary,
- carto's own edge counts by relation, which settles the **`:depends-on[]` and
  `:implements[]`** half of the card by inspection.

Both backends were available. No count below is estimated.

## 1. What the two "backends" actually are

They are not two implementations of one comparison. They answer different questions through
different ports.

| | Native (Clojure tier) | Polyglot (cbm) |
|---|---|---|
| entry | `scan-project!` / `scan-files!` | `scan-polyglot!` |
| port | `lang.ports/ILangIndex` (`index-module` → IndexAnswer) | `scan.polyglot.ports/IPolyglotAnalyzer` |
| concretion | the dialect tiers | `CbmAnalyzer` (cbm.clj), `CbmSessionAnalyzer` (cbm_session.clj) |
| node kind vocabulary | real form-types (`defn`, `defrecord`, `defprotocol`, …) | cbm labels mapped by `row-spec :label->kind` |
| qn | `ns/form` from the ns form | `module/name`, module **minted from the file path** |
| edges | `:depends-on`, `:contains`, `:implements`, `:has-schema`, `:def-alias` | normalized `:rel` from 16 cbm types |
| source-type stamp | `clojure-tier` (9 members) | `:cbm-static` |

Reproduce the port surface:

```
cd /home/alice/PP/hive/hive-carto
clj -Sdeps '{:aliases {:tnrepl {:extra-paths ["test" "dev"] :jvm-opts ["--add-modules=jdk.incubator.vector" "-Xmx4g" "-Dhive.carto.test=true"] :extra-deps {nrepl/nrepl {:mvn/version "1.3.1"}} :main-opts ["-m" nrepl.cmdline "--port" "7999"]}}}' -M:tnrepl
```

## 2. The exclusion that made the differential impossible (DIV-1)

`scan/tier.cljc` defines `clojure-tier-exts` as `hive-shape.fs.source-exts/tracked-source-exts-bare`,
and `polyglot/promote.cljc/row->form` refuses any row whose file is Clojure-tier:

```clojure
(when (and (seq nm) (some? kind)
           (not (tier/clojure-tier-file? file))          ; <- the exclusion
           (not (excluded-file? exclude-exts file))
           (or (seq file) (contains? fileless-kinds kind))) ...)
```

Measured:

```
clojure-tier-file? "/p/x.clj"        => true
clojure-tier-exts                    => ["bb" "clj" "cljc" "cljd" "cljel"
                                         "cljr" "cljrs" "cljs" "cljw" "edn" "lpy"]
```

The reason is documented and correct: cbm speaks 158 languages and tree-sitter ships a
Clojure grammar, so it *will* index a `.cljs` file — deriving the namespace from the PATH
(`ui.src.hive_store_ui.subs`, unresolvable by any Clojure caller), flattening every
form-type to `function`, reading `^:private` as part of the name, and reporting those forms
public. Indexing both would file every form twice.

**So on a Clojure repository the two graphs are disjoint by construction.** A node-set diff
over Clojure files is not "0 divergences", it is "undefined" — there is no second graph.

Every artifact named in the card was checked for a prior comparison:
`hive-carto.cartography.divergence` is **index-vs-disk**, not backend-vs-backend, so it is
not this instrument. `dev/polyglot_scratch.clj` and `dev/cbm_bench.clj` are drivers, not
comparisons. No prior differential artifact exists.

## 3. Engine availability (both were present)

```
$ codebase-memory-mcp --version
codebase-memory-mcp 0.10.8      # at /home/alice/.local/bin/codebase-memory-mcp
```

`(cbm/binary-available? ...)` → true. Carto's polyglot protocol is satisfied:
`(cbm/make-analyzer {})` is a `CbmAnalyzer` and `(satisfies? IPolyglotAnalyzer a)` → true.

## 4. Node vocabulary: live engine vs adapter mapping (DIV-2)

Engine's own answer, `get_graph_schema` on `ClojureWasm-c59c4a19`:

```
Function=6746  Variable=5140  File=882   Module=689  Section=431
Folder=154     Struct=69      Class=57   Method=56   Interface=52
Route=11       Enum=9         Field=6    Branch=1    Decorator=1  Project=1
```

Adapter fetches exactly 15 labels (`cbm/fetched-labels`):

```
Channel Class Constant Enum File Function Interface Macro Method
Module Route Section Struct Type Variable
```

Divergence classes, counted:

| class | count | members | owner |
|---|---|---|---|
| ingested, mapped to a kind | 11 | Function Method Class Interface Struct Enum Variable Module Route Section (Constant/Macro/Type fetched but absent live) | none |
| **alias-only** | 1 | `File` → resolves onto the `Module` form by path | `promote/alias-qns` |
| **unmapped, undocumented** | 5 | `Folder` `Field` `Branch` `Decorator` `Project` | adapter — no `skipped-labels` table exists |
| **fetched but never emitted on this repo** | 3 | `Channel` `Constant` `Macro` `Type` | none (costs one cheap query each) |

`Folder`/`Project`/`Branch` are *deliberately* never asked for, and the row-spec docstring
says why. But the docstring is the ONLY place it says so — edge types got a
`skipped-edge-types` table with a per-member reason, node labels did not. `Field` (6 live)
and `Decorator` (1 live) are genuinely unaccounted for: they are emitted, never fetched, and
never recorded as refused. **6 live nodes are silently invisible to carto with no audit
trail.** That asymmetry is DIV-2.

## 5. Edge vocabulary: live engine vs adapter mapping (DIV-3)

Engine's live edge types on ClojureWasm, with counts:

```
USAGE=45207  CALLS=24232  DEFINES=13934  IMPORTS=3126  CONTAINS_FILE=882
WRITES=629   CONTAINS_FOLDER=147  DEFINES_METHOD=51  CONFIGURES=39
HTTP_CALLS=13  DECORATES=2  IMPLEMENTS=2  OVERRIDE=2  CALL_REFERENCE=1  HAS_BRANCH…
```

Adapter ingests 16 types (`cbm/ingested-edge-types`) and documents 7 refusals
(`cbm/skipped-edge-types`). The classes:

| class | count | members | owner |
|---|---|---|---|
| ingested | 12 | CALLS IMPORTS DEFINES DEFINES_METHOD WRITES HTTP_CALLS CONFIGURES USAGE (+ INHERITS RAISES THROWS LISTENS_ON EMITS HANDLES TESTS DATA_FLOWS declared, absent live) | none |
| **documented refusal** | 7 | CONTAINS_FILE CONTAINS_FOLDER TESTS_FILE HAS_BRANCH SIMILAR_TO SEMANTICALLY_RELATED FILE_CHANGES_WITH | adapter, *stated* |
| **UNMAPPED AND UNDOCUMENTED** | 4 | `IMPLEMENTS` `OVERRIDE` `DECORATES` `CALL_REFERENCE` | **adapter — DIV-3, the real finding** |

### DIV-3 is the clue that explains the card's `:implements` interest

`IMPLEMENTS` is **not** in `ingested-edge-types`. It is **not** in `skipped-edge-types`. So
`stamp-rel` returns nil for it, it never reaches `:rows`, and the count silently vanishes —
no `:skipped` entry, no warning. The adapter maps `:inherits → :implements` at the *carto*
end (`promote/rel->carto-relation`), but cbm also emits a relation literally named
`IMPLEMENTS`, which the ingestion list never names.

On ClojureWasm that is **2 edges**. Small, but the failure mode is the dangerous kind: a
whole edge class disappears with nothing recorded. `promote/rel->carto-relation` *does* map
`:inherits → :implements`, so the intent was to carry inheritance; the engine's own
`IMPLEMENTS` name was never added to the fetch list.

## 6. `:depends-on` and `:implements` in carto's actual graph (card, settled)

Native carto, scope `hive-carto`, live `:carto` slot:

```clojure
[:find ?r (count ?e) :where [?e :kg-edge/scope "hive-carto"]
                            [?e :kg-edge/relation ?r] [?e :kg-edge/source-type ?s]]
```
→ `[[:depends-on 97867] [:def-alias 34] [:contains 109] [:has-schema 1095] [:implements 180]]`

Two facts follow, without any guess:
- **`:depends-on` exists** on the native tier — 97,867 edges. But **it does not exist in the
  polyglot `:rel` vocabulary at all.** `(contains? (set (vals cbm/rel-by-type)) :depends-on)`
  → `false`. The polyglot side has 16 `:rel`s, none named `:depends-on`; it reaches
  `:depends-on` only through `promote/rel->carto-relation`. So the card's "`:depends-on`
  edge sets" are **not directly comparable**: on the native side it is a primary relation, on
  the polyglot side it is the *widened sink* of 13 different `:rel`s. Diffing them would
  compare a relation against a projection of thirteen.
- **`:implements` is native-only** (180 edges) — the polyglot side cannot contribute to it,
  both because cbm's `IMPLEMENTS` is unfetched (DIV-3) and because Clojure files are excluded
  from the polyglot tier entirely (DIV-1).

## 7. Detector coverage (card's third axis)

27 detectors register, and the capability gate maps `:detect → :read?`:
`(lb/refusal :detect entry)` for the cbm analyzer throws
`No implementation of method: :language of protocol ILangDialect found for class CbmAnalyzer`.

That is DIV-4, in one line: **a `CbmAnalyzer` is not a lang tier.** It satisfies
`IPolyglotAnalyzer` and *not* `ILangIndex` / `ILangDialect`:

```
(satisfies? ILangIndex a)        => false
(satisfies? ILangDialect a)      => false
(lb/derived-capabilities a)      => {:read? false :resolve? false :search? false :write? false}
```

So `carto_detect` cannot run over a polyglot scan **at all**, and the card's "each detector's
output" is not a diff with two sides — it has exactly one side for Clojure. Coverage was
measured on the native side instead, and the result matters:

`protocol-impl-gap` — the detector that consumes exactly the `:implements` edge class the
polyglot tier cannot produce — returned `count 0` with `partial true` and
`"PARTIAL: index coverage could not be verified"`, after 20.0 s, scope `hive-mcp`.

So the one detector whose output would have been the strongest cross-check is **not
answering** on this host. Its prerequisite is not a carto defect but an unverified index
coverage state: `carto auto scope=hive-mcp`. **Detector coverage is therefore UNMEASURED on
both sides**, and this is stated rather than filled in with a plausible number.

## 8. Divergence classes, counted

| id | class | count | owning component | judgement |
|---|---|---|---|---|
| DIV-1 | Clojure files excluded from the polyglot tier, so no common input exists | 11 extensions | `scan/tier.cljc`, `promote/row->form` | **by design, correct** |
| DIV-2 | live node labels unmapped AND undocumented | 5 labels (6 live nodes on ClojureWasm) | `cbm/row-spec` (no `skipped-labels` counterpart to `skipped-edge-types`) | **defect** |
| DIV-3 | live edge types unmapped AND undocumented | 4 types (`IMPLEMENTS` 2, `OVERRIDE` 2, `DECORATES` 2, `CALL_REFERENCE` 1) | `cbm/ingested-edge-types` + `skipped-edge-types` | **defect** |
| DIV-4 | polyglot analyzer is not a lang tier, so no detector can read it | all 27 detectors | `cbm.clj` / `lang/backend.clj` port gap | **defect (architectural)** |
| DIV-5 | `:depends-on` not a member of the polyglot `:rel` vocabulary; reached only by widening | 13 `:rel`s → 1 relation | `promote/rel->carto-relation` | **by design, but non-comparable** |

Example for each, from the run above:
- DIV-2: `Field=6` and `Decorator=1` are emitted by the engine on ClojureWasm; neither is in
  `fetched-labels` nor in any refusal table. `Field` has no entry anywhere in carto.
- DIV-3: `IMPLEMENTS` (2 edges). `(get cbm/rel-by-type "IMPLEMENTS")` → nil;
  `(contains? cbm/skipped-edge-types "IMPLEMENTS")` → false.
- DIV-4: the exception text itself, pasted in §7.
- DIV-5: `(contains? (set (vals cbm/rel-by-type)) :depends-on)` → false, while native
  `:depends-on` = 97,867 in scope `hive-carto`.

## 9. Cards to file

**A. `[CARTO-POLYGLOT-4a] Record the node labels cbm emits but carto never fetches`**
Acceptance: `cbm.clj` gains a `skipped-labels` table shaped like `skipped-edge-types`
(`{label → reason}`), covering `Folder`, `Project`, `Branch`, `Decorator`, `Field`, and
`row-spec`'s docstring points at it instead of restating the reasoning. A test asserts
`(set (keys skipped-labels)) ⊇ (live-labels − fetched-labels − alias-labels)`, with the live
list taken from a recorded `get_graph_schema` fixture, so a new engine label fails the suite
rather than vanishing. Verified by the DIV-2 enumeration in §4 returning no
`unmapped-undocumented` members.

**B. `[CARTO-POLYGLOT-4b] cbm's IMPLEMENTS, OVERRIDE, DECORATES and CALL_REFERENCE vanish with no record`**
Acceptance: all four appear in either `ingested-edge-types` or `skipped-edge-types`; a test
asserts every type in a recorded `get_graph_schema` edge list is classifiable as ingested or
documented-refused; `fetch-edges`'s `:skipped` carries an entry for any type it saw and could
not stamp. Specifically decide `IMPLEMENTS`: if `:inherits → :implements` was meant to cover
inheritance, add `["IMPLEMENTS" :implements]` and let `promote` map `:implements →
:implements` rather than folding it, since folding it to `:depends-on` would lose the one
relation the native tier models separately (180 edges in `hive-carto`).

**C. `[CARTO-POLYGLOT-4c] A polyglot scan cannot be read by any detector`**
Acceptance: either `carto_detect` accepts a `:provider`/polyglot scope and runs the
edge-based detectors (`protocol-impl-gap`, `dead-code`, `cycle-detect`, `keystone`,
`test-cov`, `api-bloat`, `move-cand`, `inline-cand`, `struct-dup`, `smell-digest`) over
cbm-sourced edges with `source-type :cbm-static`, or the refusal is a typed Failure naming
the missing capability instead of an `IllegalArgumentException` escaped from
`ports/language`. Note `lang/backend.clj/refusal` is the intended gate and it cannot even
evaluate for a non-tier — that is the bug.

**D. `[CARTO-POLYGLOT-4d] protocol-impl-gap does not answer on this host`** *(prerequisite, not a polyglot defect)*
Acceptance: `carto auto` on the scope, then `carto_detect protocol-impl-gap` returns
`partial: false` and a count; if coverage still cannot be verified, the detector reports the
concrete reason instead of `"PARTIAL"` with no cause. This one blocks DIV-4's verification:
a differential on `:implements` cannot be claimed while the detector that reads it is silent.

## 10. Invocations, verbatim

```bash
# engine presence + version
codebase-memory-mcp --version

# live node/edge vocabulary on a real Clojure repo
codebase-memory-mcp cli --json index_status '{"project":"ClojureWasm-c59c4a19"}'
codebase-memory-mcp cli --json get_graph_schema '{"project":"ClojureWasm-c59c4a19"}'
```

```clojure
;; adapter vocabulary and port gap (nREPL 7999, see §1)
(require '[hive-carto.cartography.scan.polyglot.cbm :as cbm]
         '[hive-carto.cartography.lang.backend :as lb]
         '[hive-carto.cartography.lang.ports :as lp]
         '[hive-carto.cartography.scan.tier :as tier]
         '[hive-shape.fs.source-exts :as sx])
(def a (cbm/make-analyzer {}))
cbm/fetched-labels
(vector (sort (set (vals cbm/rel-by-type))))
(contains? (set (vals cbm/rel-by-type)) :depends-on)          ;=> false
(contains? (set (map first cbm/ingested-edge-types)) "IMPLEMENTS") ;=> false
(contains? cbm/skipped-edge-types "IMPLEMENTS")               ;=> false
(satisfies? lp/ILangIndex a)                                  ;=> false
(lb/derived-capabilities a)                                   ;=> all false
(tier/clojure-tier-file? "/p/x.clj")                          ;=> true
(vec (sort sx/tracked-source-exts-bare))
```

```clojure
;; native edge counts by relation (mcp__hive__code carto datalog)
[:find ?r (count ?e) :where [?e :kg-edge/scope "hive-carto"]
                            [?e :kg-edge/relation ?r] [?e :kg-edge/source-type ?s]]
;; => [[:depends-on 97867] [:def-alias 34] [:contains 109]
;;     [:has-schema 1095] [:implements 180]]
```

## 11. Limits of this run

- **No node-set diff exists**, and none can on a Clojure repo (DIV-1). The card's first
  acceptance bullet is therefore not satisfiable as worded; it should be restated as the
  vocabulary/mapping audit this report performs, or run on a fixture with both a Clojure and
  a non-Clojure file where the *non*-Clojure half gives a genuine two-sided diff.
- **Detector coverage is UNMEASURED** (DIV-4 + §7's `partial` result). Not zero — unmeasured.
- ClojureWasm was used because cbm had already indexed it (14,305 nodes / 88,268 edges); a
  fresh `index_repository` was NOT run, to respect the no-heavy-jobs instruction.
- `carto` tool calls repeatedly resolved `scope` to `hive-mcp` rather than the passed
  directory; counts in §6 were taken with an explicit `:kg-edge/scope "hive-carto"` filter
  because of it. Worth its own card if it recurs.
