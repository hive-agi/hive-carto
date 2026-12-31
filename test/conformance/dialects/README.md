# Dialect conformance corpus

One source file per Clojure dialect carto claims to index, each holding an `ns`
form and one marker `defn`. A scan of this directory must find EVERY marker.

The point is the SHAPE: identical files, identical contents, the extension as
the only variable — so a count below the dialect count names the failing
dialect and nothing else can be blamed.

Built 2026-09-14 after ClojureDart went unindexed for as long as the dialect
registry said it was indexed: `.cljd` was claimed by carto's analyzer half,
dropped by two hand-written `#"\.clj[cs]?$"` literals, and excluded from the
fs-walk half by construction. Four tiers each correctly declined and the file
fell through all of them in silence. an earlier design decision.

The file list is NOT maintained here. `dialect_corpus_test.clj` derives the
expected set from `hive-shape.fs.source-exts/clojure-syntax-exts` and fails if
this directory and the registry disagree in either direction — a dialect added
to the registry with no file here, or a file here no dialect owns.

Real-world homes for the rarer dialects, when a synthetic file is not enough:

    .cljd   clones-ref/clj-kondo, referential-projects/ClojureDart
    .cljr   clones-ref/typedclojure
    .lpy    clones-ref/calva
    .cljrs  clones-ref/clojurust
    .cljel  hive-emacs

## Real-corpus verification, measured 2026-09-14

The synthetic corpus gives COVERAGE (all ten, one variable). Real repos give
FIDELITY (real ns forms, real requires, the non-degraded analyzer path). Both
rungs are needed; they answer different questions.

Verified by scanning the repo and querying `carto search :lang <d>`:

    clj    clones-ref/test.check          23 files    579 forms
    cljc   clones-ref/test.check          (same scan)
    cljs   clones-ref/test.check          (same scan)
    cljd   referential-projects/ClojureDart  76 files  2752 forms, NON-degraded
    cljr   clones-ref/typedclojure       275 files   4777 forms
    cljrs  clones-ref/clojurust           41 files    733 forms
    cljel  hive-emacs                     (already indexed)

    bb     no real corpus verified yet
    lpy    no real corpus verified yet
    cljw   no real corpus verified yet

Those last three are covered by the synthetic corpus only. `.lpy` real code
does exist in clones-ref/calva and `.bb` is widespread, but see the scope trap
below before trying to scan them.

## The scope trap, which cost a false negative here

`clones-ref/.hive-project.edn` exists, so a sub-repo WITHOUT its own marker
folds into the clones-ref scope on scope walk-up:

    own marker        typedclojure, clojurust, test.check    scan as themselves
    no marker         calva, clj-kondo, raster               swallowed

A scan of the swallowed set then covers almost nothing: the clones-ref scope
indexed 946 files of the ~11k on disk, and `:lang cljd`, `:lang lpy` and
`:lang bb` all answered 0 there while the same dialects indexed fine from their
own repo's scope. Read a 0 from a directory-of-clones as a SCOPE question
first, not a dialect one.
