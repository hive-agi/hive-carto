<img src="doc/art/carto-banner.png" width="100%" alt="hive-carto: a map of code with a bee flying along a marked path">

# hive-carto

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-carto.svg)](https://clojars.org/io.github.hive-agi/hive-carto)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-carto)](https://cljdoc.org/d/io.github.hive-agi/hive-carto/CURRENT)
[![CI](https://github.com/hive-agi/hive-carto/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-carto/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

Code as data for Clojure, and an index of it. hive-carto scans a code base into
a graph of forms, answers questions about that graph, and edits source one form
at a time instead of one line at a time. It is an addon of
[hive-mcp](https://github.com/hive-agi/hive-mcp) and adds the `carto` commands
to its `code` tool.

## Install

```clojure
io.github.hive-agi/hive-carto {:mvn/version "0.5.1"}
```

## What it does

- **Read**: one form by its qualified name, a namespace surface, a file range.
- **Search**: by text, by name, by structure; callers, callees and references.
- **Edit**: write, insert and delete a form, edit an `ns` declaration, rename a
  symbol, extract a namespace, apply several edits as one transaction.
- **Detect**: code smells, with built-in detectors and the ones you register.

## How it attaches

```
hive-mcp  <-  hive.knowledge  <-  hive.carto
 (host)        (addon)            (addon)
```

The host finds addons through `META-INF/hive-addons/*.edn` on the classpath and
starts them in the order of `:addon/dependencies`. Calls from hive-carto into the
host are resolved late: when the host is absent, a call degrades and does not
throw.

## Extension points

| capability | register with |
|---|---|
| `:type-dialects` | `hive-carto.cartography.types.registry/register!` |
| `:detectors` | `hive-carto.cartography.detectors.core/register!` |

## Test

```
clojure -M:test          # the suite
clojure -M:test:e2e      # the tests that start a JVM of their own
```

The JVM needs `--add-modules=jdk.incubator.vector`; the `:test` alias sets it.

<!-- addon-links:start -->
## Connected addons

Builds on [hive-knowledge](https://github.com/hive-agi/hive-knowledge).

These addons build on it:

- [hive-carto-flow](https://store.hive-mcp.com) (closed): Carto's operations as a timeline: every structural edit observed, presented and replayable in an editor vessel.

The [whole graph](https://github.com/hive-agi/.github/blob/main/skills/hive-addons/references/graph.md) shows how all hive addons connect.
<!-- addon-links:end -->

## License

[MIT + No Capture License 1.1](LICENSE) (`LicenseRef-MITNC-1.1`). Source-available,
not OSI open source.
