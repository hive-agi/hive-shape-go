# hive-shape-go

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-shape-go.svg)](https://clojars.org/io.github.hive-agi/hive-shape-go)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-shape-go)](https://cljdoc.org/d/io.github.hive-agi/hive-shape-go/CURRENT)
[![CI](https://github.com/hive-agi/hive-shape-go/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-shape-go/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

The Go half of the shape substrate: **Go-as-data**. A form vocabulary, malli
value objects for every node, and a renderer whose oracle is `gofmt`.

Leaf lib. Depends *down* on `hive-shape` and never on `hive-carto`, so a cold
clone resolves with no local override.

## Install

```clojure
io.github.hive-agi/hive-shape-go {:mvn/version "0.4.1"}
```

## New to language tiers? Start elsewhere

This is the reference addon for a tier with an **external analyzer** behind
it, the harder of the two shapes a tier can take: the goast subprocess, the
EDN wire and the vendored encoder below are Go-specific machinery, not what
a tier is. Read these first, both in `hive-shape`:

1. `resources/hive_shape/writing-a-tier.md`, the `:extension/docs` of the
   `:shape/lang-tier` extension point: what a tier publishes and why.
2. `hive-shape.lang.reference`, a complete tier in pure Clojure, a single
   namespace, no external process.

Then come back here to see the same contract served by a real toolchain.

## Namespaces

| ns | what it holds |
|---|---|
| `hive-shape-go.go-spec` | Go's own facts as data: operator sets, binary precedence, associativity |
| `hive-shape-go.schema` | malli value objects for the node vocabulary, stratified expression / statement / declaration |
| `hive-shape-go.render` | node -> Go source text |
| `hive-shape-go.parse` | Go source text -> node. The other direction |
| `hive-shape-go.edit` | index-addressed declaration edits, `gofmt`-verified |
| `hive-shape-go.descriptor` | the tier published as an inert VALUE, entry points named as symbols |
| `hive-shape-go.go-init` | the `hive.shape.go` IAddon: registers the tier with hive-shape |

## How much of Go this covers

Two gates over one vocabulary, and they answer different questions. Rank with
the first, accept with the second, and never report either alone.

The **census** asks whether a `:go/kind` exists for every `go/ast` node in a
declaration. It ranks work: it says which missing kind blocks the most
declarations, over a whole corpus, in seconds.

    dev/goast/census.go, the Go standard library, go1.26.2

      7661 files, 125601 declarations, 11.77M nodes
      125601 / 125601 representable, ZERO gap nodes

      of the 56 node types go/ast declares: 42 modelled as a kind,
      10 carried structurally or as text, and 4 left over, which are
      BadDecl, BadExpr, BadStmt and Package. The first three cannot
      occur in source that parses; Package is a set of files, not
      a syntax node.

The **parse oracle** asks whether the renderer reproduces a declaration's own
bytes. It is strictly stronger and cannot rank anything, because everything it
rejects looks the same from outside.

    dev/parse_probe.clj

                      declarations    :src is the       modelled rather
                                      file's bytes      than spliced

      acme-go                   34          100.0%              100.0%
      net/http                3717          100.0%               98.3%
      strings                  425          100.0%               99.3%
      encoding/json           1803          100.0%               96.5%

`:src` is the oracle's ground truth, so the middle column is the precondition
of the right-hand one and is measured separately. A declaration that is
*spliced* still round-trips byte for byte: `:go/raw-stmt` carries its own
source, so an unmodelled construct costs a splice and never a loss.

Both numbers are re-runnable. A measurement nobody can repeat is not evidence.

## An addon, not a library you name

hive-shape-go mounts as the `hive.shape.go` IAddon. `initialize!` puts the
descriptor into `hive-shape.lang.registry` and `shutdown!` takes it back out,
so a consumer asks **hive-shape** for the Go tier and never names this library:

```clojure
(hive-shape.lang.registry/tier :go)
(hive-shape.lang.registry/tier-for-path "cmd/main.go")
```

The manifest declares `:addon/dependencies #{"hive.shape"}`, so the mounter
orders the host before this adapter. The tier is retracted on shutdown only if
the registry still holds *this* descriptor: an entry someone replaced with
`:replace?` is not ours to remove.

Entry points are named as SYMBOLS, never vars. Reading the descriptor costs a
deref; the consumer resolves at call time.

## gofmt is an oracle, not a dependency

`render` emits formatted Go without shelling out. What licenses that is the
fixpoint law `(gofmt (render f)) = (render f)`, asserted in the test suite.
`gofmt` therefore has to be on PATH to run the tests, never to use the library.

## Deps

`org.clojure/clojure`, `metosin/malli`, `io.github.hive-agi/hive-shape`.

## Test

    clojure -M:test

## License

[MIT + No Capture License 1.1](LICENSE) (`LicenseRef-MITNC-1.1`). Source-available,
not OSI open source.

The vendored EDN encoder in `resources/goast/vendor` keeps its own licence, which is
in its folder.
