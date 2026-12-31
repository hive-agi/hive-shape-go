;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.descriptor
  "What hive-shape-go can do for Go, published as a VALUE.

   Requires no other namespace of this library, registers nothing, calls
   nothing at load. Reading it costs a var deref.

   Entry points are SYMBOLS, not vars: a var would load the namespace it
   points at. The consumer resolves them itself, at call time.

   `:parse` is nil. There is no Go parser here; nil is a stated tier limit.

   Rationale: an earlier design decision."
  (:require [hive-shape.lang.schema :as ls]))

(def descriptor
  "hive-shape-go's tier, as data.

   `:formatter` names gofmt as an ORACLE, not a dependency: it is the command
   `:verify` shells to, and the render law `(gofmt (render f)) = (render f)`
   is what licenses rendering without it.

   `:extent` is exact only over gofmt-clean source, the precondition
   `:verify` keeps. A consumer holding an indexed end line should prefer it.

   `:parse` is the inverse of `:render`, and it is CONDITIONAL: it answers
   only where a go/ast helper can be compiled. The entry point is named
   unconditionally because a descriptor states a capability, not a machine's
   current ability to exercise it; `hive-shape-go.parse.port/available?` is
   the runtime probe.

   `:index` walks a whole module through go/types and answers its
   declarations and relations as hive-shape's IndexAnswer. Same helper, same
   condition, same probe: `(index-module root {:probe? true})`.

   `:refs` answers every SITE of one indexed declaration, addressed by the id
   `:index` minted for it, as hive-shape's RefsAnswer. It is what a typed
   rename is planned from: the sites are byte ranges, not name matches.

   `:check` runs Go's own module gate, gofmt, vet, build, test, after an
   edit landed, and names the gate that refused.

   `:pattern` reads a Go snippet whose `__x` identifiers are placeholders as
   form data with holes, the pattern half of a structural rewrite; the
   matching is hive-shape's.

   `:imports` edits the file header. It is a separate entry from `:edit`
   because an import is not a top-level declaration addressable by qn, and it
   is a tier entry at all because in Go an unreferenced import FAILS THE
   BUILD: a rewrite that orphans one is not finished until the header follows.

   `:evidence` states what a declaration's TYPES and BODY are, which is how
   this tier reaches hive-shape's verification ladder: `:contract` answers a
   `func`'s own signature as ONE malli function schema, and `:lower` answers
   its body in the kernel surface. Both take a declaration as `:parse`
   answers it. Neither judges provability; `hive-shape.lang.evidence` does,
   over what they state."
  {:language   :go
   :extensions #{"go"}
   :comment    {:line "//" :block ["/*" "*/"]}
   :render     {:file 'hive-shape-go.render/render-file
                :node 'hive-shape-go.render/render}
   :extent     'hive-shape-go.edit/decl-extent
   :edit       {:replace-decl      'hive-shape-go.edit/replace-decl
                :replace-decl-with 'hive-shape-go.edit/replace-decl-with
                :insert-decl-after 'hive-shape-go.edit/insert-decl-after
                :delete-decl       'hive-shape-go.edit/delete-decl}
   :verify     'hive-shape-go.edit/verify
   :validate   'hive-shape-go.schema/node?
   :formatter  {:command "gofmt" :role :oracle}
   :parse      'hive-shape-go.parse/parse
   :index      'hive-shape-go.index/index-module
   :refs       'hive-shape-go.refs/refs
   :check      'hive-shape-go.edit/check-module
   :pattern    'hive-shape-go.rewrite/pattern
   :imports    'hive-shape-go.imports/edit-imports
   :evidence   {:contract 'hive-shape-go.evidence/contract
                :lower    'hive-shape-go.evidence/lower}})

(defn valid-descriptor?
  "True iff `d` conforms to hive-shape's LangTier.

   The schema is hive-shape's, not this library's: a tier that carried its own
   copy could drift from the registry that admits it."
  [d]
  (ls/valid-tier? d))

(defn entry-symbols
  "Every symbol `d` names, in one flat vector. Pure.

   Delegates to hive-shape.lang.schema/entry-symbols, so an entry point added
   to LangTier is enumerated here without editing this fn."
  [d]
  (ls/entry-symbols d))
