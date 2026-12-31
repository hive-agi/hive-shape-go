;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.go-spec
  "Facts about the Go language, as data: operator sets and their precedence.

   No schema, no renderer, no requires. `schema` reads the sets to build its
   enums and `render` reads the precedences to parenthesise, so both project
   from one definition.

   These sets are CLOSED: the Go specification fixes them and a consumer
   cannot add to them. Completeness is therefore part of the contract.")

(def binary-precedence
  "Binary operator to its Go precedence level, 1 (loosest) to 5 (tightest).

   The five levels of the Go specification. `binary-operators` is this map's
   key set and the parenthesisation rule compares two of its values."
  {"*"  5, "/"  5, "%"  5, "<<" 5, ">>" 5, "&"  5, "&^" 5
   "+"  4, "-"  4, "|"  4, "^"  4
   "==" 3, "!=" 3, "<"  3, "<=" 3, ">"  3, ">=" 3
   "&&" 2
   "||" 1})

(def binary-operators
  "Every binary operator, derived from the precedence table."
  (into (sorted-set) (keys binary-precedence)))

(def unary-operators
  "Go's unary operators.

   `<-` is the receive operator. `^` here is bitwise complement, distinct from
   its binary XOR reading; node kind tells them apart, never the character."
  (into (sorted-set) ["+" "-" "!" "^" "*" "&" "<-"]))

(def assign-operators
  "Assignment and short-variable-declaration operators: every binary
   arithmetic operator's assigning form, plus `=` and `:=`."
  (into (sorted-set)
        (concat ["=" ":="]
                (map #(str % "=") ["+" "-" "*" "/" "%" "&" "|" "^" "<<" ">>" "&^"]))))

(def max-precedence
  "One tighter than any binary operator: what a unary expression binds at."
  (inc (reduce max (vals binary-precedence))))

(def primary-precedence
  "One tighter than a unary expression: what a PRIMARY expression binds at.

   Go's grammar puts selector, index, slice, call and type assertion above the
   unary operators, so `*p` used as the target of `[i]` needs parentheses where
   a bare identifier does not. Without this third level `*p[i]` renders for
   `(*p)[i]`, which is a different program."
  (inc max-precedence))

(def unary-kinds
  "Kinds whose node is a unary expression. Everything else that is not
   `:go/binary` is a primary."
  #{:go/unary})

(defn directive?
  "Is a `//` comment BODY a compiler directive, by go/printer's own rule?

   `body` is the text after the `//` marker. A directive is `line `, `extern `
   or `export ` at the start, or `[a-z0-9]+:[a-z0-9]` at the start, as in
   `go:embed`, `go:generate`, `nolint:x`. Pure, total."
  [body]
  (boolean
   (and (string? body)
        (or (some #(.startsWith ^String body %) ["line " "extern " "export "])
            (re-find #"^[a-z0-9]+:[a-z0-9]" body)))))

(defn precedence
  "How tightly `node` binds, as a number. Pure, total.

   Keyed on `:go/kind`, not on `:op`: a `:go/unary` node carrying \"-\" binds
   at `max-precedence`, not at subtraction's level. Every remaining node,
   `:go/raw` included, answers `primary-precedence`. For raw that is the
   escape hatch's contract: the text is spliced as the caller wrote it."
  [node]
  (let [k (:go/kind node)]
    (cond
      (= :go/binary k) (get binary-precedence (:op node) max-precedence)
      (contains? unary-kinds k) max-precedence
      :else primary-precedence)))
