;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.schema
  "Malli value objects for the Go form vocabulary.

   Every node is a map carrying `:go/kind`. The set of kinds is OPEN: this
   namespace registers the ones the renderer implements today, and a consumer
   may register more without editing anything here. That is why dispatch is a
   multimethod and this registry is a var read at call time, never a closed
   enum baked into a schema literal.

   Two strata, and they render differently:

     EXPRESSION  renders to a String, inline, no line of its own
     STATEMENT   renders to one or more LINES, each with a depth
     DECL        a top-level declaration; renders to lines, blank-separated

   Contract: a node validated by `Node` renders without throwing. The reverse
   does not hold, `:go/raw` accepts any text at all."
  (:require [malli.core :as m]
            [hive-shape-go.go-spec :as spec]))

;; =============================================================================
;; Kind registry
;; =============================================================================

(def expression-kinds
  "Kinds that render to an inline String.

   `:go/func-lit` is the exception that proves the stratum: it is an
   expression, so it renders inline, but its text carries newlines and
   `layout` indents the block as a whole."
  #{:go/ident :go/lit :go/selector :go/call :go/binary :go/unary
    :go/composite :go/key-value :go/func-lit
    :go/index :go/index-list :go/slice :go/type-assert :go/type-expr
    :go/raw})

(def statement-kinds
  "Kinds that render to lines inside a function body.

   Six kinds appear here AND in `declaration-kinds`: `:go/var`,
   `:go/const-block`, `:go/var-block`, `:go/type-alias`, `:go/struct` and
   `:go/interface`. Go admits each in both positions and writes it identically, and the schema
   references one registry entry from both strata rather than carrying two
   copies."
  #{:go/return :go/assign :go/if :go/expr-stmt
    :go/for :go/range :go/switch :go/branch :go/inc-dec :go/defer :go/go
    :go/send :go/select :go/type-switch :go/label :go/empty-stmt
    :go/var :go/const-block :go/var-block :go/type-alias :go/type-block
    :go/struct :go/interface
    :go/comment :go/blank :go/raw-stmt})

(def declaration-kinds
  "Kinds that render as top-level declarations."
  #{:go/func :go/interface :go/struct :go/const-block :go/var-block :go/var
    :go/type-alias :go/type-block :go/comment :go/raw-stmt})

(def all-kinds
  "Every kind this namespace knows. Read at call time, not captured."
  (into (sorted-set) (concat expression-kinds statement-kinds declaration-kinds)))

;; =============================================================================
;; Leaf shapes
;; =============================================================================

(def GoIdentifier
  "A Go identifier or a dotted path of them (`o`, `o.ID`, `domain.Order`).
   Deliberately permissive about the dots: `domain.Order` is one name to the
   renderer even though Go's parser sees a selector.

   `:gen/elements` is not decoration. The pattern is the AUTHORITY on what is
   accepted and stays unicode-aware, but a generator cannot be derived from it:
   test.chuck refuses `\\p{L}` outright, so every schema-derived facet over any
   node containing a name would fail to generate at all. Naming the samples
   keeps generation working and keeps it READABLE, which matters more than
   generated diversity for a leaf whose shape is one regex."
  [:re {:gen/elements ["x" "i" "ok" "err" "total" "Order" "o.ID"
                       "domain.Order" "_tmp" "HTTPServer"]}
   #"^[\p{L}_][\p{L}\p{N}_]*(\.[\p{L}_][\p{L}\p{N}_]*)*$"])

(def GoType
  "A type expression, as written. `error`, `*notify.Emailer`, `[]domain.Line`,
   `map[string]domain.Order`, `func() time.Time`. Kept as text on purpose: a
   structured type algebra buys nothing until something needs to REWRITE a
   type, and nothing does yet.

   `:gen/elements` samples real Go types. `[:string {:min 1}]` accepts any
   non-empty string and would generate control characters, which are legal
   here by construction and make every generative failure unreadable."
  [:string {:min 1
            :gen/elements ["error" "string" "int64" "*notify.Emailer"
                           "[]domain.Line" "map[string]domain.Order"
                           "func() time.Time" "chan struct{}"]}])

(def Param
  "One parameter group. Either a single named parameter, or several names
   sharing one type, which is how `(to, subject, body string)` is written.
   An unnamed parameter (legal in Go for an unused argument) omits both."
  [:map
   [:names {:optional true} [:vector {:min 1} GoIdentifier]]
   [:name {:optional true} GoIdentifier]
   [:type GoType]])

(def Result
  "One entry in a result list.

   Either a bare TYPE, which is how Go writes the common case, or the same
   `Param` shape a parameter uses when the result is NAMED:

     func Read(p []byte) (n int, err error)

   Two branches and no more, because Go's grammar closes the set. Dropping the
   names rendered a different signature that still compiled, which is exactly
   the silent rewrite the oracle exists to refuse."
  [:or GoType Param])

(def Receiver
  "A method receiver: `(m *Memory)`.

   `:name` is OPTIONAL. A method that does not use its receiver may omit it,
   `func (*SS) UnmarshalJSON(...)`, which is common in the standard library
   and is not the same text as a receiver named with the empty string."
  [:map
   [:name {:optional true} GoIdentifier]
   [:type GoType]])

(def TypeParams
  "A generic type-parameter list AS WRITTEN, brackets included: `[T any]`,
   `[K comparable, V any]`.

   Text, for the same reason `GoType` is text: nothing rewrites a constraint
   yet, and a type-parameter algebra buys nothing until something does. It is
   a slot of its own rather than part of `:name` because a consumer renaming a
   generic type must not have to parse the brackets back off."
  [:string {:min 1 :gen/elements ["[T any]" "[K comparable, V any]" "[E error]"]}])

(def Field
  "One struct field.

   `:name` is OPTIONAL because an EMBEDDED field has none: `io.Writer` inside
   a struct is a field whose type is its name. It is not an unnamed parameter
   in disguise, and it also breaks gofmt's alignment run, so the renderer
   emits it as a plain line rather than as columns.

   `:names` is the other shape, `A, B string`: several names sharing one type,
   exactly as `Param` already models for a parameter group.

   `:comment` is the trailing `// ...` gofmt aligns into a column of its own.
   Like every other layout slot in this schema it is here because the renderer
   holds no source positions and gofmt is a fixpoint on both spellings, so a
   comment the author wrote can only come back if the node carries it."
  [:map
   [:name {:optional true} GoIdentifier]
   [:names {:optional true} [:vector {:min 1} GoIdentifier]]
   [:type GoType]
   [:tag {:optional true} :string]
   [:comment {:optional true} :string]])

(def StructEntry
  "One line inside a struct body: a field, a comment, or a blank.

   A struct lays out by the same two rules a function body does, so it holds
   the same two layout nodes. That is not decoration. gofmt ends an alignment
   block at a blank line or a comment line, so a struct whose interior
   comments were dropped loses the author's COLUMNS as well as the comments,
   and every field in it re-aligns against a run it was never part of."
  [:multi {:dispatch #(get % :go/kind :field)}
   [:go/comment [:map [:go/kind [:= :go/comment]] [:text :string] [:raw {:optional true} [:vector :string]]]]
   [:go/blank [:map [:go/kind [:= :go/blank]]]]
   [:field Field]])

(def Method
  "One method in an interface, or an EMBEDDED interface.

   An embedded entry has no name and no signature: `testing.TB` inside an
   interface is the whole of `testing.TB`'s method set, spelled as a type.
   Rendering it through the method branch produced `()`, an interface with a
   nameless zero-argument method, which is not the same interface and does not
   compile."
  [:multi {:dispatch #(if (:name %) :method :embedded)}
   [:method [:map
             [:name GoIdentifier]
             [:doc {:optional true} :string]
             [:comment {:optional true} :string]
             [:params {:optional true} [:vector Param]]
             [:results {:optional true} [:vector Result]]]]
   [:embedded [:map
               [:type GoType]
               [:doc {:optional true} :string]
               [:comment {:optional true} :string]]]])

(def SpecEntry
  "One line inside a `var (` or `const (` group: a spec, a comment, or a
   blank. The third body-like construct in this schema, and it lays out by the
   same two rules the other two do.

   A spec's value is optional: a const spec may elide it and inherit the
   previous expression, which is how an `iota` run is written. Its name has
   the two shapes a parameter group has, so `var last, wn int` is one spec.

   `:doc` is the spec's OWN leading comment, and it is a slot here where the
   equivalent for a struct field is not. The difference is go/printer: an
   `ast.Spec` can be printed, and printing one includes its doc, so the
   comment is part of the spec's own bytes. An `ast.Field` cannot be printed
   at all, so its doc falls outside and is claimed as a comment BETWEEN
   fields. Both spellings end the alignment run, which is what gofmt does."
  [:multi {:dispatch #(get % :go/kind :spec)}
   [:go/comment [:map [:go/kind [:= :go/comment]] [:text :string] [:raw {:optional true} [:vector :string]]]]
   [:go/blank [:map [:go/kind [:= :go/blank]]]]
   [:spec [:map
           [:doc {:optional true} :string]
           [:name {:optional true} GoIdentifier]
           [:names {:optional true} [:vector {:min 1} GoIdentifier]]
           [:type {:optional true} GoType]
           [:comment {:optional true} :string]
           [:value {:optional true} [:ref ::expr]]]]])

(def InterfaceEntry
  "One line inside an interface body: a method, an embedded interface, a
   comment, or a blank. The same three-way shape a struct body has, for the
   same reason."
  [:multi {:dispatch #(get % :go/kind :method)}
   [:go/comment [:map [:go/kind [:= :go/comment]] [:text :string] [:raw {:optional true} [:vector :string]]]]
   [:go/blank [:map [:go/kind [:= :go/blank]]]]
   [:method Method]])

;; =============================================================================
;; Nodes
;; =============================================================================

(defn- kind
  [k]
  [:= k])

(defn- commented
  "Give every `:map` branch of a `:multi` stratum the trailing-comment slot.

   `:comment` is the line comment standing on the statement's OWN first line:

       x := len(b)      // why
       if b == nil {    // why

   It is a property of the STRATUM, not of any one kind, so it is added to the
   whole thing at once. Adding it branch by branch would make it something the
   next kind can forget, and a kind that forgets it does not fail: it silently
   deletes the author's comment, which is the exact defect that made this
   library's oracle vacuous once already.

   The renderer applies it in one place too, on the lines a node produced,
   which is why no individual render method mentions it either."
  [multi-schema]
  (into (subvec multi-schema 0 2)
        (map (fn [[k s :as branch]]
               (if (and (vector? s) (= :map (first s)))
                 [k (conj s [:comment {:optional true} :string])]
                 branch)))
        (subvec multi-schema 2)))

(def Node
  "The recursive node schema. Registered lazily through :ref so the expression
   and statement strata can nest into each other.

   Operator enums are derived from `go-spec`, which the renderer also reads,
   so the set a node may carry and the set the renderer emits are one set.

   `::var-decl`, `::spec-block`, `::type-alias`, `::struct-decl` and
   `::interface-decl` are registry entries rather than inline branches because
   Go admits each of them BOTH at the top level and inside a function body,
   and writes them identically in either. One definition, referenced from both
   strata; the renderer delegates the same way, so the two positions cannot
   drift.

   Each stratum carries a `::m/default` branch that always fails and names the
   offending kind, so an unrecognised `:go/kind` explains itself rather than
   reporting an anonymous multi-dispatch miss."
  (let [unknown (fn [stratum]
                  [:fn {:error/message (str "unknown :go/kind for a " stratum)}
                   (constantly false)])]
    [:schema
     {:registry
      {::var-decl
       [:map [:go/kind (kind :go/var)]
        [:doc {:optional true} :string]
        [:name GoIdentifier]
        [:type {:optional true} GoType]
        [:value {:optional true} [:ref ::expr]]]

       ;; A `const` or `var` block. ONE entry for both because Go writes them
       ;; identically apart from the keyword, and the keyword is the kind:
       ;; the set {const, var} is closed by the language, so it is an enum and
       ;; not an open dispatch.
       ;;
       ;; `:paren?` is layout, and it defaults TRUE, which is the parenthesised
       ;; group this renderer has always emitted. `const x = 1` and its
       ;; parenthesised form are both gofmt fixpoints.
       ;;
       ;; `:value` is optional because a const spec may elide it and inherit
       ;; the previous expression, which is how an `iota` run is written:
       ;;
       ;;     const (
       ;;             A = iota
       ;;             B
       ;;             C
       ;;     )
       ::spec-block
       [:map [:go/kind [:enum :go/const-block :go/var-block]]
        [:doc {:optional true} :string]
        [:comment {:optional true} :string]
        [:paren? {:optional true} :boolean]
        [:specs [:vector SpecEntry]]]

       ;; `type ( ... )`. Unlike a const or var group its specs are each a
       ;; declaration KIND of their own, so this holds nodes rather than
       ;; SpecEntry cells: an alias, a defined type, a struct and an interface
       ;; can stand side by side in one group, and gofmt aligns their names
       ;; into a single column regardless.
       ::type-block
       [:map [:go/kind (kind :go/type-block)]
        [:doc {:optional true} :string]
        [:specs [:vector [:ref ::decl]]]]

       ::type-alias
       [:map [:go/kind (kind :go/type-alias)]
        [:doc {:optional true} :string]
        [:comment {:optional true} :string]
        [:name GoIdentifier]
        [:type-params {:optional true} TypeParams]
        ;; `type X = Y` against `type X Y`. Semantics, not layout: an alias IS
        ;; Y, a defined type merely shares Y's underlying type. Optional so a
        ;; hand-written node still means the defined type it always meant.
        [:alias? {:optional true} :boolean]
        [:type GoType]]

       ::struct-decl
       [:map [:go/kind (kind :go/struct)]
        [:name GoIdentifier]
        [:doc {:optional true} :string]
        [:type-params {:optional true} TypeParams]
        [:inline-body? {:optional true} :boolean]
        [:fields [:vector StructEntry]]]

       ::interface-decl
       [:map [:go/kind (kind :go/interface)]
        [:name GoIdentifier]
        [:doc {:optional true} :string]
        [:type-params {:optional true} TypeParams]
        [:inline-body? {:optional true} :boolean]
        [:methods [:vector InterfaceEntry]]]

       ::expr
       [:multi {:dispatch :go/kind}
        [:go/ident [:map [:go/kind (kind :go/ident)] [:name GoIdentifier]]]
        [:go/lit [:map [:go/kind (kind :go/lit)]
                  [:value [:or :string :int :double :boolean :nil]]]]
        [:go/selector [:map [:go/kind (kind :go/selector)]
                       [:target [:ref ::expr]]
                       [:field GoIdentifier]]]
        [:go/call [:map [:go/kind (kind :go/call)]
                   [:fn [:or GoIdentifier [:ref ::expr]]]
                   [:args {:optional true} [:vector [:ref ::expr]]]]]
        [:go/binary [:map [:go/kind (kind :go/binary)]
                     [:op (into [:enum] spec/binary-operators)]
                     [:left [:ref ::expr]]
                     ;; `a +\n\tb` and `a + b` are both gofmt fixpoints, so the
                     ;; break is the author's. Layout, the same family as
                     ;; `:multiline?` on a composite literal.
                     [:break? {:optional true} :boolean]
                     [:right [:ref ::expr]]]]
        [:go/unary [:map [:go/kind (kind :go/unary)]
                    [:op (into [:enum] spec/unary-operators)]
                    [:operand [:ref ::expr]]]]
        ;; A composite literal and its keyed elements are ONE feature: they
        ;; co-occur, and the census counts them together as the single largest
        ;; block of declarations the vocabulary cannot represent.
        ;; `:type` is optional because Go elides it inside a nested composite.
        ;;
        ;; `:multiline?` is LAYOUT, and it is here because nothing else can
        ;; carry it. The renderer emits from a value and has no source
        ;; positions, while gofmt is a fixpoint on BOTH spellings of a literal
        ;; and normalises neither. So a literal the author broke across lines
        ;; can only come back that way if the node says so.
        [:go/composite [:map [:go/kind (kind :go/composite)]
                        [:type {:optional true} GoType]
                        [:multiline? {:optional true} :boolean]
                        [:elements {:optional true} [:vector [:ref ::expr]]]]]
        [:go/key-value [:map [:go/kind (kind :go/key-value)]
                        [:key [:or GoIdentifier [:ref ::expr]]]
                        [:value [:ref ::expr]]]]
        ;; Wave 2, the primary expressions. Go's grammar composes these left to
        ;; right above the unary operators, which is why `go-spec` grew a third
        ;; precedence level for their targets.
        [:go/index [:map [:go/kind (kind :go/index)]
                    [:target [:ref ::expr]]
                    [:index [:ref ::expr]]]]
        ;; Generic instantiation, `Map[string, int]`. A separate kind from
        ;; `:go/index` because Go's own grammar separates them: one index is a
        ;; subscript, several are type arguments, and a consumer rewriting one
        ;; is not rewriting the other.
        [:go/index-list [:map [:go/kind (kind :go/index-list)]
                         [:target [:ref ::expr]]
                         [:indices [:vector {:min 1} [:ref ::expr]]]]]
        ;; Every bound is optional: `x[:n]`, `x[n:]` and `x[:]` are all legal.
        ;; `:max` is the three-index form and Go requires `:high` alongside it.
        [:go/slice [:map [:go/kind (kind :go/slice)]
                    [:target [:ref ::expr]]
                    [:low {:optional true} [:ref ::expr]]
                    [:high {:optional true} [:ref ::expr]]
                    [:max {:optional true} [:ref ::expr]]]]
        [:go/type-assert [:map [:go/kind (kind :go/type-assert)]
                          [:target [:ref ::expr]]
                          [:type GoType]]]
        ;; A TYPE standing in expression position, as the first argument of
        ;; `make` or `new` or as a conversion target. It is a text carrier, the
        ;; same decision GoType already makes everywhere else in this schema,
        ;; and it is a distinct kind from `:go/raw` because it says WHAT the
        ;; text is: a consumer rewriting an element type has a slot to aim at.
        [:go/type-expr [:map [:go/kind (kind :go/type-expr)]
                        [:type GoType]]]
        ;; The one expression with a BODY. It renders as a block at its own
        ;; depth and `layout` shifts it to the enclosing one.
        [:go/func-lit [:map [:go/kind (kind :go/func-lit)]
                       [:params {:optional true} [:vector Param]]
                       [:results {:optional true} [:vector Result]]
                       [:inline-body? {:optional true} :boolean]
                       [:body {:optional true} [:vector [:ref ::stmt]]]]]
        ;; The escape hatch, and the reason it exists: a caller that already
        ;; holds correct Go text must be able to splice it without the vocabulary
        ;; growing a node for every construct. Same role as hive-shape's
        ;; ICodeAtom/Raw. It is NOT checked, so it is the one way to render
        ;; something gofmt will reject.
        [:go/raw [:map [:go/kind (kind :go/raw)] [:source :string]]]
        [::m/default (unknown "expression")]]

       ::stmt
       (commented
        [:multi {:dispatch :go/kind}
         [:go/return [:map [:go/kind (kind :go/return)]
                      [:values {:optional true} [:vector [:ref ::expr]]]]]
        [:go/assign [:map [:go/kind (kind :go/assign)]
                     [:lhs [:vector [:ref ::expr]]]
                     [:op (into [:enum] spec/assign-operators)]
                     ;; `x :=\n\ty` against `x := y`. Layout, the same family
                     ;; as `:break?` on a binary expression.
                     [:break? {:optional true} :boolean]
                     [:rhs [:vector [:ref ::expr]]]]]
        [:go/if [:map [:go/kind (kind :go/if)]
                 [:init {:optional true} [:ref ::stmt]]
                 [:cond [:ref ::expr]]
                 [:then [:vector [:ref ::stmt]]]
                 [:else {:optional true} [:vector [:ref ::stmt]]]]]
        [:go/expr-stmt [:map [:go/kind (kind :go/expr-stmt)]
                        [:expr [:ref ::expr]]]]
        ;; Wave 2, the block statements. `for` is one keyword with two node
        ;; shapes in go/ast, and they stay two kinds here because their heads
        ;; share no slot: a three-clause loop has an init/cond/post, a range
        ;; loop has a key/value/collection, and nothing is common but the body.
        ;;
        ;; Every head slot is optional because Go elides each independently:
        ;; `for {}`, `for cond {}` and `for i := 0; ; i++ {}` are all legal.
        [:go/for [:map [:go/kind (kind :go/for)]
                  [:init {:optional true} [:ref ::stmt]]
                  [:cond {:optional true} [:ref ::expr]]
                  [:post {:optional true} [:ref ::stmt]]
                  [:body {:optional true} [:vector [:ref ::stmt]]]]]
        [:go/range [:map [:go/kind (kind :go/range)]
                    [:key {:optional true} [:ref ::expr]]
                    [:value {:optional true} [:ref ::expr]]
                    [:op {:optional true} [:enum "=" ":="]]
                    [:coll [:ref ::expr]]
                    [:body {:optional true} [:vector [:ref ::stmt]]]]]
        ;; A case clause is inline rather than a kind of its own because it is
        ;; only well-formed INSIDE a switch. Giving it a `:go/kind` would let
        ;; a caller build one in a function body, where Go has no such
        ;; statement. A clause with no `:values` is `default`.
        [:go/switch [:map [:go/kind (kind :go/switch)]
                     [:init {:optional true} [:ref ::stmt]]
                     [:tag {:optional true} [:ref ::expr]]
                     [:cases [:vector
                              [:map
                               [:values {:optional true} [:vector [:ref ::expr]]]
                               [:body {:optional true} [:vector [:ref ::stmt]]]]]]]]
        [:go/branch [:map [:go/kind (kind :go/branch)]
                     [:op [:enum "break" "continue" "goto" "fallthrough"]]
                     [:label {:optional true} GoIdentifier]]]
        ;; The concurrency surface. `ch <- v` is a STATEMENT in Go's grammar
        ;; and not an assignment, which is why it is a kind rather than an
        ;; `:op` on `:go/assign`: nothing about it composes with `=`.
        [:go/send [:map [:go/kind (kind :go/send)]
                   [:chan [:ref ::expr]]
                   [:value [:ref ::expr]]]]
        ;; `select` pairs with its comm clauses the way `switch` pairs with
        ;; its cases, and a clause is inline here for the same reason: it is
        ;; well formed only INSIDE the select. A clause with no `:comm` is
        ;; `default`.
        [:go/select [:map [:go/kind (kind :go/select)]
                     [:cases [:vector
                              [:map
                               [:comm {:optional true} [:ref ::stmt]]
                               [:body {:optional true} [:vector [:ref ::stmt]]]]]]]]
        ;; `switch x := y.(type)`. A distinct kind from `:go/switch` because
        ;; its cases hold TYPES rather than expressions, and because its tag is
        ;; a type assertion with NO type, which is legal in this one position
        ;; and nowhere else. `:go/type-assert` refuses that shape on purpose.
        [:go/type-switch [:map [:go/kind (kind :go/type-switch)]
                          [:init {:optional true} [:ref ::stmt]]
                          [:bind {:optional true} GoIdentifier]
                          [:subject [:ref ::expr]]
                          [:cases [:vector
                                   [:map
                                    [:types {:optional true} [:vector GoType]]
                                    [:body {:optional true} [:vector [:ref ::stmt]]]]]]]]
        ;; A labelled statement. gofmt OUTDENTS the label one level, which is
        ;; why this wraps the statement rather than being a slot on it: the
        ;; wrapper owns the extra line and its depth.
        [:go/label [:map [:go/kind (kind :go/label)]
                    [:label GoIdentifier]
                    [:stmt [:ref ::stmt]]]]
        ;; The empty statement, which Go's grammar needs and its syntax mostly
        ;; hides. A label at the end of a block labels one, and go/ast marks
        ;; that occurrence `Implicit`: it occupies no bytes and must render to
        ;; no line at all. The explicit `;` does render.
        [:go/empty-stmt [:map [:go/kind (kind :go/empty-stmt)]
                         [:implicit? {:optional true} :boolean]]]
        [:go/inc-dec [:map [:go/kind (kind :go/inc-dec)]
                      [:op [:enum "++" "--"]]
                      [:operand [:ref ::expr]]]]
        ;; `defer` and `go` take a CALL and nothing else, which the Go spec
        ;; requires. The slot is an expression rather than a `:go/call` so a
        ;; spliced `:go/raw` still works; the renderer emits whatever it holds.
        [:go/defer [:map [:go/kind (kind :go/defer)] [:call [:ref ::expr]]]]
        [:go/go [:map [:go/kind (kind :go/go)] [:call [:ref ::expr]]]]
        ;; Inner declarations: the same three entries the declaration stratum
        ;; admits, not copies of them.
        [:go/var [:ref ::var-decl]]
        [:go/const-block [:ref ::spec-block]]
        [:go/var-block [:ref ::spec-block]]
        [:go/type-alias [:ref ::type-alias]]
        [:go/type-block [:ref ::type-block]]
        ;; A struct or interface TYPE declaration is legal inside a function
        ;; body too, and Go writes it identically there. Omitting them from
        ;; this stratum did not reject such a body: the node validated as a
        ;; DECLARATION and then reached `render-stmt`, which had no method and
        ;; threw. One registry entry, referenced twice, is what closes that.
        [:go/struct [:ref ::struct-decl]]
        [:go/interface [:ref ::interface-decl]]
        [:go/comment [:map [:go/kind (kind :go/comment)] [:text :string] [:raw {:optional true} [:vector :string]]]]
        ;; One blank line: the author's paragraph break inside a body.
        ;;
        ;; It is a NODE and not a flag on its neighbours for the same reason
        ;; `:multiline?` is a slot: the renderer has no source positions, and
        ;; gofmt keeps a blank line between two statements rather than
        ;; normalising it away. Modelling it as a statement means every
        ;; construct that holds a body (a function, a `for`, a `switch` clause)
        ;; carries paragraph breaks with no schema change of its own.
        [:go/blank [:map [:go/kind (kind :go/blank)]]]
        [:go/raw-stmt [:map [:go/kind (kind :go/raw-stmt)] [:source :string]]]
        [::m/default (unknown "statement")]])

       ::decl
       [:multi {:dispatch :go/kind}
        ;; `:inline-body?` is LAYOUT and belongs to the same family as
        ;; `:go/composite`'s `:multiline?`. gofmt is a fixpoint on BOTH
        ;;
        ;;     func (w W) Header() Header { return w.h }
        ;;     func (w W) Header() Header {
        ;;             return w.h
        ;;     }
        ;;
        ;; and on `func f() {}` beside `func f() {\n}`, so it normalises
        ;; neither and the author's choice is real information the renderer
        ;; cannot recover from anywhere else.
        [:go/func [:map [:go/kind (kind :go/func)]
                   [:name GoIdentifier]
                   [:doc {:optional true} :string]
                   [:recv {:optional true} Receiver]
                   [:type-params {:optional true} TypeParams]
                   [:params {:optional true} [:vector Param]]
                   [:results {:optional true} [:vector Result]]
                   [:inline-body? {:optional true} :boolean]
                   [:body {:optional true} [:vector [:ref ::stmt]]]]]
        [:go/interface [:ref ::interface-decl]]
        [:go/struct [:ref ::struct-decl]]
        [:go/const-block [:ref ::spec-block]]
        [:go/var-block [:ref ::spec-block]]
        [:go/var [:ref ::var-decl]]
        [:go/type-alias [:ref ::type-alias]]
        [:go/type-block [:ref ::type-block]]
        [:go/comment [:map [:go/kind (kind :go/comment)] [:text :string] [:raw {:optional true} [:vector :string]]]]
        [:go/raw-stmt [:map [:go/kind (kind :go/raw-stmt)] [:source :string]]]
        [::m/default (unknown "declaration")]]

       ::node [:or [:ref ::expr] [:ref ::stmt] [:ref ::decl]]}}
     [:ref ::node]]))

(def ImportSpec
  "One import, at the fidelity Go actually distinguishes.

   `:alias` covers all three of Go's renaming forms and they are not
   interchangeable: a name rebinds the package, `_` imports for side effects
   ONLY and makes the identifier unavailable, `.` dumps the package's exports
   into file scope. Dropping it does not produce a cosmetic difference, it
   produces a different program, or one that no longer compiles.

   `:group` is the 0-based index of the blank-line-separated block the import
   sat in. gofmt sorts WITHIN a group and never regroups, so the stdlib /
   module split real Go files carry is the author's, and preserving it is the
   difference between a diff that shows one changed line and one that shows
   the whole header."
  [:map
   [:path [:string {:min 1}]]
   [:alias {:optional true} [:string {:min 1}]]
   [:doc {:optional true} :string]
   [:comment {:optional true} :string]
   [:group {:optional true} [:int {:min 0}]]])

(def Import
  "An import entry: a bare path, or an ImportSpec when there is more to say.

   Two spellings for one thing, because the bare path is what a caller
   EMITTING a new file writes and it is the overwhelmingly common case. The
   renderer normalises, so a caller never has to choose."
  [:or [:string {:min 1}] ImportSpec])

(def File
  "A whole Go source file.

   `:imports` carry alias, doc, line comment and blank-line grouping, and
   `:import-paren?` records whether a lone import was parenthesised — the one
   thing gofmt keeps either way and so cannot be inferred. Together they make
   the import header round-trip, which is what stops an edit anywhere in a
   file from rewriting a header nobody touched.

   The renderer still SORTS within a group, because gofmt does, so import
   order inside a group is never the author's problem.

   `(render-file (parse src))` returning `src` is a law the tier now owes and
   `hive-shape.lang.tck` checks: `:render/parse-round-trips`. Anything this
   schema cannot hold is deleted by the next rewrite that passes through it.
   To change an existing file, splicing through `hive-shape-go.edit` is still
   preferred — it preserves every byte it does not replace, whatever the
   vocabulary covers."
  [:map
   [:package GoIdentifier]
   [:doc {:optional true} :string]
   [:imports {:optional true} [:vector Import]]
   [:import-paren? {:optional true} :boolean]
   [:decls [:vector Node]]])

;; =============================================================================
;; Predicates
;; =============================================================================

(def node? (m/validator Node))
(def file? (m/validator File))

(defn explain-node
  "Nil when valid, a malli explanation otherwise."
  [node]
  (m/explain Node node))

(defn explain-file
  [f]
  (m/explain File f))
