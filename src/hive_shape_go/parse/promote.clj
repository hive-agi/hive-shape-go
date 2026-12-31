(ns hive-shape-go.parse.promote
  "Generic go/ast tree -> hive-shape-go form-data. Pure.

   Three multimethods, one per stratum, mirroring the three the renderer
   already has. The set of Go syntax forms is open, so a vocabulary wave adds
   a method here and never edits a case.

   THE ORACLE. Every promotion is checked against the ast node's OWN source
   text before it is accepted: a candidate that does not render back to the
   bytes it came from is discarded in favour of raw source. So

     (render (promote decl)) = decl

   holds for every declaration by construction, whatever the vocabulary
   currently covers, and growing the vocabulary can only move a node from
   raw to structured. The check costs a render per node per level."
  (:require [clojure.string :as str]
            [hive-shape-go.render :as render]
            [hive-shape-go.schema :as schema]))

(declare expr stmt decl comment-body promote-decl)

;; =============================================================================
;; Reading the generic tree
;; =============================================================================

(defn- ident-name
  [n]
  (when (= "Ident" (:k n)) (:Name n)))

(defn- type-text
  "A type expression is carried as TEXT, which is what GoType is."
  [n]
  (when n (:src n)))

(defn- doc-text
  "A CommentGroup -> the comment BODY the renderer re-marks."
  [group]
  (when-let [lines (seq (:List group))]
    (comment-body (str/join "\n" (map #(or (:Text %) "") lines)))))

(defn- field-params
  "A FieldList -> [Param]. `(to, subject, body string)` is one field with
   three names, which is exactly the shape Param already models."
  [field-list]
  (mapv (fn [{:keys [Names Type]}]
          (let [t (type-text Type)]
            (cond
              (< 1 (count Names)) {:names (mapv :Name Names) :type t}
              (= 1 (count Names)) {:name (:Name (first Names)) :type t}
              :else {:type t})))
        (:List field-list)))

(defn- field-results
  "A result FieldList -> [Result].

   An unnamed result is its type alone, which is how Go writes the common
   case; a NAMED result keeps the `Param` shape `field-params` already
   produces, so the two lists have one reader between them."
  [field-list]
  (mapv (fn [{:keys [name names type] :as p}] (if (or name names) p type))
        (field-params field-list)))

(defn- comment-body
  "`// ...` lines -> the BODY the renderer re-marks.

   At most one SPACE is removed after the marker, and never a tab. Go's doc
   comments give both meanings: `//\tx` marks a code block and `//  1.` marks
   a list item, so stripping all leading whitespace and re-adding one space
   rewrites what godoc reads. `render/comment-lines` is the exact inverse.

   Only `//` is unwrapped. A block comment survives with its `/* */` intact,
   renders as `// /* ... */`, and the oracle demotes the enclosing declaration
   to raw, which is the honest answer for a spelling the vocabulary cannot
   hold."
  [text]
  (->> (str/split-lines (or text ""))
       (map #(str/replace % #"^[ \t]*// ?" ""))
       (str/join "\n")))

(defn- comment-node
  "A comment group as a node, carrying its own spelling where that differs
   from the canonical one.

   `//set up` and `// set up` are both gofmt fixpoints and both strip to the
   body `set up`, so the body alone cannot say which the author wrote; the
   same holds for `// \tx` against `//\tx`. Rather than change what `:text`
   means for every consumer that builds a comment by hand, the DEVIATION is
   recorded: `:raw` holds the author's lines and is present only when they are
   not what `render/marker-lines` would produce. Same shape as `:paren?` and
   `:inline-body?` — only the non-default spelling is carried."
  [{:keys [text]}]
  (let [body (comment-body text)
        ;; leading indentation is the renderer's, supplied from `:depth`, so
        ;; the comparison starts at the marker
        authors (mapv #(str/replace % #"^[ \t]+" "")
                      (str/split-lines (or text "")))]
    (cond-> {:go/kind :go/comment :text body}
      (not= authors (render/marker-lines body)) (assoc :raw authors))))

(defn- laid-out
  "[ast item] + [comment] -> [node], in the order the author wrote them.

   Statements in a body and FIELDS in a struct lay out by the same two rules,
   so they share one implementation and `->node` is the only difference. gofmt
   ends an alignment block at a blank line or a comment line, which is why a
   struct that loses its interior comments also loses the author's columns.

   Two things the renderer cannot recover on its own are restored here, and
   both for the same reason: it emits from a value and holds no source
   positions, while gofmt normalises neither away.

   BLANK LINES. A gap between one item's end line and the next one's start
   line is a paragraph break the author wrote. A run of them collapses to one,
   which is what gofmt does.

   Whether a gap ADJACENT TO A BRACE survives is not a single rule, and
   assuming it was cost 24 declarations in the probe corpus. Measured against
   gofmt 1.26.2:

       func f() {          type S struct {         const (
                                                              <- stripped
           x := 1              A int                   X = 1
                                                              <- stripped
       }                   }                       )
       ^ both kept         ^ both stripped         ^ both stripped

   So a STATEMENT block keeps them and a DECLARATION body does not. `bounds`
   is therefore passed only by the statement callers, as `{:open :close}`, the
   lines the braces stand on; without it the leading and trailing gaps are not
   produced at all, which is the declaration behaviour.

   COMMENTS. A comment is not an ast node and hangs off the FILE, so the
   serializer republishes each block's own list and this claims only the ones
   standing in a GAP between two of this block's items. A comment nested
   inside a child overlaps that child's extent and is claimed by the child's
   own block instead; a comment sharing a line with an item is not in a gap at
   all is that item's TRAILING comment and is attached to it as `:comment`,
   which the renderer lays out as a column the way gofmt aligns the comments
   of consecutive statements. A comment sharing a line with something the item
   cannot carry is simply not attached, and the item demotes honestly rather
   than deleting it.

   An item's extent is measured off its `:src`, NOT off its `:line`. The
   serializer reports `:line` from the node's own position, which starts AFTER
   an attached doc comment, while `:src` includes that comment. Reading the
   start from `:line` therefore leaves a doc comment sitting in an apparent
   gap, and it is emitted twice: once by the item that owns it and once as a
   `:go/comment` here."
  ([asts comments ->node] (laid-out asts comments ->node nil))
  ([asts comments ->node bounds]
   (let [extent (fn [{:keys [src line endLine]}]
                  ;; A node with no extent at all is legal input: the promotion
                  ;; is driven by hand-written fixtures as well as by the
                  ;; serializer, and layout is the one thing such a fixture
                  ;; cannot state. It claims a single line and no gap.
                  (if endLine
                    [(- endLine (dec (count (str/split-lines (or src ""))))) endLine]
                    [line line]))
         extents (mapv extent asts)
         in-gap? (fn [{:keys [line endLine]}]
                   (and line endLine
                        (every? (fn [[s e]] (or (< endLine s) (> line e))) extents)))
        ;; A comment that is NOT in a gap and starts on an item's own first
        ;; line is that item's trailing comment. Keyed by line, because that
        ;; is the only thing relating the two: a comment is not an ast node
        ;; and go/ast hangs it off the file, not off the statement.
         trailing (into {} (comp (remove in-gap?)
                                 (map (juxt :line #(comment-body (:text %)))))
                        comments)
         items (->> (concat (map (fn [a] (let [[s e] (extent a)]
                                           {:line s :endLine e :ast a}))
                                 asts)
                            (->> comments
                                 (filter in-gap?)
                                 (map #(assoc (select-keys % [:line :endLine]) :comment %))))
                    (sort-by :line)
                    vec)
         blank {:go/kind :go/blank}
         gap? (fn [before after] (and before after (> after (inc before))))
         nodes (into []
                     (mapcat (fn [[prev it]]
                               (let [node (if-let [a (:ast it)]
                                            (let [n (->node a)
                                                  note (trailing (:line a))]
                                              (if (and note (map? n) (not (:comment n)))
                                                (assoc n :comment note)
                                                n))
                                            (comment-node (:comment it)))]
                                 (if (gap? (:endLine prev) (:line it))
                                   [blank node]
                                   [node]))))
                     (map vector (cons nil items) items))]
     (if-let [{:keys [open close]} bounds]
       (cond-> nodes
         ;; An EMPTY block whose braces are two lines apart holds one blank and
         ;; nothing else, and gofmt keeps that too.
         (if (seq items) (gap? open (:line (first items))) (gap? open close))
         (->> (into [blank]))
         (and (seq items) (gap? (:endLine (peek items)) close))
         (conj blank))
       nodes))))

(defn- head-comment
  "The line comment standing on a block's OPENING line: `if x { // why`.

   It belongs to the statement that owns the block, not to the body: the body
   would place it on a line of its own, one deeper, which is a different
   program layout and one gofmt is a fixpoint on, so it never gets corrected."
  [block]
  (some (fn [c] (when (= (:line c) (:line block)) (comment-body (:text c))))
        (:comments block)))

(defn- block-stmts
  [block]
  (laid-out (:List block)
            (remove #(= (:line %) (:line block)) (:comments block))
            stmt
            ;; A statement block keeps a blank line adjacent to either brace,
            ;; unlike a struct or a spec block. See `laid-out`.
            (when (and (:line block) (:endLine block))
              {:open (:line block) :close (:endLine block)})))

;; =============================================================================
;; Expressions
;; =============================================================================

(defmulti promote-expr
  "Expression ast node -> candidate form-data, or nil for `no method`.
   nil is not a failure: the caller substitutes raw source."
  :k)

(defmethod promote-expr :default [_] nil)

(defmethod promote-expr "Ident"
  [{:keys [Name]}]
  {:go/kind :go/ident :name Name})

(defmethod promote-expr "BasicLit"
  [{:keys [Kind Value]}]
  ;; Only the literal spellings whose Clojure value renders back to the same
  ;; bytes. A char, an imaginary, a raw or escaped string is left to raw,
  ;; which reproduces the author's spelling rather than a normalisation of it.
  (case Kind
    "INT" (when-let [n (parse-long Value)] {:go/kind :go/lit :value n})
    "FLOAT" (when-let [n (parse-double Value)] {:go/kind :go/lit :value n})
    "STRING" (when (and (str/starts-with? Value "\"")
                        (str/ends-with? Value "\"")
                        (not (str/includes? Value "\\")))
               {:go/kind :go/lit :value (subs Value 1 (dec (count Value)))})
    nil))

(defmethod promote-expr "SelectorExpr"
  [{:keys [X Sel]}]
  (when-let [field (ident-name Sel)]
    {:go/kind :go/selector :target (expr X) :field field}))

(defmethod promote-expr "CallExpr"
  [{:keys [Fun Args]}]
  {:go/kind :go/call :fn (expr Fun) :args (mapv expr Args)})

(defmethod promote-expr "BinaryExpr"
  [{:keys [Op X Y]}]
  ;; `a +\n\tb` and `a + b` are both gofmt fixpoints, so the break is the
  ;; author's and only the node can carry it. Read off the extent, like
  ;; `:multiline?` on a composite literal.
  (cond-> {:go/kind :go/binary :op Op :left (expr X) :right (expr Y)}
    (and (:endLine X) (:line Y) (> (:line Y) (:endLine X)))
    (assoc :break? true)))

(defmethod promote-expr "UnaryExpr"
  [{:keys [Op X]}]
  {:go/kind :go/unary :op Op :operand (expr X)})

(defmethod promote-expr "CompositeLit"
  [{:keys [Type Elts line endLine]}]
  ;; The node spans more than one line exactly when the author broke it, and
  ;; gofmt keeps whichever spelling it finds. Nothing but the node can carry
  ;; that, so the layout is read off the extent here rather than guessed by the
  ;; renderer, which has no positions.
  (cond-> {:go/kind :go/composite :elements (mapv expr Elts)}
    Type (assoc :type (type-text Type))
    (and (seq Elts) (not= line endLine)) (assoc :multiline? true)))

(defmethod promote-expr "IndexExpr"
  [{:keys [X Index]}]
  {:go/kind :go/index :target (expr X) :index (expr Index)})

(defmethod promote-expr "IndexListExpr"
  [{:keys [X Indices]}]
  {:go/kind :go/index-list :target (expr X) :indices (mapv expr Indices)})

(defmethod promote-expr "SliceExpr"
  [{:keys [X Low High Max]}]
  (cond-> {:go/kind :go/slice :target (expr X)}
    Low (assoc :low (expr Low))
    High (assoc :high (expr High))
    Max (assoc :max (expr Max))))

(defmethod promote-expr "StarExpr"
  [{:keys [X]}]
  ;; A dereference is a unary expression and the vocabulary already has one.
  ;; go/ast spells it as its own node; that is a parser detail, not a second
  ;; kind for this schema to carry.
  {:go/kind :go/unary :op "*" :operand (expr X)})

(defmethod promote-expr "TypeAssertExpr"
  [{:keys [X Type]}]
  ;; A nil Type is `x.(type)`, which is legal ONLY as a type switch's tag. The
  ;; vocabulary has no type switch, so refusing here demotes to raw rather than
  ;; emitting an assertion that does not parse.
  (when Type
    {:go/kind :go/type-assert :target (expr X) :type (type-text Type)}))

;; A type standing in EXPRESSION position: `make([]byte, n)`, `new(map[k]v)`,
;; a conversion target. Carried as text, which is what every other type in this
;; schema is.
;;
;; Written out one method per ast kind rather than generated in a loop: the
;; vocabulary is the thing this project indexes, and a `doseq` that calls
;; `defmethod` hides every kind it registers from carto and from clj-kondo.
(defn- type-expr [n] {:go/kind :go/type-expr :type (:src n)})

(defmethod promote-expr "ArrayType" [n] (type-expr n))
(defmethod promote-expr "MapType" [n] (type-expr n))
(defmethod promote-expr "ChanType" [n] (type-expr n))
(defmethod promote-expr "FuncType" [n] (type-expr n))
(defmethod promote-expr "Ellipsis" [n] (type-expr n))

(defmethod promote-expr "KeyValueExpr"
  [{:keys [Key Value]}]
  {:go/kind :go/key-value :key (expr Key) :value (expr Value)})

(defn- body-spelling
  "nil, true or false: the layout slot a body needs, or none.

   Read off the extent, like `:go/composite`'s `:multiline?` and for the same
   reason: gofmt is a fixpoint on `func f() int { return 1 }` AND on its
   expanded spelling, so it normalises neither and the renderer, which holds
   no positions, can only know which one the author wrote if the node says.

   Only the NON-default spelling is recorded. An empty body renders `{}`
   unless told otherwise, so an expanded empty one is the case worth carrying;
   a non-empty body renders expanded, so a one-line one is. A node with no
   extent at all (a hand-written fixture) asks for neither."
  [block]
  (let [one-line? (= (:line block) (:endLine block))]
    (cond
      (nil? (:line block)) nil
      one-line? true
      (empty? (:List block)) false
      :else nil)))

(defmethod promote-expr "FuncLit"
  [{:keys [Type Body]}]
  (let [spelling (body-spelling Body)]
    (cond-> {:go/kind :go/func-lit
             :params (field-params (:Params Type))
             :results (field-results (:Results Type))
             :body (block-stmts Body)}
      (some? spelling) (assoc :inline-body? spelling))))

;; =============================================================================
;; Statements
;; =============================================================================

(defmulti promote-stmt :k)

(defmethod promote-stmt "ForStmt"
  [{:keys [Init Cond Post Body]}]
  (cond-> {:go/kind :go/for :body (block-stmts Body)}
    (head-comment Body) (assoc :comment (head-comment Body))
    Init (assoc :init (stmt Init))
    Cond (assoc :cond (expr Cond))
    Post (assoc :post (stmt Post))))

(defmethod promote-stmt "RangeStmt"
  [{:keys [Key Value Tok X Body]}]
  ;; `for range x` carries token.ILLEGAL, which is not an assignment operator
  ;; and must not be spelled as one. Only the two real tokens are kept.
  (cond-> {:go/kind :go/range :coll (expr X) :body (block-stmts Body)}
    (head-comment Body) (assoc :comment (head-comment Body))
    Key (assoc :key (expr Key))
    Value (assoc :value (expr Value))
    (contains? #{"=" ":="} Tok) (assoc :op Tok)))

(defmethod promote-stmt "SwitchStmt"
  [{:keys [Init Tag Body]}]
  ;; A CaseClause is not a statement in this vocabulary, so it is read here
  ;; rather than dispatched. Its parts still go through `expr` and `stmt`, so
  ;; the oracle checks them; the clause itself has no standalone rendering to
  ;; be checked against.
  (cond-> {:go/kind :go/switch
           :cases (mapv (fn [{:keys [List comments] clause-body :Body}]
                          (cond-> {:body (laid-out clause-body comments stmt)}
                            (seq List) (assoc :values (mapv expr List))))
                        (:List Body))}
    (head-comment Body) (assoc :comment (head-comment Body))
    Init (assoc :init (stmt Init))
    Tag (assoc :tag (expr Tag))))

(defmethod promote-stmt "EmptyStmt"
  [{:keys [Implicit]}]
  (cond-> {:go/kind :go/empty-stmt}
    Implicit (assoc :implicit? true)))

(defmethod promote-stmt "SendStmt"
  [{:keys [Chan Value]}]
  {:go/kind :go/send :chan (expr Chan) :value (expr Value)})

(defmethod promote-stmt "LabeledStmt"
  [{:keys [Label Stmt]}]
  {:go/kind :go/label :label (ident-name Label) :stmt (stmt Stmt)})

(defmethod promote-stmt "SelectStmt"
  [{:keys [Body]}]
  {:go/kind :go/select
   :cases (mapv (fn [{:keys [Comm comments] clause-body :Body}]
                  (cond-> {:body (laid-out clause-body comments stmt)}
                    Comm (assoc :comm (stmt Comm))))
                (:List Body))})

(defmethod promote-stmt "TypeSwitchStmt"
  [{:keys [Init Assign Body]}]
  ;; `Assign` is the whole `x := y.(type)` or the bare `y.(type)`. The type
  ;; assertion inside it carries NO type, which `promote-expr` refuses on
  ;; purpose because it is legal in this position alone; the subject is read
  ;; out of it here rather than promoted through that path.
  (let [assert-node (case (:k Assign)
                      "AssignStmt" (first (:Rhs Assign))
                      "ExprStmt" (:X Assign)
                      nil)
        bind (when (= "AssignStmt" (:k Assign))
               (ident-name (first (:Lhs Assign))))]
    (when (and assert-node (= "TypeAssertExpr" (:k assert-node)) (nil? (:Type assert-node)))
      (cond-> {:go/kind :go/type-switch
               :subject (expr (:X assert-node))
               :cases (mapv (fn [{:keys [List comments] clause-body :Body}]
                              (cond-> {:body (laid-out clause-body comments stmt)}
                                (seq List) (assoc :types (mapv type-text List))))
                            (:List Body))}
        Init (assoc :init (stmt Init))
        bind (assoc :bind bind)))))

(defmethod promote-stmt "BranchStmt"
  [{:keys [Tok Label]}]
  (cond-> {:go/kind :go/branch :op Tok}
    Label (assoc :label (ident-name Label))))

(defmethod promote-stmt "IncDecStmt"
  [{:keys [Tok X]}]
  {:go/kind :go/inc-dec :op Tok :operand (expr X)})

(defmethod promote-stmt "DeferStmt"
  [{:keys [Call]}]
  {:go/kind :go/defer :call (expr Call)})

(defmethod promote-stmt "GoStmt"
  [{:keys [Call]}]
  {:go/kind :go/go :call (expr Call)})

(defmethod promote-stmt :default [_] nil)

(defmethod promote-stmt "ReturnStmt"
  [{:keys [Results]}]
  {:go/kind :go/return :values (mapv expr Results)})

(defmethod promote-stmt "ExprStmt"
  [{:keys [X]}]
  {:go/kind :go/expr-stmt :expr (expr X)})

(defmethod promote-stmt "AssignStmt"
  [{:keys [Lhs Tok Rhs]}]
  ;; `x :=\n\ty` and `x := y` are both gofmt fixpoints, the same layout fact
  ;; `:break?` carries on a binary expression. Measured off the extent: the
  ;; first right-hand operand starts on a line after the last left-hand one
  ;; ends.
  (cond-> {:go/kind :go/assign :lhs (mapv expr Lhs) :op Tok :rhs (mapv expr Rhs)}
    (let [l (peek (vec Lhs)) r (first Rhs)]
      (and (:endLine l) (:line r) (> (:line r) (:endLine l))))
    (assoc :break? true)))

(defmethod promote-stmt "IfStmt"
  [{:keys [Init Cond Body Else]}]
  (cond-> {:go/kind :go/if :cond (expr Cond) :then (block-stmts Body)}
    (head-comment Body) (assoc :comment (head-comment Body))
    Init (assoc :init (stmt Init))
    ;; `else if` is ONE chained statement to the renderer, not a nested block,
    ;; so it arrives as a single-element else.
    Else (assoc :else (if (= "BlockStmt" (:k Else))
                        (block-stmts Else)
                        [(stmt Else)]))))

(defmethod promote-stmt "DeclStmt"
  [{:keys [Decl]}]
  ;; An inner var/const/type is the SAME node as the top-level one; the schema
  ;; references one definition from both strata and this delegates the same way.
  ;;
  ;; `promote-decl` rather than `decl`, so the declaration is judged once,
  ;; against the STATEMENT's own bytes. Checking it against the inner
  ;; declaration's as well buys nothing and can disagree: the two `:src`
  ;; values differ whenever go/printer's range for the DeclStmt does not
  ;; reach the doc comment above it. When they differ the statement demotes,
  ;; which is the honest answer; the enclosing block then claims the comment
  ;; as a gap comment and nothing is lost.
  (promote-decl Decl))

;; =============================================================================
;; Declarations
;; =============================================================================

(defmulti promote-decl :k)

(defmethod promote-decl :default [_] nil)

(defmethod promote-decl "FuncDecl"
  [{:keys [Name Doc Recv Type Body]}]
  (let [recv (first (:List Recv))
        spelling (body-spelling Body)]
    (cond-> {:go/kind :go/func
             :name (ident-name Name)
             :params (field-params (:Params Type))
             :results (field-results (:Results Type))}
      ;; NO body is not an EMPTY body. `func f()` with nothing after it
      ;; declares a function implemented elsewhere, in assembly or by a linker
      ;; directive; rendering `{}` for it defines an empty one instead, which
      ;; is a different program. `:body` is optional in the schema for exactly
      ;; this, so the slot is omitted rather than filled with `[]`.
      Body (assoc :body (block-stmts Body))
      (doc-text Doc) (assoc :doc (doc-text Doc))
      (head-comment Body) (assoc :comment (head-comment Body))
      ;; `[T any]` as written, brackets included. A generic function whose
      ;; parameters were dropped renders as a DIFFERENT function that happens
      ;; to compile, which is exactly the silent rewrite the oracle exists to
      ;; refuse.
      (:TypeParams Type) (assoc :type-params (type-text (:TypeParams Type)))
      (some? spelling) (assoc :inline-body? spelling)
      recv (assoc :recv (cond-> {:type (type-text (:Type recv))}
                          (seq (:Names recv))
                          (assoc :name (ident-name (first (:Names recv)))))))))

(defn- struct-field
  "One `ast.Field` inside a struct.

   An EMBEDDED field has no `Names` and its type IS its name, so `:name` is
   omitted rather than faked. A trailing `// ...` is a `Comment` group hanging
   off the field, and it is carried because gofmt aligns it into a column and
   normalises neither its presence nor its absence."
  [{:keys [Names Type Tag Comment]}]
  (cond-> {:type (type-text Type)}
    (< 1 (count Names)) (assoc :names (mapv :Name Names))
    (= 1 (count Names)) (assoc :name (ident-name (first Names)))
    Tag (assoc :tag (:src Tag))
    (doc-text Comment) (assoc :comment (doc-text Comment))))

(defn- interface-entry
  "One `ast.Field` inside an interface.

   No `Names` means an EMBEDDED interface, whose whole content is its type.
   Reading it as a method produced `()`, a nameless zero-argument method,
   which is a different interface that happens to compile."
  [{:keys [Names Type Comment]}]
  ;; No `:doc`, unlike a spec. go/printer cannot print an `ast.Field` at all,
  ;; so its `:src` starts at the name and the doc comment above it falls in
  ;; the gap BETWEEN entries, where `laid-out` claims it. Reading it here too
  ;; would emit it twice.
  (cond-> (if (seq Names)
            {:name (ident-name (first Names))
             :params (field-params (:Params Type))
             :results (field-results (:Results Type))}
            {:type (type-text Type)})
    (doc-text Comment) (assoc :comment (doc-text Comment))))

(defn- type-spec
  [doc {:keys [Name Type TypeParams Comment alias]}]
  (let [nm (ident-name Name)
        params (type-text TypeParams)]
    (case (:k Type)
      "StructType"
      (cond-> {:go/kind :go/struct
               :name nm
               :fields (laid-out (:List (:Fields Type))
                                 (:comments (:Fields Type))
                                 struct-field)}
        doc (assoc :doc doc)
        params (assoc :type-params params)
        ;; `struct{}` and `struct {\n}` are both gofmt fixpoints, the same
        ;; layout fact an empty function body carries.
        (some? (body-spelling (:Fields Type)))
        (assoc :inline-body? (body-spelling (:Fields Type))))

      "InterfaceType"
      (cond-> {:go/kind :go/interface
               :name nm
               :methods (laid-out (:List (:Methods Type))
                                  (:comments (:Methods Type))
                                  interface-entry)}
        doc (assoc :doc doc)
        params (assoc :type-params params)
        (some? (body-spelling (:Methods Type)))
        (assoc :inline-body? (body-spelling (:Methods Type))))

      ;; `alias` is the serialized `TypeSpec.Assign`, and it is SEMANTICS, not
      ;; layout: `type X = Y` is an alias for Y, `type X Y` is a distinct type
      ;; with Y's underlying type.
      (cond-> {:go/kind :go/type-alias :name nm :type (type-text Type)}
        doc (assoc :doc doc)
        params (assoc :type-params params)
        alias (assoc :alias? true)
        (doc-text Comment) (assoc :comment (doc-text Comment))))))

(defn- value-spec
  [doc {:keys [Names Type Values Comment]}]
  (cond-> {:go/kind :go/var :name (ident-name (first Names))}
    doc (assoc :doc doc)
    Type (assoc :type (type-text Type))
    (doc-text Comment) (assoc :comment (doc-text Comment))
    (seq Values) (assoc :value (expr (first Values)))))

(defn- value-spec-entry
  "One `ValueSpec` inside a `const (` or `var (` group.

   `Values` may be empty: a const spec that elides its expression inherits the
   previous one, which is how an `iota` run is written. A spec may also name
   SEVERAL identifiers, `var last, wn int`, which is why the name slot has the
   same two shapes a parameter does."
  [{:keys [Names Type Values Comment Doc]}]
  (cond-> {}
    (doc-text Doc) (assoc :doc (doc-text Doc))
    (< 1 (count Names)) (assoc :names (mapv :Name Names))
    (= 1 (count Names)) (assoc :name (ident-name (first Names)))
    Type (assoc :type (type-text Type))
    (seq Values) (assoc :value (expr (first Values)))
    (doc-text Comment) (assoc :comment (doc-text Comment))))

(defn- spec-block
  [kind doc paren? specs comments]
  ;; A group lays out like a struct body: gofmt ends an alignment block at a
  ;; blank line or a comment line, so a group whose interior comments were
  ;; dropped also loses the author's columns, and every spec in it re-aligns
  ;; against a run it was never part of.
  (cond-> {:go/kind kind :specs (laid-out specs comments value-spec-entry)}
    doc (assoc :doc doc)
    (not paren?) (assoc :paren? false)))

(defmethod promote-decl "GenDecl"
  [{:keys [Tok Doc Specs paren comments]}]
  (let [doc (doc-text Doc)
        one (when (= 1 (count Specs)) (first Specs))]
    (case Tok
      "const" (spec-block :go/const-block doc paren Specs comments)

      ;; A `var` with one spec, one name and no parentheses keeps the
      ;; `:go/var` kind it has always had, which is the shape every emitter in
      ;; this fleet writes. Anything else, a group or several names, is a spec
      ;; block. The two never produce the same text for the same input, so
      ;; there is no second spelling of one declaration.
      "var" (if (and one (not paren) (= 1 (count (:Names one))))
              (value-spec doc one)
              (spec-block :go/var-block doc paren Specs comments))

      ;; A `type (` group holds specs that are each a declaration KIND of
      ;; their own, so unlike a const or var group its node carries NODES
      ;; rather than spec cells: an alias, a defined type, a struct and an
      ;; interface can stand side by side in one group.
      "type" (cond
               (and one (not paren)) (type-spec doc one)
               paren (cond-> {:go/kind :go/type-block
                              :specs (laid-out Specs comments
                                               #(type-spec (doc-text (:Doc %)) %))}
                       doc (assoc :doc doc)))
      nil)))

;; =============================================================================
;; The oracle
;; =============================================================================

(def ^:private raw-kind
  {:expr :go/raw :stmt :go/raw-stmt :decl :go/raw-stmt})

(defn- raw
  [stratum ast]
  {:go/kind (raw-kind stratum) :source (or (:src ast) "")})

(defn- faithful?
  "The candidate must be a valid node AND render back to the bytes it came
   from. Both halves matter: a schema-valid node that renders differently is
   still a silent rewrite of the author's code."
  [node ast]
  (and (schema/node? node)
       (= (:src ast)
          (try (render/render node) (catch Throwable _ ::unrenderable)))))

(defn- checked
  [promote-fn stratum ast]
  (if (str/blank? (:src ast))
    (raw stratum ast)
    (let [candidate (try (promote-fn ast) (catch Throwable _ nil))]
      (if (and candidate (faithful? candidate ast))
        candidate
        (raw stratum ast)))))

(defn expr [ast] (checked promote-expr :expr ast))
(defn stmt [ast] (checked promote-stmt :stmt ast))
(defn decl [ast] (checked promote-decl :decl ast))

(defn doc
  "A CommentGroup -> the comment BODY the renderer re-marks, or nil.

   The same unwrapping every declaration's doc comment already goes through,
   exposed for the one comment group that hangs off the FILE rather than off a
   declaration: the package doc."
  [group]
  (doc-text group))

(defn structured?
  "True iff `node` is modelled rather than spliced. The coverage measure: a
   corpus's ratio of these is what a vocabulary wave moves."
  [node]
  (not (contains? #{:go/raw :go/raw-stmt} (:go/kind node))))
