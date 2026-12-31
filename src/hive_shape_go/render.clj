;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.render
  "Go form-data to gofmt-clean Go source, in one pass.

   The counterpart of `hive-shape.kernel.emit`, and it stands in the same
   relation to its formatter. cljfmt is the ORACLE kernel.emit is checked
   against, never a dependency it calls; gofmt is that for this namespace. The
   law is the same shape:

     fixpoint   (gofmt (render form)) = (render form)

   which is what licenses rendering without shelling out to gofmt on every
   call. gofmt appears in the test alias and nowhere else.

   WHICH ROUND-TRIP LAW THIS LIBRARY OWES

   Three laws are in play and they are not the same law:

     FIXPOINT    (gofmt (render-file f))  = (render-file f)   OWED
     DECL TRIP   (replace-decl s ln (text-of s ln)) = s       OWED
     FILE TRIP   (render-file (parse s))  = s                 OWED

   The edit path never re-renders a file. `edit/replace-decl` splices a line
   range into the ORIGINAL source, so every byte outside the replaced
   declaration survives untouched, whatever this namespace can or cannot
   model. Splicing remains the preferred way to change an existing file.

   FILE TRIP is owed as of 0.2.0 and holds 8 of 8 on the acme-go corpus, where
   it held 1 of 8 before `File` could carry a package doc comment and an
   import's spelling. What a vocabulary cannot hold, a rewrite passing through
   it DELETES, so the law is the gate on every future extension of `File`
   rather than a property of the emit path alone.

   Within a group imports are still SORTED, because gofmt sorts them; the
   blank-line split BETWEEN groups is the author's and is preserved.

   `dev/law_probe.clj` measures all three. Rationale: hive memory, tag
   `shape-go-law-scope`.

   Two strata, because Go is not homoiconic and its two kinds of node lay out
   differently:

     render-expr   node -> String, inline
     render-stmt   node -> [Line], each carrying its own depth

   A Line is one of
     {:depth n :text \"...\"}        plain
     {:depth n :cols [\"a\" \"b\"]}    alignable
     {:blank true}                   a blank line

   Alignment is why lines are data rather than text. gofmt pads a RUN of
   consecutive struct fields or const specs into columns, and the width of
   that padding is a property of the whole run, which a single-node renderer
   cannot know. `layout` closes over the run and resolves it.

   Measured, not remembered (gofmt 1.26.2): indentation is TABS, one per
   depth; alignment padding is SPACES; a column is padded to the run's widest
   entry PLUS ONE; imports are sorted; interface methods are NOT aligned."
  (:require [clojure.string :as str]
            [hive-shape-go.go-spec :as spec]))

;; =============================================================================
;; Layout
;; =============================================================================

(def ^:const indent-unit
  "One level of Go indentation. A tab, which is what gofmt emits."
  "\t")

(defn- blank-line? [line] (:blank line))
(defn- aligned-line? [line] (contains? line :cols))

(defn- pad-to
  [^String s width]
  (str s (apply str (repeat (- width (count s)) \space))))

(defn- align-run
  "Resolve one run of alignable lines into plain text lines.

   Every column but the last is padded to the widest entry plus one. The last
   column of a line is never padded, so no line carries trailing whitespace.

   Each COLUMN is aligned independently, over its own maximal block of
   consecutive lines, which is text/tabwriter's rule and therefore gofmt's:

     - a trailing cell is not part of an aligned column, so a line whose cell
       at position i is its last one contributes nothing to column i's width
       AND ENDS column i's block
     - a line with no cell there at all ends it too

   Both halves are visible in one struct:

       Level0 int
       Embed0
       *Embed0a
       *Embed0b `json:\"e,omitempty\"` // treated as named
       Embed0c  `json:\"-\"`           // ignored

   `int` ends its line, so `Level0` is alone in its block and is padded to its
   own width. `Embed0` and `*Embed0a` have no second cell, which ends the
   block. The last two lines then align against each other and nothing else.
   Measuring one width per column over the whole run pads `Level0` out to
   `*Embed0b`, which gofmt rewrites."
  [run]
  (let [rows (mapv :cols run)
        n (count rows)
        col-count (apply max (map count rows))
        interior? (fn [r i] (< (inc i) (count (nth rows r))))
        ;; widths[row][col]: 0 where the cell is last on its line, or absent.
        widths (reduce
                (fn [widths i]
                  (loop [start 0 widths widths]
                    (cond
                      (>= start n) widths
                      (not (interior? start i)) (recur (inc start) widths)
                      :else
                      (let [end (loop [e start]
                                  (if (and (< e n) (interior? e i)) (recur (inc e)) e))
                            w (inc (apply max (map #(count (nth (nth rows %) i))
                                                   (range start end))))]
                        (recur end
                               (reduce #(assoc-in %1 [%2 i] w) widths (range start end)))))))
                (vec (repeat n (vec (repeat (max 1 col-count) 0))))
                (range (dec col-count)))]
    (vec
     (map-indexed
      (fn [r line]
        (let [cols (:cols line)
              last-i (dec (count cols))
              text (->> (map-indexed
                         (fn [i c]
                           (if (= i last-i) c (pad-to c (get-in widths [r i] 0))))
                         cols)
                        (apply str)
                        str/trimr)]
          {:depth (:depth line) :text text}))
      run))))

(defn- resolve-alignment
  "Replace every maximal run of alignable lines at one depth with plain lines."
  [lines]
  (loop [remaining (seq lines) out []]
    (if-not remaining
      out
      (let [line (first remaining)]
        (if-not (aligned-line? line)
          (recur (next remaining) (conj out line))
          (let [depth (:depth line)
                run (take-while #(and (aligned-line? %) (= depth (:depth %)))
                                remaining)]
            (recur (seq (drop (count run) remaining))
                   (into out (align-run (vec run))))))))))

(defn- indent-embedded
  "Indent every line of one Line's text by `pad`, EXCEPT the interior of a raw
   string literal.

   A Line's `:text` may hold newlines for two different reasons and they need
   opposite treatment. A function literal is an expression with a body: it
   renders as a block at depth 0 and every embedded line takes the enclosing
   depth, so the block's own indentation rides on top. A raw string literal is
   DATA: its interior newlines and leading whitespace are the value, and
   indenting them changes what the program means.

   Go's raw strings cannot contain a backtick and have no escapes, so counting
   backticks decides which lines are interior. A backtick inside an
   interpreted string or a comment can fool that count, and the answer is then
   a render that does not match the declaration's own bytes, which the oracle
   refuses: the promotion demotes to raw and the author's text survives. The
   heuristic can cost coverage; it cannot corrupt a round trip."
  [pad text]
  (first
   (reduce (fn [[out raw?] l]
             [(conj out (cond raw? l
                              (str/blank? l) ""
                              :else (str pad l)))
              (odd? (+ (if raw? 1 0) (count (filter #(= \` %) l))))])
           [[] false]
           (str/split-lines text))))

(defn layout
  "[Line] -> source text. Resolves alignment runs, then indents."
  [lines]
  (->> (resolve-alignment lines)
       (mapcat (fn [line]
                 (cond
                   (blank-line? line) [""]
                   (str/blank? (:text line)) [""]
                   :else
                   (indent-embedded (apply str (repeat (:depth line) indent-unit))
                                    (:text line)))))
       (str/join "\n")))

;; =============================================================================
;; Literals
;; =============================================================================

(defn escape-string
  "Go interpreted-string-literal escaping."
  [^String s]
  (-> s
      (str/replace "\\" "\\\\")
      (str/replace "\"" "\\\"")
      (str/replace "\t" "\\t")
      (str/replace "\r" "\\r")
      (str/replace "\n" "\\n")))

(defn- render-literal
  [value]
  (cond
    (string? value) (str "\"" (escape-string value) "\"")
    (nil? value) "nil"
    (boolean? value) (str value)
    :else (str value)))

;; =============================================================================
;; Signatures
;; =============================================================================

(defn- render-param
  [{:keys [names name type]}]
  (cond
    (seq names) (str (str/join ", " names) " " type)
    name (str name " " type)
    :else type))

(defn render-params
  "`(o domain.Order)`, `(to, subject, body string)`, `()`."
  [params]
  (str "(" (str/join ", " (map render-param params)) ")"))

(defn render-results
  "The result list AS IT FOLLOWS a parameter list, leading space included.

   Empty for none, bare for a single UNNAMED one, parenthesized otherwise. Go
   requires the parentheses as soon as any result carries a name, including
   when there is only one: `func f() (n int)`."
  [results]
  (let [named? (boolean (some map? results))
        texts (map #(if (map? %) (render-param %) %) results)]
    (cond
      (empty? results) ""
      (and (= 1 (count results)) (not named?)) (str " " (first texts))
      :else (str " (" (str/join ", " texts) ")"))))

(defn- render-receiver
  [{:keys [name type]}]
  ;; A method may decline to name its receiver, `func (*SS) Read(...)`.
  (str "(" (when name (str name " ")) type ") "))

;; =============================================================================
;; Expressions
;; =============================================================================

;; A function literal is an expression whose body is a sequence of STATEMENTS,
;; so the expression stratum reaches forward into the statement one. Declared
;; rather than reordered: statements nest expressions far more often than the
;; reverse, and moving the statement stratum above this one would invert the
;; file for the sake of a single edge.
(declare render-body)

(defmulti render-expr
  "Render an expression node to an inline String.

   Open by construction: the set of Go expression forms is not closed, and a
   consumer adds one by adding a method, never by editing a case here."
  :go/kind)

(defmethod render-expr :default
  [node]
  (throw (ex-info "hive-shape-go: no render-expr method for kind"
                  {:kind (:go/kind node) :node node})))

(declare render-operand)

(defmethod render-expr :go/composite
  [{:keys [type elements multiline?]}]
  (let [head (str type "{")]
    (cond
      (empty? elements) (str head "}")

      ;; One element per line, each with a trailing comma, closing brace back
      ;; at the literal's own depth. `layout` indents the whole block by the
      ;; enclosing depth, so a nested literal's lines ride on top of this one's
      ;; the same way a function literal's body does.
      multiline?
      (str head "\n"
           (layout (mapv (fn [e] {:depth 1 :text (str (render-expr e) ",")})
                         elements))
           "\n}")

      :else (str head (str/join ", " (map render-expr elements)) "}"))))

(defmethod render-expr :go/key-value
  [{:keys [key value]}]
  (str (if (string? key) key (render-expr key)) ": " (render-expr value)))

(declare inline-body)

(defmethod render-expr :go/func-lit
  [{:keys [params results body inline-body?]}]
  (let [head (str "func" (render-params params) (render-results results) " {")]
    (or (inline-body head body inline-body?)
        (if (empty? body)
          (str head "\n}")
          (str head "\n" (layout (render-body body 1)) "\n}")))))

(defmethod render-expr :go/ident [{:keys [name]}] name)

(defmethod render-expr :go/lit [{:keys [value]}] (render-literal value))

(defmethod render-expr :go/raw [{:keys [source]}] source)

;; The target of a selector, index, slice, call or type assertion is a PRIMARY
;; expression, so anything looser needs parentheses: `(*p).Field`, `(a + b)[i]`.
;; `render-operand` reads the same precedence table the binary operators do.
(defn- render-primary
  [child]
  (render-operand spec/primary-precedence child))

(defmethod render-expr :go/selector
  [{:keys [target field]}]
  (str (render-primary target) "." field))

(defmethod render-expr :go/call
  [{:keys [fn args]}]
  (str (if (string? fn) fn (render-primary fn))
       "(" (str/join ", " (map render-expr args)) ")"))

(defmethod render-expr :go/index
  [{:keys [target index]}]
  (str (render-primary target) "[" (render-expr index) "]"))

(defmethod render-expr :go/index-list
  [{:keys [target indices]}]
  (str (render-primary target)
       "[" (str/join ", " (map render-expr indices)) "]"))

(defmethod render-expr :go/slice
  [{:keys [target low high max]}]
  (let [bound (fn [e] (if e (render-expr e) ""))]
    (str (render-primary target)
         "[" (bound low) ":" (bound high)
         (when max (str ":" (render-expr max)))
         "]")))

(defmethod render-expr :go/type-assert
  [{:keys [target type]}]
  (str (render-primary target) ".(" type ")"))

(defmethod render-expr :go/type-expr [{:keys [type]}] type)

(defn- render-operand
  "Render `child` as an operand binding at least as tightly as `needed`,
   parenthesising it when it does not."
  [needed child]
  (let [s (render-expr child)]
    (if (< (spec/precedence child) needed)
      (str "(" s ")")
      s)))

(defmethod render-expr :go/binary
  [{:keys [op left right break?] :as node}]
  (let [p (spec/precedence node)]
    (str (render-operand p left)
         " " op
         ;; The author broke the line after the operator. One tab, RELATIVE to
         ;; the expression's own line: `indent-embedded` adds the enclosing
         ;; depth to every embedded line, so the continuation lands one level
         ;; in from whatever statement holds it, which is where gofmt puts it.
         (if break? "\n\t" " ")
         (render-operand (inc p) right))))

(defmethod render-expr :go/unary
  [{:keys [op operand]}]
  (str op (render-operand spec/max-precedence operand)))

;; =============================================================================
;; Statements
;; =============================================================================

(defn marker-lines
  "A comment BODY back into the `//` lines that spell it, without depth.

   The CANONICAL spelling, and the single definition of it: the promoter
   compares the author's own lines against this to decide whether they deviate,
   and records `:raw` only when they do. Two copies of this rule would disagree
   the first time either moved.

   The exact inverse of the promoter's stripper, which removes `//` plus at
   most one SPACE and never a tab. So one space goes back on, unless the body
   opens with a TAB, which is the case where the stripper removed nothing.
   Both spellings godoc gives meaning to then survive:

       //\tn0  -        a tab, which marks a code block
       //   - bool      an indented list item

   Re-adding nothing whenever the body already began with whitespace looks
   right and is not: the body of `//   - bool` is `  - bool`, two spaces, and
   emitting it unprefixed returns three spaces as two. Re-adding a space
   unconditionally is equally wrong for the tab. The body records what was
   removed, and only the tab says nothing was.

   A DIRECTIVE body (`go:embed x`, `line 10`) gets no space either: `//go:`
   is a directive to the compiler and `// go:` is prose, and gofmt keeps both
   as written."
  [text]
  (mapv (fn [l]
          (cond
            (str/blank? l) "//"
            (or (str/starts-with? l "\t") (spec/directive? l)) (str "//" l)
            :else (str "// " l)))
        (str/split-lines text)))

(defn- comment-lines
  "A comment body back into `//` lines at `depth`.

   `raw` is the author's own lines, present only where they deviate from the
   canonical spelling `marker-lines` produces: `//set up` rather than
   `// set up`, or `// \tx` rather than `//\tx`. gofmt is a fixpoint on both,
   so neither is a normalisation this renderer may make."
  ([depth text] (comment-lines depth text nil))
  ([depth text raw]
   (mapv (fn [l] {:depth depth :text l}) (or raw (marker-lines text)))))

(defn- with-line-comment
  "Attach a node's `:comment` to the line the node itself starts on.

   A trailing `// ...` goes out as a COLUMN rather than as appended text
   because gofmt aligns the comments of consecutive statements, and the width
   of that column belongs to the whole run, which only `layout` can resolve.

   Leading `//` lines are skipped: a node's doc comment renders before it, and
   the trailing comment belongs to the statement, not to its documentation."
  [lines comment]
  (if-not comment
    lines
    (let [note (str "// " comment)
          i (->> (map-indexed vector lines)
                 (some (fn [[i l]]
                         (when-not (and (:text l) (str/starts-with? (:text l) "//"))
                           i))))]
      (if (nil? i)
        lines
        (update (vec lines) i
                (fn [l]
                  (if (:cols l)
                    (update l :cols conj note)
                    {:depth (:depth l) :cols [(:text l) note]})))))))

(defmulti render-stmt
  "Render a statement node to [Line] at `depth`. Dispatches on kind; the depth
   arrives as a second argument so a nested block can push its children down
   without the node itself knowing where it sits."
  (fn [node _depth] (:go/kind node)))

(defmethod render-stmt :default
  [node _depth]
  (throw (ex-info "hive-shape-go: no render-stmt method for kind"
                  {:kind (:go/kind node) :node node})))

(defmethod render-stmt :go/comment
  [{:keys [text raw]} depth]
  (comment-lines depth text raw))

(defmethod render-stmt :go/blank
  [_ _depth]
  ;; Depth 0: an empty line carries no indentation, and `layout` would other-
  ;; wise emit a line of trailing tabs.
  [{:depth 0 :text ""}])

(defmethod render-stmt :go/raw-stmt
  [{:keys [source]} depth]
  (mapv (fn [l] {:depth (if (str/blank? l) 0 depth) :text l})
        (str/split-lines source)))

(defmethod render-stmt :go/return
  [{:keys [values]} depth]
  [{:depth depth
    :text (if (seq values)
            (str "return " (str/join ", " (map render-expr values)))
            "return")}])

(defmethod render-stmt :go/expr-stmt
  [{:keys [expr]} depth]
  [{:depth depth :text (render-expr expr)}])

(defmethod render-stmt :go/assign
  [{:keys [lhs op rhs break?]} depth]
  [{:depth depth
    :text (str (str/join ", " (map render-expr lhs))
               " " op
               ;; The author broke the line after the operator. One tab
               ;; relative to this statement's own line, as on `:go/binary`.
               (if break? "\n\t" " ")
               (str/join ", " (map render-expr rhs)))}])

(defn- render-body
  [stmts depth]
  (into [] (mapcat #(with-line-comment (render-stmt % depth) (:comment %))) stmts))

(defn- inline-body
  "A body the author kept on the head's own line, as one string, or nil.

   `func f() {}` and `func f() int { return 1 }` are both gofmt fixpoints, and
   so are their expanded spellings, so this is the author's choice and not a
   normalisation.

   The two default the opposite way, which is why `:inline-body?` is
   three-valued rather than a flag. An EMPTY body is written `{}` unless the
   node says otherwise: that is what gofmt produces from scratch and what this
   renderer has always emitted. A non-empty body is expanded unless the node
   says otherwise.

   Nil also when the body does not actually fit on one line: a caller that
   sets the flag on a three-statement body gets the expanded form rather than
   Go that will not parse."
  [head stmts inline?]
  (if (empty? stmts)
    (when-not (false? inline?) (str head "}"))
    (when inline?
      (let [lines (render-body stmts 0)]
        (when (= 1 (count lines))
          ;; A `:cols` line carries no `:text` and a `:go/blank` carries an
          ;; empty one; neither is a statement that can share a line with the
          ;; braces.
          (let [text (:text (first lines))]
            (when (and (string? text)
                       (not (str/blank? text))
                       (not (str/includes? text "\n")))
              (str head " " text " }"))))))))

(defn- inline-members
  "A `struct` or `interface` body the author kept on the head's own line, as
   one string, or nil.

   `head` ends with `struct{` / `interface{`, the inline spelling; the expanded
   one is `struct {`. The brace belongs to the keyword in one and to a block in
   the other.

   gofmt is a fixpoint on `struct{}` and on `struct{ t *testing.T }`, and on
   the expanded spelling of each, so the spelling is the author's. It is NOT a
   fixpoint on anything wider: two member specs, or one carrying a tag, are
   rewritten to the expanded form. A trailing `//` comment cannot share the
   line either, since it would swallow the closing brace.

   `member-text` renders the single member; it answers nil for one that has no
   one-line spelling."
  [head members inline? member-text]
  (cond
    (empty? members)
    (when-not (false? inline?) (str head "}"))

    (not (true? inline?)) nil
    (not= 1 (count members)) nil

    :else
    (let [{:keys [tag comment] :as entry} (first members)]
      (when-not (or tag comment (:go/kind entry))
        (when-let [text (member-text entry)]
          (str head " " text " }"))))))

(defn- if-head
  [{:keys [init cond]} prefix]
  (let [init-text (when init
                    (let [lines (render-stmt init 0)]
                      (when (= 1 (count lines)) (:text (first lines)))))]
    (str prefix "if " (when init-text (str init-text "; "))
         (render-expr cond) " {")))

(defmethod render-stmt :go/if
  [{:keys [then else] :as node} depth]
  (let [head [{:depth depth :text (if-head node "")}]
        body (render-body then (inc depth))]
    (cond
      (empty? else)
      (conj (into head body) {:depth depth :text "}"})

      ;; `} else if cond {` rather than a nested block, which is both the Go
      ;; idiom and what gofmt leaves alone.
      (and (= 1 (count else)) (= :go/if (:go/kind (first else))))
      (let [chained (render-stmt (first else) depth)
            [chained-head & chained-rest] chained]
        (into (into head body)
              (into [{:depth depth :text (str "} else " (str/triml (:text chained-head)))}]
                    chained-rest)))

      :else
      (-> (into head body)
          (conj {:depth depth :text "} else {"})
          (into (render-body else (inc depth)))
          (conj {:depth depth :text "}"})))))

;; -----------------------------------------------------------------------------
;; Block statements
;; -----------------------------------------------------------------------------

(defn- inline-stmt
  "A statement rendered as the single line a `for` or `switch` head embeds it
   in. Nil when it does not fit on one line, which is what the head's `cond`
   then treats as absent."
  [node]
  (when node
    (let [lines (render-stmt node 0)]
      (when (= 1 (count lines)) (:text (first lines))))))

(defn- block
  "head line, body at depth+1, closing brace back at depth."
  [depth head body]
  (-> [{:depth depth :text head}]
      (into (render-body body (inc depth)))
      (conj {:depth depth :text "}"})))

(defmethod render-stmt :go/for
  ;; `:cond` is bound to a name of its own: destructuring it as `cond` would
  ;; shadow `clojure.core/cond` for the whole body.
  [{init :init cond-expr :cond post :post body :body} depth]
  (let [i (inline-stmt init)
        c (when cond-expr (render-expr cond-expr))
        p (inline-stmt post)
        head (cond
               ;; gofmt writes each of these three spellings as it finds them
               ;; and normalises none of them into another.
               (and (nil? i) (nil? p) (nil? c)) "for {"
               (and (nil? i) (nil? p)) (str "for " c " {")
               ;; The post clause is elided in `for i := 0; i < n; {`, and the
               ;; space before `{` belongs to the brace, not to the empty
               ;; clause: writing it unconditionally emits two.
               :else (str "for " i "; " c ";" (when p (str " " p)) " {"))]
    (block depth head body)))

(defmethod render-stmt :go/range
  [{:keys [key value op coll body]} depth]
  (let [lhs (cond
              (and key value) (str (render-expr key) ", " (render-expr value))
              key (render-expr key)
              :else nil)
        head (str "for " (when lhs (str lhs " " (or op ":=") " "))
                  "range " (render-expr coll) " {")]
    (block depth head body)))

(defn- clauses
  "head line, then one labelled clause per entry, then the closing brace.

   A clause LABEL sits at the construct's own depth, not one in, and its body
   is one deeper. That is gofmt's layout for `switch` and `select` alike, and
   it is why neither can delegate to `block`, which indents everything it is
   given.

   `->label` turns a clause into its `case ...:` text; a clause it answers nil
   for is `default:`."
  [depth head cases ->label]
  (-> [{:depth depth :text head}]
      (into (mapcat (fn [clause]
                      (into [{:depth depth
                              :text (or (->label clause) "default:")}]
                            (render-body (:body clause) (inc depth))))
                    cases))
      (conj {:depth depth :text "}"})))

(defmethod render-stmt :go/switch
  [{:keys [init tag cases]} depth]
  (let [i (inline-stmt init)
        head (str "switch "
                  (when i (str i "; "))
                  (when tag (str (render-expr tag) " "))
                  "{")]
    (clauses depth head cases
             (fn [{:keys [values]}]
               (when (seq values)
                 (str "case " (str/join ", " (map render-expr values)) ":"))))))

(defmethod render-stmt :go/type-switch
  [{:keys [init bind subject cases]} depth]
  (let [i (inline-stmt init)
        head (str "switch "
                  (when i (str i "; "))
                  (when bind (str bind " := "))
                  (render-primary subject) ".(type) {")]
    (clauses depth head cases
             (fn [{:keys [types]}]
               (when (seq types) (str "case " (str/join ", " types) ":"))))))

(defmethod render-stmt :go/select
  [{:keys [cases]} depth]
  (clauses depth "select {" cases
           (fn [{:keys [comm]}]
             (when comm (str "case " (inline-stmt comm) ":")))))

(defmethod render-stmt :go/empty-stmt
  [{:keys [implicit?]} depth]
  ;; An implicit empty statement occupies no bytes: it is what a label at the
  ;; end of a block labels. Emitting a line for it would insert a `;` the
  ;; author did not write.
  (if implicit? [] [{:depth depth :text ";"}]))

(defmethod render-stmt :go/send
  [{:keys [chan value]} depth]
  [{:depth depth :text (str (render-expr chan) " <- " (render-expr value))}])

(defmethod render-stmt :go/label
  [{:keys [label stmt]} depth]
  ;; gofmt outdents a label one level below the statement it labels:
  ;;
  ;;     func f() {
  ;;             data, i := d.data, d.off
  ;;     Switch:
  ;;             switch data[i-1] {
  ;;
  ;; A label only occurs inside a body, so `depth` is at least 1 in real use.
  ;; At depth 0 the rule would put the label at -1, and go/printer resolves
  ;; that by shifting the pair UP rather than by flattening it: the label goes
  ;; to column 0 and the statement to column 1. Clamping both is what keeps
  ;; the node's own `:src` reproducible, which is what the oracle compares.
  (into [{:depth (max 0 (dec depth)) :text (str label ":")}]
        (render-stmt stmt (max 1 depth))))

(defmethod render-stmt :go/branch
  [{:keys [op label]} depth]
  [{:depth depth :text (if label (str op " " label) op)}])

(defmethod render-stmt :go/inc-dec
  [{:keys [op operand]} depth]
  [{:depth depth :text (str (render-expr operand) op)}])

(defmethod render-stmt :go/defer
  [{:keys [call]} depth]
  [{:depth depth :text (str "defer " (render-expr call))}])

(defmethod render-stmt :go/go
  [{:keys [call]} depth]
  [{:depth depth :text (str "go " (render-expr call))}])

;; =============================================================================
;; Declarations
;; =============================================================================

(defmulti render-decl
  "Render a top-level declaration to [Line] at `depth` (normally 0)."
  (fn [node _depth] (:go/kind node)))

(defmethod render-decl :default
  [node depth]
  ;; A declaration position may legitimately hold a comment or raw text, and
  ;; those already have statement methods. Falling through to them keeps one
  ;; implementation rather than two that can drift.
  (render-stmt node depth))

(defn- doc-lines
  [doc depth]
  (if (str/blank? (str doc)) [] (comment-lines depth doc)))

(defmethod render-decl :go/func
  [{:keys [name doc recv params results body type-params inline-body?] :as node} depth]
  (let [sig (str "func " (when recv (render-receiver recv)) name type-params
                 (render-params params) (render-results results))
        head (str sig " {")]
    (into (doc-lines doc depth)
          (cond
            ;; NO body at all: the function is implemented elsewhere, in
            ;; assembly or by a linker directive. Emitting `{}` here would
            ;; define an empty one, which is a different program.
            (not (contains? node :body)) [{:depth depth :text sig}]
            :else
            (if-let [one (inline-body head body inline-body?)]
              [{:depth depth :text one}]
              (concat [{:depth depth :text head}]
                      (render-body body (inc depth))
                      [{:depth depth :text "}"}]))))))

(defmethod render-decl :go/interface
  [{:keys [name doc methods type-params inline-body?]} depth]
  (if-let [one (inline-members (str "type " name type-params " interface{")
                               methods inline-body?
                               (fn [{m-name :name :keys [params results type]}]
                                 (if m-name
                                   (str m-name (render-params params)
                                        (render-results results))
                                   type)))]
    (into (doc-lines doc depth) [{:depth depth :text one}])
    (into (doc-lines doc depth)
        (concat
         [{:depth depth :text (str "type " name type-params " interface {")}]
         ;; Interface methods are NOT column-aligned by gofmt, so these are
         ;; plain lines, not :cols. An entry with no name is an EMBEDDED
         ;; interface and is written as the type alone.
         (mapcat (fn [{m-name :name m-doc :doc :keys [params results type] :as entry}]
                   (if (:go/kind entry)
                     (render-stmt entry (inc depth))
                     (into (vec (doc-lines m-doc (inc depth)))
                           (with-line-comment
                             [{:depth (inc depth)
                               :text (if m-name
                                       (str m-name (render-params params)
                                            (render-results results))
                                       type)}]
                             (:comment entry)))))
                 methods)
         [{:depth depth :text "}"}]))))

(defmethod render-decl :go/struct
  [{:keys [name doc fields type-params inline-body?]} depth]
  (if-let [one (inline-members (str "type " name type-params " struct{")
                               fields inline-body?
                               (fn [{f-name :name f-type :type :keys [names]}]
                                 (if-let [nm (or f-name (when (seq names)
                                                          (str/join ", " names)))]
                                   (str nm " " f-type)
                                   f-type)))]
    (into (doc-lines doc depth) [{:depth depth :text one}])
    (into (doc-lines doc depth)
        (concat
         [{:depth depth :text (str "type " name type-params " struct {")}]
         ;; Fields ARE aligned, so they go out as columns and `layout`
         ;; resolves the widths across the run.
         ;;
         ;; An EMBEDDED field is the exception, and a plain line rather than a
         ;; one-cell row on purpose: gofmt's tabwriter ends a column block at a
         ;; line with fewer cells, so `io.Writer` beside `h Header` leaves the
         ;; named field unpadded. `resolve-alignment` breaks its run at any
         ;; non-aligned line, which reproduces that without a rule of its own.
         (mapcat (fn [{f-name :name f-type :type :keys [names tag comment] :as entry}]
                   (let [note (when comment (str "// " comment))
                         f-name (or f-name (when (seq names) (str/join ", " names)))]
                     (cond
                       ;; A comment or a blank line standing between fields.
                       ;; Both render as plain lines, and that is exactly what
                       ;; ends the alignment run around them, which is what
                       ;; gofmt does.
                       (:go/kind entry) (render-stmt entry (inc depth))
                       ;; An EMBEDDED field has no name cell, so its type is
                       ;; its first cell. It still joins the run: a lone
                       ;; `io.Writer` is one cell, which is last on its line
                       ;; and therefore in no column, while an embedded field
                       ;; carrying a tag or a comment has cells after it and
                       ;; aligns with its neighbours. `align-run` derives both
                       ;; from the same rule.
                       :else [{:depth (inc depth)
                               :cols (cond-> (if f-name [f-name f-type] [f-type])
                                       tag (conj tag)
                                       note (conj note))}])))
                 fields)
         [{:depth depth :text "}"}]))))

(def ^:private block-token
  "The keyword a spec block is introduced by. A closed set, because Go closes
   it: `type` blocks are not here, since each of their specs is a declaration
   kind of its own."
  {:go/const-block "const" :go/var-block "var"})

(defn- spec-cells
  "One spec as its alignable cells.

   A spec with neither type nor value is ONE cell, not a padded empty second
   one: that is the `iota` continuation

       const (
               A = iota
               B
               C
       )

   and giving `B` a second cell would align it against `= iota` and leave
   trailing space gofmt then removes."
  [{s-name :name :keys [names type value comment]}]
  (let [head (or s-name (str/join ", " names))
        rhs (str/trimr (str (when type (str type " "))
                            (when value (str "= " (render-expr value)))))]
    (cond-> [head]
      (seq rhs) (conj rhs)
      comment (conj (str "// " comment)))))

(defn- render-spec-block
  [{:keys [doc specs paren?] :as node} depth]
  (let [tok (block-token (:go/kind node))]
    (into (doc-lines doc depth)
          (if (false? paren?)
            ;; `const x = 1`, the unparenthesised spelling. gofmt is a fixpoint
            ;; on it and on the parenthesised group, so it is the author's
            ;; choice; the group stays the DEFAULT because that is what this
            ;; renderer emits when nothing says otherwise.
            (let [cells (spec-cells (first specs))]
              [{:depth depth
                :text (str tok " " (str/join " " cells))}])
            (concat
             [{:depth depth :text (str tok " (")}]
             ;; A comment or a blank between specs renders as a plain line,
             ;; which is exactly what ends the alignment run around it.
             (mapcat (fn [s]
                       (if (:go/kind s)
                         (render-stmt s (inc depth))
                         ;; A spec's own doc lines are plain text, so they end
                         ;; the alignment run before it, which is gofmt's
                         ;; layout.
                         (conj (vec (doc-lines (:doc s) (inc depth)))
                               {:depth (inc depth) :cols (spec-cells s)})))
                     specs)
             [{:depth depth :text ")"}])))))

(defmethod render-decl :go/const-block [node depth] (render-spec-block node depth))

(defmethod render-decl :go/var-block [node depth] (render-spec-block node depth))

(defmethod render-decl :go/var
  [{:keys [doc name type value]} depth]
  (into (doc-lines doc depth)
        [{:depth depth
          :text (str "var " name
                     (when type (str " " type))
                     (when value (str " = " (render-expr value))))}]))

(defmethod render-decl :go/type-alias
  [{:keys [doc name type type-params alias?]} depth]
  ;; `=` is not decoration. Without it this renders a DEFINED TYPE, which is a
  ;; distinct type to Go's checker rather than another spelling of `type`.
  (into (doc-lines doc depth)
        [{:depth depth :text (str "type " name type-params
                                  (if alias? " = " " ") type)}]))

(defmethod render-decl :go/type-block
  [{:keys [doc specs]} depth]
  (into (doc-lines doc depth)
        (concat
         [{:depth depth :text "type ("}]
         ;; The GROUP owns the `type` keyword, so each spec contributes its
         ;; name as the first alignable cell and whatever follows it as the
         ;; second. gofmt aligns those names into one column across the whole
         ;; group, whatever kind each spec is, and `layout` reproduces that
         ;; from the cells the way it does for a struct's fields.
         (mapcat
          (fn [spec]
            (let [lines (vec (render-decl spec (inc depth)))
                  head? (fn [{:keys [text] :as l}]
                          (and (= (inc depth) (:depth l))
                               (string? text)
                               (str/starts-with? text "type ")))
                  ;; only the FIRST head line: a struct body may itself hold a
                  ;; nested `type` declaration, and that one keeps its keyword
                  i (first (keep-indexed #(when (head? %2) %1) lines))
                  lines (if (nil? i)
                          lines
                          (let [rest' (subs (:text (nth lines i)) 5)
                                cut (str/index-of rest' " ")]
                            (if (nil? cut)
                              (assoc-in lines [i :text] rest')
                              (assoc lines i
                                     {:depth (inc depth)
                                      :cols [(subs rest' 0 cut)
                                             (subs rest' (inc cut))]}))))]
              ;; AFTER the head rewrite, so a trailing `// ...` becomes the
              ;; group's THIRD column rather than replacing the split. gofmt
              ;; aligns name, type and comment as three independent columns.
              (with-line-comment lines (:comment spec))))
          specs)
         [{:depth depth :text ")"}])))

;; =============================================================================
;; Files
;; =============================================================================

;; A var, const block, type alias, struct or interface is legal INSIDE a
;; function body as well as at the top level, and Go writes it identically in
;; both. These delegate rather than restating the layout, so the two positions
;; cannot drift.

(defmethod render-stmt :go/var [node depth] (render-decl node depth))

(defmethod render-stmt :go/const-block [node depth] (render-decl node depth))

(defmethod render-stmt :go/var-block [node depth] (render-decl node depth))

(defmethod render-stmt :go/type-alias [node depth] (render-decl node depth))

(defmethod render-stmt :go/type-block [node depth] (render-decl node depth))

;; A struct or interface TYPE declaration is legal in a body as well. Without
;; these two the node still VALIDATED — as a declaration — and the failure
;; surfaced only as `render-stmt` throwing on a kind it had never been told
;; about, which the oracle then read as an unmodelled function.
(defmethod render-stmt :go/struct [node depth] (render-decl node depth))

(defmethod render-stmt :go/interface [node depth] (render-decl node depth))

(defn- import-entry
  "An Import entry, bare path or ImportSpec, as a spec map."
  [i]
  (if (string? i) {:path i} i))

(defn- import-text
  [{:keys [path alias]}]
  (str (when alias (str alias " ")) "\"" (escape-string path) "\""))

(defn- import-spec-lines
  [depth {:keys [doc comment] :as spec}]
  (with-line-comment (conj (vec (doc-lines doc depth))
                           {:depth depth :text (import-text spec)})
    comment))

(defn- import-lines
  [imports paren?]
  (let [specs (map import-entry imports)
        ;; gofmt sorts within a group and never regroups, so a sorted group is
        ;; a fixpoint. Order inside a group is never the author's problem; the
        ;; SPLIT between groups is, so it is preserved.
        groups (->> specs
                    (reduce (fn [m s] (update m (:group s 0) (fnil conj []) s)) {})
                    (sort-by key)
                    (map (fn [[_ ss]] (->> ss (distinct) (sort-by :path)))))]
    (cond
      (empty? specs) []

      (and (false? paren?) (= 1 (count specs)))
      [{:depth 0 :text (str "import " (import-text (first specs)))} {:blank true}]

      :else
      (concat [{:depth 0 :text "import ("}]
              (->> groups
                   (map #(mapcat (partial import-spec-lines 1) %))
                   (interpose [{:blank true}])
                   (apply concat))
              [{:depth 0 :text ")"} {:blank true}]))))

(defn- decl-lines
  "One top-level declaration's lines, its own trailing comment included.

   The statement path goes through `render-body`; this is the declaration
   path, and both attach `:comment` in one place so no individual render
   method has to remember to."
  [node depth]
  (with-line-comment (render-decl node depth) (:comment node)))

(defn render-file
  "A File value to Go source text, newline-terminated.

   Declarations are separated by exactly one blank line, which is what gofmt
   preserves and what `go/printer` produces."
  [{:keys [package doc imports decls import-paren?]}]
  (let [lines (concat (doc-lines doc 0)
                      [{:depth 0 :text (str "package " package)} {:blank true}]
                      (import-lines imports import-paren?)
                      (->> decls
                           (map #(decl-lines % 0))
                           (interpose [{:blank true}])
                           (apply concat)))]
    (str (layout lines) "\n")))

(defn render
  "Render any node standalone, at depth 0.

   A declaration or statement comes back as text; an expression comes back as
   its inline String. Convenience for tests and for splicing one form into an
   existing file, which is the write path's actual unit of work."
  [node]
  (if (contains? (methods render-expr) (:go/kind node))
    (render-expr node)
    (layout (decl-lines node 0))))
