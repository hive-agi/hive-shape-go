(ns hive-shape-go.parse-test
  "The parse boundary.

   - Golden   : the shape `parse` answers, driven by a RECORDED host so the
                suite states the contract without a Go toolchain.
   - Contract : the round-trip law, over a corpus, run only where a host is
                actually available. The arm that ran is PRINTED, because a
                skip in a green log is indistinguishable from a pass.
   - Negative : every refusal is a named value, never a throw."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-shape-go.edit :as edit]
            [hive-shape-go.parse :as parse]
            [hive-shape-go.parse.goast :as goast]
            [hive-shape-go.parse.port :as port]
            [hive-shape-go.parse.promote :as promote]
            [hive-shape-go.render :as render]))

;; =============================================================================
;; A recorded host
;; =============================================================================

(defrecord RecordedHost [tree seen]
  port/IAstSource
  (available? [_] true)
  (ast-of [_ source] (swap! seen conj source) tree))

(defn- recorded
  [tree]
  (->RecordedHost tree (atom [])))

(def ^:private one-func-tree
  {:package "order"
   :decls [{:k "GenDecl" :src "import \"time\"" :Tok "import"
            :Specs [{:k "ImportSpec" :src "\"time\""
                     :Path {:k "BasicLit" :src "\"time\"" :Kind "STRING"
                            :Value "\"time\""}}]}
           {:k "Ident" :src "placeholder" :Name "placeholder"}]})

;; =============================================================================
;; Golden
;; =============================================================================

(deftest parse-answers-a-file-shaped-map
  (let [host (recorded one-func-tree)
        r (parse/parse "package order\n\nimport \"time\"\n" {:host host})]
    (is (= "order" (:package r)))
    (is (= ["time"] (:imports r))
        "an import is lifted out of the declarations into the File shape")
    (is (= 1 (count (:decls r)))
        "and is NOT left among them, since render-file emits it from :imports")))

(deftest a-declaration-fragment-is-wrapped-and-says-so
  (let [host (recorded one-func-tree)
        r (parse/parse "func Alpha() {}" {:host host})]
    (is (true? (:fragment? r))
        "the package name in the answer is synthetic, and the caller is told")
    (is (str/starts-with? (first @(:seen host)) "package ")
        "Go's parser demands a package clause, so one was supplied")
    (is (str/includes? (first @(:seen host)) "func Alpha() {}"))
    (is (= 1 (count @(:seen host)))
        "one host call: the wrapper is decided before parsing, not after a
         failure")))

(deftest a-whole-file-is-not-wrapped
  (let [host (recorded one-func-tree)]
    (parse/parse "package order\n\nfunc Alpha() {}\n" {:host host})
    (is (str/starts-with? (first @(:seen host)) "package order")
        "the source went through untouched")))

(deftest coverage-counts-what-the-vocabulary-actually-models
  (let [r {:decls [{:go/kind :go/func :name "A" :body []}
                   {:go/kind :go/raw-stmt :source "go f()"}]}
        c (parse/coverage r)]
    (is (= {:total 2 :structured 1 :ratio 0.5} c)))
  (is (= 0.0 (:ratio (parse/coverage {:decls []})))
      "an empty file is not a division by zero"))

;; =============================================================================
;; Negative
;; =============================================================================

(deftest a-host-failure-comes-back-as-a-value
  (let [host (recorded {:error "expected ';', found 'func'"})
        r (parse/parse "package p\n\nfunc {" {:host host})]
    (is (= "expected ';', found 'func'" (:error r)))
    (is (= :parse-error (:reason r))
        "an error the host did not classify still arrives classified")))

(deftest a-host-reason-survives-the-boundary
  (let [host (recorded {:error "no goast binary" :reason :no-host})
        r (parse/parse "package p\n" {:host host})]
    (is (= :no-host (:reason r))
        "a missing toolchain is not a parse error, and must not be reported
         as one")))

(deftest a-file-whose-package-clause-was-not-recognised-is-retried
  (let [seen (atom [])
        host (reify port/IAstSource
               (available? [_] true)
               (ast-of [_ source]
                 (swap! seen conj source)
                 (if (= 1 (count @seen))
                   {:error "expected 'package', found 'func'"}
                   one-func-tree)))
        r (parse/parse "package p\n\nfunc Alpha() {}" {:host host})]
    (is (true? (:fragment? r)))
    (is (= 2 (count @seen))
        "the regex probe is a heuristic; one retry the other way removes the
         whole class of false negative")))

;; =============================================================================
;; Contract - the law, where a host can actually run
;; =============================================================================

(def ^:private corpus
  "Wave-1 vocabulary in one gofmt-clean file, plus constructs it does NOT
   model. Both belong: the law must hold across the raw fallback too."
  (str "package sample\n"
       "\n"
       "import \"fmt\"\n"
       "\n"
       "// Kind classifies a thing.\n"
       "type Kind string\n"
       "\n"
       "const (\n"
       "\tKindA Kind = \"a\"\n"
       "\tKindB Kind = \"b\"\n"
       ")\n"
       "\n"
       "// Item is a thing with a name.\n"
       "type Item struct {\n"
       "\tName string `json:\"name\"`\n"
       "\tSize int64  `json:\"size\"`\n"
       "}\n"
       "\n"
       "// Sizer reports a size.\n"
       "type Sizer interface {\n"
       "\tSize() int64\n"
       "}\n"
       "\n"
       "// Describe names the item.\n"
       "func (i Item) Describe(prefix string) string {\n"
       "\tvar out string\n"
       "\tif i.Size > 0 {\n"
       "\t\tout = fmt.Sprintf(\"%s\", prefix)\n"
       "\t} else {\n"
       "\t\tout = prefix\n"
       "\t}\n"
       "\treturn out\n"
       "}\n"
       "\n"
       "// Total sums sizes, and uses a construct the vocabulary does not model.\n"
       "func Total(items []Item) int64 {\n"
       "\tvar n int64\n"
       "\tfor _, it := range items {\n"
       "\t\tn += it.Size\n"
       "\t}\n"
       "\treturn n\n"
       "}\n"))

(defn- host-available?
  []
  (port/available? (goast/host)))

(defn- declaration-texts
  "Every top-level declaration in `src`, cut from the file by its own extent.
   Deliberately NOT taken from the parse tree: a law checked against the
   parser's own idea of where a declaration ends proves nothing."
  [src]
  (let [lines (vec (str/split-lines src))
        tree (port/ast-of (goast/host) src)]
    (for [d (:decls tree)
          :when (not= "import" (:Tok d))
          :let [ext (edit/decl-extent src (:line d) {:with-doc? true})]
          :when (not (:error ext))]
      (str/join "\n" (subvec lines (dec (:start-line ext)) (:end-line ext))))))

(defn- law!
  [label src]
  (testing label
    (let [texts (declaration-texts src)]
      (is (seq texts) "the corpus yielded declarations to check")
      (doseq [text texts]
        (let [node (first (:decls (parse/parse text)))]
          (is (some? node) (str "no node for:\n" text))
          (when node
            (is (= text (render/render node))
                (str "render(parse(decl)) changed bytes for:\n" text))))))))

(deftest the-declaration-round-trip-law
  ;; The Go arm's absence is a genuine toolchain fact, not a pass.
  (println "parse arms:" (if (host-available?) ["goast"] []))
  (if-not (host-available?)
    (is true "no go/ast host on this machine; the law is unchecked here")
    (do
      (law! "the wave-1 corpus" corpus)
      (let [acme (io/file "/home/charlie/PP/hive/acme-go")]
        (when (.isDirectory acme)
          (doseq [f (->> (file-seq acme)
                         (filter #(str/ends-with? (.getName %) ".go"))
                         (sort-by #(.getPath %)))]
            (law! (.getName f) (slurp f))))))))

;; =============================================================================
;; The FILE trip: what a rewrite passing through parse/render must not delete
;; =============================================================================

(def ^:private file-trip-cases
  "One case per thing the File vocabulary used not to be able to hold.

   Every entry is already gofmt-clean, so a difference is this library's and
   not the fixture's."
  {"a package doc comment"
   "// Package x does a thing.\npackage x\n\nfunc A() {}\n"

   "a lone unparenthesised import"
   "package x\n\nimport \"errors\"\n\nfunc A() {}\n"

   "a lone import the author DID parenthesise"
   "package x\n\nimport (\n\t\"errors\"\n)\n\nfunc A() {}\n"

   "a renamed import"
   "package x\n\nimport f \"fmt\"\n\nfunc A() { f.Println() }\n"

   "a blank import, which is a side effect and not a name"
   "package x\n\nimport _ \"embed\"\n\nfunc A() {}\n"

   "a dot import, which dumps a package into file scope"
   "package x\n\nimport . \"fmt\"\n\nfunc A() {}\n"

   "the stdlib / module split, which gofmt preserves and never regroups"
   (str "package x\n\nimport (\n\t\"errors\"\n\t\"fmt\"\n\n"
        "\t\"github.com/hive-agi/acme-go/internal/domain\"\n)\n\nfunc A() {}\n")

   "a comment on an import"
   "package x\n\nimport (\n\t// needed for the port\n\t\"errors\"\n)\n\nfunc A() {}\n"

   "no imports at all"
   "package x\n\nfunc A() {}\n"})

(deftest the-file-round-trip-law
  (if-not (host-available?)
    (is true "no go/ast host on this machine; the law is unchecked here")
    (doseq [[what src] file-trip-cases]
      (testing what
        (let [out (render/render-file (parse/parse src))]
          (is (= src out)
              (str "render(parse(src)) changed bytes.\nwas:\n" src "\ngot:\n" out)))))))

(deftest the-file-round-trip-law-holds-over-the-acme-corpus
  ;; The measured number this replaces is 1 of 8, recorded when the File
  ;; vocabulary could not hold an import's spelling.
  (let [acme (io/file "/home/charlie/PP/hive/acme-go")]
    (if-not (and (host-available?) (.isDirectory acme))
      (is true "no go/ast host or no acme-go checkout on this machine")
      (doseq [f (->> (file-seq acme)
                     (filter #(str/ends-with? (.getName %) ".go"))
                     (sort-by #(.getPath %)))]
        (let [src (slurp f)]
          (is (= src (render/render-file (parse/parse src)))
              (str "render(parse(src)) changed bytes for " (.getPath f))))))))

(deftest the-corpus-is-mostly-modelled-not-mostly-spliced
  (if-not (host-available?)
    (is true "no go/ast host on this machine")
    (let [c (parse/coverage (parse/parse corpus))]
      (is (= 6 (:total c)))
      (is (<= 5 (:structured c))
          (str "vocabulary coverage regressed: " c)))))

(def ^:private commented
  "Every place a comment can stand that the round trip has to survive.

   acme-go has none of these, which is why the law read 34/34 for two sessions
   while one declaration in four carried a `:src` that was not the author's
   bytes at all."
  (str "package order\n"
       "\n"
       "// Total sums the lines.\n"
       "func Total(xs []int64) int64 {\n"
       "\tvar n int64\n"
       "\n"
       "\t// Add them up.\n"
       "\tfor _, x := range xs {\n"
       "\t\t// Overflow is not this example's problem.\n"
       "\t\tn += x\n"
       "\t}\n"
       "\n"
       "\treturn n\n"
       "}\n"))

(def ^:private wave-3
  "One declaration per construct wave 3 added, each chosen because it MEASURED
   as a blocker over the stdlib rather than because it looked plausible.

   Every one of these is a spelling gofmt is a fixpoint on, so the author's
   choice is real information the renderer cannot recover from anywhere else."
  (str "package order\n"
       "\n"
       "// Handler is a struct laid out the way real Go is.\n"
       "type Handler[T any] struct {\n"
       "\tio.Writer\n"
       "\tPath string // path to the executable\n"
       "\tRoot string // root URI prefix\n"
       "\n"
       "\t// Dir is documented, which ENDS the alignment run above it.\n"
       "\tDir string\n"
       "\n"
       "\tEnv        []string    // extra variables\n"
       "\tLogger     *log.Logger // nil means log.Print\n"
       "\tlongerName int         `json:\"n\"`\n"
       "\tA, B       string\n"
       "}\n"
       "\n"
       "func (*Handler[T]) Anonymous() {}\n"
       "\n"
       "type empty struct{}\n"
       "\n"
       "var testHook func(*os.Process) // nil except for some tests\n"
       "\n"
       "var (\n"
       "\tdeadline    = time.Now()\n"
       "\treqs        []int\n"
       "\tclosed      = false // have we closed it yet\n"
       "\tlast, width int\n"
       "\n"
       "\t// A comment ENDS the alignment run, so the two below align\n"
       "\t// against each other and not against the four above.\n"
       "\tn  int\n"
       "\twn int\n"
       ")\n"
       "\n"
       "const phasePanicMsg = \"decoder out of sync\"\n"
       "\n"
       "const (\n"
       "\tA = iota\n"
       "\tB\n"
       "\tC\n"
       ")\n"
       "\n"
       ;; Exactly as gofmt writes them. gofmt REFORMATS doc comments, so a
       ;; hand-written `//   - item` is not gofmt-clean and the corpus would
       ;; be testing the fixture rather than the library.
       "// Doc comment layout godoc gives meaning to:\n"
       "//\n"
       "//\t\tcode block, marked by a tab\n"
       "//\n"
       "//\t  - an indented list item\n"
       "func Documented() {}\n"
       "\n"
       ;; A raw string's interior is DATA. `layout` indents the embedded lines
       ;; of a function literal by the enclosing depth, and doing the same to
       ;; these would change the value the program computes.
       "func Raw() string {\n"
       "\tif true {\n"
       "\t\treturn `line one\n"
       "  indented by the AUTHOR, not by us\n"
       "\tlast`\n"
       "\t}\n"
       "\treturn \"\"\n"
       "}\n"
       "\n"
       ;; Every half of tabwriter's column rule in one struct. `int` ends its
       ;; line, so `Level0` is alone in its block; `Embed0` and `*Embed0a`
       ;; have no second cell, which ends the block; the last two then align
       ;; against each other and nothing else.
       "type Embeds struct {\n"
       "\tLevel0 int\n"
       "\tEmbed0\n"
       "\t*Embed0a\n"
       "\t*Embed0b `json:\"e,omitempty\"` // treated as named\n"
       "\tEmbed0c  `json:\"-\"`           // ignored\n"
       "\tLoop\n"
       "}\n"
       "\n"
       "func Trailing(xs []int) int {\n"
       "\tn := len(xs) // how many\n"
       "\tif n == 0 {  // nothing to do\n"
       "\t\treturn 0 // the empty case\n"
       "\t}\n"
       "\treturn n\n"
       "}\n"
       "\n"
       "func (h Handler[T]) Len() int { return 1 }\n"
       "\n"
       "func (h Handler[T]) Nothing(int) {}\n"
       "\n"
       "func Read(p []byte) (n int, err error) {\n"
       "\treturn len(p), nil\n"
       "}\n"
       "\n"
       "func Only() (n int) {\n"
       "\treturn 0\n"
       "}\n"))

(def ^:private concurrency
  "The surface the census ranked highest and the oracle barely saw: send,
   select with its comm clauses, the type switch, labels and generic
   instantiation.

   These block few DECLARATIONS, because an unmodelled construct splices its
   own text and costs nothing. They matter for the other direction: without
   them hive-shape-go cannot EMIT a Go program that uses a channel."
  (str "package worker\n"
       "\n"
       "type Pair[K comparable, V any] struct {\n"
       "\tK K\n"
       "\tV V\n"
       "}\n"
       "\n"
       "type Reader interface {\n"
       "\tio.Reader\n"
       "\tName() string\n"
       "}\n"
       "\n"
       "func Run(in chan int, done chan struct{}) {\n"
       "\tvar m Pair[string, int]\n"
       "\t_ = m\n"
       "Loop:\n"
       "\tfor {\n"
       "\t\tselect {\n"
       "\t\tcase v := <-in:\n"
       "\t\t\tin <- v\n"
       "\t\tcase <-done:\n"
       "\t\t\tbreak Loop\n"
       "\t\tdefault:\n"
       "\t\t\tcontinue Loop\n"
       "\t\t}\n"
       "\t}\n"
       "}\n"
       "\n"
       "func Kind(x any) string {\n"
       "\tswitch v := x.(type) {\n"
       "\tcase int, int64:\n"
       "\t\treturn \"int\"\n"
       "\tcase string:\n"
       "\t\t_ = v\n"
       "\t\treturn \"string\"\n"
       "\tdefault:\n"
       "\t\treturn \"other\"\n"
       "\t}\n"
       "}\n"))

(deftest the-concurrency-vocabulary-round-trips
  (if-not (host-available?)
    (is true "no go/ast host on this machine")
    (do
      (law! "the concurrency corpus" concurrency)
      (let [c (parse/coverage (parse/parse concurrency))]
        (is (= (:total c) (:structured c))
            (str "a concurrency construct demoted to raw: " c))))))

(deftest the-wave-3-constructs-round-trip
  (if-not (host-available?)
    (is true "no go/ast host on this machine")
    (do
      (law! "the wave-3 corpus" wave-3)
      (testing "and every declaration is MODELLED, not spliced"
        (let [c (parse/coverage (parse/parse wave-3))]
          (is (= (:total c) (:structured c))
              (str "a wave-3 construct demoted to raw: " c)))))))

(deftest a-comment-keeps-the-marker-spacing-the-author-wrote
  ;; `//set up` and `// set up` are both gofmt fixpoints and both strip to the
  ;; body `set up`, so the body alone cannot say which was written; likewise
  ;; `// \tx` against `//\tx`. Storing the body VERBATIM would be a total
  ;; inverse but would change `:doc` from "Total sums the lines." to " Total
  ;; sums the lines." for every consumer that builds a node by hand.
  ;;
  ;; So the DEVIATION is recorded instead: `:raw` carries the author's lines
  ;; and is present only when they are not what `render/marker-lines` would
  ;; produce. Same shape as `:paren?` and `:inline-body?`.
  (if-not (host-available?)
    (is true "no go/ast host on this machine")
    (do
      (testing "the canonical spelling carries no :raw and still round-trips"
        (let [src "func f() {\n\t// set up\n\t_ = 1\n}"
              node (first (:decls (parse/parse (str "package c\n\n" src "\n"))))
              cmt (first (filter #(= :go/comment (:go/kind %)) (:body node)))]
          (is (= "set up" (:text cmt)))
          (is (not (contains? cmt :raw)) "canonical lines need no :raw")
          (is (= src (render/render node)))))
      (testing "a deviating spelling carries it and comes back unchanged"
        (doseq [src ["func f() {\n\t//set up\n\t_ = 1\n}"
                     "func g() {\n\t// Output:\n\t// {\n\t// \t\"a\": 1\n\t// }\n\t_ = 1\n}"]]
          (let [node (first (:decls (parse/parse (str "package c\n\n" src "\n"))))]
            (is (= src (render/render node))
                (str "the author's marker spacing was normalised:\n" src)))))
      (testing "a hand-built comment, with no :raw, renders canonically"
        (is (= "// set up"
               (render/render {:go/kind :go/comment :text "set up"})))))))

(deftest a-body-less-function-declaration-gains-no-braces
  ;; `func f()` with nothing after it declares a function implemented
  ;; ELSEWHERE, in assembly or by a linker directive. Rendering `{}` defines an
  ;; empty one instead, which is a different program: the real implementation
  ;; stops being linked. `:body` is optional in the schema for this reason, and
  ;; the promoter now omits the slot rather than filling it with `[]`.
  (if-not (host-available?)
    (is true "no go/ast host on this machine")
    (let [src "func badServeHTTP(serverHandler, ResponseWriter, *Request)"
          node (first (:decls (parse/parse (str "package n\n\n" src "\n"))))]
      (is (= :go/func (:go/kind node)))
      (is (not (contains? node :body))
          "a declaration with no body must not claim an empty one")
      (is (= src (render/render node))))))

(deftest a-grouped-type-declaration-is-a-node-and-not-a-splice
  ;; `type ( ... )` had no promoter at all: unlike a const or var group its
  ;; specs are each a declaration KIND of their own, so there was no block node
  ;; to promote it to. The group owns the `type` keyword and gofmt aligns the
  ;; spec NAMES into one column across it whatever kind each spec is.
  (if-not (host-available?)
    (is true "no go/ast host on this machine")
    (doseq [src ["type (\n\tOne int\n)"
                 "type (\n\tIndent       string // a\n\tIndentPrefix string // b\n)"
                 "type (\n\tAlias = string\n\tPlain int\n)"
                 "type (\n\tS struct {\n\t\tA int\n\t}\n)"]]
      (let [node (first (:decls (parse/parse (str "package g\n\n" src "\n"))))]
        (is (= :go/type-block (:go/kind node))
            (str "a type group demoted to raw:\n" src))
        (is (= src (render/render node))
            (str "render(parse(group)) changed bytes for:\n" src))))))

(deftest a-blank-line-beside-a-brace-survives-in-a-BODY-and-not-in-a-DECLARATION
  ;; Not one rule. gofmt 1.26.2 keeps a blank line adjacent to the braces of a
  ;; STATEMENT block and strips one adjacent to the braces of a struct, an
  ;; interface or a spec block. `laid-out` produced interior gaps only, on the
  ;; premise that a brace-adjacent blank was always stripped, and that premise
  ;; is false for exactly half the cases: 24 declarations in the probe corpus.
  ;;
  ;; Both spellings are gofmt fixpoints in their own position, so neither is a
  ;; normalisation this renderer is entitled to make.
  (if-not (host-available?)
    (is true "no go/ast host on this machine")
    (do
      (testing "a statement block keeps them"
        (doseq [src ["func a() {\n\n\tx := 1\n\t_ = x\n}"
                     "func b() {\n\tx := 1\n\t_ = x\n\n}"
                     "func c() {\n\n}"
                     "func d() {\n\n\tfor i := 0; i < 3; i++ {\n\n\t\t_ = i\n\n\t}\n\n}"]]
          (let [node (first (:decls (parse/parse (str "package b\n\n" src "\n"))))]
            (is (= src (render/render node))
                (str "a blank line beside a brace was dropped:\n" src)))))
      (testing "a declaration body has none to keep, and none are invented"
        (doseq [src ["type S struct {\n\tA int\n}"
                     "const (\n\tX = 1\n)"
                     "type I interface {\n\tM()\n}"]]
          (let [node (first (:decls (parse/parse (str "package b\n\n" src "\n"))))]
            (is (= src (render/render node))
                (str "a declaration body gained a blank gofmt would strip:\n" src))))))))

(deftest a-type-alias-keeps-its-equals-sign
  ;; NOT a layout fact. `type X = Y` declares an ALIAS for Y; `type X Y`
  ;; declares a DEFINED TYPE that merely has Y's underlying type, and the two
  ;; are different types to Go's checker. `TypeSpec.Assign` is a token.Pos and
  ;; every Pos was dropped by the serializer as resolver noise, so the
  ;; renderer could not tell them apart and silently emitted the defined type
  ;; for both. 16 declarations in encoding/json alone.
  (if-not (host-available?)
    (is true "no go/ast host on this machine")
    (let [src (str "package alias\n\n"
                   "type Real int\n\n"
                   "type Nick = Real\n")
          [defined aliased] (:decls (parse/parse src))]
      (is (= :go/type-alias (:go/kind defined)))
      (is (not (:alias? defined)) "a defined type must not claim to be an alias")
      (is (= "type Real int" (render/render defined)))
      (is (true? (:alias? aliased)) "an alias must say so")
      (is (= "type Nick = Real" (render/render aliased))
          "dropping the = renders a DIFFERENT type that happens to compile"))))

(deftest the-serializer-reports-the-authors-bytes
  ;; :src is the ORACLE's ground truth, so this is the precondition of the
  ;; round-trip law rather than a property beside it. `format.Node` re-prints a
  ;; sub-node WITHOUT the file's comments and leaves a blank line where each
  ;; one stood, so before printing through printer.CommentedNode this failed
  ;; for every declaration containing a comment, and the law above still
  ;; reported a pass because it compared the renderer against that same
  ;; damaged text.
  (if-not (host-available?)
    (is true "no go/ast host on this machine")
    (doseq [d (:decls (port/ast-of (goast/host) commented))]
      (is (str/includes? commented (:src d))
          (str ":src is not the file's own bytes:\n" (:src d))))))

(deftest an-interior-comment-survives-the-round-trip
  (if-not (host-available?)
    (is true "no go/ast host on this machine")
    (let [node (first (:decls (parse/parse commented)))
          text (str/trimr (subs commented (str/index-of commented "// Total")))]
      (is (= :go/func (:go/kind node))
          "a comment inside a body must not demote the whole function")
      (is (= text (render/render node))
          "the author's comments come back where the author put them")
      (testing "and they are MODELLED, not smuggled through a raw splice"
        (is (some #(= :go/comment (:go/kind %)) (:body node)))
        (is (not-any? #(= :go/raw-stmt (:go/kind %)) (:body node)))))))

(deftest a-doc-comment-is-claimed-by-its-own-statement-and-not-by-the-block
  ;; A doc comment sits ABOVE the statement it documents, so the statement's
  ;; :line starts after it while its :src includes it. Reading the extent from
  ;; :line leaves the comment in an apparent gap between statements, and it is
  ;; then emitted twice: once by the statement that owns it, once by the block.
  (if-not (host-available?)
    (is true "no go/ast host on this machine")
    (let [src (str "package order\n\n"
                   "func F() {\n"
                   "\t// Why this exists.\n"
                   "\tvar n int\n"
                   "\t_ = n\n"
                   "}\n")
          node (first (:decls (parse/parse src)))
          rendered (render/render node)]
      (is (= 1 (count (re-seq #"Why this exists" rendered)))
          (str "the comment was emitted more than once:\n" rendered)))))

;; =============================================================================
;; The helper's own resources
;; =============================================================================

(deftest every-listed-helper-resource-exists
  (doseq [path goast/source-files]
    (is (some? (io/resource (str "goast/" path)))
        (str "listed but not on the classpath: " path))))

(deftest the-listed-resources-are-the-whole-helper
  (let [root (io/file "resources/goast")]
    (if-not (.isDirectory root)
      (is true "not running from the checkout; the list cannot be diffed")
      (let [on-disk (->> (file-seq root)
                         (filter #(.isFile %))
                         (map #(str/replace (.getPath %)
                                            (str (.getPath root) "/") ""))
                         ;; `go build` never compiles a _test.go, so the
                         ;; helper's own Go tests are not part of the module
                         ;; the jar must ship.
                         (remove #(str/ends-with? % "_test.go"))
                         sort)]
        (is (= on-disk (sort goast/source-files))
            "a file was added to the helper without being listed, so a jar
             build would ship a module that does not compile")))))
