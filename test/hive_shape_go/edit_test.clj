(ns hive-shape-go.edit-test
  "Extent resolution and splicing, against an inline fixture.

   The fixture is inline on purpose. A test that reads a sibling repo's
   working tree measures that repo's current state, not this namespace, and it
   goes red for reasons that have nothing to do with the code under test."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape.lang.schema :as ls]
            [hive-shape-go.edit :as edit]
            [hive-shape-go.render :as render]))

(def fixture
  (str/join
   "\n"
   ["package store"                                          ; 1
    ""                                                       ; 2
    "import ("                                               ; 3
    "\t\"errors\""                                           ; 4
    ")"                                                      ; 5
    ""                                                       ; 6
    "// ErrNotFound is returned when an id has no order."    ; 7
    "var ErrNotFound = errors.New(\"order not found\")"      ; 8
    ""                                                       ; 9
    "// Memory is an in-process Store."                      ; 10
    "type Memory struct {"                                   ; 11
    "\torders map[string]Order"                              ; 12
    "}"                                                      ; 13
    ""                                                       ; 14
    "// Save validates and stores an order."                 ; 15
    "func (m *Memory) Save(o Order) error {"                 ; 16
    "\tif o.ID == \"\" {"                                    ; 17
    "\t\treturn errors.New(\"order id is required\")"        ; 18
    "\t}"                                                    ; 19
    "\tm.orders[o.ID] = o"                                   ; 20
    "\treturn nil"                                           ; 21
    "}"                                                      ; 22
    ""]))                                                    ; 23

(deftest extent-of-a-block-declaration
  (testing "grows down to the column-zero brace and up over the doc comment"
    (is (= {:start-line 15 :end-line 22} (edit/decl-extent fixture 16))))
  (testing "with-doc? false leaves the comment alone"
    (is (= {:start-line 16 :end-line 22}
           (edit/decl-extent fixture 16 {:with-doc? false})))))

(deftest extent-of-a-single-line-declaration
  (is (= {:start-line 7 :end-line 8} (edit/decl-extent fixture 8)))
  (is (= {:start-line 8 :end-line 8}
         (edit/decl-extent fixture 8 {:with-doc? false}))))

(deftest extent-of-a-grouped-declaration
  (testing "an import block closes on `)` at column zero"
    (is (= {:start-line 3 :end-line 5} (edit/decl-extent fixture 3)))))

(deftest extent-refuses-an-address-outside-the-source
  (is (= :invalid-address (:reason (edit/decl-extent fixture 999))))
  (is (= :invalid-address (:reason (edit/decl-extent fixture 0)))))

(deftest a-supplied-end-line-is-authoritative-and-the-scan-does-not-run
  (testing "an index that agrees produces the same extent the scan would"
    (is (= {:start-line 15 :end-line 22} (edit/decl-extent fixture 16)))
    (is (= {:start-line 15 :end-line 22} (edit/decl-extent fixture 16 {:end-line 22}))))
  (testing "a SHORTER end line is honoured, not silently widened to the brace"
    (is (= {:start-line 15 :end-line 19} (edit/decl-extent fixture 16 {:end-line 19}))))
  (testing "the doc comment still grows the start upward"
    (is (= 15 (:start-line (edit/decl-extent fixture 16 {:end-line 22}))))
    (is (= 16 (:start-line (edit/decl-extent fixture 16 {:end-line 22 :with-doc? false})))))
  (testing "an end line outside the source, or before the start, is REFUSED"
    (is (= :invalid-address (:reason (edit/decl-extent fixture 16 {:end-line 999}))))
    (is (= :invalid-address (:reason (edit/decl-extent fixture 16 {:end-line 3})))))
  (testing "a single-line declaration takes the supplied end line too"
    (is (= {:start-line 7 :end-line 8} (edit/decl-extent fixture 8 {:end-line 8})))))

(deftest an-authoritative-end-line-flows-through-the-splices
  (testing "replace-decl honours it"
    (let [out (edit/replace-decl fixture 16 "func (m *Memory) Save(o Order) error {\n\treturn nil\n}"
                                 {:end-line 22 :with-doc? false})]
      (is (:ok out))
      (is (str/includes? (:source out) "// Save validates and stores an order."))
      (is (not (str/includes? (:source out) "order id is required")))))
  (testing "insert-decl-after anchors on it"
    (let [out (edit/insert-decl-after fixture 16 "func (m *Memory) Len() int {\n\treturn len(m.orders)\n}"
                                      {:end-line 22})]
      (is (:ok out))
      (is (< (str/index-of (:source out) "m.orders[o.ID] = o")
             (str/index-of (:source out) "func (m *Memory) Len() int {")))))
  (testing "a refused extent refuses the splice, and nothing is produced"
    (is (= :invalid-address (:reason (edit/replace-decl fixture 16 "x" {:end-line 999}))))))

(deftest replacing-a-declaration-keeps-its-neighbours
  (let [node {:go/kind :go/func
              :name "Save"
              :doc "Save validates and stores an order."
              :recv {:name "m" :type "*Memory"}
              :params [{:name "o" :type "Order"}]
              :results ["error"]
              :body [{:go/kind :go/if
                      :cond {:go/kind :go/binary :op "!="
                             :left {:go/kind :go/raw :source "err := validate(o); err"}
                             :right {:go/kind :go/ident :name "nil"}}
                      :then [{:go/kind :go/return :values [{:go/kind :go/ident :name "err"}]}]}
                     {:go/kind :go/assign
                      :lhs [{:go/kind :go/ident :name "m.orders[o.ID]"}]
                      :op "="
                      :rhs [{:go/kind :go/ident :name "o"}]}
                     {:go/kind :go/return :values [{:go/kind :go/ident :name "nil"}]}]}
        {:keys [source error]} (edit/replace-decl-with fixture 16 node)]
    (is (nil? error))
    (testing "the new body replaced the old"
      (is (str/includes? source "if err := validate(o); err != nil {"))
      (is (not (str/includes? source "order id is required"))))
    (testing "everything around it survived byte for byte"
      (is (str/includes? source "package store"))
      (is (str/includes? source "var ErrNotFound = errors.New(\"order not found\")"))
      (is (str/includes? source "type Memory struct {")))
    (testing "the doc comment was replaced, not duplicated"
      (is (= 1 (count (re-seq #"// Save validates and stores an order\."
                              source)))))))

(deftest inserting-a-declaration-leaves-one-blank-line
  (let [node {:go/kind :go/func
              :name "validate"
              :params [{:name "o" :type "Order"}]
              :results ["error"]
              :body [{:go/kind :go/return :values [{:go/kind :go/ident :name "nil"}]}]}
        rendered (render/render node)
        {:keys [source error]} (edit/insert-decl-after fixture 8 rendered)]
    (is (nil? error))
    (is (str/includes? source "func validate(o Order) error {"))
    (testing "the declaration it was inserted after is intact"
      (is (str/includes? source "var ErrNotFound = errors.New(\"order not found\")")))
    (testing "no run of three newlines was introduced"
      (is (not (str/includes? source "\n\n\n"))))))

(deftest verify-refuses-unformatted-and-unparseable-source
  (testing "a gofmt-clean file passes"
    (is (:ok (edit/verify fixture))))
  (testing "space indentation is refused as not-formatted, not accepted"
    (is (= :not-formatted
           (:reason (edit/verify (str/replace fixture "\t" "    "))))))
  (testing "a syntax error is refused as a parse error"
    (is (= :parse-error
           (:reason (edit/verify (str fixture "\nfunc broken( {\n")))))))

(deftest verify-tells-an-unclean-input-from-a-broken-edit
  ;; The one blocker the maturity note held the tier off :stable for: an
  ;; edit on a file that was NEVER gofmt-clean got the same refusal as an
  ;; edit that broke formatting, so the tier's correct refusal read as a
  ;; renderer bug to every consumer.
  (let [unclean "package main\n\nfunc  main() {}\n"
        clean "package main\n\nfunc main() {}\n"]
    (testing "an unclean candidate over an unclean input is the input's fault"
      (let [a (edit/verify unclean {:input unclean})]
        (is (= :input-not-formatted (:reason a)))
        (is (= clean (:formatted a)) "the formatted text is still offered, so a caller can gofmt-then-retry")))
    (testing "an unclean candidate over a CLEAN input is the edit's fault"
      (is (= :not-formatted (:reason (edit/verify unclean {:input clean})))))
    (testing "a clean candidate never looks at the input"
      (is (= {:ok clean} (edit/verify clean {:input unclean}))))
    (testing "the one-arity TCK entry cannot tell and says so with the old envelope"
      (is (= :not-formatted (:reason (edit/verify unclean)))))
    (testing "an unparseable candidate is a parse error before anything else"
      (is (= :parse-error (:reason (edit/verify "package main\nfunc {" {:input unclean})))))))

(deftest an-edit-that-breaks-formatting-is-caught-by-the-gate
  (testing "the postcondition that keeps extent detection exact"
    (let [{:keys [source]} (edit/replace-decl fixture 16 "func (m *Memory) Save(o Order) error {\n        return nil\n}")]
      (is (= :not-formatted (:reason (edit/verify source)))))))

;; =============================================================================
;; The file boundary
;;
;; The last declaration of a file is the one with no following line to anchor
;; against, and every Go file has exactly one. These pin both edits there.
;; =============================================================================

(defn- decl-start-lines
  "1-based lines beginning a top-level declaration in gofmt-clean Go."
  [source]
  (keep-indexed (fn [i l] (when (re-find #"^(func|type|var|const|import)\b" l) (inc i)))
                (str/split-lines source)))

(defn- extent-text
  [source {:keys [start-line end-line]}]
  (str/join "\n" (subvec (vec (str/split-lines source)) (dec start-line) end-line)))

(deftest replacing-a-declaration-with-its-own-text-is-the-identity
  (testing "over EVERY declaration, including the last one in the file"
    (doseq [ln (decl-start-lines fixture)]
      (let [ext (edit/decl-extent fixture ln)
            {:keys [source]} (edit/replace-decl fixture ln (extent-text fixture ext))]
        (is (= fixture source)
            (str "replacing the declaration at line " ln " with its own text "
                 "changed the file"))))))

(deftest replacing-the-last-declaration-leaves-no-trailing-blank-line
  (testing "the splice does not consume the newline that terminates the file, "
    (let [ext (edit/decl-extent fixture 16)
          {:keys [source]} (edit/replace-decl fixture 16 (extent-text fixture ext))]
      (testing "so re-terminating the replacement would double it"
        (is (not (str/ends-with? source "\n\n")))
        (is (= (count fixture) (count source))))
      (testing "and gofmt is the judge of that, not a string match"
        (is (:ok (edit/verify source)))))))

(deftest inserting-after-the-last-declaration-produces-valid-go
  (testing "anchoring at the last line's column 1 would split it around its "
    (let [{:keys [source error]} (edit/insert-decl-after fixture 16 "func probe() {}")]
      (testing "own closing brace, which gofmt reports as a parse error"
        (is (nil? error))
        (is (:ok (edit/verify source))))
      (testing "the new declaration lands after the one it was anchored to"
        (is (str/ends-with? source "func probe() {}\n"))
        (is (= 1 (count (re-seq #"func probe\(\) \{\}" source))))
        (is (str/includes? source "func (m *Memory) Save(o Order) error {")))
      (testing "separated by exactly one blank line"
        (is (not (str/includes? source "\n\n\n")))))))

;; =============================================================================
;; Deletion
;;
;; The asymmetric splice: replacing a declaration leaves the file's line
;; structure alone, removing one has to decide what happens to the blank line
;; that separated it from its neighbours. gofmt is the judge of that answer,
;; so every case below ends at `verify`.
;; =============================================================================

(deftest deleting-a-declaration-takes-its-doc-comment-with-it
  (let [{:keys [source deleted-text error]} (edit/delete-decl fixture 16)]
    (is (nil? error))
    (is (not (str/includes? source "func (m *Memory) Save(o Order) error {")))
    (is (not (str/includes? source "// Save validates and stores an order."))
        "a doc comment left behind describes a declaration that is gone")
    (testing "and :deleted-text is the declaration's own lines"
      (is (str/starts-with? deleted-text "// Save validates and stores an order."))
      (is (str/ends-with? deleted-text "}"))
      (is (not (str/ends-with? deleted-text "\n"))
          "the blank line the removal absorbed is not part of what was deleted"))
    (testing "with-doc? false leaves the comment standing"
      (let [{:keys [source]} (edit/delete-decl fixture 16 {:with-doc? false})]
        (is (str/includes? source "// Save validates and stores an order."))
        (is (not (str/includes? source "m.orders[o.ID] = o")))))))

(deftest deleting-a-single-line-declaration
  (let [{:keys [source deleted-text]} (edit/delete-decl fixture 8)]
    (is (= (str "// ErrNotFound is returned when an id has no order.\n"
                "var ErrNotFound = errors.New(\"order not found\")")
           deleted-text))
    (is (not (str/includes? source "ErrNotFound")))
    (testing "the neighbours it stood between are untouched and still separated"
      (is (str/includes? source ")\n\n// Memory is an in-process Store."))
      (is (not (str/includes? source "\n\n\n"))))
    (is (:ok (edit/verify source)))))

(deftest deleting-the-first-declaration-after-the-imports
  (let [{:keys [source]} (edit/delete-decl fixture 3)]
    (is (not (str/includes? source "import (")))
    (is (str/starts-with? source "package store\n\n// ErrNotFound")
        "exactly one blank line survives between the package clause and what
         now follows it")
    (is (:ok (edit/verify source)))))

(deftest deleting-the-last-declaration-leaves-one-terminating-newline
  (let [{:keys [source]} (edit/delete-decl fixture 16)]
    (testing "there is no following blank line to absorb, so the PRECEDING one goes"
      (is (str/ends-with? source "\torders map[string]Order\n}\n"))
      (is (not (str/ends-with? source "\n\n"))))
    (testing "and gofmt is the judge of that, not a string match"
      (is (:ok (edit/verify source))))))

(deftest deleting-refuses-an-address-outside-the-source
  (is (= :invalid-address (:reason (edit/delete-decl fixture 999))))
  (is (= :invalid-address (:reason (edit/delete-decl fixture 16 {:end-line 3}))))
  (testing "a supplied end-line is authoritative here too"
    (let [{:keys [deleted-text]} (edit/delete-decl fixture 16 {:end-line 19
                                                               :with-doc? false})]
      (is (str/ends-with? deleted-text "\t}")))))

(deftest deleting-is-pure
  (let [once (edit/delete-decl fixture 16)]
    (is (= once (edit/delete-decl fixture 16)))
    (is (= once (edit/delete-decl fixture 16))
        "no filesystem and no formatter: the same source is the same value,
         which is what lets a transaction preview a whole edit before any
         byte lands")))

;; =============================================================================
;; The deletion law, over a real corpus
;;
;; Every top-level declaration of every Go file this repository carries: the
;; source that remains after removing one must still be gofmt-clean, because
;; that is the precondition the NEXT edit's extent detection depends on.
;; =============================================================================

(def ^:private corpus
  "Go files in the checkout, as [path source]. Empty when not running from a
   checkout, which the law below reports rather than passing silently."
  (->> ["test/golden/gomod/store/store.go"
        "test/golden/gomod/store/store_test.go"
        "test/golden/gomod/app/app.go"
        "test/golden/gomod/app/app_ext_test.go"
        "resources/goast/index.go"
        "resources/goast/refs.go"
        "resources/goast/main.go"]
       (map io/file)
       (filter #(.isFile %))
       (mapv (juxt #(.getPath %) slurp))))

(deftest every-declaration-of-the-corpus-deletes-to-gofmt-clean-source
  (if (empty? corpus)
    (is true "not running from the checkout; the corpus cannot be read")
    (do
      (println "edit_test: deletion law over" (count corpus) "Go files")
      (doseq [[path source] corpus
              ln (decl-start-lines source)]
        (let [{:keys [source error] :as out} (edit/delete-decl source ln)]
          (is (nil? error) (str path ":" ln " refused: " (pr-str out)))
          (when (nil? error)
            (is (= {:ok source} (edit/verify source))
                (str "deleting the declaration at " path ":" ln
                     " left source gofmt would rewrite"))
            (is (not (str/ends-with? source "\n\n"))
                (str path ":" ln " left a trailing blank line"))))))))

;; =============================================================================
;; The module gate
;; =============================================================================

(def ^:private gomod-root
  (.getAbsolutePath (io/file "test/golden/gomod")))

(def ^:private go-available?
  (try (zero? (:exit (shell/sh "go" "version"))) (catch Throwable _ false)))

(defn- go-skipped!
  []
  (println "edit_test: no go toolchain, skipping the check-module arm")
  true)

(deftest a-clean-module-passes-every-gate-in-order
  (if-not go-available?
    (is (go-skipped!))
    (let [a (edit/check-module gomod-root ["store/store.go" "app/app.go"])]
      (is (ls/valid-check-answer? a) (str "not a CheckAnswer: " (pr-str a)))
      (is (true? (:ok a)))
      (is (= ["gofmt -l store/store.go app/app.go"
              "go vet ./..."
              "go build ./..."
              "go test ./..."]
             (mapv :gate (:runs a)))
          "the gates ran in the order a failure is cheapest to read in")
      (is (every? #(not (contains? % :output)) (:runs a))
          "a gate that passed printed nothing worth carrying"))))

(deftest skip-tests-runs-three-gates-not-four
  (if-not go-available?
    (is (go-skipped!))
    (let [a (edit/check-module gomod-root ["store/store.go"] {:skip-tests? true})]
      (is (true? (:ok a)))
      (is (= 3 (count (:runs a))))
      (is (not-any? #(= "go test ./..." (:gate %)) (:runs a))))))

(defn- broken-copy!
  "The fixture module, copied to a temp dir with one call to a function that
   does not exist. Answers the copy's root."
  []
  (let [dest (.toFile (java.nio.file.Files/createTempDirectory
                       "hive-shape-go-check"
                       (make-array java.nio.file.attribute.FileAttribute 0)))]
    (doseq [f (file-seq (io/file "test/golden/gomod"))
            :when (.isFile f)]
      (let [rel (str/replace (.getPath f) "test/golden/gomod/" "")
            out (io/file dest rel)]
        (io/make-parents out)
        (io/copy f out)))
    (spit (io/file dest "app/app.go")
          (str (slurp (io/file dest "app/app.go"))
               "\n// Broken calls a function no package declares.\n"
               "func Broken() error {\n\treturn undefinedHelper()\n}\n"))
    (.getAbsolutePath dest)))

(deftest a-failing-gate-stops-the-run-and-quotes-what-it-printed
  (if-not go-available?
    (is (go-skipped!))
    (let [a (edit/check-module (broken-copy!) ["app/app.go"])]
      (is (ls/valid-check-answer? a) (str "not a CheckAnswer: " (pr-str a)))
      (is (false? (:ok a)))
      (let [failed (last (:runs a))]
        (is (false? (:ok failed)))
        (is (= "go vet ./..." (:gate failed))
            "go vet type-checks before it looks for suspicious constructs, so
             an undefined identifier is refused THERE and never reaches the
             build gate — which is the order the gates are run in for exactly
             this reason")
        (is (str/includes? (:output failed) "undefinedHelper")
            (str "a refusal that does not name the identifier is a refusal a "
                 "caller cannot act on: " (pr-str (:output failed)))))
      (is (= #{"gofmt -l app/app.go" "go vet ./..."}
             (set (map :gate (:runs a))))
          "neither the build nor the tests ran: a gate already refused the
           tree, and a cascade of failures names the wrong one"))))

(deftest the-module-gate-refuses-a-root-that-is-not-a-directory
  (let [a (edit/check-module (.getAbsolutePath (io/file "deps.edn")) [])]
    (is (= :invalid-root (:reason a))
        "judged before the toolchain, so the refusal is the same with or
         without go on PATH")
    (is (string? (:error a)))
    (is (nil? (:runs a)) "a refusal is not a half-answer")))
