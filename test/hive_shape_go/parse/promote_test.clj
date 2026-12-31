(ns hive-shape-go.parse.promote-test
  "The promotion, driven by hand-written ast nodes.

   The wire shape is a plain map, so a fixture is written directly rather than
   recorded: a test that needs a Go toolchain to state what promotion MEANS is
   a test of the toolchain.

   The suite is organised around the oracle, because the oracle is what makes
   the round-trip law true. Every case is either `this promotes` or `this is
   demoted, and here is why the demotion is the honest answer`."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-shape-go.parse.promote :as promote]
            [hive-shape-go.render :as render]))

;; =============================================================================
;; Promotion
;; =============================================================================

(deftest an-identifier-promotes-to-a-node
  (let [n (promote/expr {:k "Ident" :src "sum" :Name "sum"})]
    (is (= {:go/kind :go/ident :name "sum"} n))))

(deftest a-literal-promotes-only-where-the-value-renders-back
  (testing "an integer is a value"
    (is (= {:go/kind :go/lit :value 42}
           (promote/expr {:k "BasicLit" :src "42" :Kind "INT" :Value "42"}))))
  (testing "a plain string is a value"
    (is (= {:go/kind :go/lit :value "boom"}
           (promote/expr {:k "BasicLit" :src "\"boom\"" :Kind "STRING"
                          :Value "\"boom\""}))))
  (testing "an escaped string keeps the AUTHOR's spelling, as raw"
    (let [n (promote/expr {:k "BasicLit" :src "\"a\\tb\"" :Kind "STRING"
                           :Value "\"a\\tb\""})]
      (is (= :go/raw (:go/kind n)))
      (is (= "\"a\\tb\"" (:source n))
          "re-escaping is a rewrite of source the author chose")))
  (testing "a rune is not modelled, and says so rather than guessing"
    (is (= :go/raw (:go/kind (promote/expr {:k "BasicLit" :src "'x'"
                                            :Kind "CHAR" :Value "'x'"}))))))

(deftest a-declaration-promotes-with-its-doc-comment
  (let [n (promote/decl
           {:k "FuncDecl"
            :src "// Total sums the lines.\nfunc Total() int64 {\n\treturn 0\n}"
            :Name {:k "Ident" :src "Total" :Name "Total"}
            :Doc {:k "CommentGroup" :src "// Total sums the lines."
                  :List [{:k "Comment" :src "// Total sums the lines."
                          :Text "// Total sums the lines."}]}
            :Type {:k "FuncType" :src "func() int64"
                   :Params {:k "FieldList" :src "()" :List []}
                   :Results {:k "FieldList" :src "int64"
                             :List [{:k "Field" :src "int64"
                                     :Type {:k "Ident" :src "int64"
                                            :Name "int64"}}]}}
            :Body {:k "BlockStmt" :src "{\n\treturn 0\n}"
                   :List [{:k "ReturnStmt" :src "return 0"
                           :Results [{:k "BasicLit" :src "0" :Kind "INT"
                                      :Value "0"}]}]}})]
    (is (= :go/func (:go/kind n)))
    (is (= "Total sums the lines." (:doc n))
        "the comment BODY, since the renderer re-marks it")
    (is (= [{:go/kind :go/return :values [{:go/kind :go/lit :value 0}]}]
           (:body n)))))

;; =============================================================================
;; The oracle
;; =============================================================================

(deftest a-promotion-that-does-not-render-back-is-refused
  (testing "the node is well formed and still wrong, so the bytes win"
    (let [n (promote/expr {:k "Ident" :src "total" :Name "sum"})]
      (is (= {:go/kind :go/raw :source "total"} n)
          "a schema-valid node that renders differently is a silent rewrite"))))

(deftest an-unmodelled-construct-carries-its-own-source
  (testing "expression stratum"
    (let [n (promote/expr {:k "IndexExpr" :src "xs[i]"})]
      (is (= {:go/kind :go/raw :source "xs[i]"} n))))
  (testing "statement stratum, which has a DIFFERENT raw kind"
    (let [n (promote/stmt {:k "RangeStmt" :src "for _, l := range xs {\n\tn++\n}"})]
      (is (= :go/raw-stmt (:go/kind n)))
      (is (= "for _, l := range xs {\n\tn++\n}" (:source n)))))
  (testing "a declaration is spliced as a statement, since Go writes it the same"
    (is (= :go/raw-stmt (:go/kind (promote/decl {:k "BadDecl" :src "???"}))))))

(deftest a-block-comment-demotes-the-declaration-that-carries-it
  (let [src "/* Alias names a thing. */\ntype Alias = int"
        n (promote/decl
           {:k "GenDecl" :src src :Tok "type"
            :Doc {:k "CommentGroup" :src "/* Alias names a thing. */"
                  :List [{:k "Comment" :src "/* Alias names a thing. */"
                          :Text "/* Alias names a thing. */"}]}
            :Specs [{:k "TypeSpec" :src "Alias = int"
                     :Name {:k "Ident" :src "Alias" :Name "Alias"}
                     :Type {:k "Ident" :src "int" :Name "int"}}]})]
    (is (= :go/raw-stmt (:go/kind n))
        "the vocabulary has no block comment, and re-marking it as // would
         change the author's source")
    (is (= src (:source n)))))

(deftest the-oracle-holds-for-every-node-it-returns
  (testing "whatever comes back renders to the bytes it came from"
    (doseq [[stratum ast] [[promote/expr {:k "Ident" :src "sum" :Name "sum"}]
                           [promote/expr {:k "Nope" :src "weird$$syntax"}]
                           [promote/stmt {:k "ReturnStmt" :src "return"
                                          :Results []}]
                           [promote/stmt {:k "Nope" :src "go f()"}]]]
      (let [n (stratum ast)]
        (is (= (:src ast) (render/render n))
            (str "round trip failed for " (:k ast)))))))

(deftest a-node-with-no-source-cannot-be-checked-and-is-not-guessed-at
  (let [n (promote/expr {:k "Ident" :Name "sum"})]
    (is (= :go/raw (:go/kind n)))
    (is (= "" (:source n))
        "no bytes to verify against means no promotion, not an unverified one")))

(deftest a-directive-doc-comment-promotes-rather-than-demoting
  ;; `//go:noinline` above a function is a directive, not prose. Before the
  ;; marker rule knew directives the candidate rendered `// go:noinline`, the
  ;; oracle refused it, and every declaration under a directive was spliced.
  (let [n (promote/decl
           {:k "FuncDecl"
            :src "//go:noinline\nfunc Total() int64 {\n\treturn 0\n}"
            :Name {:k "Ident" :src "Total" :Name "Total"}
            :Doc {:k "CommentGroup" :src "//go:noinline"
                  :List [{:k "Comment" :src "//go:noinline" :Text "//go:noinline"}]}
            :Type {:k "FuncType" :src "func() int64"
                   :Params {:k "FieldList" :src "()" :List []}
                   :Results {:k "FieldList" :src "int64"
                             :List [{:k "Field" :src "int64"
                                     :Type {:k "Ident" :src "int64" :Name "int64"}}]}}
            :Body {:k "BlockStmt" :src "{\n\treturn 0\n}"
                   :List [{:k "ReturnStmt" :src "return 0"
                           :Results [{:k "BasicLit" :src "0" :Kind "INT" :Value "0"}]}]}})]
    (is (= :go/func (:go/kind n)))
    (is (= "go:noinline" (:doc n)))
    (is (= "//go:noinline\nfunc Total() int64 {\n\treturn 0\n}" (render/render n))))
  (testing "prose that merely LOOKS like a directive once its space is stripped demotes"
    ;; `// go:noinline` is prose to Go. The body loses the space, the canonical
    ;; re-marking would mint a real directive, so the oracle refuses it.
    (let [n (promote/decl
             {:k "FuncDecl"
              :src "// go:noinline\nfunc Total() int64 {\n\treturn 0\n}"
              :Name {:k "Ident" :src "Total" :Name "Total"}
              :Doc {:k "CommentGroup" :src "// go:noinline"
                    :List [{:k "Comment" :src "// go:noinline" :Text "// go:noinline"}]}
              :Type {:k "FuncType" :src "func() int64"
                     :Params {:k "FieldList" :src "()" :List []}
                     :Results {:k "FieldList" :src "int64"
                               :List [{:k "Field" :src "int64"
                                       :Type {:k "Ident" :src "int64" :Name "int64"}}]}}
              :Body {:k "BlockStmt" :src "{\n\treturn 0\n}"
                     :List [{:k "ReturnStmt" :src "return 0"
                             :Results [{:k "BasicLit" :src "0" :Kind "INT" :Value "0"}]}]}})]
      (is (= :go/raw-stmt (:go/kind n)))
      (is (= "// go:noinline\nfunc Total() int64 {\n\treturn 0\n}" (:source n))))))

(deftest structured-names-the-difference-the-vocabulary-makes
  (is (true? (promote/structured? {:go/kind :go/ident :name "x"})))
  (is (false? (promote/structured? {:go/kind :go/raw :source "x"})))
  (is (false? (promote/structured? {:go/kind :go/raw-stmt :source "x"}))))
