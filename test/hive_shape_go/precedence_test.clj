(ns hive-shape-go.precedence-test
  "Round-trip gate for expression rendering: tree -> text -> tree.

   The re-parser below is an INDEPENDENT implementation of Go's expression
   grammar for the binary/unary sublanguage. Checking the renderer against
   itself cannot catch a missing parenthesis; checking it against a parser
   that only knows the language spec can.

   Rationale, and the measured miscompile this closes: hive memory, an earlier bug report."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape-go.go-spec :as spec]
            [hive-shape-go.render :as r]
            [hive-shape-go.schema :as s]))

;; =============================================================================
;; An independent parser for the sublanguage under test
;; =============================================================================

(def ^:private ops-by-length
  (vec (sort-by (comp - count) spec/binary-operators)))

(defn- tokenize
  "Source text -> [token]. Tokens are \"(\", \")\", an operator, or an identifier."
  [^String s]
  (loop [i 0 out []]
    (cond
      (>= i (count s)) out

      (Character/isWhitespace (.charAt s i)) (recur (inc i) out)

      (contains? #{\( \)} (.charAt s i))
      (recur (inc i) (conj out (str (.charAt s i))))

      :else
      (if-let [op (some #(when (.startsWith s % i) %) ops-by-length)]
        (recur (+ i (count op)) (conj out op))
        (let [end (loop [j i]
                    (if (and (< j (count s))
                             (or (Character/isLetterOrDigit (.charAt s j))
                                 (= \_ (.charAt s j))))
                      (recur (inc j))
                      j))]
          (if (= end i)
            (throw (ex-info "untokenizable" {:source s :at i}))
            (recur end (conj out (subs s i end)))))))))

(declare parse-expr)

(defn- parse-primary
  [tokens]
  (let [t (first tokens)]
    (cond
      (nil? t) (throw (ex-info "unexpected end of input" {}))
      (= "(" t) (let [[node rest*] (parse-expr (next tokens) 1)]
                  (when-not (= ")" (first rest*))
                    (throw (ex-info "unbalanced parenthesis" {:rest rest*})))
                  [node (next rest*)])
      :else [{:go/kind :go/ident :name t} (next tokens)])))

(defn- parse-expr
  "Precedence-climbing parse. [node remaining-tokens]."
  [tokens min-prec]
  (loop [[lhs remaining] (parse-primary tokens)]
    (let [t (first remaining)
          p (get spec/binary-precedence t)]
      (if (and p (>= p min-prec))
        (let [[rhs rest*] (parse-expr (next remaining) (inc p))]
          (recur [{:go/kind :go/binary :op t :left lhs :right rhs} rest*]))
        [lhs remaining]))))

(defn- reparse
  "Rendered Go expression text -> the node tree it denotes."
  [text]
  (let [[node remaining] (parse-expr (tokenize text) 1)]
    (when (seq remaining)
      (throw (ex-info "trailing tokens" {:text text :remaining remaining})))
    node))

(defn- round-trips? [node] (= node (reparse (r/render-expr node))))

;; =============================================================================
;; Fixtures
;; =============================================================================

(defn- id [n] {:go/kind :go/ident :name n})
(defn- bin [op l r] {:go/kind :go/binary :op op :left l :right r})

(deftest the-measured-miscompiles
  (testing "(a + b) * c, which rendered as a + b * c and computed 7 not 9"
    (let [tree (bin "*" (bin "+" (id "a") (id "b")) (id "c"))]
      (is (= "(a + b) * c" (r/render-expr tree)))
      (is (round-trips? tree))))

  (testing "(p || q) && r, which rendered as p || q && r and flipped a guard"
    (let [tree (bin "&&" (bin "||" (id "p") (id "q")) (id "r"))]
      (is (= "(p || q) && r" (r/render-expr tree)))
      (is (round-trips? tree)))))

(deftest parentheses-appear-only-where-the-tree-needs-them
  (testing "a tighter child needs none"
    (is (= "a + b * c" (r/render-expr (bin "+" (id "a") (bin "*" (id "b") (id "c"))))))
    (is (= "p || q && r" (r/render-expr (bin "||" (id "p") (bin "&&" (id "q") (id "r")))))))

  (testing "equal precedence on the LEFT needs none: the operators are left-associative"
    (is (= "a - b - c" (r/render-expr (bin "-" (bin "-" (id "a") (id "b")) (id "c"))))))

  (testing "equal precedence on the RIGHT is a different tree and must be parenthesised"
    (let [tree (bin "-" (id "a") (bin "-" (id "b") (id "c")))]
      (is (= "a - (b - c)" (r/render-expr tree)))
      (is (round-trips? tree))))

  (testing "a unary operand that is binary is parenthesised"
    (is (= "-(a + b)"
           (r/render-expr {:go/kind :go/unary :op "-"
                           :operand (bin "+" (id "a") (id "b"))})))
    (is (= "!ok" (r/render-expr {:go/kind :go/unary :op "!" :operand (id "ok")})))))

;; =============================================================================
;; The property: the failure is structural, not operator-specific
;; =============================================================================

(def ^:private gen-ident
  (gen/fmap id (gen/elements ["a" "b" "c" "d" "x" "y"])))

(def ^:private gen-expr
  (gen/recursive-gen
   (fn [inner]
     (gen/fmap (fn [[op l r]] (bin op l r))
               (gen/tuple (gen/elements (vec spec/binary-operators)) inner inner)))
   gen-ident))

(defspec rendering-denotes-the-tree-it-was-given 400
  (prop/for-all [tree gen-expr]
    (round-trips? tree)))

(defspec every-rendered-tree-is-a-valid-node 400
  (prop/for-all [tree gen-expr]
    (s/node? tree)))

;; =============================================================================
;; The gate whose absence let the schema and the renderer disagree
;; =============================================================================

(deftest the-schema-accepts-exactly-what-the-renderer-emits
  (testing "every binary operator the spec names is renderable AND valid"
    (doseq [op spec/binary-operators]
      (let [tree (bin op (id "x") (id "y"))]
        (is (= (str "x " op " y") (r/render-expr tree)) (str op " renders"))
        (is (s/node? tree) (str op " validates")))))

  (testing "every unary operator likewise"
    (doseq [op spec/unary-operators]
      (let [tree {:go/kind :go/unary :op op :operand (id "x")}]
        (is (= (str op "x") (r/render-expr tree)) (str op " renders"))
        (is (s/node? tree) (str op " validates")))))

  (testing "the bitwise operators the first enum omitted, named explicitly"
    (doseq [op ["&" "|" "^" "&^" "<<" ">>"]]
      (is (s/node? (bin op (id "x") (id "y")))
          (str op " was renderable and unschemable")))))

(deftest an-unknown-kind-explains-itself
  (let [bad {:go/kind :go/no-such-thing :name "x"}]
    (is (false? (s/node? bad)))
    (testing "and the explanation names the kind rather than a dispatch miss"
      (is (str/includes? (pr-str (s/explain-node bad)) "unknown :go/kind")))))
