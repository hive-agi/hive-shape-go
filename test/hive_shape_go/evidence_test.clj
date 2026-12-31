(ns hive-shape-go.evidence-test
  "The Go tier's evidence entries, held to hive-shape's judgement.

   Golden + property + mutation over the type-spelling CALCULATION, then the
   two entries over `:go/func` nodes built by hand in the tier's own
   vocabulary, so nothing here needs `go` on the PATH: the entries walk form
   data, and a hand-built node is the same data the parser answers."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-shape-go.descriptor :as d]
            [hive-shape-go.evidence :as ev]
            [hive-shape.lang.evidence :as evidence]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private gen-spelling
  (gen/one-of [(gen/elements (keys ev/scalar-spellings))
               (gen/fmap #(str "[]" %) (gen/elements (keys ev/scalar-spellings)))
               (gen/elements ["error" "rune" "*Memory" "map[string]int" "[]Order" "chan int" "any" "Order"])
               (gen/fmap #(str " " % " ") (gen/elements (keys ev/scalar-spellings)))]))

(deftrifecta type->schema-trifecta hive-shape-go.evidence/type->schema
  {:golden-path "test/golden/edn/evidence-type-schema.edn"
   :cases {:int "int"
           :int64 "int64"
           :uint "uint"
           :byte "byte"
           :bool "bool"
           :float "float64"
           :string "string"
           :slice-of-int "[]int"
           :slice-of-unmapped "[]Order"
           :error "error"
           :pointer "*Memory"
           :map "map[string]int"
           :padded " int "}
   :gen gen-spelling
   :num-tests 150
   :mutations [["always-int" (fn [_] :int)]
               ["unsigned-as-int" (fn [s] (let [s (str/trim (str s))] (if (str/starts-with? s "u") :int (get ev/scalar-spellings s))))]
               ["slice-of-anything" (fn [s] (let [s (str/trim (str s))] (if (str/starts-with? s "[]") [:vector :any] (get ev/scalar-spellings s))))]
               ["no-trim" (fn [s] (get ev/scalar-spellings (str s)))]]})

(defn- ident [n] {:go/kind :go/ident :name n})
(defn- lit [v] {:go/kind :go/lit :value v})
(defn- bin [op l r] {:go/kind :go/binary :op op :left l :right r})
(defn- ret [& vs] {:go/kind :go/return :values (vec vs)})
(defn- fn-decl [name params results body]
  {:go/kind :go/func :name name :params params :results results :body body})

(def ^:private add
  (fn-decl "Add" [{:names ["a" "b"] :type "int"}] ["int"]
           [(ret (bin "+" (ident "a") (ident "b")))]))

(deftest contract-and-lower-over-add
  (is (= {:schema [:=> [:cat :int :int] :int] :unmapped [] :arity 2} (ev/contract add)))
  (is (= {:name 'Add :params '[a b] :body '(+ a b)} (ev/lower add)))
  (is (= '[(malli.core/=> Add [:=> [:cat :int :int] :int])
           (ansatz.core/defn Add [a b] (+ a b))]
         (:forms (evidence/lift d/descriptor add)))))

(deftest the-fragment
  (testing "if with a trailing return, and if/else"
    (let [c (bin "<" (ident "a") (ident "b"))
          body1 [{:go/kind :go/if :cond c :then [(ret (ident "a"))]} (ret (ident "b"))]
          body2 [{:go/kind :go/if :cond c :then [(ret (ident "a"))] :else [(ret (ident "b"))]}]]
      (is (= '(if (< a b) a b) (:body (ev/lower (fn-decl "Min" [{:names ["a" "b"] :type "int"}] ["int"] body1)))))
      (is (= '(if (< a b) a b) (:body (ev/lower (fn-decl "Min" [{:names ["a" "b"] :type "int"}] ["int"] body2)))))))
  (testing "recursion on the function's own name, with a truncating division"
    (let [f (fn-decl "Fact" [{:name "n" :type "int"}] ["int"]
                     [{:go/kind :go/if :cond (bin "==" (ident "n") (lit 0))
                       :then [(ret (lit 1))]}
                      (ret (bin "*" (ident "n") {:go/kind :go/call :fn "Fact" :args [(bin "/" (ident "n") (lit 1))]}))])]
      (is (= '(if (== n 0) 1 (* n (Fact (quot n 1)))) (:body (ev/lower f))))
      (is (evidence/provable? d/descriptor f))))
  (testing "a raw expression goes through the shared reader"
    (is (= '(+ a (* b 2))
           (:body (ev/lower (fn-decl "R" [{:names ["a" "b"] :type "int"}] ["int"]
                                     [(ret {:go/kind :go/raw :source "a + b * 2"})])))))))

(deftest refusals-are-named
  (testing "a method has no contract and no lowering"
    (let [m (assoc add :recv {:name "m" :type "*Memory"})]
      (is (nil? (ev/contract m)))
      (is (= :method-receiver (:construct (ev/lower m))))))
  (testing "two results are no single-arity contract"
    (is (nil? (ev/contract (assoc add :results ["int" "error"])))))
  (testing "an unmapped result is named and refused by the kernel"
    (let [f (fn-decl "New" [] ["*Memory"] [(ret {:go/kind :go/composite :type "Memory"})])]
      (is (= ["*Memory"] (:unmapped (ev/contract f))))
      (is (= [:unmapped-type :non-kernel-type :unsupported-construct]
             (:reasons (evidence/provable d/descriptor f))))))
  (testing "a call of another function"
    (is (= :call (:construct (ev/lower (fn-decl "G" [{:name "n" :type "int"}] ["int"]
                                                [(ret {:go/kind :go/call :fn "helper" :args [(ident "n")]})]))))))
  (testing "inequality lowers faithfully and the kernel refuses it"
    (let [f (fn-decl "Differs" [{:names ["a" "b"] :type "int"}] ["bool"]
                     [(ret (bin "!=" (ident "a") (ident "b")))])]
      (is (= '(!= a b) (:body (ev/lower f))))
      (is (= [:inequality] (:reasons (evidence/provable d/descriptor f))))))
  (testing "not a function at all"
    (is (nil? (ev/contract {:go/kind :go/struct :name "S"})))
    (is (= {:error :not-a-function} (ev/lower {:go/kind :go/struct :name "S"})))))
