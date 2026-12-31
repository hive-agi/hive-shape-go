;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.vocab-test
  "Wave-2 vocabulary coverage through the house test stack.

   Three facets, and they answer three different questions:

     GOLDEN    the exact Go spelling of every wave-2 kind, snapshotted. This
               is the only artifact that pins LAYOUT, and layout is what wave 2
               is mostly about.
     PROPERTY  the renderer is total over the schema: anything `Node` accepts
               renders to a string without throwing.
     MUTATION  each mutant is a wave-2 feature undone. If the golden cases
               cannot tell the mutant from the real renderer, they are not
               pinning that feature and the suite has a blind spot there.

   The mutation facet is the one with teeth. A golden file is only as good as
   the cases in it, and nothing about a snapshot tells you whether it would
   have caught the regression you care about; a mutant does."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-shape-go.render :as render]
            [hive-shape-go.schema :as schema]))

;; The renderer as it is BEFORE the mutation facet rebinds its var. Captured on
;; purpose: a mutant expressed as "the real output, spoiled" must reach an
;; implementation the rebind cannot see, or it recurses into itself.
(def ^:private real-render render/render)

;; =============================================================================
;; The cases: one per kind wave 2 added
;; =============================================================================

(def ^:private ident {:go/kind :go/ident :name "x"})

(defn- call [f & args]
  {:go/kind :go/call :fn f :args (vec args)})

(def wave-2-cases
  "One node per kind wave 2 introduced, plus the two LAYOUT features that have
   no kind of their own. Keyed by what each is here to pin."
  {;; the two `for` shapes, and the three spellings of the first
   :for-three-clause
   {:go/kind :go/for
    :init {:go/kind :go/assign :lhs [{:go/kind :go/ident :name "i"}] :op ":="
           :rhs [{:go/kind :go/lit :value 0}]}
    :cond {:go/kind :go/binary :op "<" :left {:go/kind :go/ident :name "i"}
           :right {:go/kind :go/lit :value 10}}
    :post {:go/kind :go/inc-dec :op "++" :operand {:go/kind :go/ident :name "i"}}
    :body [{:go/kind :go/expr-stmt :expr (call "use" ident)}]}

   :for-bare {:go/kind :go/for :body [{:go/kind :go/branch :op "break"}]}

   :for-cond-only
   {:go/kind :go/for
    :cond {:go/kind :go/ident :name "ok"}
    :body [{:go/kind :go/branch :op "continue"}]}

   :range-key-value
   {:go/kind :go/range
    :key {:go/kind :go/ident :name "i"} :value {:go/kind :go/ident :name "v"}
    :op ":=" :coll {:go/kind :go/ident :name "xs"}
    :body [{:go/kind :go/expr-stmt :expr (call "use" {:go/kind :go/ident :name "v"})}]}

   :range-bare
   {:go/kind :go/range :coll {:go/kind :go/ident :name "xs"}
    :body [{:go/kind :go/expr-stmt :expr (call "tick")}]}

   ;; switch, its clauses, and `default`
   :switch
   {:go/kind :go/switch
    :tag {:go/kind :go/ident :name "kind"}
    :cases [{:values [{:go/kind :go/ident :name "A"}
                      {:go/kind :go/ident :name "B"}]
             :body [{:go/kind :go/return :values [{:go/kind :go/lit :value 1}]}]}
            {:body [{:go/kind :go/return :values [{:go/kind :go/lit :value 0}]}]}]}

   ;; the one-line statements
   :branch-labelled {:go/kind :go/branch :op "goto" :label "done"}
   :inc-dec {:go/kind :go/inc-dec :op "--" :operand ident}
   :defer {:go/kind :go/defer :call (call "f.Close")}
   :go-stmt {:go/kind :go/go :call (call "worker" ident)}

   ;; the primary expressions, and the parenthesisation they forced
   :index {:go/kind :go/index :target {:go/kind :go/ident :name "xs"}
           :index {:go/kind :go/lit :value 3}}
   :slice-both {:go/kind :go/slice :target {:go/kind :go/ident :name "xs"}
                :low {:go/kind :go/lit :value 1} :high {:go/kind :go/lit :value 4}}
   :slice-open {:go/kind :go/slice :target {:go/kind :go/ident :name "xs"}}
   :slice-three {:go/kind :go/slice :target {:go/kind :go/ident :name "xs"}
                 :low {:go/kind :go/lit :value 0}
                 :high {:go/kind :go/lit :value 2}
                 :max {:go/kind :go/lit :value 8}}
   :type-assert {:go/kind :go/type-assert :target ident :type "*Foo"}
   :type-expr-in-make (call "make" {:go/kind :go/type-expr :type "[]byte"}
                            {:go/kind :go/lit :value 0})

   ;; A dereference is the target of an index, so it must be parenthesised.
   ;; This case exists because `*p[i]` is a DIFFERENT program from `(*p)[i]`
   ;; and the old two-level precedence table emitted the first.
   :deref-indexed
   {:go/kind :go/index
    :target {:go/kind :go/unary :op "*" :operand {:go/kind :go/ident :name "p"}}
    :index {:go/kind :go/lit :value 0}}

   :sum-selected
   {:go/kind :go/selector
    :target {:go/kind :go/binary :op "+"
             :left {:go/kind :go/ident :name "a"}
             :right {:go/kind :go/ident :name "b"}}
    :field "Field"}

   ;; the two LAYOUT features, which no census can see
   :composite-multiline
   {:go/kind :go/composite :type "[]string" :multiline? true
    :elements [{:go/kind :go/lit :value "a"} {:go/kind :go/lit :value "b"}]}

   :composite-inline
   {:go/kind :go/composite :type "[]string"
    :elements [{:go/kind :go/lit :value "a"} {:go/kind :go/lit :value "b"}]}

   :blank-line-between-paragraphs
   {:go/kind :go/func :name "F"
    :body [{:go/kind :go/expr-stmt :expr (call "first")}
           {:go/kind :go/blank}
           {:go/kind :go/expr-stmt :expr (call "second")}]}})

;; =============================================================================
;; The mutants: each one is a wave-2 feature undone
;; =============================================================================

(def ^:private mutants
  [["blank-lines-dropped"
    ;; The exact regression that would undo the paragraph-break fix.
    (fn [node]
      (->> (real-render node) str/split-lines (remove str/blank?) (str/join "\n")))]

   ["composite-collapsed-to-one-line"
    (fn [node]
      (-> (real-render node) (str/replace #"\{\n\s*" "{") (str/replace #",\n\}" "}")))]

   ["index-brackets-become-parens"
    (fn [node] (-> (real-render node) (str/replace "[" "(") (str/replace "]" ")")))]

   ["primary-parentheses-dropped"
    ;; Undoes go-spec's third precedence level: `(*p)[0]` back to `*p[0]`.
    (fn [node] (str/replace (real-render node) #"\((\*?\w+)\)" "$1"))]

   ["case-labels-indented-like-a-body"
    (fn [node]
      (->> (str/split-lines (real-render node))
           (map (fn [l] (if (re-find #"^(case |default:)" l) (str "\t" l) l)))
           (str/join "\n")))]])

;; =============================================================================
;; The three facets
;; =============================================================================

;; The generator is written rather than derived, and the reason is worth
;; recording: `Node`'s three strata each carry a `::m/default` branch that is
;; `[:fn (constantly false)]`, so an unrecognised `:go/kind` explains itself
;; instead of reporting an anonymous dispatch miss. malli cannot generate
;; through a `:fn`, so `Node` is deliberately ungenerable as a whole. The
;; explain-branch is worth more than the free generator; this pays for it.
(def ^:private gen-name (gen/elements ["x" "i" "ok" "total" "o.ID" "Order"]))

(def ^:private gen-expr
  (gen/recursive-gen
   (fn [inner]
     (gen/one-of
      [(gen/fmap (fn [[t f]] {:go/kind :go/selector :target t :field f})
                 (gen/tuple inner gen-name))
       (gen/fmap (fn [[t i]] {:go/kind :go/index :target t :index i})
                 (gen/tuple inner inner))
       (gen/fmap (fn [[t l h]] {:go/kind :go/slice :target t :low l :high h})
                 (gen/tuple inner inner inner))
       (gen/fmap (fn [t] {:go/kind :go/type-assert :target t :type "*Foo"}) inner)
       (gen/fmap (fn [[op a b]] {:go/kind :go/binary :op op :left a :right b})
                 (gen/tuple (gen/elements ["+" "*" "==" "&&" "||"]) inner inner))
       (gen/fmap (fn [[op a]] {:go/kind :go/unary :op op :operand a})
                 (gen/tuple (gen/elements ["-" "!" "*" "&"]) inner))
       (gen/fmap (fn [[f args]] {:go/kind :go/call :fn f :args args})
                 (gen/tuple inner (gen/vector inner 0 3)))
       (gen/fmap (fn [es] {:go/kind :go/composite :type "[]int" :elements es})
                 (gen/vector inner 0 3))
       (gen/fmap (fn [es] {:go/kind :go/composite :type "[]int" :multiline? true
                           :elements es})
                 (gen/vector inner 1 3))]))
   (gen/one-of [(gen/fmap (fn [n] {:go/kind :go/ident :name n}) gen-name)
                (gen/fmap (fn [v] {:go/kind :go/lit :value v}) gen/small-integer)])))

(def ^:private gen-stmt
  (gen/recursive-gen
   (fn [inner]
     (gen/one-of
      [(gen/fmap (fn [[c b]] {:go/kind :go/for :cond c :body b})
                 (gen/tuple gen-expr (gen/vector inner 0 2)))
       (gen/fmap (fn [[k c b]] {:go/kind :go/range :key k :op ":=" :coll c :body b})
                 (gen/tuple gen-expr gen-expr (gen/vector inner 0 2)))
       (gen/fmap (fn [[t b1 b2]] {:go/kind :go/switch :tag t
                                  :cases [{:values [t] :body b1} {:body b2}]})
                 (gen/tuple gen-expr (gen/vector inner 0 2) (gen/vector inner 0 2)))
       (gen/fmap (fn [[c t e]] {:go/kind :go/if :cond c :then t :else e})
                 (gen/tuple gen-expr (gen/vector inner 0 2) (gen/vector inner 0 2)))]))
   (gen/one-of
    [(gen/fmap (fn [e] {:go/kind :go/expr-stmt :expr e}) gen-expr)
     (gen/fmap (fn [e] {:go/kind :go/defer :call e}) gen-expr)
     (gen/fmap (fn [e] {:go/kind :go/go :call e}) gen-expr)
     (gen/fmap (fn [e] {:go/kind :go/inc-dec :op "++" :operand e}) gen-expr)
     (gen/return {:go/kind :go/blank})
     (gen/elements [{:go/kind :go/branch :op "break"}
                    {:go/kind :go/branch :op "continue"}])])))

(def ^:private gen-node (gen/one-of [gen-expr gen-stmt]))

(defn- well-formed-output?
  "What every render must satisfy, whatever the node.

   Trailing whitespace is the one that actually fires: `layout` pads by depth,
   so any construct that emits an empty line at a non-zero depth produces a
   line of tabs. gofmt strips those, which means such a file is not a gofmt
   fixpoint and the round-trip law fails on the NEXT read, far from the cause."
  [out]
  (and (string? out)
       (schema/node? {:go/kind :go/raw :source out})
       (not (re-find #"[ \t]+\n" out))
       (not (re-find #"[ \t]+$" out))))

(deftrifecta render-wave-2
  hive-shape-go.render/render
  {:golden-path "test/golden/wave2-vocabulary.edn"
   :cases       wave-2-cases
   :mutations   mutants
   :gen         gen-node
   :pred        well-formed-output?
   :num-tests   200})

;; =============================================================================
;; The drift guard
;; =============================================================================

(deftest every-declared-kind-has-a-render-method
  ;; The kind registry and the renderer's method table are two projections of
  ;; one vocabulary, and nothing else compares them. Wave 2 added eleven kinds
  ;; across three files; this is what fails if a later wave adds a kind to the
  ;; schema and forgets the method, which reads as a runtime dispatch miss deep
  ;; inside a promotion rather than as a missing feature.
  (testing "expressions"
    (doseq [k schema/expression-kinds]
      (is (contains? (methods render/render-expr) k)
          (str "no render-expr method for " k))))
  (testing "statements"
    (doseq [k schema/statement-kinds]
      (is (contains? (methods render/render-stmt) k)
          (str "no render-stmt method for " k))))
  (testing "declarations"
    ;; render-decl legitimately falls through to render-stmt for the kinds Go
    ;; admits in both positions, so a declaration kind is covered by EITHER.
    (doseq [k schema/declaration-kinds]
      (is (or (contains? (methods render/render-decl) k)
              (contains? (methods render/render-stmt) k))
          (str "no render-decl or render-stmt method for " k)))))

(deftest the-golden-cases-cover-every-kind-wave-2-added
  ;; A golden file is only as strong as its case list, and a case list drifts
  ;; silently. This names the wave explicitly so adding a kind without a case
  ;; is a failure rather than a quiet hole in the snapshot.
  (let [rendered (str/join "\n" (map real-render (vals wave-2-cases)))
        covered (into #{}
                      (comp (map :go/kind) (remove nil?))
                      (tree-seq coll? seq (vals wave-2-cases)))]
    (doseq [k [:go/for :go/range :go/switch :go/branch :go/inc-dec :go/defer
               :go/go :go/index :go/slice :go/type-assert :go/type-expr
               :go/blank]]
      (is (contains? covered k) (str "wave 2 added " k " with no golden case")))
    (is (str/includes? rendered "(*p)[0]")
        "the primary-precedence case must actually exercise parenthesisation")
    (is (str/includes? rendered "[]string{\n")
        "the multiline-composite case must actually break the literal")))
