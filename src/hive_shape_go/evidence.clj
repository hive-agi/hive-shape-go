;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.evidence
  "The Go tier's `:evidence` entry: what a declaration's TYPES are, and what
   its BODY is, in the two shapes hive-shape's verification ladder derives
   from.

   `contract` answers a `:go/func` node's own signature as ONE malli function
   schema, `[:=> [:cat p...] ret]`, reading Go's type words through
   `type->schema`. `lower` walks the parsed body and answers `{:name :params
   :body}` over hive-shape's kernel surface, or a NAMED refusal.

   Both are pure and total, take an optional opts map that is currently
   ignored, and state facts only. Whether the facts are provable is
   `hive-shape.lang.evidence`'s judgement, never this tier's."
  (:require [clojure.string :as str]
            [hive-shape.lang.evidence.infix :as infix]
            [malli.core :as m]))

(def scalar-spellings
  "Go's predeclared scalar type words -> the malli schema each means.

   Every signed integer width is `:int`. Every unsigned one is
   `[:int {:min 0}]`, which is malli's spelling for a natural: there is no
   `:nat-int` keyword, and a lower bound of zero is what the kernel reads as
   definitionally Nat. `byte` is `uint8` under another name.

   Closed on purpose. `error`, `rune`, a pointer, a map, a channel and every
   named type are absent, so each becomes `:any` and is NAMED in
   `:unmapped` rather than silently claiming a type the kernel cannot read."
  {"int"     :int
   "int8"    :int
   "int16"   :int
   "int32"   :int
   "int64"   :int
   "uint"    [:int {:min 0}]
   "uint8"   [:int {:min 0}]
   "uint16"  [:int {:min 0}]
   "uint32"  [:int {:min 0}]
   "uint64"  [:int {:min 0}]
   "uintptr" [:int {:min 0}]
   "byte"    [:int {:min 0}]
   "bool"    :boolean
   "float32" :double
   "float64" :double
   "string"  :string})

(defn type->schema
  "One Go type spelling -> the malli schema it means, or nil when this tier
   does not map it. Pure and total.

   A slice `[]T` is `[:vector T]` when `T` maps, and nil when it does not: a
   vector of `:any` would claim a container whose elements prove nothing.
   Every other spelling answers nil, and the caller names it."
  [spelling]
  (let [s (str/trim (str spelling))]
    (cond
      (contains? scalar-spellings s) (get scalar-spellings s)
      (str/starts-with? s "[]") (when-let [el (type->schema (subs s 2))] [:vector el])
      :else nil)))

(defn- param-slots
  "Every ARGUMENT slot `params` declares, as `[name-or-nil type-spelling]`.

   One Go parameter group carries several names sharing a type, `(a, b int)`,
   and that is two slots. An unnamed parameter is one slot with no name."
  [params]
  (into []
        (mapcat (fn [{:keys [names name type]}]
                  (cond
                    (seq names) (mapv (fn [n] [n type]) names)
                    name [[name type]]
                    :else [[nil type]])))
        params))

(defn- result-spelling
  "The type spelling of one result entry, named or bare."
  [r]
  (if (map? r) (:type r) r))

(defn contract
  "The `:go/func` declaration's own signature as ONE malli function schema.

   Answers nil, meaning `this tier states no contract for it`, when `decl` is
   not a `:go/func`; when it is a METHOD, because a receiver is a hidden
   argument this tier does not model; and when it returns anything other than
   exactly ONE result, because Go's multiple returns and its bare procedures
   have no single-arity `[:=>]` to be spelled as.

   A type spelling `type->schema` does not map becomes `:any` in `:schema`
   and is named in `:unmapped`, which is empty exactly when nothing was lost."
  ([decl] (contract decl nil))
  ([decl _opts]
   (when (and (map? decl)
              (= :go/func (:go/kind decl))
              (nil? (:recv decl))
              (= 1 (count (:results decl))))
     (let [slots (param-slots (:params decl))
           spelled (conj (mapv second slots)
                         (result-spelling (first (:results decl))))
           mapped (mapv #(or (type->schema %) :any) spelled)]
       {:schema   [:=> (into [:cat] (pop mapped)) (peek mapped)]
        :unmapped (into [] (remove type->schema) spelled)
        :arity    (count slots)}))))

(def binary-heads
  "Go's binary operator spellings -> the head the kernel surface reads.

   `/` is `quot` and `%` is `rem`: Go's `/` on integers truncates, and
   lowering it to Clojure's `/` would make a verified definition mean
   something the source does not. `>`, `>=` and `!=` lower FAITHFULLY;
   normalising the first two and refusing the third is
   `hive-shape.lang.evidence.kernel`'s judgement, not this tier's."
  {"+"  '+
   "-"  '-
   "*"  '*
   "/"  'quot
   "%"  'rem
   "<"  '<
   "<=" '<=
   ">"  '>
   ">=" '>=
   "==" '==
   "!=" '!=})

(defn- unsupported
  "A refusal naming the construct that caused it."
  [construct extra]
  (merge {:error :unsupported-construct :construct construct} extra))

(defn- lower-expr
  "One parsed expression -> `{:form f}` or a refusal. `nm` is the enclosing
   declaration's own name, the only callee this fragment admits. Pure."
  [nm expr]
  (case (:go/kind expr)
    :go/ident
    {:form (symbol (:name expr))}

    :go/lit
    (let [v (:value expr)]
      (cond
        (boolean? v) {:form v}
        (integer? v) {:form (long v)}
        :else (unsupported :literal {:value v})))

    :go/binary
    (if-let [h (get binary-heads (:op expr))]
      (let [l (lower-expr nm (:left expr))
            r (lower-expr nm (:right expr))]
        (cond
          (:error l) l
          (:error r) r
          :else {:form (list h (:form l) (:form r))}))
      (unsupported :binary-operator {:op (:op expr)}))

    :go/call
    (let [f (:fn expr)
          callee (if (map? f)
                   (when (= :go/ident (:go/kind f)) (:name f))
                   f)]
      (if (and callee (= (str nm) callee))
        (let [args (mapv #(lower-expr nm %) (:args expr))]
          (or (first (filter :error args))
              {:form (apply list nm (map :form args))}))
        (unsupported :call {:fn callee})))

    :go/raw
    (let [r (infix/read-expr (:source expr))]
      (if (:error r)
        (unsupported :raw-expression {:cause (:error r) :at (:at r) :source (:source expr)})
        {:form (:form r)}))

    (unsupported (or (:go/kind expr) :expression) {})))

(defn- lower-stmts
  "A statement LIST -> `{:form f}` or a refusal. Pure.

   The fragment is three shapes, at any nesting: `return e` as the last
   statement; `if c { ... } return ...`; and `if c { ... } else { ... }`.
   Anything else is refused by name rather than lowered in part."
  [nm stmts]
  (let [[s & more] stmts]
    (cond
      (nil? s)
      (unsupported :empty-body {})

      (= :go/return (:go/kind s))
      (let [vs (:values s)]
        (cond
          (seq more) (unsupported :statement-after-return {})
          (not= 1 (count vs)) (unsupported :return-arity {:count (count vs)})
          :else (lower-expr nm (first vs))))

      (= :go/if (:go/kind s))
      (let [alt (or (:else s) (seq more))]
        (cond
          (:init s) (unsupported :if-with-init {})
          (nil? alt) (unsupported :if-without-alternative {})
          (and (:else s) (seq more)) (unsupported :statement-after-if {})
          :else
          (let [c (lower-expr nm (:cond s))
                t (lower-stmts nm (vec (:then s)))
                e (lower-stmts nm (vec alt))]
            (cond
              (:error c) c
              (:error t) t
              (:error e) e
              :else {:form (list 'if (:form c) (:form t) (:form e))}))))

      :else
      (unsupported (or (:go/kind s) :statement) {}))))

(defn lower
  "The `:go/func` declaration's body in hive-shape's kernel surface.

   What this tier lowers: a single `return e`; `if c { return x }` followed by
   `return y`, and `if c { return x } else { return y }`, nested freely; and
   inside an expression, identifiers, integer and boolean literals, Go's
   arithmetic and comparison operators through `binary-heads`, and a call of
   the function's OWN name. An expression the parser left as `:go/raw` text
   is read by the shared infix reader.

   Everything else is `{:error :unsupported-construct :construct ...}` and
   never a partial form: a loop, an assignment, a call of another function, a
   selector, a composite literal, a unary operator, several return values, a
   method receiver, an unnamed parameter."
  ([decl] (lower decl nil))
  ([decl _opts]
   (cond
     (not (and (map? decl) (= :go/func (:go/kind decl))))
     {:error :not-a-function}

     (:recv decl)
     (unsupported :method-receiver {})

     :else
     (let [slots (param-slots (:params decl))]
       (if (some (comp nil? first) slots)
         (unsupported :unnamed-parameter {})
         (let [nm (symbol (:name decl))
               r (lower-stmts nm (vec (:body decl)))]
           (if (:error r)
             r
             {:name   nm
              :params (mapv (comp symbol first) slots)
              :body   (:form r)})))))))

(m/=> type->schema [:=> [:cat :any] :any])
(m/=> contract [:function
                [:=> [:cat :any] [:maybe :map]]
                [:=> [:cat :any :any] [:maybe :map]]])
(m/=> lower [:function
             [:=> [:cat :any] :map]
             [:=> [:cat :any :any] :map]])
