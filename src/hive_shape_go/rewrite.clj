;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.rewrite
  "A Go snippet with placeholders -> form data with HOLES, the pattern half of
   a structural rewrite. The matching and the substitution are hive-shape's
   (`hive-shape.lang.unify`), language-neutral; this namespace only says
   how Go spells a hole and how a snippet is read.

   A placeholder is an identifier beginning with two underscores: `__x`
   becomes the hole `?x`, and `__` alone the anonymous hole `_`. Only an
   identifier NODE becomes a hole; a name slot that is a string (a function's
   own name, a field) does not, so a pattern can name a function but cannot
   yet abstract over one.

   A snippet is read as an EXPRESSION first, then as a STATEMENT, then as a
   DECLARATION, and the first reading that parses AND promotes to structured
   form data wins. An expression is read by wrapping it as the argument of a
   call inside a function, and unwrapping the call; a statement by wrapping
   it in a function body that must hold exactly one statement.

   Rationale: an earlier design decision (the transaction the rewrite
   feeds), and hive-shape.lang.unify."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [hive-shape.lang.schema :as ls]
            [hive-shape-go.parse :as parse]
            [hive-shape-go.parse.promote :as promote]))

(def ^:private hole-prefix "__")

(defn- hole-ident?
  [node]
  (and (map? node) (= :go/ident (:go/kind node))
       (string? (:name node)) (str/starts-with? (:name node) hole-prefix)))

(defn- ident->hole
  [{:keys [name]}]
  (let [n (subs name (count hole-prefix))]
    (if (str/blank? n) '_ (symbol (str "?" n)))))

(defn holes-in
  "Turn every placeholder identifier in `node` into a hole. Pure."
  [node]
  (walk/postwalk (fn [f] (if (hole-ident? f) (ident->hole f) f)) node))

(defn- hole-keys
  [node]
  (let [acc (atom #{})]
    (walk/postwalk (fn [f]
                     (when (and (symbol? f) (str/starts-with? (name f) "?"))
                       (swap! acc conj (keyword (subs (name f) 1))))
                     f)
                   node)
    @acc))

(defn- structured-decl
  [parsed]
  (let [decls (:decls parsed)]
    (when (and (not (:error parsed)) (= 1 (count decls)) (promote/structured? (first decls)))
      (first decls))))

(defn- read-expr
  [snippet host]
  (let [src (str "package hiveshapegopattern\n\nfunc __hive() {\n\t__hive_ret(" snippet ")\n}\n")
        d   (structured-decl (parse/parse src host))
        s   (first (:body d))]
    (when (and d (= 1 (count (:body d)))
               (= :go/expr-stmt (:go/kind s))
               (= :go/call (get-in s [:expr :go/kind]))
               (= "__hive_ret" (get-in s [:expr :fn :name]))
               (= 1 (count (get-in s [:expr :args]))))
      (let [node (first (get-in s [:expr :args]))]
        (when (promote/structured? node) node)))))

(defn- read-stmt
  [snippet host]
  (let [body (->> (str/split-lines snippet) (map #(str "\t" %)) (str/join "\n"))
        src  (str "package hiveshapegopattern\n\nfunc __hive() {\n" body "\n}\n")
        d    (structured-decl (parse/parse src host))]
    (when (and d (= 1 (count (:body d))) (promote/structured? (first (:body d))))
      (first (:body d)))))

(defn- read-decl
  [snippet host]
  (structured-decl (parse/parse snippet host)))

(defn pattern
  "Go snippet -> PatternAnswer, or `{:error :reason}`.

   `opts` may carry `:host`, an IAstSource, so a test drives this without a
   toolchain; `:role` forces one reading (:expr, :stmt or :decl) instead of
   trying the three in order."
  ([snippet] (pattern snippet {}))
  ([snippet {:keys [host role] :as opts}]
   (if-not (and (string? snippet) (not (str/blank? snippet)))
     {:error "a pattern is a non-blank Go snippet" :reason :invalid-snippet}
     (let [hopts    (cond-> {} host (assoc :host host))
           readers  (cond-> []
                      (or (nil? role) (= :expr role)) (conj [:expr read-expr])
                      (or (nil? role) (= :stmt role)) (conj [:stmt read-stmt])
                      (or (nil? role) (= :decl role)) (conj [:decl read-decl]))
           found    (some (fn [[r f]] (when-let [n (f snippet hopts)] [r n])) readers)]
       (if-not found
         (let [base-msg (str "the snippet does not read as a structured Go "
                             (if role (name role) "expression, statement or declaration")
                             ": " (pr-str snippet))
               base-map {:error base-msg :reason :unreadable-pattern}
               qmark-re #"\?([A-Za-z_][A-Za-z0-9_]*)"
               hole-names (re-seq qmark-re snippet)]
           (if (seq hole-names)
             (let [corrected (str/replace snippet qmark-re "__$1")
                   retry     (pattern corrected (assoc opts :role role))]
               (if (:error retry)
                 base-map
                 (let [hole-strs (map second hole-names)
                       hint     (str "the Go tier spells a hole `__" (first hole-strs)
                                     "` not `?" (first hole-strs) "`")]
                   (assoc base-map :error (str base-msg "; " hint)
                          :suggestion corrected))))
             base-map))
         (let [[r node] found
               holed    (holes-in node)
               answer   {:node holed :role r :holes (hole-keys holed)}]
           (if (ls/valid-pattern-answer? answer)
             answer
             {:error "the pattern does not conform to PatternAnswer" :reason :invalid-answer})))))))
