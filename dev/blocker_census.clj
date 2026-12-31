(ns blocker-census
  "Rank the parse tier's REMAINING blockers by the construct that causes each,
   so the tail is worked in the order the corpus actually pays for.

     clojure -M:test:no-runner dev/blocker_census.clj

   `dev/parse_probe.clj` answers HOW MUCH is modelled and prints a handful of
   examples; it cannot say which of six constructs the examples stand for.
   This walks the same corpus and bins every blocker.

   THE BIN IS DECIDED AT THE FIRST DIFFERING BYTE, never over the whole
   string. A declaration usually contains several constructs, so a whole-string
   rule reports whichever pattern is listed first rather than the one that
   actually broke the round trip. An earlier revision did that and mis-binned
   a third of the corpus.

   A bin named `T? ...` is UNCLASSIFIED and prints its own divergence window:
   the residue is the next category to name, not noise to round away.

   Self-contained on purpose: the walk is re-stated here rather than loaded
   from parse_probe, whose `-main` runs on load."
  (:require [malli.core]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape-go.parse.goast :as goast]
            [hive-shape-go.parse.port :as port]
            [hive-shape-go.parse.promote :as promote]
            [hive-shape-go.render :as render]))

(def goroot (str/trim (:out (sh/sh "go" "env" "GOROOT"))))

(def roots ["/home/charlie/PP/hive/acme-go"
            (str goroot "/src/net/http")
            (str goroot "/src/strings")
            (str goroot "/src/encoding/json")])

(defn go-files [root]
  (->> (file-seq (io/file root))
       (filter #(and (.isFile ^java.io.File %) (str/ends-with? (.getName ^java.io.File %) ".go")))
       (remove #(str/includes? (.getPath ^java.io.File %) "/testdata/"))))

(defn- ast-node? [x] (and (map? x) (string? (:k x))))

(defn- children [n]
  (mapcat (fn [v]
            (cond (ast-node? v) [v]
                  (sequential? v) (filter ast-node? v)
                  :else nil))
          (vals (dissoc n :k :src :line :col :endLine :comments))))

(def ^:private structural
  #{"File" "BlockStmt" "FieldList" "Field" "GenDecl" "ImportSpec" "ValueSpec"
    "TypeSpec" "FuncType" "ParenExpr" "CommentGroup" "Comment"})

(defn- stratum-of [{:keys [k]}]
  (cond (str/ends-with? k "Decl") :decl
        (str/ends-with? k "Stmt") :stmt
        (str/ends-with? k "Clause") :stmt
        :else :expr))

(defn- label [n] (str (name (stratum-of n)) ":" (:k n)))

(def ^:private checked {:decl promote/decl :stmt promote/stmt :expr promote/expr})
(def ^:private unchecked {:decl promote/promote-decl :stmt promote/promote-stmt
                          :expr promote/promote-expr})

(defn- candidate [n] (try ((unchecked (stratum-of n)) n) (catch Throwable _ nil)))
(defn- demoted? [n] (not (promote/structured? ((checked (stratum-of n)) n))))

(defn- lossy? [n]
  (if (structural (:k n))
    (boolean (some lossy? (children n)))
    (and (some? (candidate n)) (demoted? n))))

(defn- blocker-nodes [n]
  (let [bad (filter lossy? (children n))]
    (if (empty? bad) [n] (mapcat blocker-nodes bad))))

(defn- explain [n]
  (let [c (try ((unchecked (stratum-of n)) n) (catch Throwable t (str "threw: " (.getMessage t))))]
    {:kind (label n)
     :want (:src n)
     :got (cond (nil? c) "<no promoter method>"
                (string? c) c
                :else (try (render/render c)
                           (catch Throwable t (str "unrenderable: " (.getMessage t)))))}))

(defn- import-decl? [d] (and (= "GenDecl" (:k d)) (= "import" (:Tok d))))

(defn- first-diff
  "Index of the first byte at which the two strings disagree."
  [^String a ^String b]
  (loop [i 0]
    (if (and (< i (count a)) (< i (count b)) (= (.charAt a i) (.charAt b i)))
      (recur (inc i))
      i)))

(defn classify
  "The SHAPE that made this blocker lose, decided at the FIRST byte where the
   author's text and the candidate's disagree.

   Classifying on the whole string mis-bins: a declaration containing three
   constructs matches whichever rule is listed first, not the one that
   actually broke it. The divergence point is the only place the cause is."
  [{:keys [kind want got]}]
  (let [w (str want) g (str got)]
    (if (= g "<no promoter method>")
      (cond (str/starts-with? w "type (") "T7 grouped type block"
            (str/starts-with? w "var (") "T7 grouped var block"
            :else (str "T?  no promoter: " kind))
      (let [i (first-diff w g)
            ;; the tail each side takes from the divergence, and the line the
            ;; divergence falls on
            wt (subs w i (min (count w) (+ i 40)))
            gt (subs g i (min (count g) (+ i 40)))
            head (subs w (max 0 (- i 40)) i)]
        (cond
          ;; one side keeps a newline the other spends on text
          (and (str/starts-with? wt "\n") (not (str/starts-with? gt "\n")))
          (cond
            (re-find #"[-+|&*/%^]\s*$" head) "T3 line-broken binary"
            (re-find #"[:=]=?\s*$" head)     "T3 line-broken assign RHS"
            (re-find #",\s*$" head)          "T2 multi-line parameter list"
            (re-find #"\{\s*$" head)         "T6 blank line after block open"
            ;; the author left a blank line before a closing brace: the newline
            ;; ending `head` and the one opening `wt` are consecutive
            (or (str/starts-with? wt "\n\n") (str/ends-with? head "\n"))
            "T6 blank line before block close"
            ;; a `const`/`var` the author grouped, whose specs the candidate
            ;; re-spells as separate declarations
            (re-find #"(?m)^\s*(const|var)\b" gt) "T7 grouped block inside a body"
            :else (str "T?  want-newline: " (pr-str head) " | " (pr-str wt)))

          ;; the candidate broke a line the author kept whole
          (and (str/starts-with? gt "\n") (not (str/starts-with? wt "\n")))
          (cond
            (re-find #"\{\s*$" head) "T8 trailing comment on head line"
            :else (str "T?  got-newline: " (pr-str head) " | " (pr-str gt)))

          ;; the comment marker's own spacing, either direction
          (re-find #"//\s*$" head)
          (if (str/starts-with? gt "/*") "T4 block comment" "T5 comment marker spacing")

          (or (str/starts-with? wt "/*") (str/starts-with? gt "// /*")) "T4 block comment"

          ;; a doc comment the candidate re-emitted inside a nested declaration
          (and (zero? i) (str/starts-with? g "//")) "T9 doc comment duplicated into DeclStmt"

          ;; column padding: one side has run-alignment spaces the other lacks
          (and (str/starts-with? wt "  ") (not (str/starts-with? gt "  ")))
          "T10 alignment run broken by a comment"

          ;; `type X = Y` is an ALIAS and `type X Y` is a DEFINED TYPE. Dropping
          ;; the `=` is not a layout loss, it is a different program that
          ;; compiles: the two are distinct types to Go's type checker.
          (and (str/starts-with? wt "= ") (str/starts-with? gt (subs wt 2)))
          "T14 type alias `=` DROPPED (miscompile)"

          ;; the candidate invented an empty body for a declaration that has none
          (and (str/starts-with? gt " {}") (str/blank? wt)) "T12 body-less func declaration"

          ;; the candidate repeated a trailing comment
          (str/starts-with? gt " //") "T11 trailing comment emitted twice"

          (str/starts-with? wt "struct{ ") "T1 one-line struct (residual)"

          :else (str "T?  " kind " " (pr-str head) " || w " (pr-str wt) " | g " (pr-str gt)))))))

(defn -main
  "With no argument, print the ranking. With one, print the FULL want/got pair
   of every blocker whose bin name contains it:

     clojure -M:test:no-runner dev/blocker_census.clj T10

   A truncated pair is a guess. The alignment bins in particular cannot be
   read from a window, because a column's width is a property of the whole
   run and a shortened fixture reproduces neither."
  [& args]
  (let [only (first args)
        host (goast/host)
        rows (atom [])]
    (doseq [root roots
            f (go-files root)]
      (let [source (slurp f)
            tree (try (port/ast-of host source) (catch Throwable _ nil))]
        (doseq [d (:decls tree)
                :when (not (import-decl? d))
                :when (not (promote/structured? (promote/decl d)))
                b (blocker-nodes d)]
          (swap! rows conj (assoc (explain b) :file (.getPath ^java.io.File f))))))
    (if only
      (let [hits (filter #(str/includes? (classify %) only) @rows)]
        (printf "\n%d blocker(s) in bins matching %s\n" (count hits) (pr-str only))
        (doseq [r hits]
          (printf "\n========================================\n%s\n%s\n"
                  (classify r) (:file r))
          (println "---- WANT (the author's bytes) ----")
          (println (:want r))
          (println "---- GOT (the candidate) ----")
          (println (:got r))))
      (let [by (frequencies (map classify @rows))]
        (println "\nREMAINING BLOCKERS, classified —" (count @rows) "total\n")
        (doseq [[k n] (sort-by (comp - val) by)]
          (printf "  %-42s %4d\n" k n))
        (println "\nUNCLASSIFIED SAMPLES\n")
        (doseq [r (->> @rows (filter #(str/starts-with? (classify %) "T?")) (take 10))]
          (printf "\n  %s  [%s]  %s\n    want %s\n    got  %s\n"
                  (classify r) (:kind r) (:file r)
                  (pr-str (subs (str (:want r)) 0 (min 200 (count (str (:want r))))))
                  (pr-str (subs (str (:got r)) 0 (min 200 (count (str (:got r))))))))))
    (flush)
    (shutdown-agents)))

(apply -main *command-line-args*)
