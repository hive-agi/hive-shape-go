(ns parse-probe
  "How much of a real Go corpus does the PARSE tier actually model, and is the
   oracle it is judged by telling the truth?

   Run from the hive-shape-go checkout:

     clojure -M dev/parse_probe.clj                 # acme-go + a stdlib sample
     clojure -M dev/parse_probe.clj /path/to/pkg    # any roots

   A dev script, not a test: it reads sibling repos and $GOROOT, so it would
   go red for reasons that have nothing to do with this library. It exists
   because the wave-3 ranking must be re-runnable — a measurement nobody can
   repeat is not evidence.

   THREE NUMBERS, AND THEY ARE NOT THE SAME NUMBER

     SRC FIDELITY   :src of a declaration is a substring of the file it came
                    from. This is a claim about the SERIALIZER, and it is the
                    precondition of the other two: :src is the oracle's ground
                    truth, so a mangled :src makes agreement meaningless.

                    Measured modulo INTERIOR PADDING, because gofmt aligns the
                    one-line bodies of consecutive declarations into a column
                    the way it aligns struct fields:

                        func (d dirs) len() int          { return len(d) }
                        func (d dirs) isDir(i int) bool  { return d[i]... }

                    That padding belongs to the RUN, not to either declaration,
                    and a declaration printed on its own has no run to align
                    against. Counting it as infidelity would blame the
                    serializer for the neighbours, and the law this library
                    owes is per-declaration.

     ROUND TRIP     (render (promote decl)) = :src. Holds by construction, so
                    a failure here is a defect in the demotion path itself.

     STRUCTURED     the promotion is modelled rather than spliced. The number
                    a vocabulary wave moves.

   TWO TABLES, AND THE DIFFERENCE BETWEEN THEM IS THE WHOLE POINT

     BLOCKERS   the deepest node that produced a WRONG answer: a candidate
                promotion that does not render back to its own bytes. This is
                where the author's code is being lost, and it is what decides
                the next wave.

     GAPS       nodes with no promoter at all. These cost a splice and lose
                nothing: `raw` is an identity on the text it is handed, so an
                unmodelled construct does not demote the declaration around
                it. Ranking on this table instead of the first one ranks
                cheapness above correctness.

   A declaration is blamed on itself only when nothing inside it lost
   anything, because `FuncDecl 559` says nothing about what to build next."
  (:require [malli.core]
            ;; malli.core FIRST and alone: hive-shape's AOT jar crashes with an
            ;; unbound-fn error if it is the first require to reach malli.
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-go.parse.goast :as goast]
            [hive-shape-go.parse.port :as port]
            [hive-shape-go.parse.promote :as promote]
            [hive-shape-go.render :as render]))

(def ^:private default-roots
  ["/home/charlie/PP/hive/acme-go"
   (str (str/trim (:out (clojure.java.shell/sh "go" "env" "GOROOT"))) "/src/net/http")
   (str (str/trim (:out (clojure.java.shell/sh "go" "env" "GOROOT"))) "/src/strings")
   (str (str/trim (:out (clojure.java.shell/sh "go" "env" "GOROOT"))) "/src/encoding/json")])

(defn- go-files
  [root]
  (->> (file-seq (io/file root))
       (filter #(and (.isFile ^java.io.File %)
                     (str/ends-with? (.getName ^java.io.File %) ".go")))
       (remove #(str/includes? (.getPath ^java.io.File %) "/testdata/"))
       (sort-by #(.getPath ^java.io.File %))))

;; =============================================================================
;; Walking the generic tree
;; =============================================================================

(defn- ast-node? [x] (and (map? x) (string? (:k x))))

(defn- children
  "Every ast node one level below `n`, in field order. The generic tree is
   plain data, so this needs no vocabulary of its own."
  [n]
  (mapcat (fn [v]
            (cond
              (ast-node? v) [v]
              (sequential? v) (filter ast-node? v)
              :else nil))
          (vals (dissoc n :k :src :line :col :endLine :comments))))

(def ^:private structural
  "Nodes hive-shape-go models as FIELDS of their parent rather than as kinds,
   mirroring census.go's set. None has a promoter of its own, so judging one
   directly would report every function in the corpus as a gap. They are
   walked THROUGH: a structural node blocks exactly when something under it
   does, and the blame lands on that."
  #{"File" "BlockStmt" "FieldList" "Field" "GenDecl" "ImportSpec" "ValueSpec"
    "TypeSpec" "FuncType" "ParenExpr" "CommentGroup" "Comment"})

(defn- stratum-of
  "Which promoter judges this node. go/ast's own naming is the authority:
   a type whose name ends in Decl is a declaration, Stmt or Clause a
   statement, and everything else is judged as an expression."
  [{:keys [k]}]
  (cond
    (str/ends-with? k "Decl") :decl
    (str/ends-with? k "Stmt") :stmt
    (str/ends-with? k "Clause") :stmt
    :else :expr))

(defn- label [n] (str (name (stratum-of n)) ":" (:k n)))

(def ^:private checked
  {:decl promote/decl :stmt promote/stmt :expr promote/expr})

(def ^:private unchecked
  {:decl promote/promote-decl :stmt promote/promote-stmt :expr promote/promote-expr})

(defn- candidate
  [n]
  (try ((unchecked (stratum-of n)) n) (catch Throwable _ nil)))

(defn- demoted? [n] (not (promote/structured? ((checked (stratum-of n)) n))))

(defn- lossy?
  "This node produced a WRONG answer: a candidate promotion that does not
   render back to its own bytes.

   A node with NO promoter is a different thing and is deliberately excluded.
   Its `checked` result is raw, raw is an identity on the text it was given,
   and the enclosing declaration therefore renders correctly around it. So an
   unmodelled construct does not demote its parent, and blaming a declaration
   on the unmodelled leaf it happens to contain — as an earlier version of
   this walk did — ranks a construct that costs nothing above one that is
   silently losing the author's code."
  [n]
  (if (structural (:k n))
    (boolean (some lossy? (children n)))
    (and (some? (candidate n)) (demoted? n))))

(defn- blocker-nodes
  "The DEEPEST lossy nodes under `n`. A declaration is blamed on itself only
   when nothing inside it lost anything."
  [n]
  (let [bad (filter lossy? (children n))]
    (if (empty? bad) [n] (mapcat blocker-nodes bad))))

(defn- unmodelled
  "Every node under `n` that has no promoter at all: the VOCABULARY gap,
   counted separately because it costs a splice and never a silent loss."
  [n]
  (mapcat (fn [c]
            (concat (when-not (or (structural (:k c)) (candidate c)) [(label c)])
                    (unmodelled c)))
          (children n)))

(defn- blockers [n] (map label (blocker-nodes n)))

(defn- explain
  "Why this node refused: the bytes it had to reproduce, beside the bytes its
   candidate promotion actually renders. A ranking says WHAT to build; this
   says what the construct loses, which is what decides how to model it."
  [n]
  (let [f ({:decl promote/promote-decl :stmt promote/promote-stmt
            :expr promote/promote-expr} (stratum-of n))
        candidate (try (f n) (catch Throwable t (str "threw: " (.getMessage t))))]
    {:kind (label n)
     :want (:src n)
     :got (cond
            (nil? candidate) "<no promoter method>"
            (string? candidate) candidate
            :else (try (render/render candidate)
                       (catch Throwable t (str "unrenderable: " (.getMessage t)))))}))

;; =============================================================================
;; One file
;; =============================================================================

(defn- unpadded
  "Collapse every run of two or more INTERIOR spaces to one.

   Leading whitespace is left alone, since that is indentation and carries
   depth. What this erases is column padding, which gofmt computes across a
   run of adjacent lines and which therefore cannot be a property of any one
   declaration."
  [s]
  (str/replace s #"(?<=\S)  +" " "))

(defn- import-decl? [d] (and (= "GenDecl" (:k d)) (= "import" (:Tok d))))

(defn probe-file
  [host ^java.io.File f]
  (let [source (slurp f)
        tree (port/ast-of host source)]
    (if (:error tree)
      {:file (.getPath f) :error (:error tree)}
      (let [decls (remove import-decl? (:decls tree))]
        {:file (.getPath f)
         :rows
         (mapv (fn [d]
                 (let [src (:src d)
                       node (promote/decl d)
                       structured? (promote/structured? node)
                       rendered (try (render/render node)
                                     (catch Throwable _ ::unrenderable))]
                   (cond-> {:faithful-src? (and (string? src)
                                                (not (str/blank? src))
                                                (or (str/includes? source src)
                                                    (str/includes? (unpadded source)
                                                                   (unpadded src))))
                            :round-trip? (= src rendered)
                            :structured? structured?
                            :gaps (frequencies (unmodelled d))
                            :line (:line d)}
                     (not structured?)
                     (as-> row
                           (let [bad (blocker-nodes d)]
                             (assoc row
                                    :blockers (frequencies (map label bad))
                                    :explains (mapv explain bad)))))))
               decls)}))))

;; =============================================================================
;; Report
;; =============================================================================

(defn- tally
  [rows]
  {:decls (count rows)
   :faithful-src (count (filter :faithful-src? rows))
   :round-trip (count (filter :round-trip? rows))
   :structured (count (filter :structured? rows))})

(defn- pct [n d] (if (zero? d) 0.0 (* 100.0 (/ (double n) d))))

(defn- clip
  [s]
  (let [s (str s)]
    (if (< 200 (count s)) (str (subs s 0 200) " ...") s)))

(defn- divergence
  "The window around the first byte where two strings differ.

   A blocker's `want` and `got` agree for most of their length: the loss is
   one construct somewhere inside a function. Clipping from the start shows
   the prefix they share, which is the one part that carries no information."
  [want got]
  (let [a (str want) b (str got)
        i (loop [i 0] (if (and (< i (count a)) (< i (count b))
                               (= (.charAt a i) (.charAt b i)))
                        (recur (inc i)) i))
        lo (max 0 (- i 60))
        cut (fn [s] (subs s lo (min (count s) (+ i 90))))]
    (when (or (not= (count a) (count b)) (< i (count a)))
      {:at i :want (cut a) :got (cut b)})))

(defn -main [& args]
  (let [host (goast/host)
        _ (when-not (port/available? host)
            (println "no goast host: put go on PATH") (System/exit 2))
        roots (if (seq args) args default-roots)]
    (doseq [root roots]
      (let [results (mapv #(probe-file host %) (go-files root))
            errors (filter :error results)
            rows (mapcat :rows results)
            {:keys [decls faithful-src round-trip structured]} (tally rows)]
        (println (format "\n=== %s" root))
        (println (format "  files          %d%s"
                         (count results)
                         (if (seq errors) (format "  (%d unparseable)" (count errors)) "")))
        (println (format "  SRC FIDELITY   %6d / %-6d  %5.1f%%   (:src is the file's own bytes)"
                         faithful-src decls (pct faithful-src decls)))
        (println (format "  ROUND TRIP     %6d / %-6d  %5.1f%%   (render(promote d)) = :src"
                         round-trip decls (pct round-trip decls)))
        (println (format "  STRUCTURED     %6d / %-6d  %5.1f%%   modelled, not spliced"
                         structured decls (pct structured decls)))
        (let [blocking (->> rows (mapcat :blockers) (reduce (fn [m [k n]] (update m k (fnil + 0) n)) {}))
              by-kind (group-by :kind (mapcat :explains rows))]
          (when (seq blocking)
            (println "\n  blockers, deepest node that refuses to promote:")
            (doseq [[k n] (take 20 (sort-by (comp - val) blocking))]
              (println (format "    %-28s %6d" k n)))
            (println "\n  what each one loses (want = the author's bytes, got = the candidate):")
            (doseq [[k _] (take 8 (sort-by (comp - val) blocking))
                    e (->> (by-kind k) (distinct) (take 2))]
              (let [d (divergence (:want e) (:got e))]
                (println (format "    %s%s" k (if d (format "  (first differs at byte %d)" (:at d)) "")))
                (println (format "      want %s" (pr-str (clip (:want (or d e))))))
                (println (format "      got  %s" (pr-str (clip (:got (or d e)))))))))
          (let [gaps (->> rows (mapcat :gaps)
                          (reduce (fn [m [k n]] (update m k (fnil + 0) n)) {}))]
            (when (seq gaps)
              (println "\n  vocabulary gaps, nodes with no promoter (spliced, never lost):")
              (doseq [[k n] (take 12 (sort-by (comp - val) gaps))]
                (println (format "    %-28s %6d" k n))))))))
    (shutdown-agents)))

(apply -main *command-line-args*)
