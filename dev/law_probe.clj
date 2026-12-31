(ns law-probe
  "Which round-trip law does hive-shape-go owe, and which of them hold?

   Run from the hive-shape-go checkout:

     clojure -M dev/law_probe.clj

   This is a dev script, not a test. It reads a SIBLING repo's working tree,
   which is exactly why it must not be a test: it would go red for reasons
   that have nothing to do with this library.

   It replaces a harness that lived only in /tmp and did not survive the
   week. A measurement nobody can re-run is not evidence.

   THREE LAWS, AND THEY ARE NOT THE SAME LAW

     FIXPOINT     (gofmt (render-file f))  = (render-file f)
     FILE TRIP    (render-file (parse s))  = s
     DECL TRIP    (replace-decl s ln (extent-text s ln)) = s

   The suite already proves FIXPOINT. Nothing tests the other two.

   DECL TRIP is the law the edit path actually owes, because `replace-decl`
   splices a line range into the ORIGINAL source and never re-renders a file.
   FILE TRIP is owed only by a caller that parses a whole file and renders it
   back, which no consumer in this fleet does.

   The FILE TRIP leg here is deliberately a ZERO-PARSING parser: lift package,
   doc and imports, then dump every remaining byte into the documented
   `:go/raw-stmt` escape hatch. Nothing in it can lose a declaration's text,
   so whatever it fails on is the RENDER half failing, not a parser."
  (:require [malli.core]
            ;; malli.core FIRST and on its own line: hive-shape's AOT jar
            ;; crashes with an unbound-fn error if it is the first require to
            ;; reach malli. Kanban SHAPE-AOT-MALLI-ORDER.
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [hive-shape-go.edit :as edit]
            [hive-shape-go.render :as render]))

(def repo "/home/charlie/PP/hive/acme-go")

(def corpus
  ["cmd/acmed/main.go"
   "internal/domain/order.go"
   "internal/notify/notify.go"
   "internal/order/service.go"
   "internal/order/service_test.go"
   "internal/store/postgres.go"
   "internal/store/store.go"
   "pkg/api/handler.go"])

(defn- source-of [rel] (slurp (str repo "/" rel)))

;; =============================================================================
;; DECL TRIP: the law the edit path owes
;; =============================================================================

(def ^:private decl-head #"^(func|type|var|const|import)\b")

(defn decl-start-lines
  "1-based lines that begin a top-level declaration in gofmt-clean Go.

   Column-zero keyword match. Sound only over gofmt-clean source, which is the
   precondition `edit/verify` exists to keep."
  [source]
  (->> (str/split-lines source)
       (map-indexed vector)
       (keep (fn [[i l]] (when (re-find decl-head l) (inc i))))
       vec))

(defn- extent-text
  [source {:keys [start-line end-line]}]
  (str/join "\n" (subvec (vec (str/split-lines source))
                         (dec start-line)
                         end-line)))

(defn decl-trip
  "Replace every top-level declaration with its OWN exact text and demand the
   whole file back byte-identical.

   Each row carries the byte delta and both tails, because a failure whose
   only symptom is a length change is invisible in a line-by-line diff."
  [original]
  (let [n (count (str/split-lines original))]
    (vec
     (for [ln (decl-start-lines original)]
       (let [ext (edit/decl-extent original ln)]
         (if (:error ext)
           {:line ln :ok? false :why (:error ext)}
           (let [r (edit/replace-decl original ln (extent-text original ext))
                 got (:source r)]
             {:line ln
              :extent [(:start-line ext) (:end-line ext)]
              :last? (= (:end-line ext) n)
              :ok? (= got original)
              :delta (when got (- (count got) (count original)))
              :want-tail (pr-str (apply str (take-last 4 original)))
              :got-tail (when got (pr-str (apply str (take-last 4 got))))
              :gofmt-verdict (when got (:reason (edit/verify got)))
              :why (:error r)})))))))

;; =============================================================================
;; INSERT TRIP: the same file-boundary question, for the other edit
;; =============================================================================

(def ^:private marker
  "func probeMarker() {}")

(defn insert-trip
  "Insert a trivial declaration after EVERY declaration and demand the result
   still be gofmt-clean with the original text intact around it."
  [original]
  (vec
   (for [ln (decl-start-lines original)]
     (let [ext (edit/decl-extent original ln)
           r   (edit/insert-decl-after original ln marker)
           got (:source r)]
       {:line ln
        :last? (= (:end-line ext) (count (str/split-lines original)))
        :ok? (boolean (and got
                           (= 1 (count (re-seq #"probeMarker" got)))
                           (nil? (:reason (edit/verify got)))))
        :gofmt-verdict (when got (:reason (edit/verify got)))
        :why (:error r)}))))

;; =============================================================================
;; FILE TRIP: the zero-parsing parser
;; =============================================================================

(defn- doc-above
  "The `//` block immediately above 0-based index `i`, undecorated, or nil."
  [lines i]
  (let [block (->> (range (dec i) -1 -1)
                   (take-while #(str/starts-with? (nth lines %) "//"))
                   reverse
                   (map #(nth lines %)))]
    (when (seq block)
      (str/join "\n" (map #(str/replace-first % #"^// ?" "") block)))))

(defn import-shape
  "How this file spells its imports: the count of blank-separated GROUPS, and
   whether the declaration is parenthesised.

   Both are things `File` cannot currently represent, which is the point."
  [lines i]
  (let [l (nth lines i "")]
    (cond
      (str/starts-with? l "import (")
      (let [end (first (keep #(when (and (> % i) (= (nth lines %) ")")) %)
                             (range (count lines))))
            body (subvec lines (inc i) end)]
        {:paren? true
         :groups (count (remove empty? (partition-by str/blank? body)))
         :paths (vec (keep #(second (re-find #"\"([^\"]+)\"" %)) body))
         :next (inc end)})

      (str/starts-with? l "import \"")
      {:paren? false :groups 1
       :paths [(second (re-find #"\"([^\"]+)\"" l))]
       :next (inc i)}

      :else {:paren? false :groups 0 :paths [] :next i})))

(defn raw-parse
  "Lift package, doc and imports; everything else becomes one raw statement."
  [original]
  (let [lines (vec (str/split-lines original))
        pkg-i (first (keep #(when (str/starts-with? (nth lines %) "package ") %)
                           (range (count lines))))
        after (loop [i (inc pkg-i)]
                (if (and (< i (count lines)) (str/blank? (nth lines i)))
                  (recur (inc i))
                  i))
        imp   (import-shape lines after)
        body  (->> (subvec lines (:next imp))
                   (drop-while str/blank?)
                   (str/join "\n")
                   str/trimr)]
    {:file {:package (str/trim (subs (nth lines pkg-i) (count "package ")))
            :doc (doc-above lines pkg-i)
            :imports (:paths imp)
            :decls [{:go/kind :go/raw-stmt :source body}]}
     :shape (select-keys imp [:paren? :groups])}))

(defn- gofmt
  [s]
  (let [{:keys [exit out]} (shell/sh "gofmt" :in s)]
    (when (zero? exit) out)))

(defn file-trip
  [rel]
  (let [original (source-of rel)
        {:keys [file shape]} (raw-parse original)
        rendered (render/render-file file)]
    (merge shape
           {:file rel
            :exact? (= rendered original)
            :gofmt? (= (gofmt rendered) (gofmt original))
            :rendered rendered
            :original original})))

;; =============================================================================
;; Report
;; =============================================================================

(defn- first-divergence
  "1-based line of the first differing line, or nil."
  [a b]
  (->> (map vector (str/split-lines a) (str/split-lines b))
       (keep-indexed (fn [i [x y]] (when (not= x y) (inc i))))
       first))

(defn -main [& _]
  (println "\n================ DECL TRIP ================")
  (println "  (replace-decl src ln (own text)) = src, over every declaration\n")
  (let [rows (for [rel corpus
                   :let [src (source-of rel)
                         rs (decl-trip src)]]
               {:file rel :total (count rs) :bad (remove :ok? rs)})]
    (doseq [{:keys [file total bad]} rows]
      (println (format "  %-34s %2d decls  %s" file total
                       (if (empty? bad) "all identical"
                           (str "FAILED " (pr-str (mapv :line bad))))))
      (doseq [b bad]
        (println (format "      line %-4d last-decl=%-5s delta=%+d bytes  gofmt=%s"
                         (:line b) (str (:last? b)) (:delta b)
                         (or (:gofmt-verdict b) "clean")))
        (println (format "      tail want %s  got %s"
                         (:want-tail b) (:got-tail b)))))
    (let [total (reduce + (map :total rows))
          bad   (reduce + (map (comp count :bad) rows))]
      (println (format "\n  DECL TRIP: %d/%d declarations byte-identical"
                       (- total bad) total))))

  (println "\n================ INSERT TRIP ================")
  (println "  (insert-decl-after src ln marker) stays gofmt-clean\n")
  (let [rows (for [rel corpus
                   :let [rs (insert-trip (source-of rel))]]
               {:file rel :total (count rs) :bad (remove :ok? rs)})]
    (doseq [{:keys [file total bad]} rows]
      (println (format "  %-34s %2d sites  %s" file total
                       (if (empty? bad) "all clean"
                           (str "FAILED " (pr-str (mapv (juxt :line :last? :gofmt-verdict) bad)))))))
    (let [total (reduce + (map :total rows))
          bad   (reduce + (map (comp count :bad) rows))]
      (println (format "\n  INSERT TRIP: %d/%d sites clean" (- total bad) total))))

  (println "\n================ FILE TRIP ================")
  (println "  (render-file (zero-parsing-parse src)) = src\n")
  (let [rows (mapv file-trip corpus)]
    (doseq [{:keys [file exact? gofmt? groups paren?]} rows]
      (println (format "  %-34s groups=%d paren=%-5s  %s"
                       file groups (str paren?)
                       (if exact? "identical" "DIFFERS"))))
    (let [pass (count (filter :exact? rows))
          flat (filter #(<= (:groups %) 1) rows)
          grpd (filter #(> (:groups %) 1) rows)]
      (println (format "\n  FILE TRIP: %d/%d files identical" pass (count rows)))
      (println (format "    single-group imports  %d/%d"
                       (count (filter :exact? flat)) (count flat)))
      (println (format "    multi-group imports   %d/%d"
                       (count (filter :exact? grpd)) (count grpd))))
    (println "\n  first divergence per failing file:")
    (doseq [{:keys [file exact? rendered original]} rows
            :when (not exact?)]
      (let [n (first-divergence original rendered)]
        (println (format "    %-34s line %s" file n))
        (println (format "      want: %s" (pr-str (nth (str/split-lines original) (dec n) nil))))
        (println (format "      got:  %s" (pr-str (nth (str/split-lines rendered) (dec n) nil)))))))
  (shutdown-agents))

(apply -main *command-line-args*)
