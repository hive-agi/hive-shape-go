;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.edit
  "Index-addressed structural editing of Go source.

   carto can already ADDRESS a Go declaration: a polyglot scan gives every
   func, type and interface a qualified name, a file and a line. What it
   cannot do is edit one, and it says so rather than guessing:

     read-form/write-form parse Clojure and this form does not.
     This is a TIER LIMIT, not a missing entry.

   This namespace is that tier for Go. It takes the coordinate carto already
   has (a file and a START line) and resolves the rest.

   PRECONDITION, and it is load-bearing: the source is gofmt-clean. That is
   not a wish, it is what makes extent detection exact rather than heuristic.
   gofmt puts every top-level declaration's closing delimiter alone in column
   zero, so the end of a declaration is found by reading, never by guessing.
   `verify` re-checks the precondition on the OUTPUT, so an edit that would
   break it is refused instead of written.

   Everything here is pure. Nothing touches the filesystem, so a caller can
   preview, compose and gate a whole transaction before any byte lands, which
   is what the Clojure tier's refactor-tx does with its isomorphism gate."
  (:require [clojure.java.shell :as shell]
            [clojure.string :as str]
            [hive-shape.edit.raw-splice :as splice]
            [hive-shape-go.render :as render]))

;; =============================================================================
;; Extent
;; =============================================================================

(defn- opens-block?
  [^String line]
  (let [t (str/trimr line)]
    (or (str/ends-with? t "{") (str/ends-with? t "("))))

(defn- closes-block-at-column-zero?
  [^String line]
  (contains? #{"}" ")"} line))

(defn- doc-comment-line?
  [^String line]
  (str/starts-with? line "//"))

(defn decl-extent
  "Resolve the full line extent of the top-level declaration that STARTS at
   1-based `start-line`.

   Returns {:start-line n :end-line n} (both inclusive), or {:error ...}.

   With :with-doc? true the extent grows UPWARD over the declaration's `//`
   comment block, so replacing a function also replaces the doc comment that
   describes it. Leaving a stale doc comment attached to a rewritten function
   is worse than having none: it is a confident, wrong description.

   `:end-line`, when supplied, is AUTHORITATIVE and the scan is not run: a
   consumer holding an indexed extent already knows where the declaration
   ends. It is range-checked against the source and REFUSED when it does not
   name a line at or after `start-line`."
  ([source start-line] (decl-extent source start-line {}))
  ([source start-line {:keys [with-doc? end-line] :or {with-doc? true}}]
   (let [lines (vec (str/split-lines source))
         n (count lines)
         i (dec start-line)
         given (when (integer? end-line) end-line)]
     (cond
       (not (integer? start-line))
       {:error "start-line must be an integer" :reason :invalid-address}

       (or (neg? i) (>= i n))
       {:error "start-line is outside the source"
        :reason :invalid-address :line-count n}

       (and given (or (< given start-line) (> given n)))
       {:error (str "supplied end-line " given " is not a line at or after "
                    start-line " in a " n "-line source")
        :reason :invalid-address :line-count n}

       :else
       (let [end (or given
                     (if-not (opens-block? (nth lines i))
                       ;; A single-line declaration: `type OrderKind string`,
                       ;; `var ErrNotFound = errors.New(...)`.
                       start-line
                       (loop [j (inc i)]
                         (cond
                           (>= j n) nil
                           (closes-block-at-column-zero? (nth lines j)) (inc j)
                           :else (recur (inc j))))))
             start (if-not with-doc?
                     start-line
                     (loop [k (dec i)]
                       (if (and (>= k 0) (doc-comment-line? (nth lines k)))
                         (recur (dec k))
                         (+ k 2))))]
         (if (nil? end)
           {:error (str "no column-zero closing delimiter after line " start-line
                        ". Is the source gofmt-clean?")
            :reason :unterminated-declaration}
           {:start-line start :end-line end}))))))

;; =============================================================================
;; Splicing
;; =============================================================================

(defn- line-range
  "An end-EXCLUSIVE line range covering [start-line, end-line] inclusive."
  [source start-line end-line]
  (let [lines (vec (str/split-lines source))
        n (count lines)]
    (if (< end-line n)
      {:start {:line start-line :col 1} :end {:line (inc end-line) :col 1}}
      ;; The last line of the file has no following line to point at, so the
      ;; range ends at its final column instead.
      {:start {:line start-line :col 1}
       :end {:line end-line :col (inc (count (nth lines (dec end-line))))}})))

(defn- ends-file?
  "True when `end-line` is the source's last line and a newline terminates it."
  [source end-line]
  (and (>= end-line (count (str/split-lines source)))
       (str/ends-with? source "\n")))

(defn- terminate
  "`new-text` trimmed, newline-terminated only when the splice consumes the
   newline it replaces.

   At the end of the file `line-range` stops at the last line's final column,
   so the newline terminating the source is NOT in the replaced range and
   survives. Appending another one there is a trailing blank line, and gofmt
   refuses it."
  [source end-line new-text]
  (let [body (str/trimr new-text)]
    (if (ends-file? source end-line) body (str body "\n"))))

(defn replace-decl
  "Replace the declaration starting at `start-line` with `new-text`.

   Returns {:ok true :source ... :deleted-text ...} or {:error ...}. Pure: the
   caller decides whether the result is ever written."
  ([source start-line new-text] (replace-decl source start-line new-text {}))
  ([source start-line new-text opts]
   (let [{:keys [start-line end-line] :as extent} (decl-extent source start-line opts)]
     (if (:error extent)
       extent
       (splice/splice-source
        source
        {:line-range (line-range source start-line end-line)
         :new-text (terminate source end-line new-text)})))))

(defn insert-decl-after
  "Insert `new-text` as a new top-level declaration after the one starting at
   `start-line`, separated by exactly one blank line."
  ([source start-line new-text] (insert-decl-after source start-line new-text {}))
  ([source start-line new-text opts]
   (let [{:keys [end-line] :as extent} (decl-extent source start-line opts)]
     (if (:error extent)
       extent
       (let [lines (vec (str/split-lines source))
             n (count lines)
             body (str/trimr new-text)]
         (if (>= end-line n)
           ;; The declaration ends at the last line, so there is no following
           ;; line to anchor to. Anchoring at line n column 1 would insert
           ;; BEFORE that line, splitting the declaration around its own
           ;; closing delimiter. Append past its final column instead, ahead
           ;; of the newline that terminates the file.
           (let [col (inc (count (nth lines (dec n))))]
             (splice/splice-source
              source
              {:line-range {:start {:line n :col col} :end {:line n :col col}}
               :new-text (str "\n\n" body)}))
           (splice/splice-source
            source
            {:line-range {:start {:line (inc end-line) :col 1}
                          :end {:line (inc end-line) :col 1}}
             :new-text (str "\n" body "\n")})))))))

(defn replace-decl-with
  "Render `node` through hive-shape-go and splice it over the declaration at
   `start-line`. The composition this namespace exists for: form-data in,
   edited source out, with the node never becoming text in the caller."
  [source start-line node]
  (replace-decl source start-line (render/render node)))

(defn- deletion-range
  "An end-EXCLUSIVE line range covering lines [start-line, end-line] AND one
   line break, so removing it joins no two lines.

   Which break it takes depends on where the block sits. In the body of the
   file it is the break that TERMINATES the block, and the range runs to the
   start of the following line. At the end of the file that break is the one
   terminating the file itself and must survive, so the range instead starts
   at the END of the preceding line and consumes the break BEFORE the block."
  [source start-line end-line]
  (let [lines (vec (str/split-lines source))
        n (count lines)
        end-col (fn [ln] (inc (count (nth lines (dec ln)))))]
    (cond
      (< end-line n)
      {:start {:line start-line :col 1} :end {:line (inc end-line) :col 1}}

      (> start-line 1)
      {:start {:line (dec start-line) :col (end-col (dec start-line))}
       :end {:line end-line :col (end-col end-line)}}

      :else
      {:start {:line 1 :col 1} :end {:line end-line :col (end-col end-line)}})))

(defn delete-decl
  "Remove the declaration starting at `start-line`, with the blank line that
   separated it from a neighbour.

   Returns {:ok true :source ... :deleted-text ...} or {:error ...}. Pure, and
   the same opts `replace-decl` takes: `:end-line` is authoritative when
   supplied, and `:with-doc?` (default true) removes the doc comment with the
   declaration it describes.

   ONE adjacent blank line goes with the declaration — the following one when
   there is a following line, the preceding one otherwise. gofmt collapses a
   double blank between declarations, so leaving both would produce output
   `verify` refuses; taking both would fuse two declarations that the author
   separated. `:deleted-text` is the declaration's own lines, without the
   blank line the removal absorbed."
  ([source start-line] (delete-decl source start-line {}))
  ([source start-line opts]
   (let [{:keys [start-line end-line] :as extent} (decl-extent source start-line opts)]
     (if (:error extent)
       extent
       (let [lines (vec (str/split-lines source))
             n (count lines)
             text (str/join "\n" (subvec lines (dec start-line) end-line))
             follows? (and (< end-line n) (str/blank? (nth lines end-line)))
             precedes? (and (> start-line 1) (str/blank? (nth lines (- start-line 2))))
             from (if (or follows? (not precedes?)) start-line (dec start-line))
             to (if follows? (inc end-line) end-line)
             spliced (splice/splice-source
                      source
                      {:line-range (deletion-range source from to) :new-text ""})]
         (if (:error spliced)
           spliced
           (assoc spliced :deleted-text text)))))))

;; =============================================================================
;; The gate
;; =============================================================================

(defn formatted?
  "True iff gofmt would leave `source` alone. nil when it could not look
   (gofmt refused the source, or could not run)."
  [source]
  (try
    (let [{:keys [exit out]} (shell/sh "gofmt" :in source)]
      (when (zero? exit) (= out source)))
    (catch java.io.IOException _ nil)))

(defn verify
  "Run gofmt over candidate source. {:ok text} when it parses AND is already
   formatted, {:error ...} otherwise.

   This is the postcondition that keeps the precondition true: an edit whose
   output gofmt would reformat is refused, so the next edit against the same
   file still has exact extents to work from. An edit path that silently
   degrades its own addressing scheme is one that works until it doesn't.

   TWO REFUSALS, NOT ONE, when the caller passes the source the edit started
   from as `{:input original}`:

       :not-formatted        the EDIT produced unclean output. The edit is wrong.
       :input-not-formatted  the INPUT was already unclean. The edit was not
                             the problem; gofmt the file, then retry.

   Measured on hive-mcp-cli, 4 of 38 files are not gofmt-clean, and every
   edit on them was refused with the first envelope, which reads as a renderer
   bug to a consumer. The input is only inspected on the failure path, so a
   clean edit costs one gofmt as before. The one-arity form cannot tell the
   two apart and answers `:not-formatted` for both; that is the TCK entry."
  ([source] (verify source nil))
  ([source {:keys [input]}]
   (let [{:keys [exit out err]} (shell/sh "gofmt" :in source)]
     (cond
       (not (zero? exit)) {:error "gofmt rejected the source" :reason :parse-error
                           :detail err}
       (= out source) {:ok out}
       (and input (not (formatted? input)))
       {:error "input was not gofmt-clean before the edit"
        :reason :input-not-formatted
        :formatted out}
       :else {:error "source is not gofmt-clean"
              :reason :not-formatted
              :formatted out}))))

;; =============================================================================
;; The module gate
;; =============================================================================

(def ^:private output-cap
  "Characters of a failing gate's output that reach the answer. A build error
   names its file and identifier in the first lines; a whole failing test run
   does not become the value a caller has to carry."
  4000)

(defn- run-gate
  "Run one command in `dir`. {:gate command-as-run :ok bool} plus `:output`,
   stdout and stderr trimmed and capped, when it failed.

   `ok?` reads the verdict from the process result, because `gofmt -l` reports
   by PRINTING names rather than by exiting non-zero."
  [dir command ok?]
  (let [{:keys [out err] :as result}
        (try
          (apply shell/sh (concat command [:dir dir]))
          (catch Throwable t {:exit -1 :out "" :err (.getMessage t)}))
        gate {:gate (str/join " " command) :ok (boolean (ok? result))}]
    (if (:ok gate)
      gate
      (let [text (str/trim (str out (when-not (str/blank? err) "\n") err))]
        (assoc gate :output (subs text 0 (min (count text) output-cap)))))))

(defn- exit-zero? [{:keys [exit]}] (zero? exit))

(defn check-module
  "Run Go's own module-level gate over the module rooted at `root`, after an
   edit to `files` landed. Answers hive-shape's CheckAnswer.

   The gates, in order, each run with `:dir root`:

     gofmt -l <files>   formatting, reported by printing the files that differ
                        (`gofmt -l .`, the whole tree, when `files` is empty —
                        argument-less gofmt reads stdin and would never return)
     go vet ./...       the vet suite
     go build ./...     compilation
     go test ./...      the tests, unless `:skip-tests?`

   Running STOPS at the first failure: `go build` says nothing useful about a
   tree `go vet` already refused, and the answer names the gate that failed
   rather than a cascade. `:ok` is true only when every gate that RAN passed.

   A root that is not a directory is `:invalid-root`, and a machine with no
   `go` on PATH is `:no-toolchain`. Both are values, never throws."
  ([root files] (check-module root files {}))
  ([root files {:keys [skip-tests?]}]
   (let [dir (str root)]
     (cond
       (not (.isDirectory (java.io.File. dir)))
       {:error (str dir " is not a directory") :reason :invalid-root}

       (not (try (zero? (:exit (shell/sh "go" "version")))
                 (catch Throwable _ false)))
       {:error "no go on PATH: the module gate needs the Go toolchain"
        :reason :no-toolchain}

       :else
       (let [targets (if (seq files) (mapv str files) ["."])
             commands (cond-> [[(into ["gofmt" "-l"] targets)
                                #(and (exit-zero? %) (str/blank? (:out %)))]
                               [["go" "vet" "./..."] exit-zero?]
                               [["go" "build" "./..."] exit-zero?]]
                        (not skip-tests?) (conj [["go" "test" "./..."] exit-zero?]))
             runs (reduce (fn [acc [command ok?]]
                            (let [run (run-gate dir command ok?)]
                              (if (:ok run)
                                (conj acc run)
                                (reduced (conj acc run)))))
                          []
                          commands)]
         {:ok (every? :ok runs) :runs runs})))))
