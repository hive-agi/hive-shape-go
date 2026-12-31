;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.imports
  "Editing a Go file's import declarations.

   Imports are not top-level declarations addressable by a qn, so they are
   their own tier entry rather than a case of `edit`. In Go they are also not
   cosmetic: an import no declaration references FAILS THE BUILD, so a rewrite
   that orphans one has not finished until the header is edited too.

   Line-addressed and gofmt-gated, like the rest of this tier: every answer
   goes through `edit/verify`, so an edit whose output gofmt would reformat is
   refused rather than written.

   GROUPS ARE PRESERVED. gofmt sorts within a blank-line-separated group and
   never merges or reorders groups, so keeping the caller's grouping and
   sorting inside it is the only edit that is a gofmt fixpoint. Rationale:
   an earlier design decision (gofmt's layout rules, measured)."
  (:require [clojure.string :as str]
            [hive-shape-go.edit :as edit]
            [hive-shape.lang.schema :as ls]))

;; =============================================================================
;; Reading the block
;; =============================================================================

(def ^:private spec-re
  "An import spec: an optional alias (a name, `_` or `.`) then a quoted path."
  #"^\s*(?:([A-Za-z_][\w.]*|_|\.)\s+)?\"([^\"]+)\"\s*(?://.*)?$")

(def ^:private single-re
  #"^import\s+(?:([A-Za-z_][\w.]*|_|\.)\s+)?\"([^\"]+)\"\s*(?://.*)?$")

(defn- block-range
  "The import declaration's line span in `lines`, or nil when there is none.

   `:parens?` distinguishes `import ( ... )` from a single-line `import \"x\"`;
   `:end` is INCLUSIVE and, for the parenthesized form, is the `)` line."
  [lines]
  (let [n (count lines)]
    (loop [i 0]
      (cond
        (>= i n) nil
        (re-matches #"^import\s*\(\s*$" (nth lines i))
        (loop [j (inc i)]
          (cond (>= j n) nil
                (re-matches #"^\)\s*$" (nth lines j)) {:start i :end j :parens? true}
                :else (recur (inc j))))
        (re-matches single-re (nth lines i)) {:start i :end i :parens? false}
        :else (recur (inc i))))))

(defn- parse-specs
  "The specs inside a parenthesized block, each tagged with the blank-line
   GROUP it sits in. Pure."
  [lines {:keys [start end parens?]}]
  (if-not parens?
    (let [[_ alias path] (re-matches single-re (nth lines start))]
      [{:alias alias :path path :group 0}])
    (let [body (subvec (vec lines) (inc start) end)]
      (first
       (reduce (fn [[acc g] line]
                 (if (str/blank? line)
                   [acc (inc g)]
                   (if-let [[_ alias path] (re-matches spec-re line)]
                     [(conj acc {:alias alias :path path :group g}) g]
                     [acc g])))
               [[] 0]
               body)))))

;; =============================================================================
;; Deciding
;; =============================================================================

(defn- stdlib?
  "True when `path`'s first segment carries no dot. Go's own rule for telling
   a standard-library import from a fetched one: a domain has a dot."
  [path]
  (not (str/includes? (first (str/split path #"/")) ".")))

(defn- place
  "The group a newly added `path` joins: the FIRST group for a stdlib import,
   the LAST for any other. With no groups at all, group 0."
  [specs path]
  (let [gs (sort (distinct (map :group specs)))]
    (cond (empty? gs)   0
          (stdlib? path) (first gs)
          :else          (last gs))))

(defn- apply-ops
  "specs + ImportOps -> specs. Removes before adding, so naming one path in
   both is a re-spelling. Pure."
  [specs {:keys [remove add]}]
  (let [drop-set (set remove)
        kept     (vec (clojure.core/remove #(contains? drop-set (:path %)) specs))
        present  (set (map :path kept))]
    (reduce (fn [acc path]
              (if (contains? present path)
                acc
                (conj acc {:alias nil :path path :group (place acc path)})))
            kept
            (clojure.core/remove present (distinct add)))))

;; =============================================================================
;; Writing it back
;; =============================================================================

(defn- spec-line
  [{:keys [alias path]}]
  (str "\t" (when alias (str alias " ")) "\"" path "\""))

(defn- render-block
  "specs -> the lines of an import declaration, groups preserved and each one
   sorted, which is gofmt's own arrangement. Empty specs render as no lines.

   `parens?` is the form the file already used. Both forms are gofmt-clean for
   a single import, so the original is kept: a header that changes shape
   because one unrelated path was dropped is a diff nobody asked for."
  [specs parens?]
  (let [groups (->> specs
                    (group-by :group)
                    (sort-by key)
                    (map (fn [[_ ss]] (sort-by :path ss)))
                    (remove empty?))
        total  (count specs)]
    (cond
      (empty? groups) []

      (and (not parens?) (= 1 total))
      [(str "import " (str/triml (spec-line (first (first groups)))))]

      :else
      (concat ["import ("]
              (->> groups
                   (map #(map spec-line %))
                   (interpose [""])
                   (apply concat))
              [")"]))))

(defn- splice
  "Replace lines [start..end] of `lines` with `new-lines`, dropping the blank
   line that followed the block when the block itself is gone (two blank lines
   where one belongs is not gofmt-clean)."
  [lines {:keys [start end]} new-lines]
  (let [v     (vec lines)
        after (subvec v (inc end))
        after (if (and (empty? new-lines) (seq after) (str/blank? (first after)))
                (subvec after 1)
                after)]
    (vec (concat (subvec v 0 start) new-lines after))))

;; =============================================================================
;; The entry point
;; =============================================================================

(defn edit-imports
  "Go source + ImportOps -> {:ok source} | {:error ... :reason ...}.

   Pure apart from the gofmt gate. `{}` is the identity edit. Removing a path
   that is absent, or adding one already present, is a no-op rather than an
   error: the caller's stated intent already holds.

   Refuses, by name, source that must gain an import but declares neither an
   import block nor a `package` clause to anchor a new one after."
  [source ops]
  (cond
    (not (string? source))
    {:error "source must be a string" :reason :bad-source}

    (not (ls/valid-import-ops? (or ops {})))
    {:error (str "not ImportOps: " (pr-str ops)) :reason :bad-ops}

    :else
    (let [ops   (or ops {})
          lines (vec (str/split-lines source))
          blk   (block-range lines)]
      (cond
        blk
        (let [specs (parse-specs lines blk)
              body  (render-block (apply-ops specs ops) (:parens? blk))]
          (edit/verify (str (str/join "\n" (splice lines blk body)) "\n")))

        (not (seq (:add ops)))
        {:ok source}

        :else
        (if-let [pkg (first (keep-indexed
                             (fn [i l] (when (re-matches #"^package\s+\w+\s*$" l) i))
                             lines))]
          (let [added (apply-ops [] ops)
                body  (render-block added (> (count added) 1))]
            (edit/verify (str (str/join "\n" (vec (concat (subvec lines 0 (inc pkg))
                                                          [""]
                                                          body
                                                          (subvec lines (inc pkg)))))
                              "\n")))
          {:error "no import declaration and no package clause to anchor one"
           :reason :no-anchor})))))

(defn imported
  "Every import path `source` declares, in file order. Pure; [] when there is
   no import declaration. The read half, for a caller deciding what to drop."
  [source]
  (if-not (string? source)
    []
    (let [lines (vec (str/split-lines source))]
      (if-let [blk (block-range lines)]
        (mapv :path (parse-specs lines blk))
        []))))
