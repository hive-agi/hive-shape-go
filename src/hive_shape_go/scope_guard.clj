;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.scope-guard
  "Refuses an index root that is a farm of linked git worktrees: the goast
   helper parses and keeps every package under its root, so N copies of one
   repository cost N times the memory of one."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; Promote (pure)
;; =============================================================================

(def farm-threshold
  "Linked worktrees of ONE repository under a root that make it a farm."
  2)

(defn linked-main
  "The main checkout named by a linked worktree's `.git` FILE text
   (`gitdir: <main>/.git/worktrees/<name>`), or nil for any other text."
  [git-file-text]
  (when (string? git-file-text)
    (let [line   (str/trim (or (first (str/split-lines git-file-text)) ""))
          prefix "gitdir:"]
      (when (str/starts-with? line prefix)
        (let [gitdir (str/trim (subs line (count prefix)))
              i      (str/index-of gitdir "/.git/worktrees/")]
          (when (and i (pos? i))
            (subs gitdir 0 i)))))))

(m/=> linked-main [:=> [:cat :any] [:maybe :string]])

(def FarmRefusal
  [:map
   [:reason [:= :worktree-farm]]
   [:error :string]
   [:worktrees :int]
   [:repos [:map-of :string :int]]])

(defn farm-verdict
  "`mains` holds the main checkout of each linked worktree found under
   `root` (nil entries ignored). A FarmRefusal when some repository has at
   least `farm-threshold` of them, else nil."
  [root mains]
  (let [freq (frequencies (remove nil? mains))
        farm (into {} (filter (fn [[_ n]] (>= n farm-threshold))) freq)]
    (when (seq farm)
      {:reason    :worktree-farm
       :worktrees (reduce + 0 (vals freq))
       :repos     farm
       :error     (str root " holds " (reduce + 0 (vals farm))
                       " linked git worktrees of " (count farm) " repo(s), e.g. "
                       (pr-str (vec (take 3 (sort (keys farm)))))
                       ". Indexing it would parse every copy. Index one"
                       " checkout instead: a single worktree or its main repo.")})))

(m/=> farm-verdict [:=> [:cat :any [:sequential [:maybe :string]]] [:maybe FarmRefusal]])

;; =============================================================================
;; Boundary
;; =============================================================================

(def scan-depth
  "Directory levels below the root searched for linked worktrees."
  2)

(def ^:private skip-names #{"node_modules" "vendor" "target" "testdata"})

(defn- child-dirs [^java.io.File dir]
  (->> (or (.listFiles dir) (make-array java.io.File 0))
       (filter (fn [^java.io.File f]
                 (let [n (.getName f)]
                   (and (.isDirectory f)
                        (not (str/starts-with? n "."))
                        (not (str/starts-with? n "_"))
                        (not (skip-names n))))))))

(defn- worktree-main [^java.io.File dir]
  (let [git (io/file dir ".git")]
    (when (.isFile git)
      (try
        (linked-main (slurp git))
        (catch java.io.IOException _unreadable-git-file-is-not-a-worktree nil)))))

(defn linked-mains
  "Main checkout of every linked worktree within `scan-depth` levels below
   `root`, skipping hidden and vendored directories."
  [root]
  (loop [level 1 frontier (child-dirs (io/file (str root))) acc []]
    (if (or (> level scan-depth) (empty? frontier))
      acc
      (recur (inc level)
             (mapcat child-dirs frontier)
             (into acc (keep worktree-main) frontier)))))

(m/=> linked-mains [:=> [:cat :any] [:vector :string]])

(defn refusal
  "A FarmRefusal for `root`, or nil when it may be indexed."
  [root]
  (farm-verdict root (linked-mains root)))

(m/=> refusal [:=> [:cat :any] [:maybe FarmRefusal]])
