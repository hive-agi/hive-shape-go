;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.scope-guard-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-go.helper-argv :as argv]
            [hive-shape-go.index :as index]
            [hive-shape-go.scope-guard :as guard]
            [clojure.string :as str]))

(deftest a-linked-worktree-names-its-main-checkout
  (is (= "/r/svc" (guard/linked-main "gitdir: /r/svc/.git/worktrees/feat-x\n")))
  (is (= "/r/svc" (guard/linked-main "gitdir:/r/svc/.git/worktrees/feat-x")))
  (testing "anything else is not a linked worktree"
    (is (nil? (guard/linked-main "gitdir: /r/svc/.git/modules/sub")))
    (is (nil? (guard/linked-main "ref: refs/heads/main")))
    (is (nil? (guard/linked-main "")))
    (is (nil? (guard/linked-main nil)))))

(deftest two-worktrees-of-one-repo-make-a-farm
  (let [v (guard/farm-verdict "/farm" ["/r/a" "/r/a" "/r/b" nil])]
    (is (= :worktree-farm (:reason v)))
    (is (= {"/r/a" 2} (:repos v)))
    (is (= 3 (:worktrees v)))
    (is (str/includes? (:error v) "/farm holds 2 linked git worktrees"))))

(deftest one-worktree-per-repo-is-not-a-farm
  (is (nil? (guard/farm-verdict "/r" ["/r/a" "/r/b"])))
  (is (nil? (guard/farm-verdict "/r" []))))

(defn- tmp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory
            "scope-guard" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- worktree! [root rel main]
  (let [d (io/file root rel)]
    (.mkdirs d)
    (spit (io/file d ".git") (str "gitdir: " main "/.git/worktrees/" (.getName d) "\n"))))

(deftest the-walk-finds-worktrees-two-levels-down-and-skips-hidden-ones
  (let [root (tmp-dir)]
    (worktree! root "w1" "/r/a")
    (worktree! root "umbrella/w2" "/r/a")
    (worktree! root ".claude/worktrees/w3" "/r/a")
    (worktree! root "deep/er/w4" "/r/a")
    (.mkdirs (io/file root "plain/.git"))
    (is (= #{"/r/a"} (set (guard/linked-mains root))))
    (is (= 2 (count (guard/linked-mains root))))
    (is (= :worktree-farm (:reason (guard/refusal root))))))

(deftest index-module-refuses-a-farm-before-running-the-helper
  (let [root (tmp-dir)]
    (worktree! root "w1" "/r/a")
    (worktree! root "w2" "/r/a")
    (is (= :worktree-farm
           (:reason (index/index-module root {:binary "/nonexistent/goast"}))))))

(deftest limits-wrap-the-helper-in-a-capped-scope
  (let [out (argv/helper-argv {:binary "/opt/goast" :mode "index" :root "/w/m"
                               :limits {:systemd-run "/usr/bin/systemd-run"
                                        :memory-max "4G" :go-memlimit "3GiB"}})
        words (vec (take-while string? out))]
    (is (= "/usr/bin/systemd-run" (first words)))
    (is (some #{"MemoryMax=4G"} words))
    (is (some #{"MemorySwapMax=0"} words))
    (is (= ["env" "GOMEMLIMIT=3GiB" "/opt/goast" "index" "/w/m"]
           (subvec words (- (count words) 5))))
    (is (= "/w/m" (:dir (apply hash-map (drop-while string? out)))))))

(deftest a-soft-limit-alone-adds-no-scope
  (let [words (vec (take-while string? (argv/helper-argv
                                         {:binary "g" :mode "refs" :root "/m"
                                          :args ["x"] :limits {:go-memlimit "1GiB"}})))]
    (is (= ["env" "GOMEMLIMIT=1GiB" "g" "refs" "/m" "x"] words))))
