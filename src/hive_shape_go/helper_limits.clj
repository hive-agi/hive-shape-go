;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.helper-limits
  "The memory limits a goast helper runs under, as `helper-argv` :limits.

   HIVE_SHAPE_GO_MEMORY_MAX (default 4G) is the hard ceiling, enforced by a
   systemd user scope when one can be started on this host.
   HIVE_SHAPE_GO_GOMEMLIMIT (default 3GiB) is the Go GC's soft target.
   Either set to \"off\" drops that limit."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [malli.core :as m]))

(def default-memory-max "4G")
(def default-go-memlimit "3GiB")

(defn- setting [env-name default]
  (let [v (or (System/getenv env-name) default)]
    (when-not (= "off" v) v)))

(def ^:private systemd-candidates ["/usr/bin/systemd-run" "/bin/systemd-run"])

(defn- probe-scope
  "The systemd-run path when it can start a capped user scope here within
   10 s, else nil."
  []
  (when-let [exe (some (fn [p] (when (.canExecute (io/file p)) p)) systemd-candidates)]
    (try
      (when (zero? (:exit (sh/sh "timeout" "10" exe "--user" "--scope" "--quiet" "--collect"
                                 "-p" "MemoryMax=64M" "--" "true")))
        exe)
      (catch java.io.IOException _no-scope-means-no-hard-cap nil))))

(def ^:private scope-runner (delay (probe-scope)))

(def Limits
  [:map
   [:systemd-run {:optional true} :string]
   [:memory-max {:optional true} :string]
   [:go-memlimit {:optional true} :string]])

(defn limits
  "Limits for the next helper call. The scope probe runs once per process."
  []
  (let [memory-max (setting "HIVE_SHAPE_GO_MEMORY_MAX" default-memory-max)
        runner     (when memory-max @scope-runner)]
    (cond-> {}
      (and runner memory-max) (assoc :systemd-run runner :memory-max memory-max)
      (setting "HIVE_SHAPE_GO_GOMEMLIMIT" default-go-memlimit)
      (assoc :go-memlimit (setting "HIVE_SHAPE_GO_GOMEMLIMIT" default-go-memlimit)))))

(m/=> limits [:=> [:cat] Limits])
