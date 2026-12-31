(ns hive-shape-go.helper-argv-trifecta-test
  "Schema, property and mutation checks for `helper-argv`: a goast helper mode
   always runs FROM its module root, or `go/importer` resolves every import
   against the JVM's cwd and reports `go.mod file not found`."
  (:require [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.properties :refer [defprop-metamorphic]]
            [hive-shape-go.helper-argv :as argv]))

(def ^:private calls
  [{:binary "/opt/goast" :mode "index" :root "/w/octopus-wt"}
   {:binary "/opt/goast" :mode "index" :root "/w/repo/.worktrees/x"}
   {:binary "goast"      :mode "refs"  :root "/w/octopus-wt" :args ["cmd/foo.main"]}
   {:binary "goast"      :mode "refs"  :root "/w/m"          :args ["pkg/T.M"]}])

(def ^:private Call (into [:enum] calls))

(defn- opts-of [out] (apply hash-map (drop-while string? out)))

(defn- argv-law
  "Command words are binary, mode, root, then the mode's args; the option
   pairs carry UTF-8 output and `:dir` = the same root."
  [{:keys [binary mode root args]} out]
  (and (= (into [binary mode root] args) (vec (take-while string? out)))
       (= root (:dir (opts-of out)))
       (= "UTF-8" (:out-enc (opts-of out)))))

(hst/deftrifecta-from-schema helper-argv-contract
  #'argv/helper-argv
  {:in Call
   :out [:vector :any]
   :rel argv-law
   :contract true
   :num-tests 40
   :seed 0
   :n-cases 4})

(defn- move-root [call] (assoc call :root "/elsewhere/mod"))

(defn- dir-follows-root?
  [_ moved]
  (= "/elsewhere/mod" (:dir (opts-of moved))))

(defprop-metamorphic the-working-directory-follows-the-root
  argv/helper-argv
  move-root
  dir-follows-root?
  (gen/elements calls)
  {:num-tests 40})
