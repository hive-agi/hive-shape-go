(ns hive-shape-go.helper-argv
  "The argument vector for one goast helper mode over a module root. Pure.

   The helper type-checks through `go/importer`, which runs `go list` in the
   PROCESS working directory. Launched without `:dir`, it inherited the JVM's
   cwd, so every import was resolved outside the module: `go.mod file not
   found in current directory or any parent directory` once per import, and a
   carto create-file in a Go worktree reported its new file unindexed.
   Measured on octopus: 4 such errors with cwd `/`, 0 with cwd = the root."
  (:require [malli.core :as m]))

(def HelperCall
  "A helper mode invoked over a module root, with that mode's extra args.
   :limits, when given, caps the helper's memory: :systemd-run (the
   executable) and :memory-max (a systemd size, e.g. \"4G\") run it in its
   own user scope with that MemoryMax and no swap; :go-memlimit sets
   GOMEMLIMIT so the Go GC works to stay under it first."
  [:map
   [:binary :string]
   [:mode [:enum "index" "refs"]]
   [:root :string]
   [:args {:optional true} [:vector :string]]
   [:limits {:optional true}
    [:map
     [:systemd-run {:optional true} :string]
     [:memory-max {:optional true} :string]
     [:go-memlimit {:optional true} :string]]]])

(defn helper-argv
  "`{:binary :mode :root :args :limits}` -> the `sh` argv, run FROM `root`.
   Without :limits the command words are binary, mode, root, args."
  [{:keys [binary mode root args limits]}]
  (let [{:keys [systemd-run memory-max go-memlimit]} limits
        cmd (into [binary mode root] args)
        cmd (if go-memlimit
              (into ["env" (str "GOMEMLIMIT=" go-memlimit)] cmd)
              cmd)
        cmd (if (and systemd-run memory-max)
              (into [systemd-run "--user" "--scope" "--quiet" "--collect"
                     "-p" (str "MemoryMax=" memory-max) "-p" "MemorySwapMax=0" "--"]
                    cmd)
              cmd)]
    (into cmd [:out-enc "UTF-8" :dir root])))

(m/=> helper-argv [:=> [:cat HelperCall] [:vector :any]])
