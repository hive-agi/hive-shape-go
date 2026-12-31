;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.index
  "The Go tier's indexer: a module root -> its declarations and relations, as
   hive-shape's `IndexAnswer`.

   The work is the goast helper's `index` mode, which type-checks every
   package with go/types, so a call binds to the object the compiler binds it
   to, a method carries its receiver, and interface satisfaction is computed
   structurally. This namespace is the ONE promotion of that helper's
   string-keyed wire rows into the keyword-keyed value hive-shape names, plus
   the runtime probe a consumer asks before paying for a scan.

   Address scheme, spelled by the helper and validated here:

     <module>/<name>          func, type, var, const     internal.store/NewMemory
     <module>/<Recv>.<name>   method, interface method   internal.store/Memory.Save
     <module>_test/<name>     an external test package

   where <module> is the package DIRECTORY, dotted. Go guarantees the triple
   (package, receiver, name) unique within one build configuration, so the
   file basename is not part of the address."
  (:require [clojure.edn :as edn]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape.lang.schema :as ls]
            [hive-shape-go.parse.goast :as goast]
            [hive-shape-go.helper-argv :as argv]
            [hive-shape-go.scope-guard :as guard]
            [hive-shape-go.helper-limits :as limits]))

;; =============================================================================
;; Promote: wire rows -> IndexAnswer
;; =============================================================================

(def ^:private node-keys
  {"id" :id "label" :label "name" :name "module" :module "file" :file
   "line" :line "end_line" :end-line "exported" :exported "test" :test
   "doc" :doc "signature" :signature "return_type" :return-type
   "parent" :parent "receiver" :receiver})

(def ^:private edge-keys
  {"from" :from "to" :to "rel" :rel "line" :line})

(def ^:private package-keys
  {"module" :module "dir" :dir "name" :name "import_path" :import-path
   "files" :files "test_files" :test-files "errors" :errors})

(defn- promote-row
  "Keep the columns `keymap` names, under their keyword spelling, dropping
   nil values so an optional slot is ABSENT rather than nil."
  [keymap row]
  (into {}
        (keep (fn [[k v]]
                (when-let [k' (get keymap k)]
                  (when (some? v) [k' v]))))
        row))

(defn- import-failure->error
  [{:strs [path error]}]
  (str "import " path ": " error))

(defn promote
  "The helper's wire answer -> IndexAnswer. Pure.

   `root` is the caller's, kept when the helper omitted its own. An import
   the helper could not resolve is folded into `:errors`, spelled so the
   reader knows which dependency cost coverage."
  [root wire]
  {:root     (or (get wire "root") (str root))
   :language :go
   :module   (get wire "module")
   :packages (mapv #(promote-row package-keys %) (get wire "packages"))
   :nodes    (mapv #(promote-row node-keys %) (get wire "nodes"))
   :edges    (mapv #(update (promote-row edge-keys %) :rel keyword) (get wire "edges"))
   :errors   (into (vec (get wire "errors"))
                   (map import-failure->error)
                   (get wire "import_failures"))
   :stats    (into {}
                   (map (fn [[k v]] [(keyword (str/replace k "_" "-")) v]))
                   (get wire "stats"))})

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- run-index
  "Invoke the helper's `index` mode over `root`, answering its parsed EDN.

   A helper that cannot be launched at all is the same failure as one that
   wrote nothing: `:host-failed`, a value, never a throw. A helper killed by
   its memory ceiling (exit 137 under a scope) is `:memory-ceiling`."
  [binary root]
  (let [lim (limits/limits)
        {:keys [out err exit]}
        (try
          ;; Absolute, because the helper now runs FROM root: a relative
          ;; root would be resolved a second time, against itself.
          (apply sh/sh (argv/helper-argv {:binary binary :mode "index"
                                          :root (.getCanonicalPath (java.io.File. (str root)))
                                          :limits lim}))
          (catch Throwable t {:out "" :err (.getMessage t) :exit -1}))]
    (cond
      (and (str/blank? out) (= 137 exit) (:memory-max lim))
      {:error (str "goast index was killed at its memory ceiling (" (:memory-max lim)
                   ") on " root ". Index a smaller root, or raise HIVE_SHAPE_GO_MEMORY_MAX.")
       :reason :memory-ceiling}

      (str/blank? out)
      {:error (or (not-empty err) (str "goast index exited with " exit))
       :reason :host-failed}

      :else
      (try
        (edn/read-string out)
        (catch Throwable t
          {:error (.getMessage t) :reason :unreadable-answer})))))

(defn index-module
  "The Go module rooted at `root` -> IndexAnswer, or `{:error :reason}`.

   Options:
     :probe?  true answers `{:available? bool}` and indexes nothing — the
              question a consumer asks before it commits to a scan.
     :binary  an explicit goast executable, else the host's own.

   The helper is reached through the goast HOST (`goast/host`), whose
   `:binary-fn` is the one memoized resolution, so this namespace shares it
   with the parse tier rather than resolving a second time.

   Failures are values: a missing toolchain, a root that is not a directory,
   a root that is a farm of linked worktrees (`:worktree-farm`), a helper
   that failed or hit its memory ceiling, and an answer that does not
   conform are each named by `:reason` rather than thrown. The helper's own
   refusal envelope is keyword-keyed (`{:error ...}`) where its rows are
   string-keyed, so both spellings are read."
  ([root] (index-module root {}))
  ([root {:keys [probe? binary]}]
   (let [binary (or binary ((:binary-fn (goast/host))))]
     (cond
       probe?
       {:available? (some? binary)}

       (nil? binary)
       {:error "no goast binary: set HIVE_SHAPE_GO_AST_BIN, or put go on PATH"
        :reason :no-host}

       (not (.isDirectory (java.io.File. (str root))))
       {:error (str root " is not a directory") :reason :invalid-root}

       :else
       (or (guard/refusal root)
           (let [wire    (run-index binary root)
                 refused (or (:error wire) (get wire "error"))]
             (cond
               (:reason wire) wire

               refused
               {:error (str refused) :reason :index-failed}

               :else
               (let [answer (promote root wire)]
                 (if (ls/valid-index-answer? answer)
                   answer
                   {:error "the helper's answer does not conform to IndexAnswer"
                    :reason :invalid-answer
                    :explain (ls/explain-index-answer answer)})))))))))
