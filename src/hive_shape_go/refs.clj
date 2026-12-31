;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-go.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-go.refs
  "The Go tier's reference finder: one declaration's id -> every site of its
   name, as hive-shape's `RefsAnswer`.

   The work is the goast helper's `refs` mode, which type-checks the module
   with go/types and reports the sites of the object the id addresses: its
   definition, every identifier that BINDS to it, and every selector that
   resolves to it. A binding is not a name match — `Save` on two unrelated
   types is two objects, and only one of them answers here.

   Each site is a 1-based line and an END-EXCLUSIVE column range, so the
   identifier is exactly `[col, end-col)` and a rename is a splice over that
   range rather than a regex over the line.

   ONE OBJECT. Asked for an interface method, the answer carries that
   method's sites and NOT its implementations'. Which of them a rename must
   follow is the consumer's decision, made from the `inherits` edges the
   index already gave it, by asking again per implementing method id."
  (:require [clojure.edn :as edn]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape.lang.schema :as ls]
            [hive-shape-go.parse.goast :as goast]
            [hive-shape-go.helper-argv :as argv]
            [hive-shape-go.helper-limits :as limits]))

;; =============================================================================
;; Promote: wire rows -> RefsAnswer
;; =============================================================================

(def ^:private site-keys
  {"file" :file "line" :line "col" :col "end_col" :end-col
   "kind" :kind "text" :text})

(defn- promote-site
  [row]
  (-> (into {}
            (keep (fn [[k v]]
                    (when-let [k' (get site-keys k)]
                      (when (some? v) [k' v]))))
            row)
      (update :kind keyword)))

(defn promote
  "The helper's wire answer -> RefsAnswer. Pure.

   `root` and `id` are the caller's, kept when the helper omitted its own. A
   site's `:kind` arrives as a string on the wire and is a keyword in the
   value, which is the one column that is not a straight rename."
  [root id wire]
  {:root   (or (get wire "root") (str root))
   :id     (or (get wire "id") (str id))
   :name   (or (get wire "name") "")
   :sites  (mapv promote-site (get wire "sites"))
   :errors (vec (get wire "errors"))})

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- run-refs
  "Invoke the helper's `refs` mode over `root` and `id`, answering its parsed
   EDN, under the same memory limits as `index`.

   A helper that cannot be launched at all is the same failure as one that
   wrote nothing: `:host-failed`, a value, never a throw."
  [binary root id]
  (let [{:keys [out err exit]}
        (try
          ;; Absolute, because the helper now runs FROM root: a relative
          ;; root would be resolved a second time, against itself.
          (apply sh/sh (argv/helper-argv {:binary binary :mode "refs"
                                          :root (.getCanonicalPath (java.io.File. (str root)))
                                          :args [(str id)]
                                          :limits (limits/limits)}))
          (catch Throwable t {:out "" :err (.getMessage t) :exit -1}))]
    (if (str/blank? out)
      {:error (or (not-empty err) (str "goast refs exited with " exit))
       :reason :host-failed}
      (try
        (edn/read-string out)
        (catch Throwable t
          {:error (.getMessage t) :reason :unreadable-answer})))))

(defn- refusal
  "The helper's own refusal message, or nil. It spells the key as a keyword on
   the error path and as a string on the answer path, so both are read."
  [wire]
  (or (get wire :error) (get wire "error")))

(defn refs
  "Every site of the declaration `id` addresses in the Go module at `root` ->
   RefsAnswer, or `{:error :reason}`.

   `id` is an address an `IndexAnswer` node carries: `store/NewMemory`,
   `store/Memory.Save`, `store/Store.Save`.

   Options:
     :binary  an explicit goast executable, else the host's own, reached
              through `goast/host`'s `:binary-fn` like `index-module`.

   Failures are values: a missing toolchain, a root that is not a directory,
   a helper that failed, an id no declaration carries, and an answer that
   does not conform are each named by `:reason` rather than thrown."
  ([root id] (refs root id {}))
  ([root id {:keys [binary]}]
   (let [binary (or binary ((:binary-fn (goast/host))))]
     (cond
       (nil? binary)
       {:error "no goast binary: set HIVE_SHAPE_GO_AST_BIN, or put go on PATH"
        :reason :no-host}

       (not (.isDirectory (java.io.File. (str root))))
       {:error (str root " is not a directory") :reason :invalid-root}

       :else
       (let [wire (run-refs binary root id)]
         (cond
           (:reason wire) wire

           (refusal wire)
           {:error (refusal wire) :reason :refs-failed}

           :else
           (let [answer (promote root id wire)]
             (if (ls/valid-refs-answer? answer)
               answer
               {:error "the helper's answer does not conform to RefsAnswer"
                :reason :invalid-answer
                :explain (ls/explain-refs-answer answer)}))))))))
