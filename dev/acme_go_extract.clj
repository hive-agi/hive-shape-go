(ns acme-go-extract
  "End-to-end proof: close acme-go's :duplicated-validation with form-data.

   Run from the hive-shape-go checkout:

     clojure -M dev/acme_go_extract.clj [--apply]

   Without --apply it previews and gates, and writes nothing.

   This is a dev script, not a test. It reads a SIBLING repo's working tree,
   which is exactly why it must not be a test: it would go red for reasons
   that have nothing to do with this library.

   What it demonstrates, and the one thing it cannot:

   Postgres.Save is addressed by the qualified name carto's polyglot scan
   produced, `internal.store.postgres/Save`. (*Memory).Save has NO qualified
   name to address it by. store.go declares the interface method Store.Save
   above it, the Go qn carries no receiver, and the interface won the
   collision, so the implementation is unaddressable. That is kanban
   CARTO-POLYGLOT-QN-RECEIVER, and this script has to fall back to matching
   the signature line for that one call site. The asymmetry below is the
   defect, made concrete."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [hive-shape-go.edit :as edit]
            [hive-shape-go.render :as render]))

(def repo "/home/charlie/PP/hive/acme-go")

(defn path [& parts] (str/join "/" (cons repo parts)))

(defn line-of
  "1-based line number of the first line equal to `needle`, or nil."
  [source needle]
  (some->> (map-indexed vector (str/split-lines source))
           (some (fn [[i l]] (when (= l needle) (inc i))))))

;; =============================================================================
;; The forms
;; =============================================================================

(defn- guard
  [field op value message]
  {:go/kind :go/if
   :cond {:go/kind :go/binary :op op
          :left {:go/kind :go/ident :name field}
          :right {:go/kind :go/lit :value value}}
   :then [{:go/kind :go/return
           :values [{:go/kind :go/call :fn "errors.New"
                     :args [{:go/kind :go/lit :value message}]}]}]})

(def validate-func
  "The one definition the two implementations will share."
  {:go/kind :go/func
   :name "validate"
   :doc "validate rejects an order no Store should accept."
   :params [{:name "o" :type "domain.Order"}]
   :results ["error"]
   :body [(guard "o.ID" "==" "" "order id is required")
          (guard "o.Customer" "==" "" "order customer is required")
          (guard "o.Cents" "<" 0 "order total must not be negative")
          {:go/kind :go/return :values [{:go/kind :go/ident :name "nil"}]}]})

(def validate-call
  "if err := validate(o); err != nil { return err }"
  {:go/kind :go/if
   :init {:go/kind :go/assign
          :lhs [{:go/kind :go/ident :name "err"}]
          :op ":="
          :rhs [{:go/kind :go/call :fn "validate"
                 :args [{:go/kind :go/ident :name "o"}]}]}
   :cond {:go/kind :go/binary :op "!="
          :left {:go/kind :go/ident :name "err"}
          :right {:go/kind :go/ident :name "nil"}}
   :then [{:go/kind :go/return :values [{:go/kind :go/ident :name "err"}]}]})

(defn save-method
  [recv-name recv-type extra-stmts]
  {:go/kind :go/func
   :name "Save"
   :doc "Save validates and stores an order."
   :recv {:name recv-name :type recv-type}
   :params [{:name "o" :type "domain.Order"}]
   :results ["error"]
   :body (into [validate-call] extra-stmts)})

(def memory-save
  (save-method "m" "*Memory"
               [{:go/kind :go/expr-stmt :expr {:go/kind :go/call :fn "m.mu.Lock"}}
                {:go/kind :go/raw-stmt :source "defer m.mu.Unlock()"}
                {:go/kind :go/assign
                 :lhs [{:go/kind :go/ident :name "m.orders[o.ID]"}]
                 :op "=" :rhs [{:go/kind :go/ident :name "o"}]}
                {:go/kind :go/return :values [{:go/kind :go/ident :name "nil"}]}]))

(def postgres-save
  (save-method "p" "*Postgres"
               [{:go/kind :go/assign
                 :lhs [{:go/kind :go/ident :name "p.rows[o.ID]"}]
                 :op "=" :rhs [{:go/kind :go/ident :name "o"}]}
                {:go/kind :go/return :values [{:go/kind :go/ident :name "nil"}]}]))

;; =============================================================================
;; The edit
;; =============================================================================

(defn- step
  "Apply one edit, or abort loudly. No partial transaction reaches disk."
  [source f label]
  (let [{:keys [source error] :as result} (f source)]
    (when error
      (throw (ex-info (str "acme-go-extract: " label " failed") result)))
    (println "  ok:" label)
    source))

(defn rewrite-store-go
  [source]
  (-> source
      (step #(edit/insert-decl-after
              % (line-of % "type Store interface {") (render/render validate-func))
            "insert validate after the Store interface")
      (step #(edit/replace-decl-with
              % (line-of % "func (m *Memory) Save(o domain.Order) error {") memory-save)
            "rewrite (*Memory).Save  [addressed by SIGNATURE: it has no qn]")))

(defn rewrite-postgres-go
  [source postgres-save-line]
  (-> source
      (step #(edit/replace-decl-with % postgres-save-line postgres-save)
            (str "rewrite (*Postgres).Save  [addressed by carto qn "
                 "internal.store.postgres/Save, line " postgres-save-line "]"))
      ;; Dropping the three errors.New calls makes the `errors` import unused,
      ;; and an unused import does not warn in Go, it fails the build. Import
      ;; hygiene is part of the edit, not a follow-up.
      (step #(edit/replace-decl
              % (line-of % "import (")
              "import (\n\t\"github.com/hive-agi/acme-go/internal/domain\"\n)")
            "drop the now-unused errors import")))

(defn gate
  "The Go toolchain's verdict on the whole module."
  []
  (let [run (fn [& args]
              (let [{:keys [exit out err]} (apply shell/sh (concat args [:dir repo]))]
                {:cmd (str/join " " args) :exit exit :out (str out err)}))]
    [(run "gofmt" "-l" ".")
     (run "go" "vet" "./...")
     (run "go" "build" "./...")
     (run "go" "test" "./...")]))

(defn -main
  [& args]
  (let [apply? (some #{"--apply"} args)
        store-path (path "internal" "store" "store.go")
        pg-path (path "internal" "store" "postgres.go")
        store-src (slurp store-path)
        pg-src (slurp pg-path)
        ;; The line carto's index reports for internal.store.postgres/Save.
        pg-save-line 21
        new-store (rewrite-store-go store-src)
        new-pg (rewrite-postgres-go pg-src pg-save-line)]

    (println "\n== gofmt gate on the candidate sources ==")
    (doseq [[label src] [["store.go" new-store] ["postgres.go" new-pg]]]
      (let [{:keys [error reason]} (edit/verify src)]
        (println " " label (if error (str "REFUSED: " reason) "clean"))
        (when error (throw (ex-info "candidate is not gofmt-clean" {:file label})))))

    (if-not apply?
      (do (println "\n== preview only, nothing written. Pass --apply to write. ==")
          (println "\n--- store.go validate ---")
          (println (render/render validate-func)))
      (do
        (spit store-path new-store)
        (spit pg-path new-pg)
        (println "\n== written. Go toolchain gate: ==")
        (doseq [{:keys [cmd exit out]} (gate)]
          (println (format "  %-16s exit=%d %s" cmd exit
                           (if (str/blank? out) "" (str/trim out)))))))
    (shutdown-agents)))

(apply -main *command-line-args*)
