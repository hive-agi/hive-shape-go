(ns hive-shape-go.imports-test
  "The import header as an editable surface.

   Every case asserts on source that is ALREADY gofmt's own output, because
   `edit-imports` gates on the gofmt fixpoint: a fixture the tool itself
   formatted would make the gate test the fixture. Convention:
   an earlier design decision."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [hive-shape-go.imports :as imports]))

(def grouped
  "acme-go/internal/order/service.go's header: a stdlib group, a blank line,
   then the module group."
  (str "// Package order carries the ordering use-cases.\n"
       "package order\n"
       "\n"
       "import (\n"
       "\t\"fmt\"\n"
       "\t\"strings\"\n"
       "\t\"time\"\n"
       "\n"
       "\t\"github.com/hive-agi/acme-go/internal/domain\"\n"
       "\t\"github.com/hive-agi/acme-go/internal/notify\"\n"
       "\t\"github.com/hive-agi/acme-go/internal/store\"\n"
       ")\n"
       "\n"
       "func f() {}\n"))

(def single
  (str "package solo\n\nimport \"fmt\"\n\nfunc f() {}\n"))

(def bare
  (str "package bare\n\nfunc f() {}\n"))

(defn- ok [r] (:ok r))

;; =============================================================================
;; Remove: the case an orphaning rewrite creates
;; =============================================================================

(deftest removing-one-path-keeps-the-groups
  (let [out (ok (imports/edit-imports
                 grouped {:remove ["github.com/hive-agi/acme-go/internal/notify"]}))]
    (is (some? out) "the edit is gofmt-clean, so it is not refused")
    (is (not (str/includes? out "notify")))
    (testing "the blank line between the two groups survives"
      (is (str/includes? out "\t\"time\"\n\n\t\"github.com/hive-agi/acme-go/internal/domain\"")
          (str "actual:\n" out)))
    (testing "the untouched paths are all still there"
      (is (= ["fmt" "strings" "time"
              "github.com/hive-agi/acme-go/internal/domain"
              "github.com/hive-agi/acme-go/internal/store"]
             (imports/imported out))))))

(deftest removing-an-absent-path-is-a-no-op-not-an-error
  (testing "the caller wants the path gone; it already is"
    (is (= grouped (ok (imports/edit-imports grouped {:remove ["net/http"]}))))))

(deftest removing-every-path-drops-the-whole-declaration
  (let [out (ok (imports/edit-imports
                 grouped {:remove ["fmt" "strings" "time"
                                   "github.com/hive-agi/acme-go/internal/domain"
                                   "github.com/hive-agi/acme-go/internal/notify"
                                   "github.com/hive-agi/acme-go/internal/store"]}))]
    (is (some? out))
    (is (not (str/includes? out "import")))
    (is (= [] (imports/imported out)))
    (testing "and leaves exactly one blank line after the package clause"
      (is (str/includes? out "package order\n\nfunc f() {}")
          (str "actual:\n" out)))))

(deftest an-empty-op-map-is-the-identity
  (is (= grouped (ok (imports/edit-imports grouped {}))))
  (is (= grouped (ok (imports/edit-imports grouped nil)))))

;; =============================================================================
;; Add
;; =============================================================================

(deftest a-stdlib-path-joins-the-first-group-sorted
  (let [out (ok (imports/edit-imports grouped {:add ["errors"]}))]
    (is (some? out))
    (is (= ["errors" "fmt" "strings" "time"
            "github.com/hive-agi/acme-go/internal/domain"
            "github.com/hive-agi/acme-go/internal/notify"
            "github.com/hive-agi/acme-go/internal/store"]
           (imports/imported out))
        "sorted within its group, which is gofmt's own arrangement")))

(deftest a-fetched-path-joins-the-last-group
  (let [out (ok (imports/edit-imports grouped {:add ["github.com/hive-agi/acme-go/internal/audit"]}))]
    (is (some? out))
    (is (= ["fmt" "strings" "time"
            "github.com/hive-agi/acme-go/internal/audit"
            "github.com/hive-agi/acme-go/internal/domain"
            "github.com/hive-agi/acme-go/internal/notify"
            "github.com/hive-agi/acme-go/internal/store"]
           (imports/imported out)))))

(deftest adding-a-path-already-present-is-a-no-op
  (is (= grouped (ok (imports/edit-imports grouped {:add ["fmt"]})))))

(deftest a-file-with-no-import-block-gains-one-after-the-package-clause
  (let [out (ok (imports/edit-imports bare {:add ["fmt"]}))]
    (is (some? out) (str "refused: " (pr-str (imports/edit-imports bare {:add ["fmt"]}))))
    (is (= ["fmt"] (imports/imported out)))
    (is (str/includes? out "package bare\n\nimport \"fmt\"") (str "actual:\n" out))))

(deftest a-file-with-neither-imports-nor-a-package-clause-is-refused-by-name
  (let [r (imports/edit-imports "// just a comment\n" {:add ["fmt"]})]
    (is (nil? (:ok r)))
    (is (= :no-anchor (:reason r)))))

;; =============================================================================
;; The single-line form
;; =============================================================================

(deftest a-single-line-import-keeps-its-shape
  (let [out (ok (imports/edit-imports single {:add []}))]
    (is (= single out)))
  (let [out (ok (imports/edit-imports single {:remove ["fmt"]}))]
    (is (some? out))
    (is (= [] (imports/imported out)))))

(deftest a-single-line-import-becomes-a-block-when-it-grows
  (let [out (ok (imports/edit-imports single {:add ["strings"]}))]
    (is (some? out))
    (is (= ["fmt" "strings"] (imports/imported out)))
    (is (str/includes? out "import (") (str "actual:\n" out))))

;; =============================================================================
;; Ordering and refusal
;; =============================================================================

(deftest remove-runs-before-add-so-one-path-can-be-respelled
  (let [out (ok (imports/edit-imports
                 grouped {:remove ["github.com/hive-agi/acme-go/internal/notify"]
                          :add    ["github.com/hive-agi/acme-go/internal/notify/v2"]}))]
    (is (some? out))
    (is (= ["fmt" "strings" "time"
            "github.com/hive-agi/acme-go/internal/domain"
            "github.com/hive-agi/acme-go/internal/notify/v2"
            "github.com/hive-agi/acme-go/internal/store"]
           (imports/imported out)))))

(deftest a-shape-that-is-not-ImportOps-is-refused-by-name
  (is (= :bad-ops (:reason (imports/edit-imports grouped {:drop ["fmt"]}))))
  (is (= :bad-ops (:reason (imports/edit-imports grouped {:remove [""]}))))
  (is (= :bad-source (:reason (imports/edit-imports nil {})))))

(deftest an-aliased-or-blank-import-keeps-its-alias
  (let [src (str "package a\n\nimport (\n\t_ \"embed\"\n\tfoo \"github.com/x/y\"\n)\n\nfunc f() {}\n")]
    (is (= ["embed" "github.com/x/y"] (imports/imported src)))
    (let [out (ok (imports/edit-imports src {:remove ["embed"]}))]
      (is (some? out))
      (is (str/includes? out "foo \"github.com/x/y\"")
          (str "the alias is part of the spec, not decoration\n" out)))))
