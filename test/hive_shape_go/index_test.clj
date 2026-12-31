(ns hive-shape-go.index-test
  "The Go tier's module indexer.

   - Promotion : `promote` is a PURE projection of a recorded wire map, so the
                 shape of an IndexAnswer is stated without a Go toolchain.
   - Module    : `index-module` over `test/golden/gomod`, a two-package module
                 whose whole point is that `Service.Process` calls the port
                 and `Memory` satisfies it structurally. Run only where a host
                 is actually available; the arm that ran is PRINTED, because a
                 skip in a green log is indistinguishable from a pass.
   - Negative  : every refusal is a named value, never a throw."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.test :refer [deftest testing is]]
            [hive-shape.lang.schema :as ls]
            [hive-shape-go.index :as index]
            [hive-shape-go.parse.goast :as goast]
            [hive-shape-go.parse.port :as port]))

;; =============================================================================
;; A recorded wire answer
;; =============================================================================

(def ^:private recorded-wire
  "One helper answer, verbatim in the helper's own string-keyed spelling.

   Small on purpose: it exists to pin the PROJECTION, not the indexer. Every
   optional column appears at least once, and one import is unresolvable, so
   the fold into `:errors` is exercised."
  {"module" "acme.test/mini"
   "root" "/tmp/mini"
   "packages" [{"module" "store" "dir" "store" "name" "store"
                "import_path" "acme.test/mini/store"
                "files" 1 "test_files" 1}]
   "nodes" [{"id" "store/Store" "label" "Interface" "name" "Store"
             "module" "store" "file" "store/store.go"
             "line" 24 "end_line" 27 "exported" true "test" false
             "doc" "Store is the persistence port."}
            {"id" "store/Memory.Save" "label" "Method" "name" "Memory.Save"
             "module" "store" "file" "store/store.go"
             "line" 40 "end_line" 43 "exported" true "test" false
             "signature" "func (*Memory).Save(o Order) error"
             "return_type" "error" "parent" "Memory" "receiver" "*Memory"}]
   "edges" [{"from" "store/Memory.Save" "to" "store/Store" "rel" "inherits"
             "line" 40}
            {"from" "store/Memory.Save" "to" "store/Store" "rel" "usage"}]
   "errors" ["store: one package did not type-check"]
   "import_failures" [{"path" "acme.test/absent" "error" "no such package"}]
   "stats" {"nodes" 2 "edges" 2 "type_errors" 0 "import_failures" 1}})

;; =============================================================================
;; Promotion
;; =============================================================================

(deftest promote-answers-the-keyword-keyed-value
  (let [a (index/promote "/tmp/mini" recorded-wire)]
    (is (= "/tmp/mini" (:root a)))
    (is (= :go (:language a)))
    (is (= "acme.test/mini" (:module a)))
    (testing "every wire column arrives under its keyword, kebab-cased"
      (let [n (first (filter #(= "store/Memory.Save" (:id %)) (:nodes a)))]
        (is (= {:id "store/Memory.Save" :label "Method" :name "Memory.Save"
                :module "store" :file "store/store.go"
                :line 40 :end-line 43 :exported true :test false
                :signature "func (*Memory).Save(o Order) error"
                :return-type "error" :parent "Memory" :receiver "*Memory"}
               n)
            "end_line becomes :end-line and no wire key survives as a string")))
    (testing "an absent optional column is ABSENT, not nil"
      (let [n (first (filter #(= "store/Store" (:id %)) (:nodes a)))]
        (is (not (contains? n :receiver)))
        (is (= "Store is the persistence port." (:doc n)))))))

(deftest promote-keywordizes-the-relation
  (let [a (index/promote "/tmp/mini" recorded-wire)]
    (is (= [:inherits :usage] (mapv :rel (:edges a)))
        "the wire spells a relation as a string; the value is a keyword")
    (is (= 40 (:line (first (:edges a)))))
    (is (not (contains? (second (:edges a)) :line))
        "a lineless edge carries no :line rather than a nil one")))

(deftest promote-folds-an-import-failure-into-errors
  (let [a (index/promote "/tmp/mini" recorded-wire)]
    (is (= ["store: one package did not type-check"
            "import acme.test/absent: no such package"]
           (:errors a))
        "an unresolved import cost coverage, so it is reported as an error
         naming the dependency, after the module-level ones")))

(deftest promote-keywordizes-the-stats-keys
  (is (= {:nodes 2 :edges 2 :type-errors 0 :import-failures 1}
         (:stats (index/promote "/tmp/mini" recorded-wire)))
      "underscores become hyphens, so :stats is a keyword-keyed map of ints"))

(deftest a-promoted-wire-answer-conforms-to-IndexAnswer
  (let [a (index/promote "/tmp/mini" recorded-wire)]
    (is (ls/valid-index-answer? a)
        (str "not an IndexAnswer: " (pr-str (ls/explain-index-answer a))))))

(deftest promote-keeps-the-callers-root-when-the-wire-omits-its-own
  (is (= "/elsewhere"
         (:root (index/promote "/elsewhere" (dissoc recorded-wire "root"))))))

(deftest promote-is-pure
  (let [once (index/promote "/tmp/mini" recorded-wire)]
    (is (= once (index/promote "/tmp/mini" recorded-wire)))
    (is (= once (index/promote "/tmp/mini" recorded-wire))
        "no binary, no filesystem, no clock: the same wire is the same value")))

;; =============================================================================
;; The module fixture
;; =============================================================================

(def ^:private fixture-root
  (.getAbsolutePath (io/file "test/golden/gomod")))

(def ^:private host-available?
  (port/available? (goast/host)))

(def ^:private answer
  (delay (index/index-module fixture-root)))

(defn- skipped!
  "Print which arm ran and pass. A SKIP nobody can see is a green tick over an
   unmeasured claim."
  []
  (println "index_test: goast host unavailable, skipping the binary arm")
  true)

(deftest the-fixture-module-indexes-to-a-valid-answer
  (if-not host-available?
    (is (skipped!))
    (let [a @answer]
      (is (nil? (:reason a)) (str "index-module refused: " (pr-str a)))
      (is (ls/valid-index-answer? a)
          (str "not an IndexAnswer: " (pr-str (ls/explain-index-answer a))))
      (is (= :go (:language a)))
      (is (= "acme.test/mini" (:module a)))
      (is (= #{"app" "store"} (set (map :module (:packages a))))
          "the two non-test packages, keyed by package DIRECTORY")
      (is (empty? (:errors a))
          "the fixture vendors nothing and imports nothing outside itself"))))

(deftest a-method-is-addressed-by-its-receiver-not-its-file
  (if-not host-available?
    (is (skipped!))
    (let [ids (set (map :id (:nodes @answer)))]
      (doseq [id ["store/Store" "store/Store.Save" "store/Memory"
                  "store/Memory.Save" "store/NewMemory" "app/Service.Process"]]
        (is (contains? ids id) (str "no node addressed " id)))
      (is (= 6 (count (set ["store/Store" "store/Store.Save" "store/Memory"
                            "store/Memory.Save" "store/NewMemory"
                            "app/Service.Process"])))
          "the six are DISTINCT addresses, which is the whole point of the
           receiver being in the address")
      (is (= 1 (count (filter #(= "store/Memory.Save" (:id %)) (:nodes @answer))))
          "and each is minted once, not once per file that mentions it"))))

(deftest an-external-test-package-is-its-own-module
  (if-not host-available?
    (is (skipped!))
    (let [by-id (into {} (map (juxt :id identity)) (:nodes @answer))
          ext (get by-id "app_test/TestServiceProcess")
          internal (get by-id "store/TestMemorySaves")]
      (is (some? ext) "package app_test declares TestServiceProcess")
      (is (= "app_test" (:module ext))
          "an external test package is a package of its own, and Go says so")
      (is (true? (:test ext)))
      (is (some? internal) "package store declares TestMemorySaves")
      (is (= "store" (:module internal))
          "an INTERNAL test file is part of the package it tests")
      (is (true? (:test internal))
          "and is still marked :test, so a consumer can exclude it"))))

;; =============================================================================
;; Relations
;; =============================================================================

(defn- edge?
  [edges from rel to]
  (boolean (some #(and (= from (:from %)) (= to (:to %)) (= rel (:rel %)))
                 edges)))

(deftest a-call-through-an-interface-binds-to-the-interface-method
  (if-not host-available?
    (is (skipped!))
    (let [edges (:edges @answer)]
      (is (edge? edges "app/Service.Process" :calls "store/Store.Save")
          "Process holds a store.Store, so the compiler binds Save to the PORT")
      (is (not (edge? edges "app/Service.Process" :calls "store/Memory.Save"))
          "and never to an implementation it cannot see"))))

(deftest structural-satisfaction-is-reported-at-both-levels
  (if-not host-available?
    (is (skipped!))
    (let [edges (:edges @answer)]
      (is (edge? edges "store/Memory" :inherits "store/Store")
          "Go has no `implements` keyword; types.Implements answers it anyway")
      (is (edge? edges "store/Memory.Save" :inherits "store/Store.Save")
          "and the method level too, so a caller of the port reaches the impl"))))

(deftest a-type-defines-its-methods
  (if-not host-available?
    (is (skipped!))
    (is (edge? (:edges @answer) "store/Memory" :defines-method "store/Memory.Save")
        "the receiver-to-method edge is what makes the address navigable")))

(deftest every-edge-endpoint-is-a-node-in-the-same-answer
  (if-not host-available?
    (is (skipped!))
    (let [a @answer
          ids (set (map :id (:nodes a)))
          endpoints (into #{} (mapcat (juxt :from :to)) (:edges a))
          dangling (set/difference endpoints ids)]
      (is (empty? dangling)
          (str "edges resolve through the SAME address vocabulary the nodes "
               "are minted in; these do not: " (pr-str dangling))))))

(deftest the-stats-count-what-the-answer-carries
  (if-not host-available?
    (is (skipped!))
    (let [a @answer]
      (is (= (count (:nodes a)) (:nodes (:stats a))))
      (is (= (count (:edges a)) (:edges (:stats a))))
      (is (= 0 (:type-errors (:stats a)))
          "the fixture type-checks, so nothing was indexed off a broken tree"))))

;; =============================================================================
;; Negative
;; =============================================================================

(deftest a-probe-answers-availability-and-indexes-nothing
  (let [p (index/index-module fixture-root {:probe? true})]
    (is (contains? p :available?))
    (is (boolean? (:available? p)))
    (is (= host-available? (:available? p))
        "the probe agrees with the parse host, since both resolve one binary")
    (is (= #{:available?} (set (keys p)))
        "a probe that answered nodes would have paid for the scan it declines")))

(deftest a-root-that-is-not-a-directory-is-refused-by-name
  (let [a (index/index-module (.getAbsolutePath (io/file "deps.edn")))]
    (if-not host-available?
      (do (skipped!)
          (is (= :no-host (:reason a))
              "with no helper the toolchain is refused BEFORE the root is
               judged, so :invalid-root is only reachable where a host exists"))
      (do (is (= :invalid-root (:reason a)))
          (is (string? (:error a)))
          (is (nil? (:nodes a)) "a refusal is not a half-answer")))))

(deftest a-binary-that-cannot-be-launched-is-a-value-not-a-throw
  (let [a (index/index-module fixture-root {:binary "/nonexistent/goast"})]
    (is (= :host-failed (:reason a))
        "an absent helper is the same failure as one that wrote nothing")
    (is (string? (:error a)))))
