(ns hive-shape-go.refs-test
  "The Go tier's reference finder.

   - Promotion : `promote` is a PURE projection of a recorded wire map, so the
                 shape of a RefsAnswer is stated without a Go toolchain.
   - Module    : `refs` over `test/golden/gomod`, whose whole point is that
                 `Service.Process` calls the PORT and not the implementation.
                 That makes it the fixture where a name-matching reference
                 finder and a type-checking one disagree, and the disagreement
                 is what these tests measure. Run only where a host is
                 actually available; the arm that ran is PRINTED, because a
                 skip in a green log is indistinguishable from a pass.
   - Negative  : every refusal is a named value, never a throw."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-shape.lang.schema :as ls]
            [hive-shape-go.parse.goast :as goast]
            [hive-shape-go.parse.port :as port]
            [hive-shape-go.refs :as refs]))

;; =============================================================================
;; A recorded wire answer
;; =============================================================================

(def ^:private recorded-wire
  "One helper answer, verbatim in the helper's own string-keyed spelling. It
   exists to pin the PROJECTION, not the finder."
  {"root" "/tmp/mini"
   "id" "store/Store.Save"
   "name" "Store.Save"
   "sites" [{"file" "app/app.go" "line" 18 "col" 17 "end_col" 21
             "kind" "use" "text" "Save"}
            {"file" "store/store.go" "line" 25 "col" 2 "end_col" 6
             "kind" "def" "text" "Save"}]
   "errors" ["store: one package did not type-check"]})

(deftest promote-answers-the-keyword-keyed-value
  (let [a (refs/promote "/tmp/mini" "store/Store.Save" recorded-wire)]
    (is (= "/tmp/mini" (:root a)))
    (is (= "store/Store.Save" (:id a)))
    (is (= "Store.Save" (:name a)))
    (is (= ["store: one package did not type-check"] (:errors a)))
    (testing "every wire column arrives under its keyword, kebab-cased"
      (is (= {:file "store/store.go" :line 25 :col 2 :end-col 6
              :kind :def :text "Save"}
             (second (:sites a)))
          "end_col becomes :end-col and no wire key survives as a string"))
    (testing "the one column that is not a rename"
      (is (= [:use :def] (mapv :kind (:sites a)))
          "the wire spells a kind as a string; the value is a keyword"))))

(deftest a-promoted-wire-answer-conforms-to-RefsAnswer
  (let [a (refs/promote "/tmp/mini" "store/Store.Save" recorded-wire)]
    (is (ls/valid-refs-answer? a)
        (str "not a RefsAnswer: " (pr-str (ls/explain-refs-answer a))))))

(deftest promote-keeps-the-callers-root-and-id-when-the-wire-omits-them
  (let [a (refs/promote "/elsewhere" "store/X"
                        (dissoc recorded-wire "root" "id"))]
    (is (= "/elsewhere" (:root a)))
    (is (= "store/X" (:id a)))))

(deftest promote-is-pure
  (let [once (refs/promote "/tmp/mini" "store/Store.Save" recorded-wire)]
    (is (= once (refs/promote "/tmp/mini" "store/Store.Save" recorded-wire)))
    (is (= once (refs/promote "/tmp/mini" "store/Store.Save" recorded-wire))
        "no binary, no filesystem, no clock: the same wire is the same value")))

;; =============================================================================
;; The module fixture
;; =============================================================================

(def ^:private fixture-root
  (.getAbsolutePath (io/file "test/golden/gomod")))

(def ^:private host-available?
  (port/available? (goast/host)))

(defn- skipped!
  "Print which arm ran and pass. A SKIP nobody can see is a green tick over an
   unmeasured claim."
  []
  (println "refs_test: goast host unavailable, skipping the binary arm")
  true)

(defn- sites-of
  [id]
  (:sites (refs/refs fixture-root id)))

(defn- site-set
  "Each site as [file line col kind], the shape an assertion reads."
  [sites]
  (set (map (juxt :file :line :col :kind) sites)))

(deftest an-interface-method-is-used-where-the-port-is-called
  (if-not host-available?
    (is (skipped!))
    (let [a (refs/refs fixture-root "store/Store.Save")]
      (is (nil? (:reason a)) (str "refs refused: " (pr-str a)))
      (is (ls/valid-refs-answer? a)
          (str "not a RefsAnswer: " (pr-str (ls/explain-refs-answer a))))
      (is (= "Store.Save" (:name a)))
      (is (empty? (:errors a)))
      (is (= #{["store/store.go" 25 2 :def]
               ["app/app.go" 18 17 :use]}
             (site-set (:sites a)))
          "the definition in the interface, and the call through it in
           Service.Process — which binds via Selections and appears in
           info.Uses not at all"))))

(deftest a-concrete-method-is-not-used-where-the-port-is-called
  (if-not host-available?
    (is (skipped!))
    (let [sites (sites-of "store/Memory.Save")]
      (is (= #{["store/store.go" 40 18 :def]
               ["store/store_test.go" 6 24 :use]}
             (site-set sites)))
      (is (not-any? #(= "app/app.go" (:file %)) sites)
          "Process holds a store.Store and calls the PORT; a reference finder
           that matched on the NAME would rename this method from app.go and
           break the program"))))

(deftest a-function-is-found-through-both-its-callers
  (if-not host-available?
    (is (skipped!))
    (let [sites (sites-of "store/NewMemory")]
      (is (= #{["store/store.go" 35 6 :def]
               ["store/store_test.go" 6 12 :use]
               ["app/app_ext_test.go" 11 33 :use]}
             (site-set sites))
          "including the qualified use from an EXTERNAL test package, which
           is a package of its own"))))

(deftest every-site-spans-exactly-the-identifier
  (if-not host-available?
    (is (skipped!))
    (doseq [id ["store/Store.Save" "store/Memory.Save" "store/NewMemory"
                "store/ErrNotFound" "store/Order" "app/Service.Process"]]
      (let [sites (sites-of id)
            short-name (last (str/split (subs id (inc (.indexOf ^String id "/")))
                                        #"\."))]
        (is (seq sites) (str "no site for " id))
        (doseq [{:keys [text col end-col]} sites]
          (is (= short-name text)
              (str id ": a site's text is the identifier as written"))
          (is (= (count text) (- end-col col))
              (str id ": :end-col is END-EXCLUSIVE, so the identifier is "
                   "exactly [col, end-col) and a rename splices that range")))))))

(deftest sites-are-sorted-by-file-then-line-then-column
  (if-not host-available?
    (is (skipped!))
    (doseq [id ["store/Order" "store/NewMemory" "store/Store.Save"]]
      (let [sites (sites-of id)
            key (juxt :file :line :col)]
        (is (= (mapv key sites) (sort-by identity compare (mapv key sites)))
            (str id ": an unsorted plan is a plan whose splices a consumer has
                 to sort before it can apply them back-to-front"))))))

(deftest exactly-one-site-is-the-definition
  (if-not host-available?
    (is (skipped!))
    (doseq [id ["store/Store.Save" "store/Memory.Save" "store/NewMemory"
                "store/Order" "app/Service.Process"]]
      (is (= 1 (count (filter #(= :def (:kind %)) (sites-of id))))
          (str id ": the answer includes the declaration itself, once")))))

;; =============================================================================
;; Negative
;; =============================================================================

(deftest an-unknown-id-is-refused-by-name
  (if-not host-available?
    (is (skipped!))
    (let [a (refs/refs fixture-root "store/NoSuchThing")]
      (is (= :refs-failed (:reason a)))
      (is (re-find #"no declaration with id store/NoSuchThing" (:error a))
          "the helper names the id it could not resolve, so the caller does
           not have to guess whether the module or the address was wrong")
      (is (nil? (:sites a)) "a refusal is not a half-answer"))))

(deftest a-root-that-is-not-a-directory-is-refused-by-name
  (let [a (refs/refs (.getAbsolutePath (io/file "deps.edn")) "store/Order")]
    (if-not host-available?
      (do (skipped!)
          (is (= :no-host (:reason a))
              "with no helper the toolchain is refused BEFORE the root is
               judged, so :invalid-root is only reachable where a host exists"))
      (do (is (= :invalid-root (:reason a)))
          (is (string? (:error a)))))))

(deftest a-binary-that-cannot-be-launched-is-a-value-not-a-throw
  (let [a (refs/refs fixture-root "store/Order" {:binary "/nonexistent/goast"})]
    (is (= :host-failed (:reason a))
        "an absent helper is the same failure as one that wrote nothing")
    (is (string? (:error a)))))
