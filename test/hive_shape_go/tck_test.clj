(ns hive-shape-go.tck-test
  "The Go tier held to hive-shape's conformance kit.

   `hive-shape.lang.tck/conform` runs every law the substrate publishes for a
   language tier against this descriptor and the golden module under
   `test/golden/gomod`. This namespace turns that report into a gate, so a
   regression in render, extent, edit, imports, index or refs fails the
   tier's own suite instead of surfacing in a consumer.

   A green report is read in full before it is believed: `:ok` only says no
   law FAILED. The tally below also refuses a law that stopped running,
   because a skip is how a broken entry hides behind a passing suite.

   Needs hive-shape >= 0.4.147, the first build carrying
   `hive-shape.lang.tck`. Under an older pin this namespace does not load."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-go.descriptor :as d]
            [hive-shape.lang.tck :as tck]
            [hive-shape-go.parse :as parse]))

(def ^:private fixture
  "A `hive-shape.lang.tck` Fixture over the golden module.

   `:decl-line` addresses `func NewMemory` in `store/store.go`, whose doc
   comment sits on the line above. `:new-text` is a different declaration of
   the same name, gofmt-clean, so the replace law asserts something changed.
   `:absent-import` names a path the file certainly does not declare, and
   `:ref-id` is the id `index` mints for that same function.

   `:provable-decl` is `Add`, the last declaration of the file, and
   `:unprovable-decl` is `NewMemory`, whose result is a pointer and whose
   body is a composite literal. Both are declaration VALUES as this tier's
   own `:parse` answers them, and are PRESENT only when that parse succeeded:
   an absent key skips the evidence laws, where a nil one would fail them for
   the wrong reason."
  (let [source (slurp "test/golden/gomod/store/store.go")
        decls  (:decls (parse/parse source))
        decl   (fn [n] (first (filter #(= n (:name %)) decls)))]
    (merge {:source        source
            :decl-line     35
            :new-text      (str "func NewMemory() *Memory {\n"
                                "\treturn &Memory{rows: make(map[string]Order)}\n"
                                "}\n")
            :absent-import "net/http"
            :root          "test/golden/gomod"
            :ref-id        "store/NewMemory"}
           (when-let [d (decl "Add")] {:provable-decl d})
           (when-let [d (decl "NewMemory")] {:unprovable-decl d}))))

(def ^:private passed-floor
  "Laws each rung must PASS. Measured 2026-09-07 against hive-shape rev 149,
   where every one of the kit's 29 laws ran and passed for this tier, and
   again 2026-09-10 when the kit grew six evidence laws at the behaviour
   rung. Raise a floor when the kit grows; a lower one would let a law go
   quiet unnoticed."
  {:rung/descriptor 6
   :rung/behaviour  19
   :rung/module     10})

(defn- report []
  (tck/conform d/descriptor fixture))

(deftest the-go-tier-conforms
  (let [r (report)]
    (is (= :go (:tier r)))
    (is (:ok r) (str/join "\n" (tck/explain r)))))

(deftest every-law-runs-and-none-is-skipped
  (let [r (report)]
    (testing "every rung reaches its floor with nothing failed and nothing skipped"
      (doseq [[rung floor] passed-floor
              :let [{:keys [ran passed failed skipped]} (get-in r [:rungs rung])]]
        (is (>= passed floor) (str rung " passed " passed ", floor " floor))
        (is (= ran passed) (str rung " ran " ran " but passed " passed))
        (is (zero? failed) (str rung " failed " failed))
        (is (zero? skipped) (str rung " skipped " skipped))))
    (testing "the fixture supplies every input the kit reads, so no law is skipped"
      (is (empty? (:skips r))
          (str/join "\n" (map #(str (:law %) " " (:reason %) " " (:missing %)) (:skips r)))))
    (testing "the run covers the whole law set, so a new built-in law cannot go quiet"
      (is (= (count (tck/laws)) (count (:runs r)))))))
