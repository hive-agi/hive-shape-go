(ns hive-shape-go.descriptor-test
  "The descriptor is a published contract, so it is tested as one.

   Two properties matter, and they pull in opposite directions:

     INERT   requiring it loads nothing else, so a consumer can ask what the
             tier does before paying to use it;
     TRUE    every symbol it names must resolve, or a consumer that trusted it
             fails at call time instead of at availability time.

   The second is checked by resolving the named symbols HERE, in the test,
   which is exactly where that cost belongs."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [hive-shape-go.descriptor :as d]))

(deftest the-descriptor-is-a-valid-value
  (is (d/valid-descriptor? d/descriptor))
  (testing "and it is data: comparable, printable, with no opaque members"
    (is (= d/descriptor (read-string (pr-str d/descriptor))))))

(deftest every-named-symbol-resolves
  ;; The property that makes the descriptor trustworthy. A typo here is a
  ;; capability advertised and then absent on first call, which is worse than
  ;; a tier that says plainly it cannot do the thing.
  (doseq [sym (d/entry-symbols d/descriptor)]
    (testing (str sym)
      (is (some? (requiring-resolve sym))
          "the descriptor names it, so it must exist"))))

(deftest entry-symbols-enumerates-every-entry-point
  ;; The enumeration is what an availability probe walks. An entry point the
  ;; enumeration forgets is one no probe ever checks, so the tier can report
  ;; itself available while a path inside it is broken.
  (is (= #{'hive-shape-go.render/render-file
           'hive-shape-go.render/render
           'hive-shape-go.edit/decl-extent
           'hive-shape-go.edit/replace-decl
           'hive-shape-go.edit/replace-decl-with
           'hive-shape-go.edit/insert-decl-after
           'hive-shape-go.edit/delete-decl
           'hive-shape-go.edit/verify
           'hive-shape-go.schema/node?
           'hive-shape-go.parse/parse
           'hive-shape-go.index/index-module
           'hive-shape-go.refs/refs
           'hive-shape-go.edit/check-module
           'hive-shape-go.rewrite/pattern
           'hive-shape-go.imports/edit-imports
           'hive-shape-go.evidence/contract
           'hive-shape-go.evidence/lower}
         (set (d/entry-symbols d/descriptor))))
  (testing "a changed entry point is enumerated by construction, not by hand"
    (is (= (-> (set (d/entry-symbols d/descriptor))
               (disj 'hive-shape-go.parse/parse)
               (conj 'hive-shape-go.parse/some-other-parse))
           (set (d/entry-symbols
                 (assoc d/descriptor :parse 'hive-shape-go.parse/some-other-parse)))))))

(deftest the-parser-is-named-and-resolves
  (testing "the tier now answers in BOTH directions, and says which symbol does"
    (is (= 'hive-shape-go.parse/parse (:parse d/descriptor)))
    (is (some? (requiring-resolve (:parse d/descriptor)))
        "naming a var that does not exist would advertise a tier limit as a
         capability, failing at call time rather than at probe time"))
  (testing "the parse entry point is enumerated like every other"
    (is (some #{'hive-shape-go.parse/parse} (d/entry-symbols d/descriptor)))))

(deftest gofmt-is-named-as-an-oracle
  ;; The relationship, not just the command name. A consumer reading
  ;; :formatter as "pipe every edit through this" would undo the reason the
  ;; renderer can skip the subprocess.
  (is (= {:command "gofmt" :role :oracle} (:formatter d/descriptor))))

(deftest the-descriptor-carries-no-vars
  ;; The inertness property, stated over the VALUE rather than over the ns
  ;; form: a var anywhere in the map would mean its namespace was loaded to
  ;; build it, and a consumer probing the tier would pay for the renderer it
  ;; had not yet decided to use.
  (is (not-any? var? (tree-seq coll? seq d/descriptor)))
  (testing "and the namespace aliases nothing from its own library"
    (let [own (->> (ns-aliases 'hive-shape-go.descriptor)
                   vals
                   (map (comp str ns-name))
                   (filter #(str/starts-with? % "hive-shape-go.")))]
      (is (empty? own)))))
