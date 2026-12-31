(ns hive-shape-go.rewrite-test
  "A Go snippet with placeholders is a pattern, and a pattern rewrites a real
   declaration into gofmt-clean Go."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-shape.lang.unify :as unify]
            [hive-shape-go.edit :as edit]
            [hive-shape-go.parse :as parse]
            [hive-shape-go.parse.goast :as goast]
            [hive-shape-go.parse.port :as port]
            [hive-shape-go.render :as render]
            [hive-shape-go.rewrite :as rw]))

(defn- host-available? [] (port/available? (goast/host)))

(defmacro with-host
  "Run `body` when the goast host is available; otherwise PRINT which arm ran
   and pass, so a skip is visible in a green log."
  [& body]
  `(if (host-available?)
     (do ~@body)
     (do (println "rewrite_test: goast host unavailable, skipping the binary arm")
         (is true))))

(deftest a-blank-snippet-is-refused-without-a-toolchain
  (is (= :invalid-snippet (:reason (rw/pattern "   "))))
  (is (= :invalid-snippet (:reason (rw/pattern nil)))))

(deftest placeholders-become-holes
  (is (= '{:go/kind :go/binary :op "==" :left ?x :right _}
         (rw/holes-in {:go/kind :go/binary :op "=="
                       :left {:go/kind :go/ident :name "__x"}
                       :right {:go/kind :go/ident :name "__"}})))
  (testing "a name SLOT is not an identifier node, so it is not a hole"
    (is (= {:go/kind :go/func :name "__f"} (rw/holes-in {:go/kind :go/func :name "__f"})))))

(deftest an-expression-snippet-reads-as-a-node-with-holes
  (with-host
    (let [p (rw/pattern "__x == \"\"")]
      (is (= :expr (:role p)))
      (is (= #{:x} (:holes p)))
      (is (= '{:go/kind :go/binary :op "==" :left ?x :right {:go/kind :go/lit :value ""}}
             (:node p))))
    (let [t (rw/pattern "len(__x) == 0")]
      (is (= :expr (:role t)))
      (is (= '{:go/kind :go/call :fn {:go/kind :go/ident :name "len"} :args [?x]}
             (get-in t [:node :left]))))
    (testing "the anonymous placeholder"
      (is (= '_ (get-in (rw/pattern "__ == __y") [:node :left]))))))

(deftest a-statement-and-a-declaration-read-too
  (with-host
    (let [s (rw/pattern "return __err")]
      (is (= :stmt (:role s)))
      (is (= :go/return (get-in s [:node :go/kind])))
      (is (= #{:err} (:holes s))))
    (let [d (rw/pattern "func F() {}")]
      (is (= :decl (:role d)))
      (is (= :go/func (get-in d [:node :go/kind])))
      (is (= "F" (get-in d [:node :name]))))
    (testing "a forced role that does not read is refused by name"
      (is (= :unreadable-pattern (:reason (rw/pattern "return __err" {:role :expr})))))
    (testing "garbage is refused by name"
      (is (= :unreadable-pattern (:reason (rw/pattern "func (")))))))

(deftest a-rule-rewrites-a-real-declaration-into-gofmt-clean-go
  (with-host
    (let [src  (str "package store\n\n"
                    "// validate rejects an empty id.\n"
                    "func validate(id string, name string) error {\n"
                    "\tif id == \"\" {\n"
                    "\t\treturn errNoID\n"
                    "\t}\n"
                    "\tif name == \"\" {\n"
                    "\t\treturn errNoName\n"
                    "\t}\n"
                    "\treturn nil\n"
                    "}\n")
          decl (first (:decls (parse/parse src)))
          rule [(:node (rw/pattern "__x == \"\"")) (:node (rw/pattern "len(__x) == 0"))]
          {:keys [data hits]} (unify/rewrite [rule] decl)
          out  (render/render data)]
      (is (= 2 hits))
      (is (str/includes? out "if len(id) == 0 {"))
      (is (str/includes? out "if len(name) == 0 {"))
      (is (str/includes? out "// validate rejects an empty id.") "the doc comment survives")
      (is (:ok (edit/verify (str "package store\n\n" out "\n")))
          "the rewritten declaration is gofmt-clean"))))
