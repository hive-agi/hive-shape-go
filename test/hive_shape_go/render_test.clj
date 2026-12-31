(ns hive-shape-go.render-test
  "The gofmt fixpoint law, and the fixtures the acme-go write path needs.

   The law is the whole point of the namespace under test:

     (gofmt (render form)) = (render form)

   Passing it is what licenses rendering WITHOUT shelling out to gofmt on
   every call, exactly as kernel.emit's cljfmt law licenses emitting without
   cljfmt. gofmt therefore appears here and nowhere in src/.

   If gofmt is not installed these tests FAIL. They do not skip. A skipped
   oracle that reports pass is the failure mode this suite exists to prevent."
  (:require [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-go.render :as r]
            [hive-shape-go.schema :as s]))

;; =============================================================================
;; The oracle
;; =============================================================================

(defn gofmt
  "Run gofmt over source text. Returns {:ok text} or {:error stderr}."
  [source]
  (let [{:keys [exit out err]} (shell/sh "gofmt" :in source)]
    (if (zero? exit) {:ok out} {:error err})))

(defn gofmt-available?
  []
  (try
    (zero? (:exit (shell/sh "gofmt" "--help")))
    (catch Exception _ false)))

(deftest gofmt-is-installed
  (testing "the oracle is present, so a green suite below means something"
    (is (gofmt-available?)
        "gofmt not found on PATH. Every law below is vacuous without it.")))

(defn fixpoint!
  "Assert that rendering `file` produces text gofmt leaves alone."
  [file label]
  (let [source (r/render-file file)
        formatted (gofmt source)]
    (testing label
      (is (nil? (:error formatted))
          (str "gofmt REJECTED the rendered source:\n" (:error formatted)
               "\n--- source ---\n" source))
      (when-let [out (:ok formatted)]
        (is (= source out)
            (str "render output is not a gofmt fixpoint.\n"
                 "--- rendered ---\n" source
                 "--- gofmt ---\n" out))))
    source))

;; =============================================================================
;; Fixtures. Each one is a form the acme-go refactor actually needs.
;; =============================================================================

(def validate-func
  "The extraction target: the three guards duplicated across acme-go's two
   Store implementations, lifted into one package-level function."
  {:go/kind :go/func
   :name "validate"
   :doc "validate rejects an order that no Store should accept."
   :params [{:name "o" :type "domain.Order"}]
   :results ["error"]
   :body [{:go/kind :go/if
           :cond {:go/kind :go/binary :op "=="
                  :left {:go/kind :go/ident :name "o.ID"}
                  :right {:go/kind :go/lit :value ""}}
           :then [{:go/kind :go/return
                   :values [{:go/kind :go/call :fn "errors.New"
                             :args [{:go/kind :go/lit :value "order id is required"}]}]}]}
          {:go/kind :go/if
           :cond {:go/kind :go/binary :op "=="
                  :left {:go/kind :go/ident :name "o.Customer"}
                  :right {:go/kind :go/lit :value ""}}
           :then [{:go/kind :go/return
                   :values [{:go/kind :go/call :fn "errors.New"
                             :args [{:go/kind :go/lit :value "order customer is required"}]}]}]}
          {:go/kind :go/if
           :cond {:go/kind :go/binary :op "<"
                  :left {:go/kind :go/ident :name "o.Cents"}
                  :right {:go/kind :go/lit :value 0}}
           :then [{:go/kind :go/return
                   :values [{:go/kind :go/call :fn "errors.New"
                             :args [{:go/kind :go/lit :value "order total must not be negative"}]}]}]}
          {:go/kind :go/return :values [{:go/kind :go/ident :name "nil"}]}]})

(def notifier-interface
  "The DIP target: the port acme-go's order.Service should depend on instead
   of *notify.Emailer."
  {:go/kind :go/interface
   :name "Notifier"
   :doc "Notifier delivers one message. *notify.Emailer satisfies it unchanged."
   :methods [{:name "Send"
              :params [{:names ["to" "subject" "body"] :type "string"}]
              :results ["error"]}]})

(def service-struct
  "Alignment fixture: gofmt pads field names into a column."
  {:go/kind :go/struct
   :name "Service"
   :fields [{:name "store" :type "store.Store"}
            {:name "emailer" :type "Notifier"}
            {:name "c" :type "func() time.Time"}]})

(def kind-consts
  {:go/kind :go/const-block
   :specs [{:name "KindDigital" :type "OrderKind" :value {:go/kind :go/lit :value "digital"}}
           {:name "KindPhysical" :type "OrderKind" :value {:go/kind :go/lit :value "physical"}}
           {:name "KindGiftCard" :type "OrderKind" :value {:go/kind :go/lit :value "giftcard"}}]})

;; =============================================================================
;; Schema
;; =============================================================================

(deftest fixtures-are-valid-nodes
  (testing "every fixture validates against the published vocabulary"
    (doseq [[label node] [["validate" validate-func]
                          ["Notifier" notifier-interface]
                          ["Service" service-struct]
                          ["consts" kind-consts]]]
      (is (nil? (s/explain-node node))
          (str label " failed schema: " (pr-str (s/explain-node node)))))))

;; =============================================================================
;; The law
;; =============================================================================

(deftest gofmt-fixpoint-law
  (fixpoint! {:package "store"
              :imports ["errors" "github.com/hive-agi/acme-go/internal/domain"]
              :decls [validate-func]}
             "a function with guard clauses")

  (fixpoint! {:package "order" :decls [notifier-interface]}
             "an interface declaration")

  (fixpoint! {:package "order" :decls [service-struct]}
             "a struct whose fields gofmt aligns")

  (fixpoint! {:package "domain" :decls [kind-consts]}
             "a const block gofmt aligns")

  (fixpoint! {:package "order"
              :imports ["time" "fmt"]
              :decls [service-struct notifier-interface validate-func]}
             "several declarations in one file")

  (fixpoint! {:package "x"
              :decls [{:go/kind :go/func
                       :name "route"
                       :params [{:name "k" :type "Kind"}]
                       :results ["string"]
                       :body [{:go/kind :go/if
                               :cond {:go/kind :go/binary :op "=="
                                      :left {:go/kind :go/ident :name "k"}
                                      :right {:go/kind :go/ident :name "KindDigital"}}
                               :then [{:go/kind :go/return :values [{:go/kind :go/lit :value "cdn"}]}]
                               :else [{:go/kind :go/if
                                       :cond {:go/kind :go/binary :op "=="
                                              :left {:go/kind :go/ident :name "k"}
                                              :right {:go/kind :go/ident :name "KindPhysical"}}
                                       :then [{:go/kind :go/return :values [{:go/kind :go/lit :value "warehouse"}]}]
                                       :else [{:go/kind :go/return :values [{:go/kind :go/lit :value "wallet"}]}]}]}]}]}
             "an else-if chain")

  (fixpoint! {:package "x"
              :decls [{:go/kind :go/struct
                       :name "Tagged"
                       :fields [{:name "ID" :type "string" :tag "`json:\"id\"`"}
                                {:name "Customer" :type "string" :tag "`json:\"customer\"`"}]}]}
             "struct tags, a three-column alignment run"))

(def wave-1-func
  "One declaration exercising all three vocabulary-wave-1 features at once:
   a composite literal with keyed elements, a nested composite whose type Go
   elides, a function literal with its own body, and inner var / const
   declarations."
  {:go/kind :go/func
   :name "Seed"
   :doc "Seed builds a fixture order."
   :results ["domain.Order" "error"]
   :body [{:go/kind :go/var
           :name "check"
           :type "func(domain.Order) error"
           :value {:go/kind :go/func-lit
                   :params [{:name "o" :type "domain.Order"}]
                   :results ["error"]
                   :body [{:go/kind :go/if
                           :cond {:go/kind :go/binary :op "=="
                                  :left {:go/kind :go/selector
                                         :target {:go/kind :go/ident :name "o"}
                                         :field "ID"}
                                  :right {:go/kind :go/lit :value ""}}
                           :then [{:go/kind :go/return
                                   :values [{:go/kind :go/call :fn "errors.New"
                                             :args [{:go/kind :go/lit :value "id required"}]}]}]}
                          {:go/kind :go/return
                           :values [{:go/kind :go/ident :name "nil"}]}]}}
          {:go/kind :go/const-block
           :specs [{:name "maxLines" :value {:go/kind :go/lit :value 10}}
                   {:name "minLines" :value {:go/kind :go/lit :value 1}}]}
          {:go/kind :go/assign
           :lhs [{:go/kind :go/ident :name "o"}]
           :op ":="
           :rhs [{:go/kind :go/composite
                  :type "domain.Order"
                  :elements [{:go/kind :go/key-value :key "ID"
                              :value {:go/kind :go/lit :value "abc"}}
                             {:go/kind :go/key-value :key "Lines"
                              :value {:go/kind :go/composite
                                      :type "[]domain.Line"
                                      ;; The element's type is ELIDED, which is
                                      ;; what gofmt leaves and why :type is
                                      ;; optional on the node.
                                      :elements [{:go/kind :go/composite
                                                  :elements [{:go/kind :go/key-value
                                                              :key "Qty"
                                                              :value {:go/kind :go/lit :value 2}}]}]}}]}]}
          {:go/kind :go/return
           :values [{:go/kind :go/ident :name "o"}
                    {:go/kind :go/call :fn "check"
                     :args [{:go/kind :go/ident :name "o"}]}]}]})

(deftest vocabulary-wave-1-is-schema-valid-and-a-gofmt-fixpoint
  (testing "the node validates before anything is rendered"
    (is (nil? (s/explain-node wave-1-func)))
    (is (s/node? wave-1-func)))
  (fixpoint! {:package "store"
              :imports ["errors" "github.com/hive-agi/acme-go/internal/domain"]
              :decls [wave-1-func]}
             "composite literals, a func literal and inner declarations"))

(deftest a-function-literal-body-is-indented-by-its-enclosing-depth
  (testing "the block rides on top of the statement's indentation"
    (let [text (r/render wave-1-func)
          lines (str/split-lines text)
          body-line (first (filter #(str/includes? % "errors.New") lines))]
      ;; One tab for the function body, one for the literal's body, one for
      ;; the if. A renderer that indented the block from depth 0 would emit
      ;; fewer, and gofmt would then rewrite the file, which is why the
      ;; fixpoint test above cannot be the only assertion.
      (is (str/starts-with? body-line "\t\t\t"))
      (is (not (str/starts-with? body-line "\t\t\t\t")))))
  (testing "an empty body stays on one line, as gofmt writes it"
    (is (= "func() {}"
           (r/render {:go/kind :go/func-lit})))))

(deftest an-inner-declaration-renders-exactly-as-the-top-level-one
  (testing "one definition reached from both strata, so they cannot drift"
    (doseq [node [{:go/kind :go/var :name "n" :type "int"}
                  {:go/kind :go/const-block
                   :specs [{:name "k" :value {:go/kind :go/lit :value 1}}]}
                  {:go/kind :go/type-alias :name "ID" :type "string"}]]
      (is (= (r/layout (r/render-decl node 0))
             (r/layout (r/render-stmt node 0)))
          (str (:go/kind node) " renders identically in both positions")))))

;; =============================================================================
;; Shape of the output, so a regression says WHAT changed and not merely that
;; the fixpoint broke.
;; =============================================================================

(deftest alignment-is-spaces-after-a-tab-indent
  (let [source (r/render-file {:package "order" :decls [service-struct]})
        field-lines (->> (str/split-lines source)
                         (filter #(str/starts-with? % "\t")))]
    (testing "one tab of indent, then space padding to the run's widest name"
      (is (= ["\tstore   store.Store"
              "\temailer Notifier"
              "\tc       func() time.Time"]
             field-lines)))))

(deftest imports-are-sorted-and-deduplicated
  (let [source (r/render-file {:package "x" :imports ["fmt" "errors" "fmt"] :decls []})]
    (is (str/includes? source "import (\n\t\"errors\"\n\t\"fmt\"\n)"))))

(deftest no-line-carries-trailing-whitespace
  (let [source (r/render-file {:package "order"
                               :imports ["time"]
                               :decls [service-struct notifier-interface validate-func]})]
    (is (empty? (filter #(re-find #"[ \t]+$" %) (str/split-lines source))))))

(deftest a-for-head-with-no-post-clause-writes-one-space
  ;; `for i := 0; i < n; {` is legal Go and gofmt is a fixpoint on it. Writing
  ;; the separator as "; " unconditionally emitted the space belonging to the
  ;; brace a second time, which gofmt then rewrote — invisible to the fixpoint
  ;; law only because nothing rendered this shape.
  (let [node {:go/kind :go/for
              :init {:go/kind :go/assign
                     :lhs [{:go/kind :go/ident :name "i"}]
                     :op ":="
                     :rhs [{:go/kind :go/lit :value 0}]}
              :cond {:go/kind :go/binary :op "<"
                     :left {:go/kind :go/ident :name "i"}
                     :right {:go/kind :go/ident :name "n"}}
              :body [{:go/kind :go/branch :op "break"}]}]
    (is (= "for i := 0; i < n; {\n\tbreak\n}" (r/render node)))
    (fixpoint! {:package "x"
                :decls [{:go/kind :go/func :name "F" :body [node]}]}
               "a for head with no post clause")))

(deftest a-type-declaration-renders-inside-a-body-too
  ;; Go admits `type X struct{...}` in a function body and writes it the same
  ;; way there. `:go/struct` was registered as a DECLARATION kind only, so such
  ;; a node validated and then reached `render-stmt`, which had no method and
  ;; threw — a legal program the library could not emit.
  (doseq [inner [{:go/kind :go/struct :name "pair"
                  :fields [{:name "k" :type "string"}
                           {:name "v" :type "int"}]}
                 {:go/kind :go/interface :name "closer"
                  :methods [{:name "Close" :results ["error"]}]}]]
    (let [f {:go/kind :go/func :name "F" :body [inner]}]
      (is (string? (r/render f))
          "a body holding a type declaration renders rather than throwing")
      (fixpoint! {:package "x" :decls [f]}
                 (str "a body holding " (:go/kind inner))))))

(deftest an-unknown-kind-raises-rather-than-emitting-nonsense
  (testing "a missing method is a loud error, never a silently dropped form"
    (is (thrown? clojure.lang.ExceptionInfo
                 (r/render {:go/kind :go/no-such-kind})))))

(deftest a-directive-comment-keeps-its-marker-tight
  ;; `//go:embed x` is a compiler directive and `// go:embed x` is prose. The
  ;; marker rule is go/printer's own: `line `, `extern `, `export `, or
  ;; `[a-z0-9]+:[a-z0-9]` at the start of the body.
  (testing "the canonical spelling of a directive body has no space"
    (is (= ["//go:embed guides/*" "//go:noinline" "//line x.go:10" "//export Add"
            "//nolint:errcheck" "// Go: not a directive" "// http://x is prose"
            "//  a:b with a space stays prose"]
           (r/marker-lines (str/join "\n" ["go:embed guides/*" "go:noinline" "line x.go:10" "export Add"
                                           "nolint:errcheck" "Go: not a directive"
                                           "http://x is prose" " a:b with a space stays prose"])))))
  (testing "a declaration carrying a directive is a gofmt fixpoint"
    ;; gofmt canonicalises a doc comment to prose, a blank `//`, then the
    ;; directives, so that order is the only one this law can be stated on.
    (fixpoint! {:package "x" :decls [(assoc validate-func :doc "go:noinline")]}
               "a function under //go:noinline alone")
    (fixpoint! {:package "x"
                :decls [(assoc validate-func :doc "validate rejects an order.\n\ngo:noinline")]}
               "prose, a blank line, then the directive")))
