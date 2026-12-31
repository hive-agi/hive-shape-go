(ns hive-shape-go.parse.position-trifecta-test
  "Schema, property and mutation checks for declaration positions. The
   friction: Go decls carried no :line, so carto's write-form by bare name
   built a target with a nil line and died on (dec nil)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.properties :refer [defprop-metamorphic]]
            [hive-shape-go.parse :as parse]
            [hive-shape-go.parse.position :as position]))

(def ^:private receivers
  {"T" "T" "*T" "T" "*Store[K, V]" "Store" "Pair[A]" "Pair" " *X " "X"})

(def ^:private Receiver (into [:enum] (keys receivers)))

(defn- receiver-law [t out] (= (get receivers t) out))

(hst/deftrifecta-from-schema receiver-base-contract
  #'position/receiver-base
  {:in Receiver
   :out :string
   :rel receiver-law
   :contract true
   :num-tests 30
   :seed 0
   :n-cases 5})

(def ^:private source
  (str "package keg\n\n"
       "// ParseDex counts.\n"
       "func ParseDex(s string) int {\n\treturn len(s)\n}\n\n"
       "type T struct{}\n\n"
       "func (t *T) M() int {\n\treturn 1\n}\n"))

(defn- decl-lines
  "The :line metadata of every declaration parsed from `source` behind `k`
   leading blank lines."
  [{:keys [k]}]
  (->> (parse/parse (str (str/join (repeat k "\n")) source))
       :decls
       (mapv (comp :line meta))))

(defn- shifted-by-one? [before after] (= (mapv inc before) after))

(defprop-metamorphic a-leading-blank-line-shifts-every-declaration-by-one
  decl-lines
  #(update % :k inc)
  shifted-by-one?
  (gen/fmap (fn [k] {:k k}) (gen/choose 0 4))
  {:num-tests 10})

(deftest positions-name-the-declaration-lines-and-the-receiver
  (let [decls (:decls (parse/parse source))
        by-name (into {} (map (juxt :name meta)) decls)]
    (is (= 4 (:line (get by-name "ParseDex"))))
    (is (= 6 (:end-line (get by-name "ParseDex"))))
    (is (= {:line 10 :end-line 12 :container "T"} (get by-name "M")))))

(deftest positions-never-change-the-form-data
  (testing "metadata is invisible to equality, so goldens and round trips hold"
    (is (= (:decls (parse/parse source))
           (:decls (parse/parse (str "\n\n\n" source)))))))

(deftest a-fragment-is-positioned-in-the-caller's-lines
  (let [d (first (:decls (parse/parse "func F() int {\n\treturn 1\n}\n")))]
    (is (= 1 (:line (meta d))))))
