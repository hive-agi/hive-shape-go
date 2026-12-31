(ns hive-shape-go.src-fidelity-test
  "The serializer's own fidelity, as a SUITE gate rather than a dev script.

   `:src` is the oracle's ground truth: the round-trip law compares the
   renderer against it, so a serializer that damages `:src` makes every
   downstream law vacuous. `the-serializer-reports-the-authors-bytes` in
   parse_test pins the one shape already found (comments). This gate runs the
   same check over a vendored multi-file corpus, test/golden/fidelity, chosen
   to span constructs that fixture lacks: struct tags, embedded fields, iota
   const groups with trailing comments, grouped type alias/defined pairs,
   generics with union constraints, labelled loops, goroutine closures,
   select, type switches and raw strings.

   Without a go/ast host the gate cannot run; the arm that ran is PRINTED,
   because a skip in a green log is indistinguishable from a pass."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-schemas.test :as hst]
            [hive-shape-go.parse.goast :as goast]
            [hive-shape-go.parse.port :as port]))

(def ^:private corpus-dir "test/golden/fidelity")

(def ^:private corpus-files ["types.go" "funcs.go"])

(def ^:private CorpusFile (into [:enum] corpus-files))

(def ^:private FidelityAnswer
  [:map
   [:arm [:enum :host :no-host]]
   [:decls :int]
   [:offenders [:vector :string]]])

(defn src-fidelity
  "Subject: a corpus file name -> which of its declarations' `:src` are NOT
   the file's own bytes, through the real go/ast host. A nil or blank `:src`
   counts as an offender: an empty string is a substring of every text."
  [file]
  (let [host (goast/host)]
    (if-not (port/available? host)
      {:arm :no-host :decls 0 :offenders []}
      (let [text  (slurp (io/file corpus-dir file))
            decls (:decls (port/ast-of host text))]
        {:arm       :host
         :decls     (count decls)
         :offenders (into [] (comp (map :src)
                                   (remove #(and (string? %)
                                                 (not (str/blank? %))
                                                 (str/includes? text %)))
                                   (map str))
                          decls)}))))

(defn- every-src-is-the-authors-bytes?
  [_file {:keys [arm decls offenders]}]
  (or (= :no-host arm)
      (and (pos? decls) (empty? offenders))))

(hst/deftrifecta-from-schema serializer-src-fidelity-over-the-corpus
  #'src-fidelity
  {:in CorpusFile
   :out FidelityAnswer
   :rel every-src-is-the-authors-bytes?
   :num-tests 4
   :seed 0
   :n-cases 2})

(deftest the-fidelity-arm-that-ran-is-printed
  (let [answers (mapv src-fidelity corpus-files)
        arm     (:arm (first answers))]
    (println "src-fidelity arm:" arm
             "decls:" (reduce + (map :decls answers))
             "offenders:" (reduce + (map (comp count :offenders) answers)))
    (is (every? #(= arm (:arm %)) answers))
    (when (= :host arm)
      (is (every? (comp empty? :offenders) answers)
          (pr-str (mapcat :offenders answers))))))
