(ns hive-shape-go.hole-spelling-test
  "A hole always spells `__name` in the Go tier, not `?name` as in the Clojure
   DSL. When a callers writes the Clojure-style `?name`, the refusal message
   must tell them the Go spelling."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-shape-go.parse.goast :as goast]
            [hive-shape-go.parse.port :as port]
            [hive-shape-go.rewrite :as rw]))

(deftest a-question-mark-hole-is-refused-with-the-go-spelling
  (is (port/available? (goast/host)))
  (let [r (rw/pattern "errors.New(?msg)")]
    (is (= :unreadable-pattern (:reason r)))
    (is (str/includes? (:error r) "__msg"))
    (is (= "errors.New(__msg)" (:suggestion r)))))

(deftest a-question-mark-hole-named-err-carries-the-correct-hint
  (is (port/available? (goast/host)))
  (let [r (rw/pattern "errors.New(?err)")]
    (is (= :unreadable-pattern (:reason r)))
    (is (str/includes? (:error r) "__err"))
    (is (= "errors.New(__err)" (:suggestion r)))))

(deftest a-pattern-without-question-marks-is-unchanged
  (is (port/available? (goast/host)))
  (let [r (rw/pattern "func (")]
    (is (= :unreadable-pattern (:reason r)))
    (is (nil? (:suggestion r)))))
