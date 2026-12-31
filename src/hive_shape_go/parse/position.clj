(ns hive-shape-go.parse.position
  "Pure: where a promoted declaration sits in its source, carried as METADATA
   on its form-data, so that equality, render and round-trip goldens never see
   it while a consumer that resolves a declaration by name can read its line.

     {:line 3 :end-line 5 :container \"T\"}

   `:container` is the receiver's base type for a method (pointer and type
   parameters stripped), and is absent for anything else."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def Position
  [:map
   [:line pos-int?]
   [:end-line {:optional true} pos-int?]
   [:container {:optional true} :string]])

(defn receiver-base
  "Pure: the base type name of a receiver type string: `*Store[K, V]` -> `Store`."
  [t]
  (let [t (str/trim t)
        t (if (str/starts-with? t "*") (subs t 1) t)
        i (str/index-of t "[")]
    (str/trim (if i (subs t 0 i) t))))

(m/=> receiver-base [:=> [:cat :string] :string])

(defn position
  "Pure: the Position of raw AST declaration `raw` promoted to `promoted`,
   with `offset` lines subtracted (the lines a synthetic package clause added),
   or nil when the AST carries no usable line."
  [raw promoted offset]
  (let [line (some-> (:line raw) (- offset))
        end  (some-> (:endLine raw) (- offset))
        recv (get-in promoted [:recv :type])]
    (when (and (integer? line) (pos? line))
      (cond-> {:line line}
        (and (integer? end) (>= end line)) (assoc :end-line end)
        (and (string? recv) (seq (receiver-base recv))) (assoc :container (receiver-base recv))))))

(m/=> position [:=> [:cat :any :any :int] [:maybe Position]])

(defn with-position
  "`promoted` carrying the Position of `raw` as metadata; unchanged when it
   cannot carry metadata or no position is known."
  [promoted raw offset]
  (let [p (position raw promoted offset)]
    (if (and p (instance? clojure.lang.IObj promoted))
      (vary-meta promoted merge p)
      promoted)))

(m/=> with-position [:=> [:cat :any :any :int] :any])
