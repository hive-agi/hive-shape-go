(ns hive-shape-go.parse
  "The parse tier's boundary: Go source text -> form-data.

   This is the symbol the descriptor's `:parse` names, and the direction that
   was missing. `render` turns form-data into Go; this turns Go back into
   form-data, so a consumer can READ a declaration, restructure it and write it
   back, which is what the Clojure tier has always been able to do.

   The answer is a File-shaped map, the same shape `render/render-file`
   consumes:

     {:package \"order\" :imports [\"time\"] :decls [node ...]}

   or a map carrying `:error` and `:reason`. A failure is a value.

   A DECLARATION is a legal input too. Go's parser demands a package clause, so
   a fragment is wrapped in one and the answer carries `:fragment? true` to say
   the package name is synthetic. That is the shape `carto read-form` needs: it
   holds one declaration's text and wants one node back."
  (:require [clojure.string :as str]
            [hive-shape-go.parse.goast :as goast]
            [hive-shape-go.parse.port :as port]
            [hive-shape-go.parse.promote :as promote]
            [hive-shape-go.parse.position :as position]))

(def ^:private wrapper-package "hiveshapegofragment")

(def ^:private package-clause #"(?m)^package[ \t]+\S")

(defn- unquote-path
  [s]
  (if (and (string? s) (< 1 (count s)) (str/starts-with? s "\""))
    (subs s 1 (dec (count s)))
    s))

(defn- import-decl?
  [d]
  (and (= "GenDecl" (:k d)) (= "import" (:Tok d))))

(defn- spec-start-line
  "The first line the spec OWNS, its doc comment included.

   Reading `:line` alone would count a doc comment as a blank-line gap and
   split one group in two."
  [{:keys [Doc line]}]
  (or (:line (first (:List Doc))) line))

(defn- import-spec
  "One ImportSpec node -> an Import entry, bare path when there is nothing else
   to carry."
  [group {:keys [Path Name Doc Comment]}]
  (let [doc (promote/doc Doc)
        comment (promote/doc Comment)
        alias (:Name Name)
        path (unquote-path (:Value Path))]
    (if (and (nil? alias) (nil? doc) (nil? comment) (zero? group))
      path
      (cond-> {:path path}
        alias (assoc :alias alias)
        doc (assoc :doc doc)
        comment (assoc :comment comment)
        (pos? group) (assoc :group group)))))

(defn- import-entries
  "Every import spec across the file's import declarations, in source order,
   with a group index that increments across each blank line."
  [specs]
  (loop [[s & more] specs prev nil group 0 acc []]
    (if (nil? s)
      acc
      (let [group (if (and prev (> (- (spec-start-line s) (:endLine prev)) 1))
                    (inc group)
                    group)]
        (recur more s group (conj acc (import-spec group s)))))))

(defn- promote-file
  [tree fragment?]
  (let [decls (:decls tree)
        doc (promote/doc (:doc tree))
        idecls (filterv import-decl? decls)
        imports (import-entries (mapcat :Specs idecls))
        offset (if fragment? 2 0)]
    (cond-> {:package (:package tree)
             :imports imports
             :decls (into [] (comp (remove import-decl?)
                                   (map #(position/with-position (promote/decl %) % offset)))
                          decls)}
      doc (assoc :doc doc)
      ;; Only a LONE import is ambiguous: Go requires the parens above one,
      ;; and gofmt normalises neither spelling.
      (and (= 1 (count imports)) (not (true? (:paren (first idecls)))))
      (assoc :import-paren? false)

      fragment? (assoc :fragment? true))))

(defn- wrap-fragment
  [source]
  (str "package " wrapper-package "\n\n" source "\n"))

(defn parse
  "Go source -> a File-shaped map of form-data, or `{:error :reason}`.

   Options: `:host`, any `IAstSource`. Injected rather than looked up, so a
   test drives the promotion from a recorded tree and never shells out."
  ([source] (parse source {}))
  ([source {:keys [host] :or {host (goast/host)}}]
   (let [wrapped? (nil? (re-find package-clause source))
         first-try (port/ast-of host (if wrapped? (wrap-fragment source) source))]
     (cond
       (not (:error first-try))
       (promote-file first-try wrapped?)

       ;; The package-clause probe is a regex over text, so it can be wrong
       ;; about a file whose clause it failed to recognise. One retry the other
       ;; way costs a subprocess and removes the whole class of false negative.
       (not wrapped?)
       (let [retry (port/ast-of host (wrap-fragment source))]
         (if (:error retry)
           (update first-try :reason #(or % :parse-error))
           (promote-file retry true)))

       :else
       (update first-try :reason #(or % :parse-error))))))

(defn coverage
  "How much of a parsed file is MODELLED rather than spliced, over top-level
   declarations. The measure a vocabulary wave moves."
  [{:keys [decls]}]
  (let [total (count decls)
        structured (count (filter promote/structured? decls))]
    {:total total
     :structured structured
     :ratio (if (zero? total) 0.0 (double (/ structured total)))}))
