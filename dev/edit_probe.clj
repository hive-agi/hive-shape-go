(ns edit-probe
  "Does every tier entry answer on REAL modules, including one that is not
   gofmt-clean? Run from the hive-shape-go checkout, or load it in a REPL:

     clojure -M:test:no-runner dev/edit_probe.clj

   A dev script, not a test: it reads sibling repos, so it would go red for
   reasons that have nothing to do with this library."
  (:require [malli.core]
            ;; malli.core FIRST and alone. Kanban SHAPE-AOT-MALLI-ORDER.
            [clojure.string :as str]
            [hive-addon.protocol :as proto]
            [hive-shape-go.edit :as edit]
            [hive-shape-go.go-init :as gi]
            [hive-shape-go.imports :as imports]
            [hive-shape-go.parse :as parse]
            [hive-shape-go.refs :as refs]
            [hive-shape-go.render :as render]
            [hive-shape-go.rewrite :as rewrite]
            [hive-shape.lang.registry :as reg]))

(def acme "/home/charlie/PP/hive/acme-go")
(def cli "/home/charlie/PP/hive/hive-mcp-cli")
(def till "/home/charlie/PP/bookstore/till-payment")

(defn brief [m] (if (map? m) (select-keys m [:ok :error :reason :gate :start-line :end-line :detail]) m))

(defn probe-unclean-file []
  (println "\n## A. non-gofmt-clean file: extent / replace / verify")
  (let [src (slurp (str cli "/internal/detect/detect.go"))
        lines (str/split-lines src)
        fn-lines (keep-indexed (fn [i l] (when (str/starts-with? l "func ") (inc i))) lines)]
    (println "  gofmt-clean?" (boolean (:ok (edit/verify src))) "| func decls at" (vec (take 6 fn-lines)))
    (doseq [ln (take 3 fn-lines)]
      (let [ext (edit/decl-extent src ln)
            own (when-not (:error ext) (str/join "\n" (subvec lines (dec (:start-line ext)) (:end-line ext))))
            rep (when own (edit/replace-decl src ln own))]
        (println "  line" ln "extent" (brief ext) "| replace-self identical?" (when rep (= src (:source rep)))
                 "| verify(after)" (brief (when rep (edit/verify (:source rep)))))))))

(defn probe-check []
  (println "\n## B. check-module")
  (println "  acme-go     " (brief (edit/check-module acme [] {:skip-tests? true})))
  (println "  hive-mcp-cli" (brief (edit/check-module cli [] {:skip-tests? true})))
  (println "  bogus root  " (brief (edit/check-module "/nonexistent" [] {}))))

(defn probe-refs []
  (println "\n## C. refs on real ids")
  (doseq [[root id] [[acme "internal.store/Store.Save"]
                     [cli "internal.setup/Step"]
                     [till "internal.application/LedgerPublisher.Publish"]
                     [acme "nope/Nope"]]]
    (let [t0 (System/nanoTime) a (refs/refs root id {}) ms (/ (- (System/nanoTime) t0) 1e6)]
      (println " " id (format "%.0fms" ms)
               (if (:error a) (brief a) {:sites (count (:sites a)) :keys (keys a) :first (first (:sites a))})))))

(defn probe-pattern []
  (println "\n## D. pattern")
  (doseq [s ["__x.Save(__ctx, __v)" "if err != nil { return __e }" "func __f(__a int) error { return nil }" "   " "this is not go ((("]]
    (let [a (rewrite/pattern s)]
      (println "  " (pr-str s) "->" (if (:error a) (brief a) {:role (:role a) :holes (:holes a) :keys (keys a)})))))

(defn probe-imports []
  (println "\n## E. imports")
  (let [src (slurp (str acme "/internal/store/store.go"))]
    (println "  imported" (imports/imported src))
    (let [a (imports/edit-imports src {:add ["os"] :remove ["sync"]})]
      (println "  add os / remove sync ->" (brief a))
      (when (:ok a) (println (str/join "\n" (take 14 (str/split-lines (:ok a)))))))))

(defn probe-parse-render []
  (println "\n## F. parse -> render on a fragment, and the //go: directive")
  (let [a (parse/parse "func Add(a, b int) int { return a + b }")]
    (println "  fragment decls" (count (:decls a)) "kind" (:go/kind (first (:decls a)))
             "render:" (pr-str (render/render (first (:decls a))))))
  (let [a (parse/parse "package x\n\nimport \"embed\"\n\n//go:embed guides/*\nvar guideFS embed.FS\n")]
    (println "  directive decl kind" (:go/kind (first (:decls a))) "render:" (pr-str (render/render (first (:decls a)))))
    (println "  coverage" (parse/coverage a))))

(defn probe-registry []
  (println "\n## G. registry round trip via the IAddon")
  (let [addon (gi/addon-ctor {})]
    (println "  ctor ok, type" (type addon))
    (try (proto/initialize! addon {}) (catch Throwable t (println "  init threw" (.getMessage t))))
    (println "  tier :go present?" (some? (reg/tier :go)) "| tier-for-path main.go ->" (:language (reg/tier-for-path "cmd/main.go")))
    (try (proto/shutdown! addon) (catch Throwable t (println "  shutdown threw" (.getMessage t))))
    (println "  after shutdown tier :go present?" (some? (reg/tier :go)))))

(defn -main [& _]
  (probe-unclean-file) (probe-check) (probe-refs) (probe-pattern) (probe-imports) (probe-parse-render) (probe-registry))

(when (= *file* (System/getProperty "babashka.file")) (-main))
