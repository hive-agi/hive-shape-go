(ns hive-shape-go.parse.goast
  "The go/ast host: an IAstSource backed by the `goast` helper program.

   go/ast is the only parser that agrees with the Go compiler about what Go
   means, so the tier borrows it rather than reimplementing it. The helper
   ships as RESOURCES, vendor tree included, and is compiled on first use into
   the user cache keyed by its own source AND the Go toolchain that built it.
   A checkout with no Go toolchain simply has no parse tier, which
   `available?` reports rather than throws; a checkout with no network still
   builds, because nothing is fetched.

   The binary is a one-shot command, ~4ms per call. That is also the measured
   cost of a Go wasip1 COMMAND module, and the reason a wasm host would have to
   be a reactor to be worth building; see kanban SHAPE-GO-PARSE-TIER."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape-go.parse.port :as port]
            [hive-shape.lang.toolchain :as toolchain]))

(def source-files
  "Every file the helper module needs, relative to the `goast` resource root.

   Listed rather than discovered because a resource DIRECTORY cannot be walked
   from inside a jar. `goast-resources-test` compares this list against the
   checkout, so it cannot silently rot."
  ["go.mod"
   "go.sum"
   "index.go"
   "main.go"
   "refs.go"
   "vendor/modules.txt"
   "vendor/olympos.io/encoding/edn/.travis.yml"
   "vendor/olympos.io/encoding/edn/LICENSE"
   "vendor/olympos.io/encoding/edn/README.md"
   "vendor/olympos.io/encoding/edn/compact.go"
   "vendor/olympos.io/encoding/edn/decode.go"
   "vendor/olympos.io/encoding/edn/edn_tags.go"
   "vendor/olympos.io/encoding/edn/encode.go"
   "vendor/olympos.io/encoding/edn/extras.go"
   "vendor/olympos.io/encoding/edn/fold.go"
   "vendor/olympos.io/encoding/edn/lexer.go"
   "vendor/olympos.io/encoding/edn/pprint.go"
   "vendor/olympos.io/encoding/edn/tags.go"
   "vendor/olympos.io/encoding/edn/types.go"])

(defn- resource-text
  [path]
  (some-> (io/resource (str "goast/" path)) slurp))

(defn- helper-key
  "The cache key: the helper's own source AND the compiler that builds it.

   A Go binary bakes in its builder's GOROOT. A helper compiled by a toolchain
   that has since been removed still runs, and then `go list` inside it cannot
   find the standard library; a source-only key calls that binary fresh."
  [texts]
  (toolchain/helper-key texts (toolchain/version-of "go" "version") {:length 6}))

(defn- cache-dir
  []
  (io/file (or (System/getenv "XDG_CACHE_HOME")
               (str (io/file (System/getProperty "user.home") ".cache")))
           "hive-shape-go"))

(defn- on-path?
  [cmd]
  (try (zero? (:exit (sh/sh cmd "version"))) (catch Throwable _ false)))

(defn- build!
  "Compile the helper into `dest`. True on success. Never throws.

   `-mod=vendor` explicitly: the vendor tree is the whole point, and a stray
   GOFLAGS in the environment must not turn this back into a network build."
  [texts dest]
  (try
    (let [tmp (.toFile (java.nio.file.Files/createTempDirectory
                        "hive-shape-go-goast"
                        (make-array java.nio.file.attribute.FileAttribute 0)))]
      (doseq [[path text] (map vector source-files texts)]
        (let [f (io/file tmp path)]
          (io/make-parents f)
          (spit f text)))
      (io/make-parents dest)
      (let [{:keys [exit]} (sh/sh "go" "build" "-mod=vendor" "-o" (str dest) "."
                                  :dir (str tmp)
                                  :env (assoc (into {} (System/getenv))
                                              "GOFLAGS" "-mod=vendor"
                                              "GOPROXY" "off"))]
        (and (zero? exit) (.exists dest))))
    (catch Throwable _ false)))

(defn resolve-binary
  "An executable goast, or nil. Explicit override first, then the cache, then
   one build."
  []
  (or (some-> (System/getenv "HIVE_SHAPE_GO_AST_BIN") not-empty)
      (let [texts (mapv resource-text source-files)]
        (when (every? some? texts)
          (let [dest (io/file (cache-dir) (str "goast-" (helper-key texts)))]
            (cond
              (.canExecute dest) (str dest)
              (not (on-path? "go")) nil
              (build! texts dest) (str dest)
              :else nil))))))

(def ^:private cached
  "Memoized because resolution may COMPILE. A nil result is cached too: a
   machine with no Go toolchain must not re-probe on every read."
  (delay (resolve-binary)))

(defn binary
  "The resolved goast executable, or nil. The same memoized resolution the
   host uses, published for the index mode, which invokes the helper with a
   different argument shape and cannot go through `IAstSource`."
  []
  @cached)

(defn- run
  [binary source]
  (let [{:keys [out err exit]} (sh/sh binary "-" :in source
                                      :in-enc "UTF-8" :out-enc "UTF-8")]
    (if (str/blank? out)
      {:error (or (not-empty err) (str "goast exited with " exit))
       :reason :host-failed}
      (try
        (edn/read-string out)
        (catch Throwable t
          {:error (.getMessage t) :reason :unreadable-tree})))))

(defrecord GoastHost [binary-fn]
  port/IAstSource
  (available? [_] (some? (binary-fn)))
  (ast-of [_ source]
    (if-let [binary (binary-fn)]
      (run binary source)
      {:error "no goast binary: set HIVE_SHAPE_GO_AST_BIN, or put go on PATH"
       :reason :no-host})))

(defn host
  "The default host. Resolution is deferred to call time, so a toolchain that
   appears after this namespace loaded is still found on the first parse."
  []
  (->GoastHost (fn [] @cached)))
