(ns wasm-bench
  "Host the go/ast helper as a wasip1 wasm module inside the JVM, and price it
   against the native binary.

   Run from the hive-shape-go checkout, after building the module:

     cd dev/goast && GOOS=wasip1 GOARCH=wasm go build -o /tmp/census.wasm .
     clojure -M:wasm dev/wasm_bench.clj

   This answers kanban SHAPE-GO-WASM-PARSE. The question is NOT which parser
   is better. It is how the parse tier reaches a machine that is not this one.
   A wasm module is one artifact for every platform and `resources` is already
   on hive-shape-go's :paths, so it ships inside the jar. The alternatives
   were a PATH prerequisite, per-platform binaries, or a build alias.

   Chicory is a pure-JVM wasm host, so nothing native is introduced and
   hive-carto's AOT sealed jar survives.

   The measurement that matters is PER-CALL cost. A Go wasip1 build is a
   COMMAND module: `_start` runs main and exits, so every parse needs a fresh
   instance. Module parsing is paid once and is reported separately."
  (:import [com.dylibso.chicory.wasm Parser]
           [com.dylibso.chicory.runtime Instance ImportValues]
           [com.dylibso.chicory.compiler MachineFactoryCompiler]
           [com.dylibso.chicory.wasi WasiPreview1 WasiOptions]
           [java.io ByteArrayInputStream ByteArrayOutputStream File]))

(def wasm-path "/tmp/census.wasm")

(def corpus-root "/home/charlie/PP/hive/acme-go")

(def corpus
  ["cmd/acmed/main.go"
   "internal/domain/order.go"
   "internal/notify/notify.go"
   "internal/order/service.go"
   "internal/order/service_test.go"
   "internal/store/postgres.go"
   "internal/store/store.go"
   "pkg/api/handler.go"])

(defn run-once
  "One parse: fresh instance, source on stdin, JSON back on stdout.

   `machine-factory` nil selects Chicory's interpreter; passing the compiler's
   factory selects the JVM-bytecode backend. Both are measured, because a
   verdict taken on the interpreter alone would price the slower of two
   supported execution modes and call it the technology."
  [module source machine-factory]
  (let [out (ByteArrayOutputStream.)
        err (ByteArrayOutputStream.)
        opts (-> (WasiOptions/builder)
                 (.withStdin (ByteArrayInputStream. (.getBytes source "UTF-8")))
                 (.withStdout out)
                 (.withStderr err)
                 (.withArguments ["census" "-stdin"])
                 ;; Go's runtime ends main with proc_exit(0). Without this the
                 ;; normal path throws and every successful parse looks failed.
                 (.withThrowOnExit0 false)
                 (.build))]
    (with-open [wasi (-> (WasiPreview1/builder) (.withOptions opts) (.build))]
      (let [imports (-> (ImportValues/builder)
                        (.addFunction (.toHostFunctions wasi))
                        (.build))
            b (cond-> (Instance/builder module)
                true (.withImportValues imports)
                machine-factory (.withMachineFactory machine-factory))]
        (.build b)
        (.toString out "UTF-8")))))

(defn- ms [^long nanos] (/ (double nanos) 1e6))

(defn -main [& _]
  (println "chicory host, wasip1 go/ast census\n")

  (let [t0 (System/nanoTime)
        module (Parser/parse (File. wasm-path))
        t1 (System/nanoTime)]
    (println (format "  module parse (once):      %8.1f ms   [%.1f MB]"
                     (ms (- t1 t0))
                     (/ (.length (File. wasm-path)) 1048576.0)))

    (let [src (slurp (str corpus-root "/internal/order/service.go"))
          t2 (System/nanoTime)
          compiled (MachineFactoryCompiler/compile module)
          t3 (System/nanoTime)]
      (println (format "  wasm->JVM compile (once): %8.1f ms" (ms (- t3 t2))))
      (println)

      (doseq [[label factory] [["interpreter" nil] ["compiled" compiled]]]
        ;; Warm the JIT before timing. A first-call number on the JVM prices
        ;; the compiler, not the workload.
        (dotimes [_ 3] (run-once module src factory))
        (let [n 20
              t0 (System/nanoTime)
              outs (doall (repeatedly n #(run-once module src factory)))
              t1 (System/nanoTime)]
          (println (format "  %-12s per call:    %8.1f ms   over %d calls, stable=%s"
                           label (/ (ms (- t1 t0)) n) n
                           (= 1 (count (distinct outs)))))
          (spit (str "/tmp/out-chicory-" label ".json") (first outs))))

      (println "\n  whole corpus (compiled), one instance per file:")
      (let [t0 (System/nanoTime)
            _ (doseq [rel corpus]
                (run-once module (slurp (str corpus-root "/" rel)) compiled))
            t1 (System/nanoTime)]
        (println (format "    %d files                %8.1f ms   (%.1f ms/file)"
                         (count corpus) (ms (- t1 t0))
                         (/ (ms (- t1 t0)) (count corpus)))))))
  (shutdown-agents))

(apply -main *command-line-args*)
