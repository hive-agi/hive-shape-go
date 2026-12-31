(ns hive-shape-go.parse.port
  "The parse tier's ports.

   Protocols only, and no requires: this namespace must load before anything
   that touches a schema registry or shells out, so an AOT compile cannot
   order it wrong.

   `IAstSource` is role-sized. A host that cannot answer simply does not
   satisfy it, and `satisfies?` is the capability probe.")

(defprotocol IAstSource
  "Something that can turn Go SOURCE TEXT into a generic go/ast tree.

   Source text, not a path, so a host is exercised without a file and the
   caller decides where bytes come from."
  (available? [host]
    "True iff this host can answer right now. Never throws.")
  (ast-of [host source]
    "Go source -> the generic tree as data, or a map carrying `:error`.
     A failure is a value; parse errors are not exceptional here."))
