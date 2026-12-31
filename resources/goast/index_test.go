package main

import (
	"go/types"
	"os"
	"path/filepath"
	"testing"
)

// writeTree materialises {relative path -> contents} under a fresh temp dir.
func writeTree(t *testing.T, files map[string]string) string {
	t.Helper()
	root := t.TempDir()
	for rel, body := range files {
		full := filepath.Join(root, filepath.FromSlash(rel))
		if err := os.MkdirAll(filepath.Dir(full), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(full, []byte(body), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	return root
}

// The monorepo shape: no go.mod at the scan root, one per service. Pruning
// nested modules made every one of these invisible: on bookstore it left the
// indexer with a single stray directory out of ~2100 Go files. Each package
// must be found, and addressed by the module that GOVERNS it rather than by
// its path from the scan root.
func TestDiscoverIndexesEveryNestedModule(t *testing.T) {
	root := writeTree(t, map[string]string{
		"svc-a/go.mod":                "module example.com/svc-a\n\ngo 1.21\n",
		"svc-a/internal/store/s.go":   "package store\n\nfunc Save() {}\n",
		"libs/authz/go.mod":           "module example.com/libs/authz\n\ngo 1.21\n",
		"libs/authz/authz.go":         "package authz\n\nfunc Allow() bool { return true }\n",
		"not-a-module/loose/loose.go": "package loose\n\nfunc Loose() {}\n",
	})

	ix, err := checkedIndexer(root)
	if err != nil {
		t.Fatalf("checkedIndexer: %v", err)
	}

	want := map[string]string{
		"svc-a/internal/store": "example.com/svc-a/internal/store",
		"libs/authz":           "example.com/libs/authz",
		// Governed by no go.mod at all: the only address available is the
		// directory, and it must still be indexed rather than dropped.
		"not-a-module/loose": "not-a-module/loose",
	}
	got := map[string]string{}
	for _, ps := range ix.pkgs {
		got[ps.rel] = ps.importPath
	}
	for rel, imp := range want {
		if got[rel] != imp {
			t.Errorf("package %q: importPath = %q, want %q", rel, got[rel], imp)
		}
		if ix.byPath[imp] == nil {
			t.Errorf("byPath has no entry for %q, so cross-package imports cannot resolve", imp)
		}
	}
	if len(ix.pkgs) != len(want) {
		t.Errorf("found %d packages, want %d: %v", len(ix.pkgs), len(want), got)
	}
}

// A single-module repo must keep addressing its packages exactly as before.
func TestImportPathUnchangedForASingleModule(t *testing.T) {
	root := writeTree(t, map[string]string{
		"go.mod":              "module example.com/solo\n\ngo 1.21\n",
		"internal/api/api.go": "package api\n\nfunc Serve() {}\n",
		"root.go":             "package solo\n\nfunc Root() {}\n",
	})

	ix, err := checkedIndexer(root)
	if err != nil {
		t.Fatalf("checkedIndexer: %v", err)
	}
	want := map[string]string{
		".":            "example.com/solo",
		"internal/api": "example.com/solo/internal/api",
	}
	for _, ps := range ix.pkgs {
		if w, ok := want[ps.rel]; ok && ps.importPath != w {
			t.Errorf("package %q: importPath = %q, want %q", ps.rel, ps.importPath, w)
		}
	}
}

// A typed nil stored in a types.Object is the shape that reached objID from
// nodesOf and segfaulted in (*types.Func).Pkg. objID must answer false for
// it, not dereference it.
func TestObjIDRefusesTypedNil(t *testing.T) {
	ix := &indexer{moduleOf: map[*types.Package]string{}}
	cases := []types.Object{
		nil,
		(*types.Func)(nil),
		(*types.Var)(nil),
		(*types.TypeName)(nil),
		(*types.Const)(nil),
	}
	for i, o := range cases {
		if id, ok := ix.objID(o); ok || id != "" {
			t.Fatalf("case %d: objID(%T) = (%q, %v), want (\"\", false)", i, o, id, ok)
		}
	}
}

// A universe-scope object (Pkg() == nil) is outside every module and must be
// refused the same way, without a panic.
func TestObjIDRefusesUniverseObject(t *testing.T) {
	ix := &indexer{moduleOf: map[*types.Package]string{}}
	if id, ok := ix.objID(types.Universe.Lookup("error")); ok || id != "" {
		t.Fatalf("objID(universe error) = (%q, %v), want (\"\", false)", id, ok)
	}
}
