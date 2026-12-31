// `goast index <module-root>`: a Go module as a code graph, in EDN.
//
// The serializer in main.go answers for ONE file and knows no types. This
// mode answers for a whole module and does: every package is type-checked
// with go/types, so a call resolves to the object the compiler would bind it
// to, a method carries its receiver, and interface satisfaction is computed
// structurally rather than guessed from a name.
//
// The answer is rows, not a tree. A node is one addressable declaration; an
// edge is one relation between two of them. Both ends of every edge are ids
// minted by ONE function (objID), so a node and the edges that touch it can
// never disagree about its address.
//
// Address scheme, and why:
//
//	<module>/<name>            func, type, var, const     internal.store/NewMemory
//	<module>/<Recv>.<name>     method, interface method   internal.store/Memory.Save
//	<module>_test/...          an external test package   internal.order_test/TestX
//
// <module> is the package DIRECTORY, dotted. Go's identity for a method is
// (package, receiver, name), and within one build configuration the language
// itself guarantees that triple is unique, so the file basename is not part
// of the address. Files a build constraint excludes on this host are not
// indexed, which is the same rule `go build` applies.
package main

import (
	"fmt"
	"go/ast"
	"go/build"
	"go/importer"
	"go/parser"
	"go/token"
	"go/types"
	"os"
	"path/filepath"
	"reflect"
	"runtime"
	"sort"
	"strings"

	"olympos.io/encoding/edn"
)

// row is the wire shape of a node or an edge: string keys, so the Clojure
// side reads it through a column spec without a keywordizing pass.
type row = map[string]any

// skipDirs never hold module source the index should see.
var skipDirs = map[string]bool{
	"vendor":       true,
	"testdata":     true,
	"node_modules": true,
	".git":         true,
}

// pkgSrc is one package directory, parsed and later checked. Test files in
// the package's own name are checked together with it, as `go test` does;
// files declaring `<name>_test` are a second package that imports the first.
type pkgSrc struct {
	dir, rel, importPath, name string
	files, xfiles              []*ast.File
	fileRel                    map[*ast.File]string
	testFile                   map[*ast.File]bool
	imports, ximports          []string
	pkg, xpkg                  *types.Package
	ignored                    int
	errs                       []string
}

type indexer struct {
	root, modulePath string
	// modulePaths is the module path declared by every go.mod found under
	// root, keyed by the directory holding it. A monorepo has no single
	// module identity, so an import path can only be derived against the
	// module that GOVERNS a package directory, never against the scan root.
	modulePaths    map[string]string
	fset           *token.FileSet
	info           *types.Info
	pkgs           []*pkgSrc
	byPath         map[string]*pkgSrc
	moduleOf       map[*types.Package]string
	seen           map[string]bool
	nodes          []row
	edges          []row
	edgeSeen       map[string]bool
	errors         []string
	importFailures map[string]string
}

// ---------------------------------------------------------------------------
// Discovery
// ---------------------------------------------------------------------------

func readModulePath(root string) string {
	b, err := os.ReadFile(filepath.Join(root, "go.mod"))
	if err != nil {
		return ""
	}
	for _, line := range strings.Split(string(b), "\n") {
		line = strings.TrimSpace(line)
		if strings.HasPrefix(line, "module ") {
			return strings.Trim(strings.TrimSpace(strings.TrimPrefix(line, "module ")), "\"`")
		}
	}
	return ""
}

// moduleAddress is the carto namespace for a package directory: the relative
// directory with dots for separators. The module root itself, which has no
// directory to name, takes the module path's last segment.
func (ix *indexer) moduleAddress(rel string) string {
	if rel == "." || rel == "" {
		if ix.modulePath == "" {
			return "root"
		}
		return ix.modulePath[strings.LastIndex(ix.modulePath, "/")+1:]
	}
	return strings.ReplaceAll(filepath.ToSlash(rel), "/", ".")
}

// moduleRootFor is the nearest go.mod at or above dir, bounded by the scan
// root. A walk is top-down, so every ancestor has already been recorded by the
// time a directory is reached.
func (ix *indexer) moduleRootFor(dir string) (string, string) {
	for d := dir; strings.HasPrefix(d, ix.root); d = filepath.Dir(d) {
		if mp, ok := ix.modulePaths[d]; ok {
			return d, mp
		}
		if d == ix.root {
			break
		}
	}
	return ix.root, ix.modulePath
}

// importPathFor is the path OTHER packages import this directory by. It is
// derived against the governing module, not the scan root: in a monorepo the
// two differ for every package, and a path built from the scan root matches no
// import anybody writes, so byPath never resolves and every cross-package edge
// falls through to modImporter's empty placeholder.
func (ix *indexer) importPathFor(dir, rel string) string {
	mr, mp := ix.moduleRootFor(dir)
	if mp == "" {
		// No module identity anywhere above: the directory is the only
		// address available, and it is at least unique within the scan.
		if rel == "." || rel == "" {
			return ""
		}
		return filepath.ToSlash(rel)
	}
	sub, err := filepath.Rel(mr, dir)
	if err != nil {
		sub = rel
	}
	sub = filepath.ToSlash(sub)
	if sub == "." || sub == "" {
		return mp
	}
	return mp + "/" + sub
}

func (ix *indexer) discover() error {
	ctx := build.Default
	return filepath.WalkDir(ix.root, func(path string, d os.DirEntry, err error) error {
		if err != nil {
			return nil
		}
		if !d.IsDir() {
			return nil
		}
		name := d.Name()
		if path != ix.root && (skipDirs[name] || strings.HasPrefix(name, ".") || strings.HasPrefix(name, "_")) {
			return filepath.SkipDir
		}
		// A nested module is its own unit of work, so RECORD it and keep
		// walking. Pruning here is what made a monorepo invisible: a tree
		// whose every service carries its own go.mod was skipped service by
		// service, and a root without one left nothing at all to index.
		if mp := readModulePath(path); mp != "" {
			ix.modulePaths[path] = mp
		}
		bp, err := ctx.ImportDir(path, 0)
		if err != nil {
			if _, ok := err.(*build.NoGoError); ok {
				return nil
			}
			rel, _ := filepath.Rel(ix.root, path)
			ix.errors = append(ix.errors, fmt.Sprintf("%s: %v", rel, err))
			return nil
		}
		rel, _ := filepath.Rel(ix.root, path)
		ps := &pkgSrc{
			dir:        path,
			rel:        filepath.ToSlash(rel),
			importPath: ix.importPathFor(path, rel),
			name:       bp.Name,
			fileRel:    map[*ast.File]string{},
			testFile:   map[*ast.File]bool{},
			ignored:    len(bp.IgnoredGoFiles),
		}
		parse := func(names []string, test bool, into *[]*ast.File) {
			for _, fn := range names {
				full := filepath.Join(path, fn)
				f, err := parser.ParseFile(ix.fset, full, nil, parser.ParseComments)
				if err != nil {
					ps.errs = append(ps.errs, err.Error())
					if f == nil {
						continue
					}
				}
				*into = append(*into, f)
				r, _ := filepath.Rel(ix.root, full)
				ps.fileRel[f] = filepath.ToSlash(r)
				ps.testFile[f] = test
			}
		}
		parse(bp.GoFiles, false, &ps.files)
		parse(bp.CgoFiles, false, &ps.files)
		parse(bp.TestGoFiles, true, &ps.files)
		parse(bp.XTestGoFiles, true, &ps.xfiles)
		ps.imports = append(append([]string{}, bp.Imports...), bp.TestImports...)
		ps.ximports = bp.XTestImports
		if len(ps.files) == 0 && len(ps.xfiles) == 0 {
			return nil
		}
		ix.pkgs = append(ix.pkgs, ps)
		ix.byPath[ps.importPath] = ps
		return nil
	})
}

// ---------------------------------------------------------------------------
// Type checking
// ---------------------------------------------------------------------------

// modImporter answers an import from the module first, then from export
// data, then from source, and finally with an empty placeholder so that ONE
// unresolvable dependency costs the identifiers that reach it and nothing
// else. Every fallback is recorded.
type modImporter struct {
	ix    *indexer
	gc    types.Importer
	src   types.Importer
	cache map[string]*types.Package
}

func (m *modImporter) Import(path string) (*types.Package, error) {
	return m.ImportFrom(path, "", 0)
}

func (m *modImporter) ImportFrom(path, dir string, mode types.ImportMode) (*types.Package, error) {
	if path == "unsafe" {
		return types.Unsafe, nil
	}
	if ps, ok := m.ix.byPath[path]; ok && ps.pkg != nil {
		return ps.pkg, nil
	}
	if p, ok := m.cache[path]; ok {
		return p, nil
	}
	var p *types.Package
	var err error
	if from, ok := m.gc.(types.ImporterFrom); ok && dir != "" {
		p, err = from.ImportFrom(path, dir, 0)
	} else {
		p, err = m.gc.Import(path)
	}
	if err != nil || p == nil {
		var err2 error
		if from, ok := m.src.(types.ImporterFrom); ok && dir != "" {
			p, err2 = from.ImportFrom(path, dir, 0)
		} else {
			p, err2 = m.src.Import(path)
		}
		if err2 != nil || p == nil {
			m.ix.importFailures[path] = fmt.Sprintf("gc: %v; source: %v", err, err2)
			p = types.NewPackage(path, path[strings.LastIndex(path, "/")+1:])
			p.MarkComplete()
		}
	}
	m.cache[path] = p
	return p, nil
}

// checkOrder is a topological order over in-module imports, so a package is
// checked after everything it imports. Go forbids import cycles, so the
// order always exists; a cycle in a broken tree is appended at the end.
func (ix *indexer) checkOrder() []*pkgSrc {
	indeg := map[*pkgSrc]int{}
	dependents := map[*pkgSrc][]*pkgSrc{}
	for _, ps := range ix.pkgs {
		indeg[ps] += 0
		for _, imp := range ps.imports {
			if dep, ok := ix.byPath[imp]; ok && dep != ps {
				indeg[ps]++
				dependents[dep] = append(dependents[dep], ps)
			}
		}
	}
	var ready, out []*pkgSrc
	for _, ps := range ix.pkgs {
		if indeg[ps] == 0 {
			ready = append(ready, ps)
		}
	}
	sort.Slice(ready, func(i, j int) bool { return ready[i].rel < ready[j].rel })
	done := map[*pkgSrc]bool{}
	for len(ready) > 0 {
		ps := ready[0]
		ready = ready[1:]
		out = append(out, ps)
		done[ps] = true
		for _, d := range dependents[ps] {
			indeg[d]--
			if indeg[d] == 0 {
				ready = append(ready, d)
			}
		}
	}
	for _, ps := range ix.pkgs {
		if !done[ps] {
			out = append(out, ps)
		}
	}
	return out
}

func (ix *indexer) check() {
	imp := &modImporter{
		ix:    ix,
		gc:    importer.ForCompiler(ix.fset, "gc", nil),
		src:   importer.ForCompiler(ix.fset, "source", nil),
		cache: map[string]*types.Package{},
	}
	sizes := types.SizesFor("gc", runtime.GOARCH)
	checkOne := func(ps *pkgSrc, path string, files []*ast.File) *types.Package {
		conf := types.Config{
			Importer:    imp,
			FakeImportC: true,
			Sizes:       sizes,
			Error: func(err error) {
				ps.errs = append(ps.errs, err.Error())
			},
		}
		pkg, _ := conf.Check(path, ix.fset, files, ix.info)
		return pkg
	}
	for _, ps := range ix.checkOrder() {
		if len(ps.files) > 0 {
			ps.pkg = checkOne(ps, ps.importPath, ps.files)
			ix.moduleOf[ps.pkg] = ix.moduleAddress(ps.rel)
		}
	}
	for _, ps := range ix.pkgs {
		if len(ps.xfiles) > 0 {
			ps.xpkg = checkOne(ps, ps.importPath+"_test", ps.xfiles)
			ix.moduleOf[ps.xpkg] = ix.moduleAddress(ps.rel) + "_test"
		}
	}
}

// ---------------------------------------------------------------------------
// Addressing
// ---------------------------------------------------------------------------

// baseNamed is the named type behind a receiver: through a pointer, and
// through an instantiation back to the generic declaration.
func baseNamed(t types.Type) *types.Named {
	if p, ok := t.(*types.Pointer); ok {
		t = p.Elem()
	}
	if n, ok := t.(*types.Named); ok {
		return n.Origin()
	}
	return nil
}

// nilObject is true for a nil interface AND for a typed nil stored in one:
// `Defs[ident].(*types.Func)` on a missing entry yields a nil *types.Func,
// which as a types.Object compares != nil and then SIGSEGVs in Pkg().
func nilObject(o types.Object) bool {
	if o == nil {
		return true
	}
	v := reflect.ValueOf(o)
	return v.Kind() == reflect.Ptr && v.IsNil()
}

// objID is THE address of an object, or false when the object is not one
// the index names: a local, a field, a parameter, or anything outside the
// module.
func (ix *indexer) objID(o types.Object) (string, bool) {
	if nilObject(o) || o.Pkg() == nil {
		return "", false
	}
	mod, ok := ix.moduleOf[o.Pkg()]
	if !ok {
		return "", false
	}
	switch f := o.(type) {
	case *types.Func:
		if r := f.Type().(*types.Signature).Recv(); r != nil {
			n := baseNamed(r.Type())
			if n == nil {
				return "", false
			}
			return mod + "/" + n.Obj().Name() + "." + f.Name(), true
		}
		return mod + "/" + f.Name(), true
	case *types.Var:
		if f.IsField() || f.Parent() != o.Pkg().Scope() {
			return "", false
		}
	case *types.Const, *types.TypeName:
		if o.Parent() != o.Pkg().Scope() {
			return "", false
		}
	default:
		return "", false
	}
	return mod + "/" + o.Name(), true
}

func qualifierFor(pkg *types.Package) types.Qualifier {
	return func(p *types.Package) string {
		if p == pkg {
			return ""
		}
		return p.Name()
	}
}

// ---------------------------------------------------------------------------
// Nodes
// ---------------------------------------------------------------------------

func (ix *indexer) position(pos token.Pos) (string, int) {
	p := ix.fset.Position(pos)
	rel, err := filepath.Rel(ix.root, p.Filename)
	if err != nil {
		rel = p.Filename
	}
	return filepath.ToSlash(rel), p.Line
}

func docText(g *ast.CommentGroup) string {
	if g == nil {
		return ""
	}
	return strings.TrimSpace(g.Text())
}

// addNode records one declaration. `_` is not a name, and a second `init`
// in one package is a second function with the same name, so a repeated id
// is suffixed with its line rather than silently dropped or merged.
func (ix *indexer) addNode(id, label, name, module string, node ast.Node, nameEnd ast.Node, exported, test bool, doc, sig, ret, parent, recv string) string {
	if name == "_" {
		return ""
	}
	if ix.seen[id] {
		_, line := ix.position(node.Pos())
		id = fmt.Sprintf("%s@%d", id, line)
		name = fmt.Sprintf("%s@%d", name, line)
	}
	ix.seen[id] = true
	file, line := ix.position(node.Pos())
	_, end := ix.position(nameEnd.End())
	r := row{
		"id":       id,
		"label":    label,
		"name":     name,
		"module":   module,
		"file":     file,
		"line":     line,
		"end_line": end,
		"exported": exported,
		"test":     test,
	}
	if doc != "" {
		r["doc"] = doc
	}
	if sig != "" {
		r["signature"] = sig
	}
	if ret != "" {
		r["return_type"] = ret
	}
	if parent != "" {
		r["parent"] = parent
	}
	if recv != "" {
		r["receiver"] = recv
	}
	ix.nodes = append(ix.nodes, r)
	return id
}

func typeLabel(t types.Type) string {
	switch t.Underlying().(type) {
	case *types.Struct:
		return "Struct"
	case *types.Interface:
		return "Interface"
	}
	return "Type"
}

func resultsString(sig *types.Signature, q types.Qualifier) string {
	if sig == nil || sig.Results() == nil || sig.Results().Len() == 0 {
		return ""
	}
	s := types.TypeString(sig.Results(), q)
	if sig.Results().Len() == 1 && sig.Results().At(0).Name() == "" {
		return strings.TrimSuffix(strings.TrimPrefix(s, "("), ")")
	}
	return s
}

func (ix *indexer) nodesOf(ps *pkgSrc, pkg *types.Package, files []*ast.File, module string) {
	if pkg == nil {
		return
	}
	q := qualifierFor(pkg)
	for _, f := range files {
		test := ps.testFile[f]
		for _, decl := range f.Decls {
			switch d := decl.(type) {
			case *ast.FuncDecl:
				obj, isFunc := ix.info.Defs[d.Name].(*types.Func)
				if !isFunc || obj == nil {
					continue
				}
				id, ok := ix.objID(obj)
				if !ok {
					continue
				}
				sig, _ := obj.Type().(*types.Signature)
				var label, parent, recv string
				name := d.Name.Name
				if sig != nil && sig.Recv() != nil {
					label = "Method"
					if n := baseNamed(sig.Recv().Type()); n != nil {
						parent = n.Obj().Name()
						name = parent + "." + d.Name.Name
					}
					recv = types.TypeString(sig.Recv().Type(), q)
				} else {
					label = "Function"
				}
				ix.addNode(id, label, name, module, d, d, d.Name.IsExported(), test,
					docText(d.Doc), types.ObjectString(obj, q), resultsString(sig, q), parent, recv)

			case *ast.GenDecl:
				if d.Tok == token.IMPORT {
					continue
				}
				single := len(d.Specs) == 1 && !d.Lparen.IsValid()
				for _, spec := range d.Specs {
					switch s := spec.(type) {
					case *ast.TypeSpec:
						obj, _ := ix.info.Defs[s.Name].(*types.TypeName)
						id, ok := ix.objID(obj)
						if !ok {
							continue
						}
						doc := docText(s.Doc)
						if doc == "" && single {
							doc = docText(d.Doc)
						}
						var extent ast.Node = s
						if single {
							extent = d
						}
						label := typeLabel(obj.Type())
						sig := ""
						if label == "Type" {
							sig = types.TypeString(obj.Type().Underlying(), q)
						}
						ix.addNode(id, label, s.Name.Name, module, extent, extent, s.Name.IsExported(), test,
							doc, sig, "", "", "")
						// An interface's methods are declarations in their own
						// right: an interface-typed call binds to them, and an
						// implementation is measured against them.
						if it, ok := s.Type.(*ast.InterfaceType); ok && it.Methods != nil {
							for _, m := range it.Methods.List {
								if len(m.Names) == 0 {
									continue
								}
								mobj, _ := ix.info.Defs[m.Names[0]].(*types.Func)
								mid, ok := ix.objID(mobj)
								if !ok {
									continue
								}
								msig, _ := mobj.Type().(*types.Signature)
								ix.addNode(mid, "Method", s.Name.Name+"."+m.Names[0].Name, module, m, m,
									m.Names[0].IsExported(), test, docText(m.Doc),
									types.ObjectString(mobj, q), resultsString(msig, q), s.Name.Name, s.Name.Name)
								ix.addEdge(id, mid, "defines-method", m.Pos())
							}
						}
					case *ast.ValueSpec:
						for _, n := range s.Names {
							obj := ix.info.Defs[n]
							id, ok := ix.objID(obj)
							if !ok {
								continue
							}
							label := "Variable"
							if _, isConst := obj.(*types.Const); isConst {
								label = "Constant"
							}
							doc := docText(s.Doc)
							if doc == "" && single {
								doc = docText(d.Doc)
							}
							var extent ast.Node = s
							if single {
								extent = d
							}
							ix.addNode(id, label, n.Name, module, extent, extent, n.IsExported(), test,
								doc, types.TypeString(obj.Type(), q), "", "", "")
						}
					}
				}
			}
		}
	}
}

// ---------------------------------------------------------------------------
// Edges
// ---------------------------------------------------------------------------

func (ix *indexer) addEdge(from, to, rel string, pos token.Pos) {
	if from == "" || to == "" || from == to {
		return
	}
	key := from + "\x00" + to + "\x00" + rel
	if ix.edgeSeen[key] {
		return
	}
	ix.edgeSeen[key] = true
	r := row{"from": from, "to": to, "rel": rel}
	if pos.IsValid() {
		_, line := ix.position(pos)
		r["line"] = line
	}
	ix.edges = append(ix.edges, r)
}

// callee is the object a call expression binds to, through parentheses and
// a generic instantiation. A method call through an interface binds to the
// INTERFACE's method: that is what the compiler resolves, and the implements
// edges carry the fan-out from there.
func (ix *indexer) callee(e ast.Expr) types.Object {
	switch x := e.(type) {
	case *ast.ParenExpr:
		return ix.callee(x.X)
	case *ast.IndexExpr:
		return ix.callee(x.X)
	case *ast.IndexListExpr:
		return ix.callee(x.X)
	case *ast.Ident:
		return ix.info.Uses[x]
	case *ast.SelectorExpr:
		if sel, ok := ix.info.Selections[x]; ok {
			return sel.Obj()
		}
		return ix.info.Uses[x.Sel]
	}
	return nil
}

// edgesOf walks every top-level body in the package. Each identifier that
// binds to an in-module declaration yields a `usage` edge from the
// enclosing declaration; each call whose callee is a function yields a
// `calls` edge, and the `usage` the same identifier would also have minted
// is dropped in favour of it.
func (ix *indexer) edgesOf(ps *pkgSrc, files []*ast.File) {
	for _, f := range files {
		for _, decl := range f.Decls {
			var from string
			var body ast.Node
			switch d := decl.(type) {
			case *ast.FuncDecl:
				obj, isFunc := ix.info.Defs[d.Name].(*types.Func)
				if !isFunc || obj == nil {
					continue
				}
				id, ok := ix.objID(obj)
				if !ok {
					continue
				}
				from, body = id, d
			case *ast.GenDecl:
				if d.Tok == token.IMPORT {
					continue
				}
				// A declaration group has one body per spec, and each spec
				// is its own source node.
				for _, spec := range d.Specs {
					switch s := spec.(type) {
					case *ast.TypeSpec:
						if id, ok := ix.objID(ix.info.Defs[s.Name]); ok {
							ix.walkEdges(id, s.Type)
							if it, ok := s.Type.(*ast.InterfaceType); ok && it.Methods != nil {
								for _, m := range it.Methods.List {
									if len(m.Names) > 0 {
										if mid, ok := ix.objID(ix.info.Defs[m.Names[0]]); ok {
											ix.walkEdges(mid, m.Type)
										}
									}
								}
							}
						}
					case *ast.ValueSpec:
						for i, n := range s.Names {
							if id, ok := ix.objID(ix.info.Defs[n]); ok {
								if s.Type != nil {
									ix.walkEdges(id, s.Type)
								}
								if i < len(s.Values) {
									ix.walkEdges(id, s.Values[i])
								} else if len(s.Values) == 1 {
									ix.walkEdges(id, s.Values[0])
								}
							}
						}
					}
				}
				continue
			}
			ix.walkEdges(from, body)
		}
	}
}

func (ix *indexer) walkEdges(from string, n ast.Node) {
	if n == nil {
		return
	}
	calls := map[string]bool{}
	var usages []struct {
		to  string
		pos token.Pos
	}
	ast.Inspect(n, func(x ast.Node) bool {
		switch e := x.(type) {
		case *ast.CallExpr:
			if obj := ix.callee(e.Fun); obj != nil {
				if fn, ok := obj.(*types.Func); ok {
					if to, ok := ix.objID(fn); ok {
						ix.addEdge(from, to, "calls", e.Pos())
						calls[to] = true
					}
				}
			}
		case *ast.Ident:
			if obj := ix.info.Uses[e]; obj != nil {
				if to, ok := ix.objID(obj); ok {
					usages = append(usages, struct {
						to  string
						pos token.Pos
					}{to, e.Pos()})
				}
			}
		case *ast.SelectorExpr:
			// A method selected through a value (`s.store.Save`) binds via
			// Selections, which Uses does not carry for the receiver-typed
			// case; record it so a method VALUE that is never called still
			// counts as a usage.
			if sel, ok := ix.info.Selections[e]; ok {
				if to, ok := ix.objID(sel.Obj()); ok {
					usages = append(usages, struct {
						to  string
						pos token.Pos
					}{to, e.Sel.Pos()})
				}
			}
		}
		return true
	})
	for _, u := range usages {
		if !calls[u.to] {
			ix.addEdge(from, u.to, "usage", u.pos)
		}
	}
}

// implementsEdges computes structural satisfaction over the module: every
// named type against every non-empty interface, by go/types' own rule, and
// then method by method so a concrete method points at the interface method
// it satisfies. Interfaces are compared with each other too, which is how an
// embedding or a subtype relation between two interfaces surfaces.
func (ix *indexer) implementsEdges() {
	var named []*types.Named
	var ifaces []*types.Named
	for _, ps := range ix.pkgs {
		for _, pkg := range []*types.Package{ps.pkg, ps.xpkg} {
			if pkg == nil {
				continue
			}
			scope := pkg.Scope()
			for _, name := range scope.Names() {
				tn, ok := scope.Lookup(name).(*types.TypeName)
				if !ok || tn.IsAlias() {
					continue
				}
				n, ok := tn.Type().(*types.Named)
				if !ok {
					continue
				}
				if it, ok := n.Underlying().(*types.Interface); ok {
					if it.NumMethods() > 0 {
						ifaces = append(ifaces, n)
					}
					continue
				}
				named = append(named, n)
			}
		}
	}
	for _, iface := range ifaces {
		iid, ok := ix.objID(iface.Obj())
		if !ok {
			continue
		}
		it := iface.Underlying().(*types.Interface)
		for _, t := range named {
			if t.TypeParams() != nil && t.TypeParams().Len() > 0 {
				continue
			}
			ptr := types.NewPointer(t)
			if !types.Implements(t, it) && !types.Implements(ptr, it) {
				continue
			}
			tid, ok := ix.objID(t.Obj())
			if !ok {
				continue
			}
			ix.addEdge(tid, iid, "inherits", t.Obj().Pos())
			mset := types.NewMethodSet(ptr)
			for i := 0; i < it.NumMethods(); i++ {
				im := it.Method(i)
				imid, ok := ix.objID(im)
				if !ok {
					continue
				}
				sel := mset.Lookup(im.Pkg(), im.Name())
				if sel == nil {
					continue
				}
				if cm, ok := sel.Obj().(*types.Func); ok {
					if cid, ok := ix.objID(cm); ok {
						ix.addEdge(cid, imid, "inherits", cm.Pos())
					}
				}
			}
		}
		for _, other := range ifaces {
			if other == iface {
				continue
			}
			if types.Implements(other, it) {
				if oid, ok := ix.objID(other.Obj()); ok {
					ix.addEdge(oid, iid, "inherits", other.Obj().Pos())
				}
			}
		}
	}
	// A concrete type contains the methods declared on it.
	for _, t := range named {
		tid, ok := ix.objID(t.Obj())
		if !ok {
			continue
		}
		for i := 0; i < t.NumMethods(); i++ {
			if mid, ok := ix.objID(t.Method(i)); ok {
				ix.addEdge(tid, mid, "defines-method", t.Method(i).Pos())
			}
		}
	}
}

// ---------------------------------------------------------------------------
// Entry
// ---------------------------------------------------------------------------

// checkedIndexer is the work every mode of this file shares: resolve the
// root, walk it, and type-check every package in dependency order. What a
// caller does with the checked module — enumerate it, or look one object up
// in it — is the only thing that differs after this returns.
func checkedIndexer(root string) (*indexer, error) {
	abs, err := filepath.Abs(root)
	if err != nil {
		return nil, err
	}
	ix := &indexer{
		root:           abs,
		modulePath:     readModulePath(abs),
		modulePaths:    map[string]string{},
		fset:           token.NewFileSet(),
		byPath:         map[string]*pkgSrc{},
		moduleOf:       map[*types.Package]string{},
		seen:           map[string]bool{},
		edgeSeen:       map[string]bool{},
		importFailures: map[string]string{},
		info: &types.Info{
			Defs:       map[*ast.Ident]types.Object{},
			Uses:       map[*ast.Ident]types.Object{},
			Selections: map[*ast.SelectorExpr]*types.Selection{},
			Implicits:  map[ast.Node]types.Object{},
		},
	}
	if err := ix.discover(); err != nil {
		return nil, err
	}
	ix.check()
	return ix, nil
}

// moduleErrors is every module-level failure that may have cost coverage,
// in one flat list: discovery, then each package's type errors, then each
// import that could not be resolved. Deterministic: package order is walk
// order and the import failures are sorted.
func (ix *indexer) moduleErrors() []string {
	out := append([]string{}, ix.errors...)
	for _, ps := range ix.pkgs {
		for _, e := range ps.errs {
			out = append(out, ps.rel+": "+e)
		}
	}
	for _, k := range sortedKeys(ix.importFailures) {
		out = append(out, "import "+k+": "+ix.importFailures[k])
	}
	return out
}

func runIndex(root string) {
	// The tier contract is IndexAnswer | {:error ...}. A panic is neither, and
	// a scan that loses this provider to a crash still reports success, so an
	// unanticipated panic becomes the error answer rather than a dead process.
	defer func() {
		if r := recover(); r != nil {
			emitError(fmt.Errorf("index panicked: %v", r))
		}
	}()
	ix, err := checkedIndexer(root)
	if err != nil {
		emitError(err)
		return
	}
	abs := ix.root
	for _, ps := range ix.pkgs {
		ix.nodesOf(ps, ps.pkg, ps.files, ix.moduleAddress(ps.rel))
		ix.nodesOf(ps, ps.xpkg, ps.xfiles, ix.moduleAddress(ps.rel)+"_test")
	}
	for _, ps := range ix.pkgs {
		ix.edgesOf(ps, ps.files)
		ix.edgesOf(ps, ps.xfiles)
	}
	ix.implementsEdges()

	packages := make([]any, 0, len(ix.pkgs))
	files, testFiles, typeErrors, ignored := 0, 0, 0, 0
	for _, ps := range ix.pkgs {
		nf, nt := 0, 0
		for f := range ps.fileRel {
			if ps.testFile[f] {
				nt++
			} else {
				nf++
			}
		}
		files += nf
		testFiles += nt
		typeErrors += len(ps.errs)
		ignored += ps.ignored
		p := row{
			"import_path": ps.importPath,
			"dir":         ps.rel,
			"name":        ps.name,
			"module":      ix.moduleAddress(ps.rel),
			"files":       nf,
			"test_files":  nt,
		}
		if ps.ignored > 0 {
			p["ignored_files"] = ps.ignored
		}
		if len(ps.errs) > 0 {
			p["errors"] = toAny(ps.errs)
		}
		packages = append(packages, p)
	}
	failures := make([]any, 0, len(ix.importFailures))
	for _, k := range sortedKeys(ix.importFailures) {
		failures = append(failures, row{"path": k, "error": ix.importFailures[k]})
	}
	out := row{
		"module":   ix.modulePath,
		"root":     abs,
		"packages": packages,
		"nodes":    toAny(ix.nodes),
		"edges":    toAny(ix.edges),
		"errors":   toAny(ix.errors),
		"stats": row{
			"packages":      len(ix.pkgs),
			"files":         files,
			"test_files":    testFiles,
			"ignored_files": ignored,
			"nodes":         len(ix.nodes),
			"edges":         len(ix.edges),
			"type_errors":   typeErrors,
		},
	}
	if len(failures) > 0 {
		out["import_failures"] = failures
	}
	b, err := edn.Marshal(out)
	if err != nil {
		emitError(err)
		return
	}
	os.Stdout.Write(b)
	os.Stdout.Write([]byte("\n"))
}

func toAny[T any](xs []T) []any {
	out := make([]any, 0, len(xs))
	for _, x := range xs {
		out = append(out, x)
	}
	return out
}

func sortedKeys(m map[string]string) []string {
	keys := make([]string, 0, len(m))
	for k := range m {
		keys = append(keys, k)
	}
	sort.Strings(keys)
	return keys
}
