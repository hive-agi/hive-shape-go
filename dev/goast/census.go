// Command goast-census reports which Go constructs a corpus actually uses and
// which of them hive-shape-go's node vocabulary can represent.
//
// It answers the SCOPING question directly: not "how many kinds are missing"
// as a feeling, but which kinds appear, how often, and what fraction of real
// declarations could round-trip with ZERO escape-hatch nodes.
//
// Two modes, on purpose:
//
//	census -stdin < file.go     one file on stdin, report on stdout
//	census path [path...]       walk directories, report on stdout
//
// The stdin mode exists so the same binary can run as a wasip1 wasm module
// with no host filesystem shim. That is the measurement kanban
// SHAPE-GO-WASM-PARSE asks for.
//
// Zero requires. It uses only the standard library, so it cross-compiles and
// targets wasm without a dependency story.
package main

import (
	"encoding/json"
	"flag"
	"fmt"
	"go/ast"
	"go/parser"
	"go/token"
	"io"
	"os"
	"path/filepath"
	"reflect"
	"sort"
	"strings"
)

// modelled maps a go/ast node type onto the hive-shape-go kind that carries
// it. Derived from schema.clj's vocabulary, of which two entries are the
// escape hatches :go/raw and :go/raw-stmt.
var modelled = map[string]string{
	"*ast.Ident":         ":go/ident",
	"*ast.BasicLit":      ":go/lit",
	"*ast.BinaryExpr":    ":go/binary",
	"*ast.UnaryExpr":     ":go/unary",
	"*ast.CallExpr":      ":go/call",
	"*ast.SelectorExpr":  ":go/selector",
	"*ast.AssignStmt":    ":go/assign",
	"*ast.ReturnStmt":    ":go/return",
	"*ast.IfStmt":        ":go/if",
	"*ast.ExprStmt":      ":go/expr-stmt",
	"*ast.FuncDecl":      ":go/func",
	"*ast.StructType":    ":go/struct",
	"*ast.InterfaceType": ":go/interface",
	"*ast.Comment":       ":go/comment",
	"*ast.CommentGroup":  ":go/comment",
	// Vocabulary wave 1. CompositeLit and KeyValueExpr co-occur and were
	// counted as one feature; FuncLit is the only expression with a body;
	// DeclStmt is an inner var/const/type, which the schema now reaches by
	// referencing the declaration stratum's own entries.
	"*ast.CompositeLit": ":go/composite",
	"*ast.KeyValueExpr": ":go/key-value",
	// Vocabulary wave 2, ranked against THIS corpus rather than acme-go.
	// Statements: the two `for` shapes, `switch` with its clauses, and the
	// four one-liners. Expressions: the primaries, plus a type standing in
	// expression position, which the schema carries as text the way it
	// carries every other type.
	//
	// CaseClause maps to :go/switch because a clause is modelled INSIDE the
	// switch node, not as a kind a caller can build on its own.
	"*ast.ForStmt":        ":go/for",
	"*ast.RangeStmt":      ":go/range",
	"*ast.SwitchStmt":     ":go/switch",
	"*ast.CaseClause":     ":go/switch",
	"*ast.BranchStmt":     ":go/branch",
	"*ast.IncDecStmt":     ":go/inc-dec",
	"*ast.DeferStmt":      ":go/defer",
	"*ast.GoStmt":         ":go/go",
	"*ast.IndexExpr":      ":go/index",
	"*ast.SliceExpr":      ":go/slice",
	"*ast.TypeAssertExpr": ":go/type-assert",
	// A dereference is spelled StarExpr by go/ast and :go/unary by the schema.
	// In TYPE position it never reaches here: typeText swallows it as text.
	"*ast.StarExpr":  ":go/unary",
	"*ast.ArrayType": ":go/type-expr",
	"*ast.MapType":   ":go/type-expr",
	"*ast.ChanType":  ":go/type-expr",
	"*ast.Ellipsis":  ":go/type-expr",
	"*ast.FuncLit":   ":go/func-lit",
	"*ast.DeclStmt":  ":go/var",
	// Vocabulary wave 3. The census ranked this batch highest and the parse
	// ORACLE barely saw it, and both readings are right: an unmodelled
	// construct splices its own text, so it blocks no declaration from
	// round-tripping. It blocks the other direction. Without these kinds
	// hive-shape-go cannot EMIT a Go program that uses a channel.
	//
	// CommClause maps to :go/select for the same reason CaseClause maps to
	// :go/switch: a clause is modelled INSIDE the construct, not as a kind a
	// caller can build on its own.
	"*ast.SendStmt":       ":go/send",
	"*ast.SelectStmt":     ":go/select",
	"*ast.CommClause":     ":go/select",
	"*ast.TypeSwitchStmt": ":go/type-switch",
	"*ast.LabeledStmt":    ":go/label",
	"*ast.IndexListExpr":  ":go/index-list",
	"*ast.EmptyStmt":      ":go/empty-stmt",
}

// structural nodes carry no vocabulary of their own: hive-shape-go models them
// as FIELDS of the node that contains them (a block is the :body vector, a
// FieldList is :params) rather than as kinds. Counting them as gaps would
// inflate the gap with things that are not missing.
var structural = map[string]bool{
	"*ast.File":       true,
	"*ast.BlockStmt":  true,
	"*ast.FieldList":  true,
	"*ast.Field":      true,
	"*ast.GenDecl":    true,
	"*ast.ImportSpec": true,
	"*ast.ValueSpec":  true,
	"*ast.TypeSpec":   true,
	"*ast.FuncType":   true,
	// The renderer reconstructs parentheses from operator precedence, so a
	// ParenExpr in the source needs no kind of its own to come back correctly.
	"*ast.ParenExpr": true,
}

type report struct {
	Files           int            `json:"files"`
	Decls           int            `json:"decls"`
	DeclsClean      int            `json:"decls_representable"`
	Nodes           int            `json:"nodes"`
	NodesAsTypeText int            `json:"nodes_as_type_text"`
	NodesModelled   int            `json:"nodes_modelled"`
	NodesGap        int            `json:"nodes_gap"`
	Gaps            map[string]int `json:"gaps"`
	Modelled        map[string]int `json:"modelled"`
	BlockingByDecl  map[string]int `json:"gaps_blocking_a_decl"`
	Errors          []string       `json:"errors,omitempty"`
}

func newReport() *report {
	return &report{
		Gaps:           map[string]int{},
		Modelled:       map[string]int{},
		BlockingByDecl: map[string]int{},
	}
}

// classify returns the hive-shape-go kind for a node, and whether it is a gap.
func classify(n ast.Node) (kind string, gap bool) {
	t := reflect.TypeOf(n).String()
	if k, ok := modelled[t]; ok {
		return k, false
	}
	if structural[t] {
		return "", false
	}
	return t, true
}

// typeText reports whether a type expression is carried as TEXT by
// hive-shape-go rather than as a node.
//
// This distinction decides the whole census. hive-shape-go stores types as
// strings, as in {:name "o" :type "*domain.Order"}, so a pointer, slice, map or
// channel TYPE round-trips through the string and needs no kind of its own.
// The same *ast.StarExpr in EXPRESSION position (a dereference) has no
// representation and is a real gap. Counting the two together inflates the
// gap with things that already work.
//
// Structs and interfaces are the exception: they ARE modelled as kinds, so
// the walk descends into them rather than swallowing them as text.
func typeText(e ast.Expr) bool {
	switch e.(type) {
	case *ast.StructType, *ast.InterfaceType:
		return false
	}
	return e != nil
}

func (r *report) walkDecl(d ast.Decl) {
	r.Decls++
	blocking := map[string]bool{}
	asType := map[ast.Node]bool{}

	mark := func(e ast.Expr) {
		if typeText(e) {
			asType[e] = true
		}
	}

	ast.Inspect(d, func(n ast.Node) bool {
		if n == nil {
			return false
		}
		if asType[n] {
			r.NodesAsTypeText++
			return false // carried as a string; do not count its subtree
		}
		r.Nodes++
		kind, gap := classify(n)
		switch {
		case gap:
			r.NodesGap++
			r.Gaps[kind]++
			blocking[kind] = true
		case kind != "":
			r.NodesModelled++
			r.Modelled[kind]++
		}

		// Register the child positions that hold a TYPE, before the walk
		// descends into them. ast.Inspect is pre-order, so the parent's
		// callback runs first and these marks are in place in time.
		switch x := n.(type) {
		case *ast.Field:
			mark(x.Type)
		case *ast.ValueSpec:
			mark(x.Type)
		case *ast.TypeSpec:
			mark(x.Type)
		case *ast.CompositeLit:
			mark(x.Type)
		case *ast.TypeAssertExpr:
			mark(x.Type)
		}
		return true
	})

	if len(blocking) == 0 {
		r.DeclsClean++
		return
	}
	for k := range blocking {
		r.BlockingByDecl[k]++
	}
}

func (r *report) addSource(name, src string) {
	fset := token.NewFileSet()
	f, err := parser.ParseFile(fset, name, src, parser.ParseComments)
	if err != nil {
		r.Errors = append(r.Errors, fmt.Sprintf("%s: %v", name, err))
		return
	}
	r.Files++
	for _, d := range f.Decls {
		r.walkDecl(d)
	}
}

// =============================================================================
// The node universe, DERIVED not hand-listed
//
// The set of node kinds a language has is published by that language and must
// not be retyped here. For Go the publication is $GOROOT/src/go/ast/ast.go:
// every AST node is a type with a `Pos() token.Pos` method, so the universe is
// recoverable by parsing that file with this same tool.
//
// A hand-maintained list is a second source of truth that silently goes stale
// the first time the language grows a node. Deriving it means a new Go release
// shows up as a new uncovered kind instead of as nothing at all.
//
// The same discipline carries to the other language tiers: tree-sitter ships
// `src/node-types.json` per grammar, generated from the grammar itself, for
// every language it supports. That is the file a Rust or TypeScript tier
// should read. Only the MAPPING from a language's vocabulary onto
// hive-shape-go's kinds is ours to write.
// =============================================================================

// nodeUniverse parses Go's own ast.go and returns every declared AST node
// type, recognised by its Pos() method.
func nodeUniverse(astGoPath string) ([]string, error) {
	b, err := os.ReadFile(astGoPath)
	if err != nil {
		return nil, err
	}
	fset := token.NewFileSet()
	f, err := parser.ParseFile(fset, astGoPath, string(b), parser.SkipObjectResolution)
	if err != nil {
		return nil, err
	}
	var out []string
	for _, d := range f.Decls {
		fn, ok := d.(*ast.FuncDecl)
		if !ok || fn.Name.Name != "Pos" || fn.Recv == nil || len(fn.Recv.List) == 0 {
			continue
		}
		t := fn.Recv.List[0].Type
		if star, ok := t.(*ast.StarExpr); ok {
			t = star.X
		}
		if id, ok := t.(*ast.Ident); ok {
			out = append(out, "*ast."+id.Name)
		}
	}
	sort.Strings(out)
	return out, nil
}

func reportVocabulary(astGoPath string) int {
	universe, err := nodeUniverse(astGoPath)
	if err != nil {
		fmt.Fprintln(os.Stderr, "vocabulary:", err)
		return 2
	}
	var modelledKinds, structuralKinds, uncovered []string
	for _, n := range universe {
		switch {
		case modelled[n] != "":
			modelledKinds = append(modelledKinds, n+" -> "+modelled[n])
		case structural[n]:
			structuralKinds = append(structuralKinds, n)
		default:
			uncovered = append(uncovered, n)
		}
	}
	fmt.Printf("go/ast declares %d node types (derived from %s)\n\n", len(universe), astGoPath)
	fmt.Printf("  modelled as a hive-shape-go kind   %3d\n", len(modelledKinds))
	fmt.Printf("  carried structurally or as text    %3d\n", len(structuralKinds))
	fmt.Printf("  NOT representable                  %3d\n\n", len(uncovered))
	for _, u := range uncovered {
		fmt.Println("    ", u)
	}
	return 0
}

// =============================================================================
// The AST oracle
//
// Text equality is the wrong gate for a renderer: it fails on formatting that
// gofmt would fix, and it PASSES on a whole file smuggled through the
// :go/raw-stmt escape hatch. AST equality modulo positions and comments is the
// gate kanban SHAPE-GO-AST-ORACLE asks for.
// =============================================================================

// skipField names the struct fields that carry position or commentary rather
// than structure. Dropping them is what "modulo positions and comments" means.
var skipField = map[string]bool{
	"Doc": true, "Comment": true, "Comments": true,
	"Obj": true, "Scope": true, "Unresolved": true,
}

// astSig writes a canonical structural signature: node types and the scalar
// fields that distinguish them, with every position elided.
func astSig(b *strings.Builder, v reflect.Value) {
	if !v.IsValid() {
		b.WriteString("nil")
		return
	}
	t := v.Type()
	if t.String() == "token.Pos" {
		return
	}
	switch v.Kind() {
	case reflect.Pointer, reflect.Interface:
		if v.IsNil() {
			b.WriteString("nil")
			return
		}
		astSig(b, v.Elem())
	case reflect.Slice:
		b.WriteByte('[')
		for i := 0; i < v.Len(); i++ {
			if i > 0 {
				b.WriteByte(' ')
			}
			astSig(b, v.Index(i))
		}
		b.WriteByte(']')
	case reflect.Struct:
		b.WriteString("(" + t.Name())
		for i := 0; i < t.NumField(); i++ {
			f := t.Field(i)
			if f.PkgPath != "" || skipField[f.Name] || f.Type.String() == "token.Pos" {
				continue
			}
			b.WriteByte(' ')
			astSig(b, v.Field(i))
		}
		b.WriteByte(')')
	default:
		fmt.Fprintf(b, "%v", v.Interface())
	}
}

// signature parses `src` and returns its structural signature.
//
// SkipObjectResolution keeps the tree acyclic, and comments are not parsed at
// all, so the two exclusions the law names are enforced by the parser rather
// than trusted to the walk.
func signature(name, src string) (string, error) {
	fset := token.NewFileSet()
	f, err := parser.ParseFile(fset, name, src, parser.SkipObjectResolution)
	if err != nil {
		return "", err
	}
	var b strings.Builder
	astSig(&b, reflect.ValueOf(f))
	return b.String(), nil
}

func astDiff(pathA, pathB string) int {
	read := func(p string) (string, error) {
		b, err := os.ReadFile(p)
		if err != nil {
			return "", err
		}
		return signature(p, string(b))
	}
	sa, err := read(pathA)
	if err != nil {
		fmt.Fprintln(os.Stderr, "parse:", err)
		return 2
	}
	sb, err := read(pathB)
	if err != nil {
		fmt.Fprintln(os.Stderr, "parse:", err)
		return 2
	}
	if sa == sb {
		fmt.Println("AST-EQUAL")
		return 0
	}
	i := 0
	for i < len(sa) && i < len(sb) && sa[i] == sb[i] {
		i++
	}
	lo := i - 60
	if lo < 0 {
		lo = 0
	}
	fmt.Println("AST-DIFFERS")
	fmt.Printf("  first divergence at signature offset %d\n", i)
	fmt.Printf("  a: ...%s\n", sa[lo:min(len(sa), i+60)])
	fmt.Printf("  b: ...%s\n", sb[lo:min(len(sb), i+60)])
	return 1
}

func main() {
	stdin := flag.Bool("stdin", false, "read one Go source file from stdin")
	diff := flag.Bool("astdiff", false, "compare two files by AST, modulo positions and comments")
	vocab := flag.String("vocab", "", "derive the node universe from go/ast's own source at this path")
	flag.Parse()

	if *diff {
		if flag.NArg() != 2 {
			fmt.Fprintln(os.Stderr, "usage: census -astdiff a.go b.go")
			os.Exit(2)
		}
		os.Exit(astDiff(flag.Arg(0), flag.Arg(1)))
	}

	if *vocab != "" {
		os.Exit(reportVocabulary(*vocab))
	}

	r := newReport()

	if *stdin {
		b, err := io.ReadAll(os.Stdin)
		if err != nil {
			fmt.Fprintln(os.Stderr, "read stdin:", err)
			os.Exit(1)
		}
		r.addSource("stdin.go", string(b))
	} else {
		for _, root := range flag.Args() {
			err := filepath.Walk(root, func(p string, info os.FileInfo, err error) error {
				if err != nil || info.IsDir() || filepath.Ext(p) != ".go" {
					return nil
				}
				b, err := os.ReadFile(p)
				if err != nil {
					r.Errors = append(r.Errors, fmt.Sprintf("%s: %v", p, err))
					return nil
				}
				r.addSource(p, string(b))
				return nil
			})
			if err != nil {
				r.Errors = append(r.Errors, fmt.Sprintf("%s: %v", root, err))
			}
		}
	}

	out, _ := json.MarshalIndent(r, "", "  ")
	fmt.Println(string(out))

	// Sorted human summary on stderr, so stdout stays machine-readable.
	type kv struct {
		k string
		n int
	}
	var gaps []kv
	for k, n := range r.Gaps {
		gaps = append(gaps, kv{k, n})
	}
	sort.Slice(gaps, func(i, j int) bool { return gaps[i].n > gaps[j].n })
	fmt.Fprintf(os.Stderr, "\nfiles=%d decls=%d representable=%d nodes=%d gap-nodes=%d\n",
		r.Files, r.Decls, r.DeclsClean, r.Nodes, r.NodesGap)
	fmt.Fprintln(os.Stderr, "\ngap kinds by frequency (blocking-decls in brackets):")
	for _, g := range gaps {
		fmt.Fprintf(os.Stderr, "  %-26s %5d  [%d]\n", g.k, g.n, r.BlockingByDecl[g.k])
	}
}
