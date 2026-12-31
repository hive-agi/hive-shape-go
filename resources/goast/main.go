// Command goast prints a Go source file as a generic go/ast tree in EDN.
//
// It is a SERIALIZER, not a translator. It knows nothing about hive-shape-go's
// node vocabulary: every exported field of every ast node is emitted under its
// own Go field name, so promoting the tree into form-data is a Clojure-side
// concern and a vocabulary wave never requires rebuilding this binary.
//
// EDN rather than JSON so the reader is clojure.edn and keys arrive as
// keywords. Serialization is olympos.io/encoding/edn's job, vendored here so
// the helper still compiles with no network.
//
// Every node carries :src, its own canonical gofmt text at depth zero. That is
// what lets an unmodelled construct render as raw source, and what makes
// render(promote(decl)) byte-identical over gofmt-clean input.
package main

import (
	"bufio"
	"bytes"
	"fmt"
	"go/ast"
	"go/format"
	"go/parser"
	"go/printer"
	"go/token"
	"io"
	"os"
	"reflect"
	"strings"

	"olympos.io/encoding/edn"
)

// ednMap is the wire shape: an EDN map with keyword keys, which is what the
// Clojure side reads without a keywordizing pass.
type ednMap = map[edn.Keyword]any

// skipped fields carry resolver state rather than syntax. Obj and Scope are
// cyclic; Imports duplicates what Decls already reaches.
//
// Comments is skipped as a FIELD and re-emitted deliberately: the file's
// comment list is what makes :src the author's bytes (see text), and a
// BlockStmt republishes the groups that fall inside it so the Clojure side
// can place them between statements.
var skipped = map[string]bool{
	"Obj":        true,
	"Scope":      true,
	"Imports":    true,
	"Comments":   true,
	"Unresolved": true,
}

var (
	nodeType  = reflect.TypeOf((*ast.Node)(nil)).Elem()
	posType   = reflect.TypeOf(token.Pos(0))
	tokenType = reflect.TypeOf(token.Token(0))
)

type encoder struct {
	fset     *token.FileSet
	src      []byte
	comments []*ast.CommentGroup
}

// text is the node's own source at depth zero. format.Node re-prints from the
// tree, so a statement nested six levels deep comes back unindented and the
// caller may place it at whatever depth it renders into. Nodes the printer
// refuses fall back to their exact bytes, dedented by their own start column.
// text is the node's canonical source, and it is the ORACLE the Clojure side
// checks every promotion against. It must therefore be the declaration's bytes
// and nothing else.
//
// format.Node appends a newline when the node carries a trailing line comment
// (`var x T // why`) and omits it otherwise. That terminator is the formatter's,
// not the declaration's: no renderer emits it and no splice wants it, so
// leaving it in made 13 of 2143 stdlib declarations compare unequal for a
// reason that had nothing to do with the vocabulary. Trimming it here makes
// :src uniform; it does not relax the byte comparison downstream.
//
// COMMENTS. Comments hang off ast.File, not off the statement that encloses
// them, so a bare format.Node re-prints a sub-node WITHOUT them and leaves a
// blank line where each one stood. That silently made :src something other
// than the author's bytes for one declaration in four, and :src is the oracle
// every promotion is judged against: agreement then proved nothing.
//
// Printing through printer.CommentedNode fixes it at the source. The whole
// file's list is handed over rather than a filtered one because go/printer
// already restricts it to the node's range, and its notion of that range is
// the correct one: it extends backwards over an attached doc comment and
// forwards over a trailing line comment, neither of which lies within
// [n.Pos(), n.End()).
func (e *encoder) text(n ast.Node) string {
	var buf bytes.Buffer
	var target any = n
	if len(e.comments) > 0 {
		target = &printer.CommentedNode{Node: n, Comments: e.comments}
	}
	if err := format.Node(&buf, e.fset, target); err == nil {
		return strings.TrimRight(buf.String(), "\n")
	}
	start := e.fset.Position(n.Pos())
	end := e.fset.Position(n.End())
	if start.Offset < 0 || end.Offset > len(e.src) || start.Offset >= end.Offset {
		return ""
	}
	return dedent(string(e.src[start.Offset:end.Offset]), start.Column-1)
}

// dedent strips up to n leading tabs from every line after the first. gofmt
// indents with tabs, so this is exact over gofmt-clean source.
func dedent(s string, n int) string {
	if n <= 0 {
		return s
	}
	lines := strings.Split(s, "\n")
	for i := 1; i < len(lines); i++ {
		cut := 0
		for cut < n && cut < len(lines[i]) && lines[i][cut] == '\t' {
			cut++
		}
		lines[i] = lines[i][cut:]
	}
	return strings.Join(lines, "\n")
}

// commentsIn republishes the comment groups lying strictly inside (lo, hi),
// each with the extent the Clojure side needs to place it.
//
// Only BODY nodes carry this. A comment is not an ast node and hangs off the
// file, so the promoter has nowhere to read one from; giving a block its own
// list lets it interleave comments with statements by line, which is the only
// information that says where the author put them.
//
// A comment nested inside a CHILD statement appears in this list too, and in
// the child's. That is deliberate: the promoter keeps only what falls in a gap
// BETWEEN its own statements, so each comment is claimed by exactly one block
// and no rule about nesting has to be encoded here.
func (e *encoder) commentsIn(lo, hi token.Pos) []any {
	var out []any
	for _, g := range e.comments {
		if g.Pos() > lo && g.End() < hi {
			out = append(out, ednMap{
				"line":    e.fset.Position(g.Pos()).Line,
				"endLine": e.fset.Position(g.End()).Line,
				"col":     e.fset.Position(g.Pos()).Column,
				"text":    e.text(g),
			})
		}
	}
	return out
}

// bodyComments is the comment list for the nodes that HOLD a statement list.
// Everything else returns nil and gains no field.
func (e *encoder) bodyComments(n ast.Node) []any {
	switch b := n.(type) {
	case *ast.BlockStmt:
		return e.commentsIn(b.Lbrace, b.Rbrace)
	case *ast.CaseClause:
		return e.commentsIn(b.Colon, b.End())
	case *ast.CommClause:
		return e.commentsIn(b.Colon, b.End())
	case *ast.GenDecl:
		// A `var (` or `const (` group lays out like a struct body: gofmt
		// ends an alignment block at a blank or comment line, so the promoter
		// has to see both to reproduce the author's columns.
		if b.Lparen.IsValid() && b.Rparen.IsValid() {
			return e.commentsIn(b.Lparen, b.Rparen)
		}
	case *ast.FieldList:
		// A struct's fields and an interface's methods lay out like a body:
		// gofmt ends an alignment block at a blank line or a comment line, so
		// the promoter has to see both to reproduce the author's columns.
		if b.Opening.IsValid() && b.Closing.IsValid() {
			return e.commentsIn(b.Opening, b.Closing)
		}
	}
	return nil
}

func (e *encoder) node(n ast.Node) ednMap {
	rv := reflect.ValueOf(n)
	if !rv.IsValid() || (rv.Kind() == reflect.Ptr && rv.IsNil()) {
		return nil
	}
	elem := rv
	for elem.Kind() == reflect.Ptr || elem.Kind() == reflect.Interface {
		elem = elem.Elem()
	}
	if !elem.IsValid() || elem.Kind() != reflect.Struct {
		return nil
	}
	t := elem.Type()
	start := e.fset.Position(n.Pos())
	out := ednMap{
		"k":       t.Name(),
		"line":    start.Line,
		"col":     start.Column,
		"endLine": e.fset.Position(n.End()).Line,
		"src":     e.text(n),
	}
	if cs := e.bodyComments(n); len(cs) > 0 {
		out["comments"] = cs
	}
	// Lparen is a token.Pos, and every Pos is dropped as resolver noise, so
	// the one BIT of it that is syntax has to be published on its own:
	// `const x = 1` and `const (\n\tx = 1\n)` are both gofmt fixpoints, and
	// nothing else in the tree distinguishes them.
	if d, ok := n.(*ast.GenDecl); ok && d.Lparen.IsValid() {
		out["paren"] = true
	}
	// Assign is a token.Pos too, and dropping it is not a layout loss: `type X
	// = Y` declares an ALIAS for Y and `type X Y` declares a DEFINED TYPE that
	// merely has Y's underlying type. Go's type checker treats the two
	// differently, so a serializer that cannot tell them apart hands the
	// renderer a different program that happens to compile.
	if s, ok := n.(*ast.TypeSpec); ok && s.Assign.IsValid() {
		out["alias"] = true
	}
	for i := 0; i < t.NumField(); i++ {
		f := t.Field(i)
		if skipped[f.Name] || f.PkgPath != "" {
			continue
		}
		if v, ok := e.value(elem.Field(i)); ok {
			out[edn.Keyword(f.Name)] = v
		}
	}
	return out
}

func (e *encoder) value(v reflect.Value) (any, bool) {
	switch v.Type() {
	case posType:
		return nil, false
	case tokenType:
		return v.Interface().(token.Token).String(), true
	}
	switch v.Kind() {
	case reflect.Ptr, reflect.Interface:
		if v.IsNil() {
			return nil, false
		}
		if v.Type().Implements(nodeType) {
			m := e.node(v.Interface().(ast.Node))
			if m == nil {
				return nil, false
			}
			return m, true
		}
		return e.value(v.Elem())
	case reflect.Slice:
		if v.IsNil() {
			return nil, false
		}
		out := make([]any, 0, v.Len())
		for i := 0; i < v.Len(); i++ {
			if item, ok := e.value(v.Index(i)); ok {
				out = append(out, item)
			}
		}
		return out, true
	case reflect.String:
		return v.String(), true
	case reflect.Bool:
		return v.Bool(), true
	case reflect.Int, reflect.Int8, reflect.Int16, reflect.Int32, reflect.Int64:
		return v.Int(), true
	case reflect.Struct:
		if v.CanAddr() && v.Addr().Type().Implements(nodeType) {
			m := e.node(v.Addr().Interface().(ast.Node))
			if m == nil {
				return nil, false
			}
			return m, true
		}
		return nil, false
	}
	return nil, false
}

func (e *encoder) file(f *ast.File) ednMap {
	decls := make([]any, 0, len(f.Decls))
	for _, d := range f.Decls {
		if m := e.node(d); m != nil {
			decls = append(decls, m)
		}
	}
	out := ednMap{
		"package": f.Name.Name,
		"decls":   decls,
	}
	if f.Doc != nil {
		out["doc"] = e.node(f.Doc)
	}
	return out
}

// ---------------------------------------------------------------------------

func main() {
	args := os.Args[1:]
	if len(args) == 2 && args[0] == "index" {
		runIndex(args[1])
		return
	}
	if len(args) == 3 && args[0] == "refs" {
		runRefs(args[1], args[2])
		return
	}
	if len(args) != 1 {
		fmt.Fprintln(os.Stderr, "usage: goast <file.go>|-   (- reads source from stdin)\n       goast index <module-root>\n       goast refs <module-root> <id>")
		os.Exit(2)
	}

	name := args[0]
	var src []byte
	var err error
	if name == "-" {
		name = "stdin.go"
		src, err = io.ReadAll(os.Stdin)
	} else {
		src, err = os.ReadFile(name)
	}
	if err != nil {
		emitError(err)
		return
	}

	fset := token.NewFileSet()
	f, err := parser.ParseFile(fset, name, src, parser.ParseComments|parser.SkipObjectResolution)
	if err != nil {
		emitError(err)
		return
	}

	enc := &encoder{fset: fset, src: src, comments: f.Comments}
	out, err := edn.Marshal(enc.file(f))
	if err != nil {
		emitError(err)
		return
	}

	w := bufio.NewWriter(os.Stdout)
	w.Write(out)
	w.WriteByte('\n')
	w.Flush()
}

// emitError writes the failure in the same EDN envelope a success uses, so a
// caller reads one shape and never has to consult stderr to learn what broke.
func emitError(err error) {
	out, _ := edn.Marshal(ednMap{"error": err.Error()})
	os.Stdout.Write(out)
	os.Stdout.Write([]byte("\n"))
	os.Exit(1)
}
