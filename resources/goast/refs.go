// `goast refs <module-root> <id>`: every site of ONE declaration, in EDN.
//
// Same discovery and the same go/types check the `index` mode runs, and the
// same `objID` addresses: a site is reported for the object whose id equals
// the requested one, so an answer here and a node there always mean the same
// declaration. That is what makes this the plan a rename is executed from —
// each site is the exact byte range of an identifier, and nothing else.
//
// Three sources, because go/types records a reference in three places:
//
//	info.Defs        the declaration's own name
//	info.Uses        every identifier that binds to the object
//	info.Selections  a method reached THROUGH a value (`s.store.Save`)
//
// The third is not redundant. Uses does not carry the selected name of a
// method call on a receiver-typed value, and for an INTERFACE method it is
// the only place the binding is recorded at all, so a refs answer built from
// Uses alone would report an interface method as never used.
//
// ONE OBJECT, NOT A SATISFACTION SET. Asked for an interface method, this
// answers the sites of THAT method and never the sites of the concrete
// methods implementing it; asked for a concrete method, it never adds the
// interface's. Which of them a rename must follow is the consumer's call,
// and it is a call it can only make with the `inherits` edges the index
// already gave it: it asks refs again, per implementing method id. Folding
// them in here would make a rename that must NOT propagate impossible to
// express, and the narrower answer is the one that composes.
package main

import (
	"fmt"
	"go/ast"
	"go/types"
	"os"
	"path/filepath"
	"sort"

	"olympos.io/encoding/edn"
)

// site is the wire shape of one occurrence: `col` is the 1-based column of
// the identifier's first byte and `end_col` is END-EXCLUSIVE, so the
// identifier occupies exactly [col, end_col) on that line.
type site struct {
	file string
	line int
	col  int
	end  int
	kind string
	text string
}

func (s site) row() row {
	return row{
		"file":    s.file,
		"line":    s.line,
		"col":     s.col,
		"end_col": s.end,
		"kind":    s.kind,
		"text":    s.text,
	}
}

// siteOf places an identifier. The columns go/token reports are byte offsets
// within the line, so the end column is the start plus the identifier's
// length IN BYTES and a splice over that range is exact for any encoding.
func (ix *indexer) siteOf(id *ast.Ident, kind string) site {
	p := ix.fset.Position(id.Pos())
	rel, err := filepath.Rel(ix.root, p.Filename)
	if err != nil {
		rel = p.Filename
	}
	return site{
		file: filepath.ToSlash(rel),
		line: p.Line,
		col:  p.Column,
		end:  p.Column + len(id.Name),
		kind: kind,
		text: id.Name,
	}
}

// nameOf is the declaration's name as an index node spells it: qualified by
// the receiver for a method, bare otherwise. It is the id's last segment, and
// it is derived from the object rather than parsed back out of the string so
// the two spellings cannot drift.
func nameOf(o types.Object) string {
	if f, ok := o.(*types.Func); ok {
		if r := f.Type().(*types.Signature).Recv(); r != nil {
			if n := baseNamed(r.Type()); n != nil {
				return n.Obj().Name() + "." + f.Name()
			}
		}
	}
	return o.Name()
}

// runRefs answers every site of the object addressed by `id`.
func runRefs(root, id string) {
	ix, err := checkedIndexer(root)
	if err != nil {
		emitError(err)
		return
	}

	// The definition, and with it the object the id names. Defs is walked in
	// map order, so the earliest position wins: an id a second declaration
	// collides with (two `init`s in one package) resolves to the first one,
	// which is the one the index minted the unsuffixed id for.
	var target types.Object
	var defIdent *ast.Ident
	for ident, obj := range ix.info.Defs {
		if obj == nil {
			continue
		}
		if oid, ok := ix.objID(obj); !ok || oid != id {
			continue
		}
		if defIdent == nil || ident.Pos() < defIdent.Pos() {
			target, defIdent = obj, ident
		}
	}
	if target == nil {
		emitError(fmt.Errorf("no declaration with id %s", id))
		return
	}

	seen := map[string]bool{}
	var sites []site
	add := func(ident *ast.Ident, kind string) {
		s := ix.siteOf(ident, kind)
		key := fmt.Sprintf("%s:%d:%d", s.file, s.line, s.col)
		if seen[key] {
			return
		}
		seen[key] = true
		sites = append(sites, s)
	}

	add(defIdent, "def")
	for ident, obj := range ix.info.Uses {
		if oid, ok := ix.objID(obj); ok && oid == id {
			add(ident, "use")
		}
	}
	for sel, s := range ix.info.Selections {
		if s == nil {
			continue
		}
		if oid, ok := ix.objID(s.Obj()); ok && oid == id {
			add(sel.Sel, "use")
		}
	}

	sort.Slice(sites, func(i, j int) bool {
		a, b := sites[i], sites[j]
		if a.file != b.file {
			return a.file < b.file
		}
		if a.line != b.line {
			return a.line < b.line
		}
		return a.col < b.col
	})

	rows := make([]any, 0, len(sites))
	for _, s := range sites {
		rows = append(rows, s.row())
	}
	b, err := edn.Marshal(row{
		"root":   ix.root,
		"id":     id,
		"name":   nameOf(target),
		"sites":  rows,
		"errors": toAny(ix.moduleErrors()),
	})
	if err != nil {
		emitError(err)
		return
	}
	os.Stdout.Write(b)
	os.Stdout.Write([]byte("\n"))
}
