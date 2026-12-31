// Package fidelity is a serializer-fidelity corpus: every declaration's
// :src must be the file's own bytes. It spans constructs the hand-written
// `commented` fixture in parse_test does not.
package fidelity

import (
	"errors"
	"fmt"
)

// Kind enumerates order kinds.
type Kind int

// The kinds, with a trailing comment on each spec.
const (
	KindNone   Kind = iota // zero value
	KindRetail             // a shop
	KindBulk               /* a warehouse */
)

// Order carries a struct tag, an embedded type and field comments.
type Order struct {
	fmt.Stringer // embedded interface

	// ID is the primary key.
	ID    string `json:"id" db:"id"`
	Total int64  `json:"total,omitempty"`
	Lines []Line
}

// Line is one order line.
type Line struct {
	SKU string
	Qty int
}

// Store is an interface with a commented method set.
type Store interface {
	// Save persists o.
	Save(o Order) error
	Load(id string) (Order, error) // by key
}

// Alias and a defined type side by side.
type (
	OrderID = string
	Cents   int64
)

// ErrMissing is a sentinel.
var ErrMissing = errors.New("missing")

var (
	defaultKind = KindRetail
	// counter counts.
	counter int
)
