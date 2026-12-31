// Package store keeps orders behind a port.
package store

import "errors"

// Status is an order's lifecycle state.
type Status int

const (
	Pending Status = iota
	Shipped
)

// ErrNotFound is answered when no order carries the id.
var ErrNotFound = errors.New("store: not found")

// Order is one record.
type Order struct {
	ID     string
	Status Status
}

// Store is the persistence port.
type Store interface {
	Save(o Order) error
	Get(id string) (Order, error)
}

// Memory is an in-process Store.
type Memory struct {
	rows map[string]Order
}

// NewMemory answers an empty Memory.
func NewMemory() *Memory {
	return &Memory{rows: map[string]Order{}}
}

// Save writes o.
func (m *Memory) Save(o Order) error {
	m.rows[o.ID] = o
	return nil
}

// Get reads the order the id names.
func (m *Memory) Get(id string) (Order, error) {
	o, ok := m.rows[id]
	if !ok {
		return Order{}, ErrNotFound
	}
	return o, nil
}

// Add answers the sum, and is the declaration the evidence laws lower.
func Add(a int, b int) int {
	return a + b
}
