// Package app orchestrates orders through the store port.
package app

import "acme.test/mini/store"

// Service processes orders through a Store.
type Service struct {
	store store.Store
}

// NewService wires s.
func NewService(s store.Store) *Service {
	return &Service{store: s}
}

// Process persists o through the INTERFACE, not the implementation.
func (s *Service) Process(o store.Order) error {
	return s.store.Save(o)
}
