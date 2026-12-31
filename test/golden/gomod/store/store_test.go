package store

import "testing"

func TestMemorySaves(t *testing.T) {
	if err := NewMemory().Save(Order{ID: "a", Status: Pending}); err != nil {
		t.Fatal(err)
	}
}
