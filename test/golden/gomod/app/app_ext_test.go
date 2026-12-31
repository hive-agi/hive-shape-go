package app_test

import (
	"testing"

	"acme.test/mini/app"
	"acme.test/mini/store"
)

func TestServiceProcess(t *testing.T) {
	if err := app.NewService(store.NewMemory()).Process(store.Order{ID: "a"}); err != nil {
		t.Fatal(err)
	}
}
