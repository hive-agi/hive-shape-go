package fidelity

import (
	"context"
	"strings"
	"sync"
)

// Map is generic over a constraint union.
func Map[T any, U ~int | ~string](xs []T, f func(T) U) []U {
	out := make([]U, 0, len(xs))
	for _, x := range xs {
		out = append(out, f(x)) // keep order
	}
	return out
}

// Number is a type-set constraint.
type Number interface {
	~int | ~int64 | ~float64
}

// Sum folds with a generic receiver-less helper.
func Sum[N Number](ns ...N) (total N) {
	for i := range ns {
		total += ns[i]
	}
	return
}

// Total is a pointer-receiver method with a labelled loop.
func (o *Order) Total2() int64 {
	var t int64
outer:
	for i, l := range o.Lines {
		switch {
		case l.Qty < 0:
			break outer
		case i > 100:
			continue
		default:
			t += int64(l.Qty)
		}
	}
	return t
}

// Fanout uses goroutines, a select and a closure.
func Fanout(ctx context.Context, ids []string) <-chan string {
	ch := make(chan string)
	var wg sync.WaitGroup
	for _, id := range ids {
		wg.Add(1)
		go func(id string) {
			defer wg.Done()
			select {
			case ch <- strings.ToUpper(id):
			case <-ctx.Done():
				/* cancelled: drop it */
			}
		}(id)
	}
	go func() { wg.Wait(); close(ch) }()
	return ch
}

// Describe uses a type switch and a raw string.
func Describe(v any) string {
	const tmpl = `kind:
	%v`
	switch x := v.(type) {
	case nil:
		return "nil"
	case interface{ String() string }:
		return x.String()
	default:
		_ = tmpl
		return "?"
	}
}
