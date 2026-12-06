package core

import (
	"fmt"
	"strconv"
	"strings"
	"unicode/utf8"
)

// Shower is what shows itself into a Show: each record of a generated recursive model's cycle (a JlvmExpr's, a
// SigmaProposition's), and Optional and TextMap, which may hold one.
type Shower interface {
	// ShowAt writes the value into s, depth levels of a recursive model's records into what is shown.
	ShowAt(s *Show, depth int)
}

// Show is a bounded diagnostic rendering in progress, as a generated recursive model's String writes it: at most
// DebugDepth levels of the model's records and DebugBudget bytes, the rest elided as "…", as a Value's String bounds
// itself. A model built deeper than any stack holds is shown recursing at most DebugDepth levels, and one sharing a
// part at each level within the budget. fmt's own walk of a struct recurses once per level, so each such record formats
// itself (Format) through one.
type Show struct {
	b    strings.Builder
	left int
}

// ShowOf is x shown, from depth 0, within DebugDepth levels and DebugBudget bytes.
func ShowOf(x Shower) string {
	s := Show{left: DebugBudget}
	x.ShowAt(&s, 0)
	return s.b.String()
}

// FormatShown writes ShowOf(x) under verb as fmt formats a string: what a Shower's Format does, so that no verb has
// fmt walk its fields.
func FormatShown(f fmt.State, verb rune, x Shower) {
	_, _ = fmt.Fprintf(f, fmt.FormatString(f, verb), ShowOf(x))
}

// Spent reports whether the budget is spent: nothing more is written.
func (s *Show) Spent() bool { return s.left <= 0 }

// Text writes t, or as much of it as the budget holds, cut before a code point, and then "…".
func (s *Show) Text(t string) {
	if s.left <= 0 {
		return
	}
	if len(t) <= s.left {
		s.b.WriteString(t)
		s.left -= len(t)
		return
	}
	cut := s.left
	for cut > 0 && !utf8.RuneStart(t[cut]) {
		cut--
	}
	s.b.WriteString(t[:cut])
	s.b.WriteString("…")
	s.left = 0
}

// Open begins a record of a recursive model depth levels in, writing head, and reports whether its fields are shown:
// from DebugDepth levels on it is "…" and they are not, nor once the budget is spent.
func (s *Show) Open(depth int, head string) bool {
	if s.Spent() {
		return false
	}
	if depth >= DebugDepth {
		s.Text("…")
		return false
	}
	s.Text(head)
	return !s.Spent()
}

// ShowValue shows v: a Shower shows itself, depth levels in; anything else as fmt formats it with %v, within the
// budget.
func ShowValue[T any](s *Show, depth int, v T) {
	if s.Spent() {
		return
	}
	if x, ok := any(v).(Shower); ok {
		x.ShowAt(s, depth)
		return
	}
	s.Text(fmt.Sprint(v))
}

// ShowSliceOf shows a slice as "[a, b]", each element by elem, at the slice's depth; none past the budget is read.
func ShowSliceOf[T any](elem func(*Show, int, T)) func(*Show, int, []T) {
	return func(s *Show, depth int, xs []T) {
		s.Text("[")
		for i, x := range xs {
			if s.Spent() {
				return
			}
			if i > 0 {
				s.Text(", ")
			}
			elem(s, depth, x)
		}
		s.Text("]")
	}
}

// ShowPointerOf shows a pointer as "&" and what it points to, by elem, or "nil".
func ShowPointerOf[T any](elem func(*Show, int, T)) func(*Show, int, *T) {
	return func(s *Show, depth int, p *T) {
		if p == nil {
			s.Text("nil")
			return
		}
		s.Text("&")
		elem(s, depth, *p)
	}
}

// ShowOptionalOf shows an Optional as its value, by elem, or "none".
func ShowOptionalOf[T any](elem func(*Show, int, T)) func(*Show, int, Optional[T]) {
	return func(s *Show, depth int, o Optional[T]) {
		if !o.ok {
			s.Text("none")
			return
		}
		elem(s, depth, o.value)
	}
}

// ShowTextMapOf shows a TextMap as `{"k": v}`, in its key order, each value by elem; none past the budget is read.
func ShowTextMapOf[T any](elem func(*Show, int, T)) func(*Show, int, TextMap[T]) {
	return func(s *Show, depth int, m TextMap[T]) {
		s.Text("{")
		for i, k := range m.keys {
			if s.Spent() {
				return
			}
			if i > 0 {
				s.Text(", ")
			}
			s.Text(strconv.Quote(k) + ": ")
			elem(s, depth, m.vals[i])
		}
		s.Text("}")
	}
}
