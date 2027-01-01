package main

import (
	"reflect"
	"strings"
	"testing"

	"github.com/vinchacho/vibing-steampunk/pkg/graph"
)

// Names, packages and call details come from SAP, and a dynamic call's detail
// is a piece of source code: none of them may become markup in the report.
func TestTransportBoundariesHTMLEscapesEverythingFromSAP(t *testing.T) {
	const bad = `<img src=x onerror=alert(1)>`
	var e graph.TransportBoundaryEntry
	for v, i := reflect.ValueOf(&e).Elem(), 0; i < v.NumField(); i++ {
		v.Field(i).SetString(bad)
	}
	entries := []graph.TransportBoundaryEntry{e}
	out := captureStdout(t, func() {
		printTRBoundariesHTML(&graph.TransportBoundaryReport{
			Scope: bad, ObjectCount: 1,
			Missing: entries, Standard: entries, Dynamic: entries, CrossPackage: entries,
		}, true)
	})
	if n := strings.Count(out, "<img"); n != 0 {
		t.Errorf("%d values reach the page as markup", n)
	}
	// title, h1, 6 + 5 + 3 cells, and a heading with 6 cells.
	if n := strings.Count(out, "&lt;img src=x onerror=alert(1)&gt;"); n != 23 {
		t.Errorf("%d values are shown escaped, want 23", n)
	}
}
