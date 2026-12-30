package main

import (
	"io"
	"os"
	"strings"
	"testing"

	"github.com/vinchacho/vibing-steampunk/pkg/adt"
	"github.com/vinchacho/vibing-steampunk/pkg/graph"
)

// Everything in the report comes from SAP, or from whatever answered in its
// place, so none of it may reach the page as markup.
func TestHealthHTMLEscapesEverythingItShows(t *testing.T) {
	const x = `<script>demo</script>`
	result := &cliHealthResult{Signals: map[string]cliHealthSignal{"tests": {Status: "ERROR", Details: map[string]any{"message": x}}}}
	result.Scope.Package = x
	result.Summary.Headline = x
	alerts := []adt.UnitTestAlert{{Kind: x, Title: x, Details: []string{x}}}
	result.TestDetails = &adt.UnitTestResult{Classes: []adt.UnitTestClass{{Name: x, ParentName: x, TestMethods: []adt.UnitTestMethod{{Name: x, Alerts: alerts}}}}}
	result.ATCDetails = &adt.ATCWorklist{Objects: []adt.ATCObject{{Type: x, Name: x, Findings: []adt.ATCFinding{{CheckTitle: x, MessageTitle: x, Location: x}}}}}
	result.CrossingDetails = &graph.CrossingReport{Entries: []graph.CrossingEntry{{Direction: graph.CrossExternal, SourcePackage: x, SourceType: x,
		SourceObject: x, TargetPackage: x, TargetType: x, TargetObject: x, RefDetail: x}}}

	old := os.Stdout
	r, w, err := os.Pipe()
	if err != nil {
		t.Fatal(err)
	}
	os.Stdout = w
	done := make(chan string)
	go func() { b, _ := io.ReadAll(r); done <- string(b) }()
	printCLIHealthHTML(result, true)
	w.Close()
	os.Stdout = old
	out := <-done
	if n := strings.Count(out, "<script>"); n > 0 {
		t.Fatalf("%d values reach the page unescaped", n)
	}
	if strings.Count(out, "&lt;script&gt;") < 18 || !strings.Contains(out, "<strong>") {
		t.Fatalf("values are missing or the report's own markup is escaped:\n%s", out)
	}
}
