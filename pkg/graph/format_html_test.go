package graph

import (
	"html"
	"strings"
	"testing"
)

func TestWrapMermaidHTMLEscapes(t *testing.T) {
	const bad = `</div><script>alert(1)</script>`
	diagram := "graph LR\n    A[\"" + bad + "\"] --> B\n"
	page := WrapMermaidHTML(bad, diagram)
	if strings.Contains(page, "<script>alert") {
		t.Errorf("a name reaches the page as markup:\n%s", page)
	}
	// A browser decodes the text before Mermaid reads it, so the diagram
	// itself must come back unchanged.
	_, rest, _ := strings.Cut(page, "<div class=\"mermaid\">\n")
	text, _, _ := strings.Cut(rest, "\n</div>")
	if html.UnescapeString(text) != diagram {
		t.Errorf("the diagram changed:\n%s", html.UnescapeString(text))
	}
}
