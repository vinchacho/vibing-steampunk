package adt

import (
	"bytes"
	"encoding/xml"
	"fmt"
	"slices"
	"strings"
)

// checkAnswerRoot refuses an answer whose root element is not one the caller
// knows. encoding/xml matches elements by name and is silent about a document
// that has none of them, so a logon page or an exception document under a 200
// parses into an empty struct, which reads as "no findings". Every parser that
// answers "nothing wrong" when it finds nothing calls this first.
//
// To accept another shape SAP sends, add its root to the caller's list; the
// error names the root that was refused.
func checkAnswerRoot(data []byte, roots ...string) error {
	root := answerRoot(data)
	if slices.Contains(roots, root) {
		return nil
	}
	return fmt.Errorf("unexpected answer: %s, expected <%s>", describeAnswer(root, data), strings.Join(roots, "> or <"))
}

// answerRoot is the local name of the document's root element, "" if it has
// none (empty, or not XML).
func answerRoot(data []byte) string {
	dec := newAnswerDecoder(data)
	for {
		tok, err := dec.Token()
		if err != nil {
			return ""
		}
		if start, ok := tok.(xml.StartElement); ok {
			return start.Name.Local
		}
	}
}

// describeAnswer renders an answer nobody expected as one short line: its root
// element and the start of its text, which for an error page or an exception
// document is the part that says what went wrong.
func describeAnswer(root string, data []byte) string {
	const maxText = 200
	var text strings.Builder
	dec := newAnswerDecoder(data)
	skip := 0 // depth inside <style> or <script>
	for text.Len() < maxText {
		tok, err := dec.Token()
		if err != nil {
			break
		}
		switch t := tok.(type) {
		case xml.StartElement:
			if skip > 0 || isPageCode(t.Name.Local) {
				skip++
			}
		case xml.EndElement:
			if skip > 0 {
				skip--
			}
		case xml.CharData:
			if words := strings.Join(strings.Fields(string(t)), " "); words != "" && skip == 0 {
				text.WriteString(words + " ")
			}
		}
	}
	what := "a <" + root + "> document"
	if root == "" {
		what = "no XML document"
	}
	said := []rune(strings.TrimSpace(text.String()))
	if len(said) == 0 {
		return what
	}
	if len(said) > maxText {
		said = append(said[:maxText], '…')
	}
	return fmt.Sprintf("%s saying %q", what, string(said))
}

func isPageCode(name string) bool {
	return strings.EqualFold(name, "style") || strings.EqualFold(name, "script")
}

// newAnswerDecoder reads leniently: an HTML page is seldom well-formed XML.
func newAnswerDecoder(data []byte) *xml.Decoder {
	dec := xml.NewDecoder(bytes.NewReader(data))
	dec.Strict = false
	dec.AutoClose = xml.HTMLAutoClose
	dec.Entity = xml.HTMLEntity
	return dec
}
