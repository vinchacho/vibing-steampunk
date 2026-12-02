package adt

import "fmt"

// EditPair is one old_string → new_string replacement of an EditSource call.
type EditPair struct {
	OldString  string `json:"oldString"`
	NewString  string `json:"newString"`
	ReplaceAll bool   `json:"replaceAll,omitempty"`
}

// MaxEditPairs caps the edits one EditSource call may carry.
const MaxEditPairs = 50

// ValidateEditPairs checks a caller's edits list before anything is read.
func ValidateEditPairs(edits []EditPair) error {
	if len(edits) == 0 {
		return fmt.Errorf("edits is empty")
	}
	if len(edits) > MaxEditPairs {
		return fmt.Errorf("edits has %d entries; at most %d are allowed in one call", len(edits), MaxEditPairs)
	}
	for i, e := range edits {
		if e.OldString == "" {
			return fmt.Errorf("edits[%d].old_string is empty", i)
		}
		if e.OldString == e.NewString {
			return fmt.Errorf("edits[%d]: new_string equals old_string, so the edit changes nothing", i)
		}
	}
	return nil
}

// applyEdits applies edits in order. Each old_string must match the text the
// previous edits left, exactly once unless ReplaceAll is set. method names the
// method the text was cut from ("" for the whole source); it only shapes the
// messages. On a miss it returns the message for the first edit that failed and
// the counts so far; the caller then writes nothing.
//
// A single edit keeps EditSource's historical messages word for word; with
// several, the subject is edits[i].old_string so the caller knows which one.
func applyEdits(source string, edits []EditPair, caseInsensitive bool, method string) (string, []int, string) {
	counts := make([]int, 0, len(edits))
	for i, e := range edits {
		subject := "old_string"
		if len(edits) > 1 {
			subject = fmt.Sprintf("edits[%d].old_string", i)
		}
		n := countMatches(source, e.OldString, caseInsensitive)
		counts = append(counts, n)
		if n == 0 {
			return "", counts, editNotFoundMessage(subject, method, caseInsensitive)
		}
		if !e.ReplaceAll && n > 1 {
			return "", counts, editAmbiguousMessage(subject, method, n)
		}
		source = replaceMatches(source, e.OldString, e.NewString, e.ReplaceAll, caseInsensitive)
	}
	return source, counts, ""
}

func editNotFoundMessage(subject, method string, caseInsensitive bool) string {
	switch {
	case method != "" && caseInsensitive:
		return fmt.Sprintf("%s not found in method %s (case-insensitive). Check for exact match.", subject, method)
	case method != "":
		return fmt.Sprintf("%s not found in method %s. Check for exact match.", subject, method)
	case caseInsensitive:
		return fmt.Sprintf("%s not found in source (case-insensitive). Check for exact match (including whitespace, line breaks).", subject)
	default:
		return fmt.Sprintf("%s not found in source. Check for exact match (including whitespace, line breaks, case).", subject)
	}
}

func editAmbiguousMessage(subject, method string, n int) string {
	if method != "" {
		return fmt.Sprintf("%s matches %d locations in method %s (not unique). Set replaceAll=true or include more context.", subject, n, method)
	}
	return fmt.Sprintf("%s matches %d locations (not unique). Set replaceAll=true to replace all, or include more surrounding context to make match unique.", subject, n)
}

func sumCounts(counts []int) int {
	total := 0
	for _, n := range counts {
		total += n
	}
	return total
}
