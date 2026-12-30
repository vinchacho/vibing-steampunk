package adt

import (
	"context"
	"fmt"
	"strings"
)

// --- Surgical Edit Tools ---

// EditSourceResult represents the result of editing source code.
type EditSourceResult struct {
	// Transport is the request the write went under, and TransportNote
	// says how it was chosen when the caller named none.
	Transport          string            `json:"transport,omitempty"`
	TransportNote      string            `json:"transportNote,omitempty"`
	Success            bool              `json:"success"`
	ObjectURL          string            `json:"objectUrl"`
	ObjectName         string            `json:"objectName"`
	MatchCount         int               `json:"matchCount"`
	EditMatchCounts    []int             `json:"editMatchCounts,omitempty"` // per edit, when Edits was used
	OldString          string            `json:"oldString,omitempty"`
	NewString          string            `json:"newString,omitempty"`
	SyntaxErrors       []string          `json:"syntaxErrors,omitempty"`
	SyntaxWarnings     []string          `json:"syntaxWarnings,omitempty"`
	Activation         *ActivationResult `json:"activation,omitempty"`
	Impact             *ImpactSummary    `json:"impact,omitempty"`
	ExpectedSourceHash string            `json:"expectedSourceHash,omitempty"`
	TargetSourceHash   string            `json:"targetSourceHash,omitempty"`
	VerifiedSourceHash string            `json:"verifiedSourceHash,omitempty"`
	Message            string            `json:"message,omitempty"`
	Method             string            `json:"method,omitempty"` // Method name if method-level edit
}

// EditSourceOptions provides optional parameters for EditSource.
type EditSourceOptions struct {
	ReplaceAll  bool // If true, replace all occurrences; if false, require unique match
	SyntaxCheck bool // If true, validate syntax before saving (default: true if not set)
	// Deprecated: warnings no longer block an edit, so this has no effect.
	// Kept so existing callers keep compiling and existing MCP arguments keep
	// being accepted rather than rejected as unknown. Warnings are reported in
	// EditSourceResult.SyntaxWarnings and named in the result message.
	IgnoreWarnings     bool
	CaseInsensitive    bool   // If true, ignore case when matching
	Method             string // For CLAS only: constrain search/replace to this method only
	Transport          string // Transport request number (required for non-$TMP packages)
	ExpectedSourceHash string // Optional SourceHash returned by GetSource
	// Edits replaces the single oldString/newString pair: applied in order,
	// syntax-checked and written once. Give one form, not both.
	Edits []EditPair
}

// normalizeLineEndings converts CRLF to LF for consistent matching
// SAP ADT returns source with \r\n but AI assistants typically send \n
func normalizeLineEndings(s string) string {
	return strings.ReplaceAll(s, "\r\n", "\n")
}

// countMatches counts occurrences of substring in s (case-sensitive or case-insensitive)
// Line endings are normalized (CRLF → LF) before comparison
func countMatches(s, substr string, caseInsensitive bool) int {
	// Normalize line endings - SAP uses CRLF, AI sends LF
	s = normalizeLineEndings(s)
	substr = normalizeLineEndings(substr)

	if !caseInsensitive {
		return strings.Count(s, substr)
	}
	// Case-insensitive count
	count := 0
	sLower := strings.ToLower(s)
	substrLower := strings.ToLower(substr)
	pos := 0
	for {
		idx := strings.Index(sLower[pos:], substrLower)
		if idx == -1 {
			break
		}
		count++
		pos += idx + len(substrLower)
	}
	return count
}

// replaceMatches replaces occurrences of old with new in s (case-sensitive or case-insensitive)
// Line endings are normalized (CRLF → LF) for consistent matching
func replaceMatches(s, old, new string, replaceAll, caseInsensitive bool) string {
	// Normalize line endings - SAP uses CRLF, AI sends LF
	s = normalizeLineEndings(s)
	old = normalizeLineEndings(old)
	new = normalizeLineEndings(new)

	if !caseInsensitive {
		if replaceAll {
			return strings.ReplaceAll(s, old, new)
		}
		return strings.Replace(s, old, new, 1)
	}
	// Case-insensitive replace
	sLower := strings.ToLower(s)
	oldLower := strings.ToLower(old)

	var result strings.Builder
	pos := 0
	replacements := 0

	for {
		idx := strings.Index(sLower[pos:], oldLower)
		if idx == -1 {
			result.WriteString(s[pos:])
			break
		}

		// Write everything before match
		result.WriteString(s[pos : pos+idx])
		// Write replacement
		result.WriteString(new)

		pos += idx + len(old)
		replacements++

		if !replaceAll && replacements >= 1 {
			result.WriteString(s[pos:])
			break
		}
	}

	return result.String()
}

// EditSource performs surgical string replacement on ABAP source code.
// This is a backward-compatible wrapper for EditSourceWithOptions.
func (c *Client) EditSource(ctx context.Context, objectURL, oldString, newString string, replaceAll, syntaxCheck, caseInsensitive bool) (*EditSourceResult, error) {
	return c.EditSourceWithOptions(ctx, objectURL, oldString, newString, &EditSourceOptions{
		ReplaceAll:      replaceAll,
		SyntaxCheck:     syntaxCheck,
		CaseInsensitive: caseInsensitive,
	})
}

// EditSourceWithOptions performs surgical string replacement on ABAP source code with options.
//
// This tool matches the Edit pattern used for local files, enabling surgical
// edits without downloading/uploading full source each time.
//
// Workflow: GetSource → FindReplace → SyntaxCheck → Lock → UpdateSource → Unlock → Activate
//
// Parameters:
//   - objectURL: ADT URL (e.g., /sap/bc/adt/programs/programs/ZTEST)
//   - oldString: Exact string to find (must be unique in source)
//   - newString: Replacement string
//   - opts: Optional parameters (ReplaceAll, SyntaxCheck, CaseInsensitive, Method)
//
// Method-level isolation (CLAS only):
//
//	When opts.Method is set, the search is constrained to the specified method only.
//	This prevents accidental edits in other methods when the same pattern exists elsewhere.
//
// Example:
//
//	EditSourceWithOptions(ctx, "/sap/bc/adt/oo/classes/ZCL_TEST",
//	  "METHOD foo.\n  ENDMETHOD.",
//	  "METHOD foo.\n  rv_result = 42.\n  ENDMETHOD.",
//	  &EditSourceOptions{Method: "FOO"})
func (c *Client) EditSourceWithOptions(ctx context.Context, objectURL, oldString, newString string, opts *EditSourceOptions) (*EditSourceResult, error) {
	// A class include is its own source: the /source/main some callers append,
	// as every other object has one, is not part of its address.
	if lower := lowerASCII(objectURL); strings.Contains(lower, "/oo/classes/") && strings.Contains(lower, "/includes/") {
		objectURL = objectURL[:len(strings.TrimSuffix(lower, "/source/main"))]
	}

	// Default options
	if opts == nil {
		opts = &EditSourceOptions{SyntaxCheck: true}
	}
	// Decided before anything is sent: a refused call reads nothing.
	edits := opts.Edits
	if len(edits) > 0 {
		if oldString != "" || newString != "" {
			return nil, fmt.Errorf("EditSource: give either edits or old_string/new_string, not both")
		}
		if err := ValidateEditPairs(edits); err != nil {
			return nil, fmt.Errorf("EditSource: %w", err)
		}
	} else {
		edits = []EditPair{{OldString: oldString, NewString: newString, ReplaceAll: opts.ReplaceAll}}
	}
	ctx = withExpectedSourceHash(ctx, opts.ExpectedSourceHash)

	// Advisory blast radius: computed once, before the policy gate and lock
	// acquisition (never between LOCK and PUT). EditSource always targets an
	// existing object, so there is no create-path exemption here. Skipped
	// when the local op-type policy would refuse the write anyway (e.g.
	// read-only mode): checkSafety is local and idempotent, and the gate
	// below re-runs the same OpUpdate/"EditSource" check to produce the
	// refusal error.
	var impact *ImpactSummary
	if impactGateActive(&c.config.Safety) && c.checkSafety(OpUpdate, "EditSource") == nil {
		impact = c.computeURLWriteImpact(ctx, objectURL)
		ctx = withImpactComputed(ctx, impact, OpUpdate, objectURL)
	}

	// Unified mutation policy gate (op type + package + transport). The mark
	// on the returned context stops the identical package resolve running a
	// second time from inside the lock window, where it would retire the
	// session the lock handle lives in (issue #91). A class include marks the
	// same key as its parent class, which is the object ADT resolves the
	// package from either way.
	ctx, err := c.gateAndMark(ctx, MutationContext{
		Op:        OpUpdate,
		OpName:    "EditSource",
		ObjectURL: objectURL,
		Transport: opts.Transport,
	})
	if err != nil {
		return nil, err
	}
	// SyntaxCheck defaults to true if not explicitly set (zero value is false, so we need to handle this)
	// Note: caller should explicitly set SyntaxCheck=false if they don't want it

	result := &EditSourceResult{
		ObjectURL:          objectURL,
		OldString:          oldString,
		NewString:          newString,
		Impact:             impact,
		ExpectedSourceHash: opts.ExpectedSourceHash,
	}
	var recovered bool
	defer func() {
		if recovered {
			result.Message += " — " + sourceReadBackWarning
		}
	}()

	// Extract object name from URL for error messages
	parts := strings.Split(objectURL, "/")
	if len(parts) > 0 {
		result.ObjectName = parts[len(parts)-1]
	}

	// The route segments are matched on an ASCII-lowercased copy, so an
	// uppercase caller is not misread as a plain class (#118). The copy has the
	// same byte offsets, so the names are sliced from objectURL itself and keep
	// their case: a namespaced class stays %2FDMO%2FCL_FLIGHT.
	lowerURL := lowerASCII(objectURL)

	// Detect if this is a class URL (not an include)
	isClass := strings.Contains(lowerURL, "/sap/bc/adt/oo/classes/") && !strings.Contains(lowerURL, "/includes/")
	var classNameForMethod string
	if isClass && opts.Method != "" {
		// Extract class name for method-level isolation
		classesPrefix := "/sap/bc/adt/oo/classes/"
		if idx := strings.Index(lowerURL, classesPrefix); idx >= 0 {
			rest := objectURL[idx+len(classesPrefix):]
			if slashIdx := strings.Index(rest, "/"); slashIdx > 0 {
				classNameForMethod = rest[:slashIdx]
			} else {
				classNameForMethod = rest
			}
		}
		result.Method = opts.Method
	}

	// Detect if this is a class include (e.g., /sap/bc/adt/oo/classes/ZCL_FOO/includes/testclasses).
	// Program includes (/programs/includes/ZZ_NAME) are NOT class includes — /includes/ is their collection path.
	isClassInclude := strings.Contains(lowerURL, "/oo/classes/") && strings.Contains(lowerURL, "/includes/")
	var className string
	var includeType ClassIncludeType
	var parentClassURL string

	if isClassInclude {
		// Parse class name and include type from URL
		// URL format: /sap/bc/adt/oo/classes/{class_name}/includes/{include_type}
		includesIdx := strings.Index(lowerURL, "/includes/")
		if includesIdx > 0 {
			classesPrefix := "/sap/bc/adt/oo/classes/"
			if strings.Contains(lowerURL, classesPrefix) {
				classStart := strings.Index(lowerURL, classesPrefix) + len(classesPrefix)
				className = objectURL[classStart:includesIdx]
				includeType = ClassIncludeType(lowerURL[includesIdx+len("/includes/"):])
				parentClassURL = objectURL[:includesIdx]
			}
		}
	}

	// 1. Get current source
	// For class includes, the source is accessed directly without /source/main suffix
	sourceURL := objectURL
	if !isClassInclude && !strings.HasSuffix(lowerURL, "/source/main") {
		sourceURL = objectURL + "/source/main"
	}

	resp, err := c.transport.Request(ctx, sourceURL, &RequestOptions{
		Method: "GET",
		Accept: "text/plain",
	})
	if err != nil {
		result.Message = fmt.Sprintf("Failed to read source: %v", err)
		return result, nil
	}
	source := string(resp.Body)

	// Method-level isolation: constrain search to the specified method only
	var methodStart, methodEnd int
	if classNameForMethod != "" && opts.Method != "" {
		methods, err := c.GetClassMethods(ctx, classNameForMethod)
		if err != nil {
			result.Message = fmt.Sprintf("Failed to get class methods: %v", err)
			return result, nil
		}

		// Find the specified method
		var foundMethod *MethodInfo
		methodNameUpper := strings.ToUpper(opts.Method)
		for i := range methods {
			if methods[i].Name == methodNameUpper {
				foundMethod = &methods[i]
				break
			}
		}
		if foundMethod == nil {
			result.Message = fmt.Sprintf("Method %s not found in class %s", opts.Method, classNameForMethod)
			return result, nil
		}

		methodStart = foundMethod.ImplementationStart
		methodEnd = foundMethod.ImplementationEnd

		// Extract method source for match counting
		sourceLines := strings.Split(source, "\n")
		if methodEnd > len(sourceLines) {
			methodEnd = len(sourceLines)
		}
		if methodStart < 1 {
			methodStart = 1
		}
		methodSource := strings.Join(sourceLines[methodStart-1:methodEnd], "\n")

		newMethodSource, counts, miss := applyEdits(methodSource, edits, opts.CaseInsensitive, opts.Method)
		result.MatchCount = sumCounts(counts)
		if len(opts.Edits) > 0 {
			result.EditMatchCounts = counts
		}
		if miss != "" {
			result.Message = miss
			return result, nil
		}

		// Reconstruct full source with the edited method
		var newSourceLines []string
		newSourceLines = append(newSourceLines, sourceLines[:methodStart-1]...)
		newSourceLines = append(newSourceLines, strings.Split(newMethodSource, "\n")...)
		newSourceLines = append(newSourceLines, sourceLines[methodEnd:]...)
		source = strings.Join(newSourceLines, "\n")
	} else {
		// Non-method edit: the edits apply to the full source.
		newText, counts, miss := applyEdits(source, edits, opts.CaseInsensitive, "")
		result.MatchCount = sumCounts(counts)
		if len(opts.Edits) > 0 {
			result.EditMatchCounts = counts
		}
		if miss != "" {
			result.Message = miss
			return result, nil
		}
		source = newText
	}

	newSource := source

	// 4. Optional syntax check
	if opts.SyntaxCheck {
		// For class includes, pass the include URL directly - SyntaxCheck handles it
		syntaxResults, err := c.SyntaxCheck(ctx, objectURL, newSource)
		if err != nil {
			result.Message = fmt.Sprintf("Syntax check failed: %v", err)
			return result, nil
		}

		if len(syntaxResults) > 0 {
			// Separate errors from warnings/info
			var errors, warnings []string
			for _, e := range syntaxResults {
				msg := fmt.Sprintf("Line %d: %s", e.Line, e.Text)
				if e.Severity == "E" {
					errors = append(errors, msg)
				} else {
					warnings = append(warnings, msg)
				}
			}

			result.SyntaxWarnings = warnings

			if len(errors) > 0 {
				// Always block on actual errors
				result.SyntaxErrors = errors
				result.Message = fmt.Sprintf("Edit would introduce %d syntax error(s). Changes NOT saved.", len(errors))
				return result, nil
			}

			// Warnings do not block. They used to, unless the caller passed
			// ignore_warnings on that call — which made vsp stricter than
			// Eclipse ADT, where a warning is shown and the save proceeds.
			//
			// Blocking added no information: the warnings are in
			// result.SyntaxWarnings either way, so a caller who wants to act on
			// them can, and one who does not would not have read the refusal
			// either. What it added was a refused write and a parameter the
			// caller had to know to pass on every single call.
			//
			// Errors still block, above. That distinction is the whole point:
			// an error means the object would not compile, a warning means
			// somebody should look.
		}
	}

	// 5. Lock object (for class includes, lock the parent class)
	lockURL := objectURL
	if isClassInclude && parentClassURL != "" {
		lockURL = parentClassURL
	}
	trPlan := c.planTransport(ctx, opts.Transport, lockURL, "")
	lockResult, err := c.LockObject(ctx, lockURL, "MODIFY", trPlan.lockCorrNr(opts.Transport))
	if err != nil {
		result.Message = fmt.Sprintf("Failed to lock object: %v", err)
		return result, nil
	}

	// Ensure unlock. Detached from ctx's cancellation and given its own
	// deadline (issue #91/#166) — a failure that cancelled ctx would
	// otherwise never send the compensating UNLOCK at all.
	unlocked := false
	// unlockRetried marks a failed unlock after the write: the release below
	// is then its retry, on a context detached from ctx (an expired call
	// deadline fails the first UNLOCK before it leaves the process).
	unlockRetried := false
	defer func() {
		if !unlocked {
			if unlockErr := c.releaseLockAfterFailure(ctx, lockURL, lockResult.LockHandle); unlockErr != nil {
				result.Message = fmt.Sprintf("%s — %s", result.Message, strandedLockAdvice(lockURL, unlockErr))
			} else if unlockRetried && result != nil {
				result.Message += " — the lock was released on a retry"
			}
		}
	}()

	// Reuse the request the object is already bound to when the caller supplied no
	// transport, so an already-captured object is not rejected with a spurious 409
	// (issue #144). Re-checks transportable-edit policy on the resolved request.
	tr, trNote, err := c.resolveWriteTransportFor(trPlan, opts.Transport, lockResult.CorrNr, "EditSource")
	if err != nil {
		result.Message = fmt.Sprintf("Transportable-edit check failed: %v", err)
		return result, nil
	}
	result.Transport, result.TransportNote = tr, trNote

	// 6. Update source
	if isClassInclude && className != "" {
		// Use UpdateClassInclude for class includes
		err = c.UpdateClassInclude(ctx, className, includeType, newSource, lockResult.LockHandle, tr)
	} else {
		err = c.updateSourceAndRecord(ctx, sourceURL, newSource, lockResult.LockHandle, tr, &recovered)
	}
	if err != nil {
		result.Message = fmt.Sprintf("Failed to update source: %v", err)
		return result, nil
	}

	// 7. Unlock
	err = c.UnlockObject(ctx, lockURL, lockResult.LockHandle)
	if err == nil {
		unlocked = true
	} else {
		// Left to the deferred release, which retries detached from ctx.
		unlockRetried = true
	}
	if err != nil {
		result.Message = fmt.Sprintf("Source updated but unlock failed: %v", err)
		return result, nil
	}

	// 8. Activate (for class includes, activate the parent class)
	activateURL := objectURL
	activateName := result.ObjectName
	if isClassInclude && parentClassURL != "" && className != "" {
		activateURL = parentClassURL
		activateName = className
	}
	activation, err := c.Activate(ctx, activateURL, activateName)
	if err != nil {
		result.Message = fmt.Sprintf("Source updated but activation failed: %v", err)
		return result, nil
	}
	result.Activation = activation
	if !activation.Success {
		// The write went through, the activation did not: say so instead of
		// reporting an activated object that is still inactive.
		result.Message = fmt.Sprintf("Source updated but activation failed: %s",
			strings.Join(activation.ProblemLines(), "; "))
		return result, nil
	}
	if opts.ExpectedSourceHash != "" {
		result.TargetSourceHash = SourceHash(newSource)
		resp, verifyErr := c.transport.Request(ctx, sourceURL, &RequestOptions{
			Method: "GET", Accept: "text/plain",
		})
		if verifyErr != nil {
			result.Message = fmt.Sprintf("Source was written and activated, but post-write verification could not read it: %v. Do not retry blindly.", verifyErr)
			return result, nil
		}
		result.VerifiedSourceHash = SourceHash(string(resp.Body))
		if result.VerifiedSourceHash != result.TargetSourceHash {
			result.Message = fmt.Sprintf("Source was written and activated, but post-write verification differs (target %s, actual %s). Do not retry blindly.", result.TargetSourceHash, result.VerifiedSourceHash)
			return result, nil
		}
	}

	result.Success = true
	// Warnings no longer stop the write, so the message has to carry them —
	// otherwise the only trace is a field the caller may not read, and a
	// warning nobody sees is the thing the old block was trying to prevent.
	warned := ""
	if n := len(result.SyntaxWarnings); n > 0 {
		warned = fmt.Sprintf(" (%d syntax warning(s): see syntaxWarnings)", n)
	}
	if opts.Method != "" {
		result.Message = fmt.Sprintf("Successfully edited method %s and activated %s%s", opts.Method, result.ObjectName, warned)
	} else if opts.ReplaceAll {
		result.Message = fmt.Sprintf("Successfully replaced %d occurrences and activated %s%s", result.MatchCount, result.ObjectName, warned)
	} else {
		result.Message = fmt.Sprintf("Successfully edited and activated %s%s", result.ObjectName, warned)
	}
	return result, nil
}

// lowerASCII lowercases A-Z only. Unlike strings.ToLower it never changes the
// byte length, so an index found in the result is valid in the input.
func lowerASCII(s string) string {
	b := []byte(s)
	for i, c := range b {
		if 'A' <= c && c <= 'Z' {
			b[i] = c + ('a' - 'A')
		}
	}
	return string(b)
}
