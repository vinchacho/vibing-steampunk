package adt

import (
	"context"
	"errors"
	"fmt"
	"strings"
)

// This file holds the fork's class + test-include write (design:
// docs/plans/2026-12-02-class-write-integrity-design.md). It lives apart from
// workflows_source.go so an upstream sync conflicts only on the call-outs.

// syntaxCheckClassSet checks a class's main source and test include as one
// set: SAP sees both new texts, so tests that use a new main method pass.
func (c *Client) syntaxCheckClassSet(ctx context.Context, classURL, mainSource, testSource string) ([]SyntaxCheckResult, error) {
	body, err := c.postCheckRunArtifacts(ctx, classURL, []checkArtifact{
		{URI: classURL + "/source/main", Content: mainSource},
		{URI: classURL + "/includes/" + string(ClassIncludeTestClasses), Content: testSource},
	})
	if err != nil {
		return nil, err
	}
	return parseSyntaxCheckResults(body)
}

// writeClassWithTests updates a class's main source and its test include as
// one change: one check of both, one lock, both writes, one activation of the
// class, then the tests. Success means both parts are active.
//
// result arrives pre-filled by WriteSource (ObjectType, ObjectName, Mode,
// Impact); it is completed and returned.
func (c *Client) writeClassWithTests(ctx context.Context, name, mainSource, testSource, transport string, result *WriteSourceResult) (*WriteSourceResult, error) {
	name = strings.ToUpper(unescapeObjectName(name))
	objectURL := GetObjectURL(ObjectTypeClass, name, "")
	result.ObjectURL = objectURL

	// The full gate runs above the lock, so nothing inside the lock window
	// repeats the stateless package lookup (#91). WriteSource has already
	// stashed the impact marker for this class, so the include and main
	// writes below are judged once, not once each.
	ctx, err := c.gateAndMark(ctx, MutationContext{Op: OpUpdate, OpName: "WriteSource", ObjectURL: objectURL, Transport: transport})
	if err != nil {
		return nil, err
	}

	checks, err := c.syntaxCheckClassSet(ctx, objectURL, mainSource, testSource)
	if err != nil {
		result.Message = fmt.Sprintf("Syntax check failed, nothing was saved: %v", err)
		return result, nil
	}
	result.SyntaxErrors = checks
	if msg := classSetErrors(checks); msg != "" {
		result.Message = msg
		return result, nil
	}

	trPlan := c.planTransport(ctx, transport, objectURL, "")
	lock, err := c.LockObject(ctx, objectURL, "MODIFY", trPlan.lockCorrNr(transport))
	if err != nil {
		result.Message = fmt.Sprintf("Failed to lock class %s: %v", name, err)
		return result, nil
	}
	held := c.holdLock(objectURL, lock.LockHandle)
	defer held.releaseOnReturn(ctx, &result.Message)

	tr, trNote, err := c.resolveWriteTransportFor(trPlan, transport, lock.CorrNr, "WriteSource(testclasses)")
	if err != nil {
		result.Message = fmt.Sprintf("Transportable-edit check failed: %v", err)
		return result, nil
	}
	result.Transport, result.TransportNote = tr, trNote

	created, err := c.putTestIncludeCreatingIfMissing(ctx, name, testSource, lock.LockHandle, tr)
	note := ""
	if created {
		note = " (the testclasses include did not exist and was created)"
	}
	if err != nil {
		result.Message = fmt.Sprintf("Failed to write the test include of %s: %v%s", name, err, note)
		return result, nil
	}
	if err := c.UpdateSource(ctx, objectURL+"/source/main", mainSource, lock.LockHandle, tr); err != nil {
		result.Message = fmt.Sprintf("The test include was written, the main source was not: %v%s. Both stay inactive until the class is written again.", err, note)
		return result, nil
	}
	if err := held.unlock(ctx); err != nil {
		result.Message = fmt.Sprintf("Both sources were written, but unlocking %s failed: %v%s", name, err, note)
		return result, nil
	}

	activation, err := c.Activate(ctx, objectURL, name)
	result.Activation = activation
	if err != nil {
		result.Message = fmt.Sprintf("Both sources were written but the class was not activated: %v%s", err, note)
		return result, nil
	}
	if actErr := ActivationResultError(activation); actErr != nil {
		result.Message = fmt.Sprintf("Both sources were written, but %v%s", actErr, note)
		return result, nil
	}

	result.Success = true
	result.Message = fmt.Sprintf("Class %s and its test include were written and activated%s", name, note)
	flags := DefaultUnitTestFlags()
	tests, err := c.RunUnitTests(ctx, objectURL, &flags)
	switch {
	case err != nil:
		result.Message += fmt.Sprintf("; the tests could not be run: %v", err)
	case tests == nil || len(tests.Classes) == 0:
		result.TestResults = tests
		result.Message += "; the test run found no test classes (check the test include's FOR TESTING classes and the client's ABAP Unit setup)"
	default:
		result.TestResults = tests
	}
	return result, nil
}

// classSetErrors is the refusal for a class set with E, A or X messages, or ""
// when it may be written. Each message is named by the include it is in.
func classSetErrors(checks []SyntaxCheckResult) string {
	var lines []string
	for _, ch := range checks {
		if !strings.ContainsAny(ch.Severity, activationErrorTypes) {
			continue
		}
		part := "main"
		if uri := strings.ToLower(ch.URI); strings.Contains(uri, "/includes/") {
			part = uri[strings.LastIndex(uri, "/includes/")+len("/includes/"):]
			if i := strings.IndexAny(part, "/#"); i >= 0 {
				part = part[:i]
			}
		}
		lines = append(lines, fmt.Sprintf("%s line %d: %s", part, ch.Line, ch.Text))
	}
	if len(lines) == 0 {
		return ""
	}
	return fmt.Sprintf("Syntax errors in the class or its test include, nothing was saved: %s", strings.Join(lines, "; "))
}

// putTestIncludeCreatingIfMissing writes the testclasses include and creates
// it first when the PUT says it does not exist. It mirrors the create rule of
// writeClassIncludeUpdate (class_include_write.go) and is kept separate so
// that upstream file stays untouched.
func (c *Client) putTestIncludeCreatingIfMissing(ctx context.Context, name, source, lockHandle, transport string) (bool, error) {
	err := c.UpdateClassInclude(ctx, name, ClassIncludeTestClasses, source, lockHandle, transport)
	var putErr *classIncludePutError
	if err == nil || !errors.As(err, &putErr) || !testIncludeMissing(putErr.err, name) {
		return false, err
	}
	if createErr := c.CreateTestInclude(ctx, name, lockHandle, transport); createErr != nil {
		return false, fmt.Errorf("%w; creating the testclasses include also failed: %v", err, createErr)
	}
	return true, c.UpdateClassInclude(ctx, name, ClassIncludeTestClasses, source, lockHandle, transport)
}

// spliceClassMethod returns the class's main source with methodName's
// METHOD … ENDMETHOD block replaced by methodSource. The block's lines come
// from the object structure; they are only trusted when they still point at
// that method's METHOD and ENDMETHOD lines (stale line numbers: gap G6).
//
// The errors read as the method path's messages always have once their first
// letter is capitalised (see sentenceCase).
func (c *Client) spliceClassMethod(ctx context.Context, className, methodName, methodSource string) (string, error) {
	className = strings.ToUpper(className)
	methodName = strings.ToUpper(methodName)
	methods, err := c.GetClassMethods(ctx, className)
	if err != nil {
		return "", fmt.Errorf("failed to get class methods: %w", err)
	}
	var found *MethodInfo
	for i := range methods {
		if methods[i].Name == methodName {
			found = &methods[i]
			break
		}
	}
	if found == nil {
		return "", fmt.Errorf("method %s not found in class %s", methodName, className)
	}
	if found.ImplementationStart == 0 || found.ImplementationEnd == 0 {
		return "", fmt.Errorf("method %s has no implementation lines (abstract method?)", methodName)
	}
	current, err := c.GetClassSource(ctx, className)
	if err != nil {
		return "", fmt.Errorf("failed to get current class source: %w", err)
	}
	lines := strings.Split(current, "\n")
	start, end := found.ImplementationStart, found.ImplementationEnd
	if end > len(lines) || start > end {
		return "", fmt.Errorf("method line range (%d-%d) exceeds source lines (%d)", start, end, len(lines))
	}
	if err := methodBlockMatches(lines[start-1], lines[end-1], methodName); err != nil {
		return "", err
	}
	out := append([]string{}, lines[:start-1]...)
	out = append(out, strings.Split(methodSource, "\n")...)
	out = append(out, lines[end:]...)
	return strings.Join(out, "\n"), nil
}

// methodBlockMatches checks that first and last are the METHOD <name> and
// ENDMETHOD lines of one block.
func methodBlockMatches(first, last, methodName string) error {
	head := strings.Fields(strings.ToUpper(first))
	if len(head) < 2 || head[0] != "METHOD" || strings.TrimSuffix(head[1], ".") != methodName {
		return fmt.Errorf("line range of method %s does not start with METHOD %s (found %q); the class structure is stale, read the class again and retry", methodName, methodName, strings.TrimSpace(first))
	}
	if !strings.HasPrefix(strings.ToUpper(strings.TrimSpace(last)), "ENDMETHOD") {
		return fmt.Errorf("line range of method %s does not end with ENDMETHOD (found %q); the class structure is stale, read the class again and retry", methodName, strings.TrimSpace(last))
	}
	return nil
}

// sentenceCase turns an error into a result message: Go error strings start
// lower-case, WriteSource messages start with a capital.
func sentenceCase(err error) string {
	msg := err.Error()
	if msg == "" {
		return msg
	}
	return strings.ToUpper(msg[:1]) + msg[1:]
}
