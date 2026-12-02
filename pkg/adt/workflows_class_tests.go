package adt

import "context"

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
