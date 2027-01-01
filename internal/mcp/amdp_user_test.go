package mcp

import (
	"context"
	"strings"
	"testing"

	"github.com/mark3labs/mcp-go/mcp"
)

func amdpResultText(t *testing.T, res *mcp.CallToolResult) string {
	t.Helper()
	var sb strings.Builder
	for _, c := range res.Content {
		if tc, ok := c.(mcp.TextContent); ok {
			sb.WriteString(tc.Text)
		}
	}
	return sb.String()
}

func TestAMDPStartDebugsTheUserAskedFor(t *testing.T) {
	for _, tc := range []struct {
		name       string
		args       map[string]any
		user, casc string
	}{
		{"no user", nil, "TESTUSER", "FULL"},
		{"blank user", map[string]any{"user": "  "}, "TESTUSER", "FULL"},
		{"another user", map[string]any{"user": " demouser ", "cascade_mode": "NONE"}, "DEMOUSER", "NONE"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			f := newFakeZADTVSP(t)
			s := f.server()
			res, err := s.handleAMDPDebuggerStart(context.Background(), toolArgs(tc.args))
			if err != nil || res.IsError {
				t.Fatalf("start: %v %+v", err, res)
			}
			defer func() { _, _ = s.handleAMDPDebuggerStop(context.Background(), toolArgs(nil)) }()
			f.mu.Lock()
			defer f.mu.Unlock()
			if len(f.starts) != 1 {
				t.Fatalf("%d starts were sent, want 1", len(f.starts))
			}
			sent, _ := f.starts[0].(map[string]any)
			if sent["user"] != tc.user || sent["cascadeMode"] != tc.casc {
				t.Errorf("sent %v, want user %s and cascade mode %s", sent, tc.user, tc.casc)
			}
			text := amdpResultText(t, res)
			if !strings.Contains(text, tc.user) {
				t.Errorf("the answer does not name the debugged user %s:\n%s", tc.user, text)
			}
			if !strings.Contains(text, "was ended") {
				t.Errorf("the answer does not say an open session was ended:\n%s", text)
			}
		})
	}
}

// SAP cuts the name to 12 characters, which could name somebody else, so a
// name that cannot be right is refused before anything is sent.
func TestAMDPStartRefusesAnImpossibleUser(t *testing.T) {
	for name, user := range map[string]any{
		"too long": "ABCDEFGHIJKLM", "not text": 42, "quote": `A"B`, "backslash": `A\B`,
	} {
		t.Run(name, func(t *testing.T) {
			f := newFakeZADTVSP(t)
			s := f.server()
			res, _ := s.handleAMDPDebuggerStart(context.Background(), toolArgs(map[string]any{"user": user}))
			if !res.IsError {
				t.Error("the start was accepted")
			}
			if n := f.opened.Load(); n != 0 {
				t.Errorf("%d connections were opened", n)
			}
			if res, _ := s.handleAMDPDebuggerStart(context.Background(), toolArgs(nil)); res.IsError {
				t.Errorf("a refused start blocks the next one: %s", amdpResultText(t, res))
			}
		})
	}
}

// The start ends the debugged user's open session: not somebody else's under
// --read-only.
func TestAMDPStartUnderReadOnlyIsForOneselfOnly(t *testing.T) {
	f := newFakeZADTVSP(t)
	s := NewServer(&Config{BaseURL: f.URL, Username: "TESTUSER", Password: "x", Client: "100", Language: "EN", Mode: "hyperfocused", ReadOnly: true})
	res, _ := s.handleAMDPDebuggerStart(context.Background(), toolArgs(map[string]any{"user": "DEMOUSER"}))
	if !res.IsError || !strings.Contains(amdpResultText(t, res), "read-only") {
		t.Errorf("debugging another user was not refused: %s", amdpResultText(t, res))
	}
	if n := f.opened.Load(); n != 0 {
		t.Errorf("%d connections were opened", n)
	}
	if res, _ := s.handleAMDPDebuggerStart(context.Background(), toolArgs(map[string]any{"user": "testuser"})); res.IsError {
		t.Errorf("debugging oneself was refused: %s", amdpResultText(t, res))
	}
}
