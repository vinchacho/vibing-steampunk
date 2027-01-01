// Package mcp provides the MCP server implementation for ABAP ADT tools.
// handlers_amdp.go contains handlers for AMDP (HANA) SQLScript debugging.
package mcp

import (
	"context"
	"fmt"
	"strings"
	"unicode/utf8"

	"github.com/mark3labs/mcp-go/mcp"

	"github.com/vinchacho/vibing-steampunk/pkg/adt"
)

// routeAMDPAction routes "debug" AMDP sub-actions.
func (s *Server) routeAMDPAction(ctx context.Context, action, objectType, objectName string, params map[string]any) (*mcp.CallToolResult, bool, error) {
	if action != "debug" {
		return nil, false, nil
	}
	switch objectType {
	case "AMDP_START":
		return s.callHandler(ctx, s.handleAMDPDebuggerStart, params)
	case "AMDP_RESUME":
		return s.callHandler(ctx, s.handleAMDPDebuggerResume, params)
	case "AMDP_STOP":
		return s.callHandler(ctx, s.handleAMDPDebuggerStop, params)
	case "AMDP_STEP":
		return s.callHandler(ctx, s.handleAMDPDebuggerStep, params)
	case "AMDP_GET_VARIABLES":
		return s.callHandler(ctx, s.handleAMDPGetVariables, params)
	case "AMDP_SET_BREAKPOINT":
		return s.callHandler(ctx, s.handleAMDPSetBreakpoint, params)
	case "AMDP_GET_BREAKPOINTS":
		return s.callHandler(ctx, s.handleAMDPGetBreakpoints, params)
	}
	return nil, false, nil
}

// --- AMDP (HANA) Debugger Handlers ---

// amdpDebugUser reads the user to debug; empty means the logged-on one. SAP
// cuts the name to 12 characters, which could turn it into somebody else's, so
// a name that cannot be right is refused instead of sent.
func amdpDebugUser(args map[string]any) (string, error) {
	raw, given := args["user"]
	if !given || raw == nil {
		return "", nil
	}
	user, ok := raw.(string)
	if !ok {
		return "", fmt.Errorf("user must be text, got %v", raw)
	}
	user = strings.ToUpper(strings.TrimSpace(user))
	if utf8.RuneCountInString(user) > 12 || strings.ContainsAny(user, `"\`) {
		return "", fmt.Errorf("%q is not an SAP user name", user)
	}
	return user, nil
}

func (s *Server) handleAMDPDebuggerStart(ctx context.Context, request mcp.CallToolRequest) (*mcp.CallToolResult, error) {
	user, err := amdpDebugUser(request.GetArguments())
	if err != nil {
		return newToolResultError(fmt.Sprintf("AMDPDebuggerStart: %v", err)), nil
	}
	// Starting ends the debugged user's open session, so under --read-only it
	// may only be one's own.
	if user != "" && s.config.ReadOnly && !strings.EqualFold(user, s.config.Username) {
		return newToolResultError(fmt.Sprintf("AMDPDebuggerStart: debugging another user (%s) is blocked: read-only mode enabled, and the start would end that user's open AMDP session", user)), nil
	}

	// Reserve the session first: a second start meanwhile is refused instead
	// of leaving one of the two connections open and forgotten.
	s.amdpMu.Lock()
	if s.amdpStarting || (s.amdpSess != nil && s.amdpSess.IsActive()) {
		s.amdpMu.Unlock()
		return newToolResultError("AMDP session already active. Use AMDPDebuggerStop first."), nil
	}
	s.amdpStarting = true
	stale := s.amdpSess
	s.amdpSess = nil
	s.amdpMu.Unlock()

	var started *adt.AMDPWebSocketClient
	defer func() {
		s.amdpMu.Lock()
		s.amdpSess, s.amdpStarting = started, false
		s.amdpMu.Unlock()
	}()
	if stale != nil {
		_ = stale.Close()
	}

	// Connect to ZADT_VSP WebSocket
	ws := s.adtClient.NewAMDPWebSocketClient()
	if err := ws.Connect(ctx); err != nil {
		return newToolResultError(fmt.Sprintf("AMDPDebuggerStart: WebSocket connect failed: %v", err)), nil
	}

	// Start AMDP debug session
	cascadeMode := "FULL"
	if cm, ok := request.GetArguments()["cascade_mode"].(string); ok && cm != "" {
		cascadeMode = cm
	}

	if err := ws.Start(ctx, user, cascadeMode); err != nil {
		_ = ws.Close()
		return newToolResultError(fmt.Sprintf("AMDPDebuggerStart failed: %v", err)), nil
	}
	started = ws

	var sb strings.Builder
	sb.WriteString("AMDP Debug Session Started (WebSocket via ZADT_VSP)\n\n")
	if user == "" {
		user = ws.GetUser()
	}
	if user == "" {
		user = "the logged-on user"
	}
	fmt.Fprintf(&sb, "Debugging: %s (any AMDP debug session this user already had open was ended)\n", user)
	fmt.Fprintf(&sb, "Cascade Mode: %s\n", cascadeMode)
	sb.WriteString("\nSession uses WebSocket connection to ZADT_VSP APC handler.")
	sb.WriteString("\nUse AMDPDebuggerStep, AMDPGetVariables to interact.")
	sb.WriteString("\nUse AMDPDebuggerStop to terminate the session.")

	return mcp.NewToolResultText(sb.String()), nil
}

func (s *Server) handleAMDPDebuggerResume(ctx context.Context, request mcp.CallToolRequest) (*mcp.CallToolResult, error) {
	ws, errResult := s.requireActiveAMDPSession()
	if errResult != nil {
		return errResult, nil
	}

	result, err := ws.Resume(ctx)
	if err != nil {
		return newToolResultError(fmt.Sprintf("AMDPDebuggerResume failed: %v", err)), nil
	}

	var sb strings.Builder
	sb.WriteString("AMDP Debugger Resume\n\n")

	if len(result.Events) == 0 {
		sb.WriteString("Waiting for debuggee... (no events yet)\n")
		sb.WriteString("Execute AMDP code to trigger breakpoints.\n")
	} else {
		for i, event := range result.Events {
			fmt.Fprintf(&sb, "Event %d: %s\n", i+1, event.Kind)
			if event.ContextID != "" {
				fmt.Fprintf(&sb, "  Context ID: %s\n", event.ContextID)
			}
			if event.Kind == "on_break" {
				sb.WriteString("\n=== BREAKPOINT HIT ===\n")
				if event.ABAPPosition != nil {
					fmt.Fprintf(&sb, "  ABAP Position: %s/%s line %d\n",
						event.ABAPPosition.Program,
						event.ABAPPosition.Include,
						event.ABAPPosition.Line)
				}
				if event.NativePosition != nil {
					fmt.Fprintf(&sb, "  Native Position: %s.%s line %d\n",
						event.NativePosition.Schema,
						event.NativePosition.Name,
						event.NativePosition.Line)
				}
				fmt.Fprintf(&sb, "  Variable Count: %d\n", event.VariableCount)
				fmt.Fprintf(&sb, "  Stack Depth: %d\n", event.StackDepth)
			}
			if event.Aborted {
				sb.WriteString("  Session was aborted\n")
			}
		}
	}

	return mcp.NewToolResultText(sb.String()), nil
}

func (s *Server) handleAMDPDebuggerStop(ctx context.Context, request mcp.CallToolRequest) (*mcp.CallToolResult, error) {
	// Taken out first, so that a second stop does not close it again.
	s.amdpMu.Lock()
	ws, starting := s.amdpSess, s.amdpStarting
	s.amdpSess = nil
	s.amdpMu.Unlock()
	if starting {
		return newToolResultError("The AMDP session is still starting. Stop it once AMDPDebuggerStart has answered."), nil
	}
	if ws == nil {
		return mcp.NewToolResultText("No AMDP session active."), nil
	}

	// Stop AMDP debug session, and close the connection either way
	err := ws.Stop(ctx)
	_ = ws.Close()
	if err != nil {
		return newToolResultError(fmt.Sprintf("AMDPDebuggerStop failed: %v", err)), nil
	}

	return mcp.NewToolResultText("AMDP debug session stopped. WebSocket connection closed."), nil
}

func (s *Server) handleAMDPDebuggerStep(ctx context.Context, request mcp.CallToolRequest) (*mcp.CallToolResult, error) {
	ws, errResult := s.requireActiveAMDPSession()
	if errResult != nil {
		return errResult, nil
	}

	stepType, ok := request.GetArguments()["step_type"].(string)
	if !ok || stepType == "" {
		return newToolResultError("step_type is required"), nil
	}

	// Execute step via WebSocket
	if err := ws.Step(ctx, stepType); err != nil {
		return newToolResultError(fmt.Sprintf("AMDPDebuggerStep failed: %v", err)), nil
	}

	var sb strings.Builder
	fmt.Fprintf(&sb, "Step executed: %s\n\n", stepType)
	sb.WriteString("Use AMDPDebuggerResume to check for breakpoint events.\n")

	return mcp.NewToolResultText(sb.String()), nil
}

func (s *Server) handleAMDPGetVariables(ctx context.Context, request mcp.CallToolRequest) (*mcp.CallToolResult, error) {
	ws, errResult := s.requireActiveAMDPSession()
	if errResult != nil {
		return errResult, nil
	}

	result, err := ws.GetVariables(ctx)
	if err != nil {
		return newToolResultError(fmt.Sprintf("AMDPGetVariables failed: %v", err)), nil
	}

	var sb strings.Builder
	sb.WriteString("AMDP Variables:\n\n")

	if len(result.Variables) == 0 {
		sb.WriteString("No variables available (session may not be at breakpoint)\n")
	} else {
		for _, v := range result.Variables {
			if v.Type == "table" {
				fmt.Fprintf(&sb, "  %s: [TABLE %d rows]\n", v.Name, v.Rows)
			} else {
				fmt.Fprintf(&sb, "  %s = %s (%s)\n", v.Name, v.Value, v.Type)
			}
		}
	}

	return mcp.NewToolResultText(sb.String()), nil
}

func (s *Server) handleAMDPSetBreakpoint(ctx context.Context, request mcp.CallToolRequest) (*mcp.CallToolResult, error) {
	ws, errResult := s.requireActiveAMDPSession()
	if errResult != nil {
		return errResult, nil
	}

	procName, _ := request.GetArguments()["proc_name"].(string)
	if procName == "" {
		return newToolResultError("proc_name is required"), nil
	}

	lineFloat, ok := request.GetArguments()["line"].(float64)
	if !ok {
		return newToolResultError("line is required"), nil
	}
	line := int(lineFloat)

	// Set breakpoint via WebSocket
	if err := ws.SetBreakpoint(ctx, procName, line); err != nil {
		return newToolResultError(fmt.Sprintf("AMDPSetBreakpoint failed: %v", err)), nil
	}

	return mcp.NewToolResultText(fmt.Sprintf("AMDP breakpoint set at %s line %d", procName, line)), nil
}

func (s *Server) handleAMDPGetBreakpoints(ctx context.Context, request mcp.CallToolRequest) (*mcp.CallToolResult, error) {
	ws, errResult := s.requireActiveAMDPSession()
	if errResult != nil {
		return errResult, nil
	}

	result, err := ws.GetBreakpoints(ctx)
	if err != nil {
		return newToolResultError(fmt.Sprintf("AMDPGetBreakpoints failed: %v", err)), nil
	}

	var sb strings.Builder
	sb.WriteString("AMDP Breakpoints:\n\n")

	if len(result.Breakpoints) == 0 {
		sb.WriteString("No breakpoints set.\n")
	} else {
		for i, bp := range result.Breakpoints {
			enabled := "enabled"
			if !bp.Enabled {
				enabled = "disabled"
			}
			fmt.Fprintf(&sb, "  %d. %s line %d (%s)\n", i+1, bp.ObjectName, bp.Line, enabled)
		}
	}

	return mcp.NewToolResultText(sb.String()), nil
}
