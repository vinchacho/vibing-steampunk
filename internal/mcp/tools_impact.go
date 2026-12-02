package mcp

import "github.com/mark3labs/mcp-go/mcp"

// confirmParam is the shared optional `confirm` parameter, registered on every
// tool that can surface an *adt.ImpactBlockedError (all such tools funnel into
// the primitive-gated UpdateSource / UpdateClassInclude / DeleteObject paths).
// Handlers thread it via applyImpactConfirm (server.go). Fork feature.
func confirmParam() mcp.ToolOption {
	return mcp.WithString("confirm",
		mcp.Description("Impact-gate confirmation token from a prior blocked attempt (impact-confirm-...). Retry the identical call with this set."),
	)
}
