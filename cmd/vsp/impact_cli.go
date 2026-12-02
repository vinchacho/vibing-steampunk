package main

// Impact-gated writes (fork feature) — CLI side: flag validation, the
// flag > environment > system-profile resolution for subcommands, the
// --confirm-impact token flag, and the advisory summary line.

import (
	"context"
	"fmt"
	"os"
	"strings"

	"github.com/spf13/cobra"
	"github.com/vinchacho/vibing-steampunk/pkg/adt"
)

// validateImpactConfig normalizes and validates the impact gate settings
// resolved from flags and environment (SAP_IMPACT_GATE / SAP_IMPACT_THRESHOLD).
// Called from the root PersistentPreRunE so every subcommand inherits it, and
// again by the MCP server after resolveConfig has read the environment.
func validateImpactConfig() error {
	gate, err := adt.NormalizeImpactGate(cfg.ImpactGate)
	if err != nil {
		return err
	}
	cfg.ImpactGate = gate

	threshold, err := adt.NormalizeImpactThreshold(cfg.ImpactThreshold)
	if err != nil {
		return err
	}
	cfg.ImpactThreshold = threshold
	return nil
}

// resolveImpactSettings picks the impact gate and threshold for a CLI
// subcommand, by the same precedence resolveAllowTransportableEdits uses:
// an explicit flag, then SAP_IMPACT_GATE / SAP_IMPACT_THRESHOLD, then the
// system's .vsp.json profile, then the defaults (off / high). Every value is
// normalized; an invalid one is an error rather than a silently ungated run.
func resolveImpactSettings(cmd *cobra.Command, configuredGate, configuredThreshold string) (string, string, error) {
	gate, err := resolveImpactSetting(cmd, "impact-gate", "SAP_IMPACT_GATE", configuredGate, adt.NormalizeImpactGate)
	if err != nil {
		return "", "", err
	}
	threshold, err := resolveImpactSetting(cmd, "impact-threshold", "SAP_IMPACT_THRESHOLD", configuredThreshold, adt.NormalizeImpactThreshold)
	if err != nil {
		return "", "", err
	}
	return gate, threshold, nil
}

func resolveImpactSetting(cmd *cobra.Command, flagName, envName, configured string, normalize func(string) (string, error)) (string, error) {
	raw := configured
	source := ".vsp.json"
	if v, ok := os.LookupEnv(envName); ok && strings.TrimSpace(v) != "" {
		raw, source = v, envName
	}
	// A command built without the root's persistent flags (tests, embedded
	// callers) has no flag to consult; the environment and config still apply.
	if flag := cmd.Flags().Lookup(flagName); flag != nil && flag.Changed {
		raw, source = flag.Value.String(), "--"+flagName
	}
	value, err := normalize(raw)
	if err != nil {
		return "", fmt.Errorf("%s: %w", source, err)
	}
	return value, nil
}

// confirmImpactFlagHelp documents the process-lifetime caveat: impact tokens
// are minted and kept in the refusing process's memory, so a one-shot CLI run
// (a fresh process) can never present a token that a previous run issued.
const confirmImpactFlagHelp = "Impact-gate confirmation token (impact-confirm-...) from a prior blocked attempt. The token store is per-process, so in today's one-shot CLI usage a fresh run can never redeem a token issued by a previous run — the flag exists for interface parity and a future long-running serve mode. Under a block-mode gate, lower --impact-gate for the invocation instead."

// addConfirmImpactFlag registers --confirm-impact on write commands.
func addConfirmImpactFlag(cmds ...*cobra.Command) {
	for _, c := range cmds {
		c.Flags().String("confirm-impact", "", confirmImpactFlagHelp)
	}
}

// withConfirmImpact wraps ctx with the --confirm-impact token when set.
func withConfirmImpact(ctx context.Context, cmd *cobra.Command) context.Context {
	if token, _ := cmd.Flags().GetString("confirm-impact"); token != "" {
		return adt.WithImpactConfirm(ctx, token)
	}
	return ctx
}

// formatImpactLine renders the one-line blast-radius summary attached to
// write results when --impact-gate is advise or block. Empty for nil.
func formatImpactLine(impact *adt.ImpactSummary) string {
	if impact == nil {
		return ""
	}
	if !impact.Available {
		return fmt.Sprintf("impact: %s — where-used unavailable (%s)", impact.Risk, impact.Unavailable)
	}
	return fmt.Sprintf("impact: %s — %d callers across %d packages", impact.Risk, impact.Callers, len(impact.Packages))
}

// printImpactLine writes the impact summary line to stderr, if any.
func printImpactLine(impact *adt.ImpactSummary) {
	if line := formatImpactLine(impact); line != "" {
		fmt.Fprintln(os.Stderr, line)
	}
}
