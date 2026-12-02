package adt

import (
	"context"
	"errors"
	"fmt"
	"net/http"
	"net/url"
)

// --- Delete Object Operations ---

// PrepareDeleteImpact computes the advisory blast radius of deleting objectURL
// when the impact gate is active, and stashes it on the returned context as
// the origin marker for (OpDelete, objectURL), so block mode refuses at the
// delete's own gate — DeleteObject, or DeleteObjectGated's pre-lock gate —
// until confirmed with a token. Returns ctx unchanged and a nil summary when
// the gate is off, or when the local op-type policy would refuse the delete
// anyway (checkSafety is local and idempotent; the gate re-runs it to produce
// the refusal error).
func (c *Client) PrepareDeleteImpact(ctx context.Context, objectURL string) (context.Context, *ImpactSummary) {
	if !impactGateActive(&c.config.Safety) || c.checkSafety(OpDelete, "DeleteObject") != nil {
		return ctx, nil
	}
	impact := c.computeURLWriteImpact(ctx, objectURL)
	return withImpactComputed(ctx, impact, OpDelete, objectURL), impact
}

// DeleteObject deletes an ABAP object.
// objectURL is the ADT URL of the object (e.g., "/sap/bc/adt/programs/programs/ZTEST")
// lockHandle is required (from LockObject)
// transport is optional (for transportable objects)
//
// Deliberately NOT impact-gated at the primitive (unlike UpdateSource, which
// stashes its own marker in block mode). DeleteObject's markerless callers
// are error-recovery/cleanup paths — reconcileFailedCreate, ExecuteABAP's
// temp-object rollback, and RenameObject step 6 — that delete zombie or
// just-replaced objects. A block there (e.g. risk "unknown" under threshold
// "medium" while the where-used service is down) would strand those zombies
// with no caller positioned to surface the refusal or retry with a token.
// The user-facing delete entry is DeleteObjectWithResult, which computes and
// stashes the impact marker so checkImpactGate applies normally.
func (c *Client) DeleteObject(ctx context.Context, objectURL string, lockHandle string, transport string) error {
	_, err := c.deleteObject(ctx, objectURL, lockHandle, transport)
	return err
}

// DeleteResult is the structured outcome of a delete, carrying the advisory
// blast-radius summary when the impact gate is active.
type DeleteResult struct {
	Success bool           `json:"success"`
	Object  string         `json:"object"`
	Impact  *ImpactSummary `json:"impact,omitempty"`
}

// DeleteObjectWithResult deletes an existing object like DeleteObject, but
// returns a structured result that carries the advisory ImpactSummary when
// the impact gate is active. DeleteObject keeps its plain-error signature for
// the internal cleanup paths (reconcileFailedCreate, RenameObject step 6,
// workflow rollbacks) where a blast radius is meaningless — those delete
// zombie or just-replaced objects; this wrapper is the user-facing entry
// (the MCP DeleteObject tool).
//
// The impact is computed before delegating to DeleteObject, so the
// usageReferences lookup precedes the DELETE. The caller's lock was acquired
// in an earlier, separate call, and running requests in that window is not
// entirely hazard-free: the mutation gate's package-check precedent here is
// a CSRF-free GET, while the impact legs issue CSRF-bearing POSTs. If the
// cached CSRF token expires between the caller's lock call and this delete,
// the impact POST's 403-triggered refresh runs fetchCSRFToken with
// stateful=false, and SAP may bind the session stateless — failing the
// subsequent DELETE that carries the lock handle (see the warning on
// fetchCSRFToken in http.go). The case is narrow (the token must expire
// inside this window), loud (the DELETE fails with an explicit error;
// nothing is silently lost), and gate-on only. Hardening — a stateful CSRF
// fetch while a lock handle is live — is deferred to the block-mode and
// integration-test tasks. Skipped when the local op-type policy would refuse
// the delete anyway (e.g. read-only mode): checkSafety is local and
// idempotent, and DeleteObject's checkMutation re-runs the same
// OpDelete/"DeleteObject" check to produce the refusal error.
func (c *Client) DeleteObjectWithResult(ctx context.Context, objectURL string, lockHandle string, transport string) (*DeleteResult, error) {
	result := &DeleteResult{Object: objectURL}
	ctx, result.Impact = c.PrepareDeleteImpact(ctx, objectURL)
	if err := c.DeleteObject(ctx, objectURL, lockHandle, transport); err != nil {
		return nil, err
	}
	result.Success = true
	return result, nil
}

// deleteObject is DeleteObject that also says whether the lock went with the
// DELETE: lockGone is true only behind a session-holding proxy whose context
// retirement was confirmed. Everywhere else the ENQUEUE outlives the DELETE
// and the caller must UNLOCK (releaseLockAfterDelete).
func (c *Client) deleteObject(ctx context.Context, objectURL string, lockHandle string, transport string) (lockGone bool, err error) {
	transport = c.effectiveLockTransport(lockHandle, transport)
	// Unified mutation policy gate (op type + package + transport)
	if err := c.checkMutation(ctx, MutationContext{
		Op:         OpDelete,
		OpName:     "DeleteObject",
		ObjectURL:  objectURL,
		Transport:  transport,
		LockHandle: lockHandle,
	}); err != nil {
		return false, err
	}

	params := url.Values{}
	params.Set("lockHandle", lockHandle)
	if transport != "" {
		params.Set("corrNr", transport)
	}

	if _, err := c.transport.Request(ctx, objectURL, &RequestOptions{
		Method:   http.MethodDelete,
		Query:    params,
		Stateful: true, // Lock handles are session-specific — must match the session that acquired the lock (issue #88)
	}); err != nil {
		return false, fmt.Errorf("deleting object: %w", err)
	}

	// A delete consumes the handle without an UNLOCK ever being sent, which is
	// how a lock-window counter ends up permanently non-zero.
	c.noteLockClosed(lockHandle)

	// The DELETE consumed the handle, but the ENQUEUE the LOCK took lives on
	// with the stateful context. Behind a session-holding proxy that context
	// outlives the chain, and SM12 keeps showing a lock on an object that no
	// longer exists. Retire the context the way UnlockObject does.
	if c.transport.config == nil || !c.transport.config.ProxyContextIDGuard {
		return false, nil
	}
	return c.transport.retireProxyContext(ctx) == nil, nil
}

// errLockUnverified marks an UNLOCK after a DELETE whose answer neither
// releases the lock nor proves it held: see releaseLockAfterDelete.
var errLockUnverified = errors.New("the lock's release could not be verified")

// releaseLockAfterDelete releases the lock a successful deleteObject left,
// on a detached, bounded context. lockGone (a confirmed proxy context
// retirement) or an UNLOCK that SAP accepts are the only outcomes that count
// as released; every other outcome is an error.
//
// Behind the proxy, an UNLOCK answered "session gone" or "invalid lock
// handle" proves nothing either way: the proxy may have switched to a fresh
// context (a concurrent LockObject does that) while the old one, and the
// ENQUEUE in it, stays live. That answer comes back wrapped in
// errLockUnverified, for lockAdviceAfterDelete's "may still be locked".
func (c *Client) releaseLockAfterDelete(ctx context.Context, objectURL, lockHandle string, lockGone bool) error {
	if lockGone {
		return nil
	}
	err := c.releaseLockAfterFailure(ctx, objectURL, lockHandle)
	if err == nil {
		return nil
	}
	var apiErr *APIError
	if c.transport.config != nil && c.transport.config.ProxyContextIDGuard &&
		errors.As(err, &apiErr) && (apiErr.IsSessionExpired() || isInvalidLockHandle(apiErr)) {
		return fmt.Errorf("%w: %w", errLockUnverified, err)
	}
	return err
}

// lockAdviceAfterDelete is the advice for releaseLockAfterDelete's error:
// "may still be locked; check SM12" when the release could not be verified,
// the stranded-lock advice when it definitely failed.
func lockAdviceAfterDelete(objectURL string, err error) string {
	if errors.Is(err, errLockUnverified) {
		return uncertainLockAdvice(objectURL, err)
	}
	return strandedLockAdvice(objectURL, err)
}

// DeleteObjectGated deletes an object in one call, taking and releasing its
// own lock: DeleteObject's gate (read-only, operation, package whitelist,
// transportable edit) before the LOCK, then LOCK, DELETE and UNLOCK, with the
// UNLOCK sent after a successful DELETE too, because the DELETE does not
// release the ENQUEUE the LOCK took (see deleteGated). note is non-empty
// when the object was deleted but that UNLOCK failed.
func (c *Client) DeleteObjectGated(ctx context.Context, objectURL, transport string) (note string, err error) {
	note, _, err = c.deleteGated(ctx, objectURL, transport)
	return note, err
}
