package mcp

import (
	"context"
	"sync"
)

// wsConn is what a shared WebSocket client must offer.
type wsConn interface {
	comparable
	Connect(ctx context.Context) error
	IsConnected() bool
	Close() error
}

// sharedWS is one WebSocket client that concurrent tool calls use together.
// A caller keeps the client get returned for its whole call: reading a shared
// field again later could find it replaced, or gone.
//
// The zero value is ready to use.
type sharedWS[C wsConn] struct {
	mu      sync.Mutex
	conn    C
	attempt *wsAttempt[C]
}

type wsAttempt[C wsConn] struct {
	done      chan struct{}
	conn      C
	err       error
	abandoned bool // the caller that was connecting gave up
}

// get returns the connected client, connecting one from create if there is
// none. Callers that arrive meanwhile wait for that attempt and share its
// outcome. A refused logon is shared too: repeated by every waiting call, it
// would count toward locking the account.
func (s *sharedWS[C]) get(ctx context.Context, create func() C) (C, error) {
	var none C
	for {
		s.mu.Lock()
		if s.conn != none && s.conn.IsConnected() {
			defer s.mu.Unlock()
			return s.conn, nil
		}
		a := s.attempt
		if a == nil {
			a = &wsAttempt[C]{done: make(chan struct{})}
			s.attempt = a
			s.mu.Unlock()
			s.connect(ctx, a, create)
			return a.conn, a.err
		}
		s.mu.Unlock()

		select {
		case <-ctx.Done():
			return none, ctx.Err()
		case <-a.done:
			if !a.abandoned {
				return a.conn, a.err
			}
		}
	}
}

func (s *sharedWS[C]) connect(ctx context.Context, a *wsAttempt[C], create func() C) {
	// Deferred, so that a panic on the way does not leave the others waiting.
	a.abandoned = true
	defer func() {
		s.mu.Lock()
		if a.err == nil && !a.abandoned {
			s.conn = a.conn
		}
		s.attempt = nil
		s.mu.Unlock()
		close(a.done)
	}()

	conn := create()
	if err := conn.Connect(ctx); err != nil {
		_ = conn.Close()
		a.err = err
		a.abandoned = ctx.Err() != nil
		return
	}
	a.conn, a.abandoned = conn, false
}
