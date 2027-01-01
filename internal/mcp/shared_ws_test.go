package mcp

import (
	"context"
	"errors"
	"net/http"
	"net/http/httptest"
	"strings"
	"sync"
	"sync/atomic"
	"testing"
	"time"

	"github.com/gorilla/websocket"
	"github.com/mark3labs/mcp-go/mcp"
)

// fakeZADTVSP answers every request with success, and counts connections.
type fakeZADTVSP struct {
	*httptest.Server
	opened, open atomic.Int64
	refuse       atomic.Bool
	hold         chan struct{} // when set, a job status waits for it
	polled       chan struct{} // gets a value when a job status is asked for

	mu     sync.Mutex
	starts []any // the params of each AMDP start
}

func newFakeZADTVSP(t *testing.T) *fakeZADTVSP {
	t.Helper()
	f := &fakeZADTVSP{polled: make(chan struct{}, 100)}
	up := websocket.Upgrader{}
	f.Server = httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		if r.Header.Get("Upgrade") == "" {
			w.WriteHeader(http.StatusForbidden)
			return
		}
		f.opened.Add(1)
		time.Sleep(20 * time.Millisecond) // long enough for the others to arrive
		if f.refuse.Load() {
			w.WriteHeader(http.StatusForbidden)
			return
		}
		c, err := up.Upgrade(w, r, nil)
		if err != nil {
			return
		}
		f.open.Add(1)
		defer f.open.Add(-1)
		defer c.Close()
		_ = c.WriteJSON(map[string]any{"id": "welcome", "success": true, "data": map[string]any{"session": "S1"}})
		for {
			var req map[string]any
			if c.ReadJSON(&req) != nil {
				return
			}
			if req["domain"] == "amdp" && req["action"] == "start" {
				f.mu.Lock()
				f.starts = append(f.starts, req["params"])
				f.mu.Unlock()
			}
			if req["action"] == "getJobStatus" {
				f.polled <- struct{}{}
				if f.hold != nil {
					<-f.hold
				}
			}
			_ = c.WriteJSON(map[string]any{"id": req["id"], "success": true, "data": map[string]any{
				"report": "ZDEMO", "jobname": "ZDEMO", "jobcount": "1", "status": "finished", "session_id": "A1",
			}})
		}
	}))
	t.Cleanup(f.Close)
	return f
}

func (f *fakeZADTVSP) server() *Server {
	return NewServer(&Config{BaseURL: f.URL, Username: "TESTUSER", Password: "x", Client: "100", Language: "EN", Mode: "hyperfocused"})
}

func (f *fakeZADTVSP) waitOpen(t *testing.T, want int64) {
	t.Helper()
	for deadline := time.Now().Add(3 * time.Second); f.open.Load() != want; time.Sleep(5 * time.Millisecond) {
		if time.Now().After(deadline) {
			t.Fatalf("%d connections are open, want %d", f.open.Load(), want)
		}
	}
}

func toolArgs(args map[string]any) mcp.CallToolRequest {
	var r mcp.CallToolRequest
	r.Params.Arguments = args
	return r
}

type toolHandler func(context.Context, mcp.CallToolRequest) (*mcp.CallToolResult, error)

func atOnce(n int, f func()) {
	var wg sync.WaitGroup
	for range n {
		wg.Go(f)
	}
	wg.Wait()
}

func TestParallelCallsShareOneConnection(t *testing.T) {
	f := newFakeZADTVSP(t)
	s := f.server()
	for name, h := range map[string]toolHandler{"RunReport": s.handleRunReport, "CallRFC": s.handleCallRFC} {
		before := f.opened.Load()
		atOnce(20, func() {
			res, err := h(context.Background(), toolArgs(map[string]any{"report": "ZDEMO", "function": "Z_DEMO"}))
			if err != nil || res.IsError {
				t.Errorf("%s: %v %+v", name, err, res)
			}
		})
		if n := f.opened.Load() - before; n != 1 {
			t.Errorf("%s: 20 calls opened %d connections, want 1", name, n)
		}
	}
}

// Repeated by every waiting call, a refused logon would lock the account.
func TestParallelCallsShareARefusal(t *testing.T) {
	f := newFakeZADTVSP(t)
	f.refuse.Store(true)
	s := f.server()
	atOnce(20, func() {
		res, err := s.handleRunReport(context.Background(), toolArgs(map[string]any{"report": "ZDEMO"}))
		if err != nil || !res.IsError {
			t.Errorf("the server refuses every connection: %v %+v", err, res)
		}
	})
	if n := f.opened.Load(); n >= 20 {
		t.Errorf("20 waiting calls made %d logons", n)
	}
	f.refuse.Store(false)
	if res, _ := s.handleRunReport(context.Background(), toolArgs(map[string]any{"report": "ZDEMO"})); res.IsError {
		t.Errorf("no new attempt after a refusal: %+v", res)
	}
}

func TestStoppingAMDPLeavesARunningReportAlone(t *testing.T) {
	f := newFakeZADTVSP(t)
	f.hold = make(chan struct{})
	s := f.server()
	ctx := context.Background()
	if res, _ := s.handleAMDPDebuggerStart(ctx, toolArgs(nil)); res.IsError {
		t.Fatalf("start: %+v", res)
	}
	report := make(chan *mcp.CallToolResult, 1)
	go func() {
		res, _ := s.handleRunReport(ctx, toolArgs(map[string]any{"report": "ZDEMO"}))
		report <- res
	}()
	<-f.polled
	if res, _ := s.handleAMDPDebuggerStop(ctx, toolArgs(nil)); res.IsError {
		t.Fatalf("stop: %+v", res)
	}
	f.waitOpen(t, 1)
	close(f.hold)
	select {
	case res := <-report:
		if res.IsError {
			t.Fatalf("the report failed when the AMDP session stopped: %+v", res)
		}
	case <-time.After(5 * time.Second):
		t.Fatal("the report never came back")
	}
}

func TestParallelAMDPStartsKeepOneSession(t *testing.T) {
	f := newFakeZADTVSP(t)
	s := f.server()
	var started atomic.Int64
	atOnce(10, func() {
		if res, _ := s.handleAMDPDebuggerStart(context.Background(), toolArgs(nil)); !res.IsError {
			started.Add(1)
		}
	})
	if started.Load() != 1 {
		t.Errorf("%d starts succeeded, want 1", started.Load())
	}
	f.waitOpen(t, 1)
	atOnce(10, func() {
		if res, _ := s.handleAMDPDebuggerStop(context.Background(), toolArgs(nil)); res.IsError {
			t.Errorf("stop: %+v", res)
		}
	})
	f.waitOpen(t, 0)
}

type fakeConn struct {
	connect func(context.Context) error
	up      atomic.Bool
}

func (c *fakeConn) Connect(ctx context.Context) error {
	err := c.connect(ctx)
	c.up.Store(err == nil)
	return err
}
func (c *fakeConn) IsConnected() bool { return c.up.Load() }
func (c *fakeConn) Close() error      { c.up.Store(false); return nil }

func TestSharedWSWaiters(t *testing.T) {
	var shared sharedWS[*fakeConn]
	entered := make(chan struct{})
	ok := func() *fakeConn { return &fakeConn{connect: func(context.Context) error { return nil }} }
	first, cancelFirst := context.WithCancel(context.Background())
	defer cancelFirst()
	firstErr := make(chan error, 1)
	go func() {
		_, err := shared.get(first, func() *fakeConn {
			return &fakeConn{connect: func(ctx context.Context) error { close(entered); <-ctx.Done(); return ctx.Err() }}
		})
		firstErr <- err
	}()
	<-entered

	// A waiting call can give up on its own.
	gone, cancel := context.WithCancel(context.Background())
	cancel()
	if _, err := shared.get(gone, ok); !errors.Is(err, context.Canceled) {
		t.Fatalf("a cancelled waiter got %v", err)
	}

	// The connecting call giving up is not the others' failure.
	waiter := make(chan error, 1)
	go func() { _, err := shared.get(context.Background(), ok); waiter <- err }()
	cancelFirst()
	if err := <-firstErr; !errors.Is(err, context.Canceled) {
		t.Fatalf("the first call got %v", err)
	}
	if err := <-waiter; err != nil {
		t.Fatalf("the waiting call failed with the first one: %v", err)
	}

	// A lost connection is replaced.
	old, _ := shared.get(context.Background(), ok)
	_ = old.Close()
	if again, err := shared.get(context.Background(), ok); err != nil || again == old || !again.IsConnected() {
		t.Fatalf("after a lost connection: %v %v", again, err)
	}
}

func TestCallsWithoutAnAMDPSessionSaySo(t *testing.T) {
	s := newFakeZADTVSP(t).server()
	res, _ := s.handleAMDPGetVariables(context.Background(), toolArgs(nil))
	if text := res.Content[0].(mcp.TextContent).Text; !res.IsError || !strings.Contains(text, "No active AMDP session") {
		t.Fatalf("%v %s", res.IsError, text)
	}
}
