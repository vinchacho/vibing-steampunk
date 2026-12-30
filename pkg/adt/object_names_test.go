package adt

import (
	"context"
	"io"
	"net/http"
	"net/http/httptest"
	"slices"
	"strings"
	"sync"
	"testing"
)

func TestEscapeObjectNameEscapesOnce(t *testing.T) {
	for in, want := range map[string]string{
		"ZCL_DEMO":             "ZCL_DEMO",
		"$TMP":                 "$TMP",
		"/DMO/CL_FLIGHT":       "%2FDMO%2FCL_FLIGHT",
		"%2FDMO%2FCL_FLIGHT":   "%2FDMO%2FCL_FLIGHT",
		"%2fdmo%2fcl_flight":   "%2Fdmo%2Fcl_flight",
		"%252FDMO%252FCL_DEMO": "%252FDMO%252FCL_DEMO", // escaped twice is nobody's name
	} {
		if got := EscapeObjectName(in); got != want {
			t.Errorf("%s: %s, want %s", in, got, want)
		}
	}
}

// wireLog answers everything with route and keeps the paths as sent.
func wireLog(t *testing.T, route http.HandlerFunc, opts ...Option) (*Client, func() []string) {
	t.Helper()
	var mu sync.Mutex
	var sent []string
	srv := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		mu.Lock()
		sent = append(sent, r.Method+" "+r.URL.EscapedPath())
		mu.Unlock()
		w.Header().Set("X-CSRF-Token", "TOKEN")
		route(w, r)
	}))
	t.Cleanup(srv.Close)
	cfg := NewConfig(srv.URL, "TESTUSER", "secret", opts...)
	return NewClientWithTransport(cfg, NewTransport(cfg)), func() []string {
		mu.Lock()
		defer mu.Unlock()
		return slices.Clone(sent)
	}
}

func TestReadsAcceptARawOrAnEscapedName(t *testing.T) {
	ctx := context.Background()
	source := func(kind string) func(*Client, string) {
		return func(c *Client, n string) { _, _ = c.GetSource(ctx, kind, n, nil) }
	}
	for name, tc := range map[string]struct {
		call func(*Client, string)
		want string
	}{
		"class":        {func(c *Client, n string) { _, _ = c.GetClass(ctx, n) }, "/oo/classes/%2FDMO%2FDEMO/source/main"},
		"methods":      {func(c *Client, n string) { _, _ = c.GetClassMethods(ctx, n) }, "/oo/classes/%2FDMO%2FDEMO/objectstructure"},
		"source CLAS":  {source("CLAS"), "/oo/classes/%2FDMO%2FDEMO/source/main"},
		"source PROG":  {source("PROG"), "/programs/programs/%2FDMO%2FDEMO/source/main"},
		"source INTF":  {source("INTF"), "/oo/interfaces/%2FDMO%2FDEMO/source/main"},
		"source DDLS":  {source("DDLS"), "/ddic/ddl/sources/%2FDMO%2FDEMO/source/main"},
		"table":        {func(c *Client, n string) { _, _ = c.GetTable(ctx, n) }, "/ddic/tables/%2FDMO%2FDEMO/source/main"},
		"data element": {func(c *Client, n string) { _, _ = c.GetTypeInfo(ctx, n) }, "/ddic/dataelements/%2FDMO%2FDEMO"},
	} {
		for _, n := range []string{"/DMO/DEMO", "%2FDMO%2FDEMO", "%2fdmo%2fdemo"} {
			c, sent := wireLog(t, func(w http.ResponseWriter, _ *http.Request) { _, _ = io.WriteString(w, "source") })
			tc.call(c, n)
			if got := sent(); len(got) == 0 || !strings.EqualFold(got[0], "GET /sap/bc/adt"+tc.want) {
				t.Errorf("%s %s: sent %v, want %s first", name, n, got, tc.want)
			}
		}
	}
}

func TestCreateTableLocksTheNamespacedTable(t *testing.T) {
	c, sent := wireLog(t, func(w http.ResponseWriter, r *http.Request) {
		if r.URL.Query().Get("_action") == "LOCK" {
			w.WriteHeader(http.StatusForbidden) // far enough
		}
	})
	err := c.CreateTable(context.Background(), CreateTableOptions{Name: "/DMO/ZDEMO", Description: "demo", Package: "$TMP",
		Fields: []TableField{{Name: "ID", Type: "CHAR10", IsKey: true}}})
	if err == nil {
		t.Fatal("the lock was refused")
	}
	if got := sent(); !slices.Contains(got, "POST /sap/bc/adt/ddic/tables/%2Fdmo%2Fzdemo") {
		t.Fatalf("sent %v (%v)", got, err)
	}
}

func TestEditSourceAcceptsTheFullAddressOfAClassInclude(t *testing.T) {
	const include = "/sap/bc/adt/oo/classes/zcl_demo/includes/testclasses"
	for _, url := range []string{include, include + "/source/main"} {
		c, sent := wireLog(t, func(w http.ResponseWriter, _ *http.Request) { _, _ = io.WriteString(w, "other") })
		res, err := c.EditSourceWithOptions(context.Background(), url, "absent", "x", &EditSourceOptions{})
		if err != nil {
			t.Fatal(err)
		}
		if got := sent(); len(got) != 1 || got[0] != "GET "+include || res.ObjectURL != include {
			t.Errorf("%s: sent %v for %s", url, got, res.ObjectURL)
		}
	}
}

// Escaping must not become a way around the package allowlist: a name in
// either form is judged by the package of the object it names, and a name
// built to climb out of its segment is refused. Nothing is written.
func TestObjectNamesDoNotPassThePackageGate(t *testing.T) {
	for _, n := range []string{
		"/DMO/CL_DEMO", "%2FDMO%2FCL_DEMO", "%2fdmo%2fcl_demo", "%252FDMO%252FCL_DEMO",
		"ZCL_OK/../CL_DEMO", "ZCL_OK%2F..%2FCL_DEMO", "%2e%2e%2fCL_DEMO", "ZCL_OK%3Fx", "ZCL_OK%23x",
	} {
		for _, mode := range []WriteSourceMode{WriteModeUpdate, WriteModeUpsert, WriteModeCreate} {
			c, sent := wireLog(t, func(w http.ResponseWriter, r *http.Request) {
				if strings.Contains(r.URL.Path, "informationsystem/search") {
					_, _ = io.WriteString(w, searchXMLFor("/sap/bc/adt/oo/classes/%2fdmo%2fcl_demo", "/DMO/CL_DEMO", "/DMO/FLIGHT"))
					return
				}
				_, _ = io.WriteString(w, "CLASS demo.")
			}, WithSafety(SafetyConfig{AllowedPackages: []string{"ZOK"}}))
			res, err := c.WriteSource(context.Background(), "CLAS", n, "CLASS demo.", &WriteSourceOptions{Mode: mode, Package: "/DMO/FLIGHT"})
			if err == nil && res.Success {
				t.Errorf("%s (%s): written", n, mode)
			}
			for _, s := range sent() {
				if strings.HasPrefix(s, "PUT ") || (strings.HasPrefix(s, "POST ") && !strings.Contains(s, "/checkruns")) {
					t.Errorf("%s (%s): sent %s", n, mode, s)
				}
			}
		}
	}
}

// A create that fails is cleaned up by address. Were the escaped spelling sent
// in the body and decoded in the address, SAP would refuse the odd name and the
// cleanup would delete the object that already has the real one.
func TestFailedCreateNeverDeletesAnExistingObject(t *testing.T) {
	ctx := context.Background()
	for name, create := range map[string]func(*Client, string) error{
		"object": func(c *Client, n string) error {
			return c.CreateObject(ctx, CreateObjectOptions{ObjectType: ObjectTypeClass, Name: n, Description: "demo", PackageName: "$TMP"})
		},
		"table": func(c *Client, n string) error {
			return c.CreateTable(ctx, CreateTableOptions{Name: n, Description: "demo", Package: "$TMP",
				Fields: []TableField{{Name: "ID", Type: "CHAR10", IsKey: true}}})
		},
		"function module": func(c *Client, n string) error {
			_, err := c.CreateFunctionModule(ctx, CreateFunctionModuleOptions{Name: n, Group: "%2FDMO%2FGROUP", Description: "demo", PackageName: "$TMP"})
			return err
		},
	} {
		for _, n := range []string{"/DMO/DEMO", "%2FDMO%2FDEMO", "%2fdmo%2fdemo", "%252FDMO%252FDEMO"} {
			var mu sync.Mutex
			var harm []string
			c, sent := wireLog(t, func(w http.ResponseWriter, r *http.Request) {
				if r.Method == http.MethodDelete || r.Method == http.MethodPut || r.URL.Query().Get("_action") != "" {
					mu.Lock()
					harm = append(harm, r.Method+" "+r.URL.String())
					mu.Unlock()
				}
				if r.Method != http.MethodPost {
					return // it exists
				}
				body, _ := io.ReadAll(r.Body)
				if strings.Contains(string(body), `adtcore:name="/DMO/DEMO"`) {
					w.WriteHeader(http.StatusBadRequest)
					_, _ = io.WriteString(w, "ExceptionResourceAlreadyExists: /DMO/DEMO already exists")
					return
				}
				w.WriteHeader(http.StatusInternalServerError)
				_, _ = io.WriteString(w, "invalid name")
			})
			if err := create(c, n); err == nil {
				t.Errorf("%s %s: created", name, n)
			}
			if len(harm) != 0 {
				t.Errorf("%s %s: touched the existing object: %v", name, n, harm)
			}
			if strings.Contains(n, "%25") && len(sent()) != 0 {
				t.Errorf("%s %s: sent %v", name, n, sent())
			}
		}
	}
}
