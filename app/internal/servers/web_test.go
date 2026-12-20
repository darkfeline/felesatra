package servers

import (
	"net/http"
	"net/http/httptest"
	"os"
	"path/filepath"
	"testing"
)

func newTestSiteDir(t *testing.T) string {
	t.Helper()
	dir := t.TempDir()
	files := map[string]string{
		"index.html":                 "root index",
		"404.html":                   "custom 404",
		"about.html":                 "about page",
		"robots.txt":                 "User-agent: *",
		"daily/index.html":           "daily index",
		"daily/2023/index.html":      "daily 2023 index",
		"daily/2023/2023-01-02.html": "daily 2023-01-02",
		"both.html":                  "both file",
		"both/index.html":            "both index",
		"日本語/index.html":             "jp index",
	}
	for rel, content := range files {
		full := filepath.Join(dir, filepath.FromSlash(rel))
		if err := os.MkdirAll(filepath.Dir(full), 0o755); err != nil {
			t.Fatalf("mkdir %s: %v", full, err)
		}
		if err := os.WriteFile(full, []byte(content), 0o644); err != nil {
			t.Fatalf("write %s: %v", full, err)
		}
	}
	if err := os.Mkdir(filepath.Join(dir, "empty"), 0o755); err != nil {
		t.Fatalf("mkdir empty: %v", err)
	}
	return dir
}

type serverTestCase struct {
	name       string
	target     string
	wantStatus int
	wantBody   string
	wantLoc    string
	wantCT     string
}

func runServerCases(t *testing.T, h http.Handler, tests []serverTestCase) {
	t.Helper()
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			req := httptest.NewRequest(http.MethodGet, tc.target, nil)
			rec := httptest.NewRecorder()
			h.ServeHTTP(rec, req)

			if rec.Code != tc.wantStatus {
				t.Fatalf("status = %d, want %d (body: %q, location: %q)", rec.Code, tc.wantStatus, rec.Body.String(), rec.Header().Get("Location"))
			}
			if tc.wantLoc != "" {
				if got := rec.Header().Get("Location"); got != tc.wantLoc {
					t.Errorf("Location = %q, want %q", got, tc.wantLoc)
				}
			}
			if tc.wantBody != "" {
				if got := rec.Body.String(); got != tc.wantBody {
					t.Errorf("body = %q, want %q", got, tc.wantBody)
				}
			}
			if tc.wantCT != "" {
				if got := rec.Header().Get("Content-Type"); got != tc.wantCT {
					t.Errorf("Content-Type = %q, want %q", got, tc.wantCT)
				}
			}
		})
	}
}

func TestQuartzServer(t *testing.T) {
	h := quartzServer{pageServer{fs: http.Dir(newTestSiteDir(t))}}

	runServerCases(t, h, []serverTestCase{
		{
			name:       "root index",
			target:     "/",
			wantStatus: http.StatusOK,
			wantBody:   "root index",
		},
		{
			name:       "nested dir with trailing slash",
			target:     "/daily/2023/",
			wantStatus: http.StatusOK,
			wantBody:   "daily 2023 index",
		},
		{
			name:       "nested dir without trailing slash redirects",
			target:     "/daily/2023",
			wantStatus: http.StatusPermanentRedirect,
			wantLoc:    "/daily/2023/",
		},
		{
			name:       "nested dir without trailing slash preserves query",
			target:     "/daily/2023?foo=bar",
			wantStatus: http.StatusPermanentRedirect,
			wantLoc:    "/daily/2023/?foo=bar",
		},
		{
			name:       "dir with trailing slash",
			target:     "/daily/",
			wantStatus: http.StatusOK,
			wantBody:   "daily index",
		},
		{
			name:       "dir without trailing slash redirects",
			target:     "/daily",
			wantStatus: http.StatusPermanentRedirect,
			wantLoc:    "/daily/",
		},
		{
			name:       "page without extension",
			target:     "/daily/2023/2023-01-02",
			wantStatus: http.StatusOK,
			wantBody:   "daily 2023-01-02",
		},
		{
			name:       "page with trailing slash redirects",
			target:     "/daily/2023/2023-01-02/",
			wantStatus: http.StatusPermanentRedirect,
			wantLoc:    "/daily/2023/2023-01-02",
		},
		{
			name:       "about without extension",
			target:     "/about",
			wantStatus: http.StatusOK,
			wantBody:   "about page",
		},
		{
			name:       "about with trailing slash redirects",
			target:     "/about/",
			wantStatus: http.StatusPermanentRedirect,
			wantLoc:    "/about",
		},
		{
			name:       "about.html direct",
			target:     "/about.html",
			wantStatus: http.StatusOK,
			wantBody:   "about page",
		},
		{
			name:       "about.html with trailing slash handles ENOTDIR",
			target:     "/about.html/",
			wantStatus: http.StatusPermanentRedirect,
			wantLoc:    "/about.html",
		},
		{
			name:       "robots.txt direct",
			target:     "/robots.txt",
			wantStatus: http.StatusOK,
			wantBody:   "User-agent: *",
		},
		{
			name:       "robots.txt with trailing slash redirects",
			target:     "/robots.txt/",
			wantStatus: http.StatusPermanentRedirect,
			wantLoc:    "/robots.txt",
		},
		{
			name:       "robots.txt subpath handles ENOTDIR",
			target:     "/robots.txt/sub",
			wantStatus: http.StatusNotFound,
			wantBody:   "custom 404",
			wantCT:     "text/html; charset=utf-8",
		},
		{
			name:       "empty dir without trailing slash returns 404",
			target:     "/empty",
			wantStatus: http.StatusNotFound,
			wantBody:   "custom 404",
			wantCT:     "text/html; charset=utf-8",
		},
		{
			name:       "empty dir with trailing slash returns 404",
			target:     "/empty/",
			wantStatus: http.StatusNotFound,
			wantBody:   "custom 404",
			wantCT:     "text/html; charset=utf-8",
		},
		{
			name:       "missing without trailing slash returns 404",
			target:     "/missing",
			wantStatus: http.StatusNotFound,
			wantBody:   "custom 404",
			wantCT:     "text/html; charset=utf-8",
		},
		{
			name:       "missing with trailing slash returns 404",
			target:     "/missing/",
			wantStatus: http.StatusNotFound,
			wantBody:   "custom 404",
			wantCT:     "text/html; charset=utf-8",
		},
		{
			name:       "both html file preferred without trailing slash",
			target:     "/both",
			wantStatus: http.StatusOK,
			wantBody:   "both file",
		},
		{
			name:       "both dir index preferred with trailing slash",
			target:     "/both/",
			wantStatus: http.StatusOK,
			wantBody:   "both index",
		},
		{
			name:       "non-ASCII dir redirect encodes location",
			target:     "/日本語",
			wantStatus: http.StatusPermanentRedirect,
			wantLoc:    "/%E6%97%A5%E6%9C%AC%E8%AA%9E/",
		},
	})

	t.Run("missing without 404.html uses http.NotFound", func(t *testing.T) {
		h2 := quartzServer{pageServer{fs: http.Dir(t.TempDir())}}
		req := httptest.NewRequest(http.MethodGet, "/missing", nil)
		rec := httptest.NewRecorder()
		h2.ServeHTTP(rec, req)

		if rec.Code != http.StatusNotFound {
			t.Fatalf("status = %d, want %d", rec.Code, http.StatusNotFound)
		}
		if got := rec.Body.String(); got != "404 page not found\n" {
			t.Errorf("body = %q, want %q", got, "404 page not found\n")
		}
	})
}

func TestPageServer(t *testing.T) {
	h := pageServer{fs: http.Dir(newTestSiteDir(t))}

	runServerCases(t, h, []serverTestCase{
		{
			name:       "root index",
			target:     "/",
			wantStatus: http.StatusOK,
			wantBody:   "root index",
		},
		{
			name:       "about without extension",
			target:     "/about",
			wantStatus: http.StatusOK,
			wantBody:   "about page",
		},
		{
			name:       "about with trailing slash redirects",
			target:     "/about/",
			wantStatus: http.StatusPermanentRedirect,
			wantLoc:    "/about",
		},
		{
			name:       "about with trailing slash preserves query",
			target:     "/about/?foo=bar",
			wantStatus: http.StatusPermanentRedirect,
			wantLoc:    "/about?foo=bar",
		},
		{
			name:       "missing with trailing slash redirects",
			target:     "/missing/",
			wantStatus: http.StatusPermanentRedirect,
			wantLoc:    "/missing",
		},
		{
			name:       "dir with trailing slash redirects",
			target:     "/daily/2023/",
			wantStatus: http.StatusPermanentRedirect,
			wantLoc:    "/daily/2023",
		},
		{
			name:       "dir without trailing slash returns 404",
			target:     "/daily/2023",
			wantStatus: http.StatusNotFound,
			wantBody:   "custom 404",
			wantCT:     "text/html; charset=utf-8",
		},
		{
			name:       "empty dir without trailing slash returns 404",
			target:     "/empty",
			wantStatus: http.StatusNotFound,
			wantBody:   "custom 404",
			wantCT:     "text/html; charset=utf-8",
		},
		{
			name:       "empty dir with trailing slash redirects",
			target:     "/empty/",
			wantStatus: http.StatusPermanentRedirect,
			wantLoc:    "/empty",
		},
		{
			name:       "robots.txt direct",
			target:     "/robots.txt",
			wantStatus: http.StatusOK,
			wantBody:   "User-agent: *",
		},
		{
			name:       "robots.txt subpath handles ENOTDIR",
			target:     "/robots.txt/sub",
			wantStatus: http.StatusNotFound,
			wantBody:   "custom 404",
			wantCT:     "text/html; charset=utf-8",
		},
	})

	t.Run("missing without 404.html uses http.NotFound", func(t *testing.T) {
		h2 := pageServer{fs: http.Dir(t.TempDir())}
		req := httptest.NewRequest(http.MethodGet, "/missing", nil)
		rec := httptest.NewRecorder()
		h2.ServeHTTP(rec, req)

		if rec.Code != http.StatusNotFound {
			t.Fatalf("status = %d, want %d", rec.Code, http.StatusNotFound)
		}
		if got := rec.Body.String(); got != "404 page not found\n" {
			t.Errorf("body = %q, want %q", got, "404 page not found\n")
		}
	})
}
