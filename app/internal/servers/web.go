package servers

import (
	"errors"
	"io"
	"io/fs"
	"log"
	"net/http"
	"net/url"
	"strings"
	"syscall"
	"time"
)

func NewWeb(f CheckFunc) http.Handler {
	m := http.NewServeMux()
	m.Handle("/private/", chain(
		http.FileServer(http.Dir("srv/www")),
		withCompress,
		withBasicAuth("yggdrasil", f),
	))
	m.Handle("/", chain(
		pageServer{fs: http.Dir("srv/www")},
		withCompress,
		withCacheControl("public,max-age=604800"), // 7d
	))
	return m
}

func NewSaphy(f CheckFunc) http.Handler {
	return chain(
		quartzServer{pageServer{fs: http.Dir("srv/saphy")}},
		withCompress,
		withBasicAuth("yggdrasil", f),
	)
}

func NewWKD() http.Handler {
	return chain(
		pageServer{fs: http.Dir("srv/openpgpkey")},
		withCompress,
		withCacheControl("public,max-age=604800"), // 7d
	)
}

type pageServer struct {
	fs http.FileSystem
}

func (h pageServer) ServeHTTP(w http.ResponseWriter, req *http.Request) {
	p := req.URL.Path
	switch {
	case p == "", p == "/":
		p = "/index"
	case strings.HasSuffix(p, "/"):
		h.redirect(w, req, p[:len(p)-1])
		return
	}
	if h.tryServeFile(w, req, p) {
		return
	}
	if h.tryServeFile(w, req, p+".html") {
		return
	}
	h.write404(w, req)
}

func (h pageServer) openFile(name string) (http.File, fs.FileInfo, error) {
	f, err := h.fs.Open(name)
	if err != nil {
		if errors.Is(err, fs.ErrNotExist) || errors.Is(err, syscall.ENOTDIR) {
			return nil, nil, nil
		}
		return nil, nil, err
	}
	fi, err := f.Stat()
	if err != nil {
		_ = f.Close()
		return nil, nil, err
	}
	return f, fi, nil
}

func (h pageServer) openRegularFile(name string) (http.File, error) {
	f, fi, err := h.openFile(name)
	if err != nil || f == nil {
		return nil, err
	}
	if fi.IsDir() {
		_ = f.Close()
		return nil, nil
	}
	return f, nil
}

func (h pageServer) tryServeFile(w http.ResponseWriter, req *http.Request, name string) (done bool) {
	f, err := h.openRegularFile(name)
	if err != nil {
		log.Printf("Error: pageServer serve file %s: %s", name, err)
		http.Error(w, "Server Error", http.StatusInternalServerError)
		return true
	}
	if f == nil {
		return false
	}
	defer f.Close()
	http.ServeContent(w, req, name, time.Time{}, f)
	return true
}

func (h pageServer) hasRegularFile(w http.ResponseWriter, name string) (ok bool, errWritten bool) {
	f, err := h.openRegularFile(name)
	if err != nil {
		log.Printf("Error: pageServer serve file %s: %s", name, err)
		http.Error(w, "Server Error", http.StatusInternalServerError)
		return false, true
	}
	if f == nil {
		return false, false
	}
	_ = f.Close()
	return true, false
}

func (h pageServer) redirect(w http.ResponseWriter, req *http.Request, targetPath string) {
	if strings.HasPrefix(targetPath, "//") {
		targetPath = "/" + strings.TrimLeft(targetPath, "/")
	}
	u := url.URL{Path: targetPath, RawQuery: req.URL.RawQuery}
	http.Redirect(w, req, u.RequestURI(), http.StatusPermanentRedirect)
}

func (h pageServer) write404(w http.ResponseWriter, r *http.Request) {
	f, err := h.openRegularFile("404.html")
	if err != nil {
		log.Printf("Error reading 404 page: %s", err)
		http.NotFound(w, r)
		return
	}
	if f == nil {
		http.NotFound(w, r)
		return
	}
	defer f.Close()
	w.Header().Set("Content-Type", "text/html; charset=utf-8")
	w.WriteHeader(http.StatusNotFound)
	_, _ = io.Copy(w, f)
}

type quartzServer struct {
	pageServer
}

func (h quartzServer) ServeHTTP(w http.ResponseWriter, req *http.Request) {
	p := req.URL.Path
	if p == "" {
		p = "/"
	}
	if strings.HasSuffix(p, "/") {
		h.serveDir(w, req, p)
		return
	}
	h.serveFile(w, req, p)
}

func (h quartzServer) serveDir(w http.ResponseWriter, req *http.Request, p string) {
	if h.tryServeFile(w, req, p+"index.html") {
		return
	}
	if p == "/" {
		h.write404(w, req)
		return
	}
	trimmed := strings.TrimRight(p, "/")
	if trimmed == "" {
		h.write404(w, req)
		return
	}
	if ok, errWritten := h.hasRegularFile(w, trimmed); errWritten {
		return
	} else if ok {
		h.redirect(w, req, trimmed)
		return
	}
	if ok, errWritten := h.hasRegularFile(w, trimmed+".html"); errWritten {
		return
	} else if ok {
		h.redirect(w, req, trimmed)
		return
	}
	h.write404(w, req)
}

func (h quartzServer) serveFile(w http.ResponseWriter, req *http.Request, name string) {
	f, fi, err := h.openFile(name)
	if err != nil {
		log.Printf("Error: pageServer serve file %s: %s", name, err)
		http.Error(w, "Server Error", http.StatusInternalServerError)
		return
	}
	isDir := false
	if f != nil {
		if !fi.IsDir() {
			defer f.Close()
			http.ServeContent(w, req, name, time.Time{}, f)
			return
		}
		_ = f.Close()
		isDir = true
	}

	if h.tryServeFile(w, req, name+".html") {
		return
	}

	if isDir {
		if ok, errWritten := h.hasRegularFile(w, name+"/index.html"); errWritten {
			return
		} else if ok {
			h.redirect(w, req, name+"/")
			return
		}
	}

	h.write404(w, req)
}
