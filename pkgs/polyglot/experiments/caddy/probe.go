package main

import (
	"bytes"
	"crypto/sha256"
	"encoding/json"
	"fmt"
	"go/ast"
	"go/format"
	"go/parser"
	"go/token"
	"os"
	"reflect"
	"runtime"
	"strings"

	"github.com/caddyserver/caddy/v2"
	h "github.com/caddyserver/caddy/v2/caddyconfig/httpcaddyfile"
	_ "github.com/caddyserver/caddy/v2/modules/standard"
)

func check(err error) {
	if err != nil {
		panic(err)
	}
}

// recover the registered callback before the matcher wrapper
func callback(name string, setup any) map[string]any {
	handler, ok := h.ProbeHandlers[name]
	if ok {
		setup = handler
	}
	pc := reflect.ValueOf(setup).Pointer()
	fn := runtime.FuncForPC(pc)
	file, line := fn.FileLine(pc)
	path, local := strings.CutPrefix(file, "github.com/caddyserver/caddy/v2/")
	if !local {
		panic(file)
	}
	src, err := os.ReadFile(path)
	check(err)
	fs := token.NewFileSet()
	tree, err := parser.ParseFile(fs, path, src, parser.SkipObjectResolution)
	check(err)
	for _, decl := range tree.Decls {
		f, okDecl := decl.(*ast.FuncDecl)
		if !okDecl || fs.Position(f.Pos()).Line != line || !strings.HasSuffix(fn.Name(), "."+f.Name.Name) {
			continue
		}
		body := []string{}
		for _, stmt := range f.Body.List {
			var buf bytes.Buffer
			check(format.Node(&buf, fs, stmt))
			body = append(body, buf.String())
		}
		return map[string]any{
			"handler": ok, "callback": fn.Name(), "body": body,
			"path": path, "line": line, "last": fs.Position(f.End()).Line,
			"sha256": fmt.Sprintf("%x", sha256.Sum256(src)),
		}
	}
	panic(fn.Name())
}

func main() {
	dirs := map[string]any{}
	for name, setup := range h.ProbeDirectives {
		dirs[name] = callback(name, setup)
	}
	check(json.NewEncoder(os.Stdout).Encode(map[string]any{"modules": caddy.Modules(), "directives": dirs}))
}
