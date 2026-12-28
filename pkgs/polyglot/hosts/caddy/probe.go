package main

import (
	"crypto/sha256"
	"encoding/json"
	"fmt"
	"go/ast"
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

var files = map[string]string{}

func read(path string) []byte {
	src, err := os.ReadFile(path)
	check(err)
	files[path] = fmt.Sprintf("%x", sha256.Sum256(src))
	return src
}

func callback(setup any, handler bool, option bool) map[string]any {
	pc := reflect.ValueOf(setup).Pointer()
	fn := runtime.FuncForPC(pc)
	file, line := fn.FileLine(pc)
	path, local := strings.CutPrefix(file, "github.com/caddyserver/caddy/v2/")
	if !local {
		panic(file)
	}
	src := read(path)
	fs := token.NewFileSet()
	tree, err := parser.ParseFile(fs, path, src, parser.SkipObjectResolution)
	check(err)
	for _, decl := range tree.Decls {
		f, okDecl := decl.(*ast.FuncDecl)
		if !okDecl || fs.Position(f.Pos()).Line != line || !strings.HasSuffix(fn.Name(), "."+f.Name.Name) {
			continue
		}
		body := [][2]int{}
		for _, stmt := range f.Body.List {
			body = append(body, [2]int{fs.Position(stmt.Pos()).Offset, fs.Position(stmt.End()).Offset})
		}
		previous := false
		if option {
			params := f.Type.Params.List
			if len(params) != 2 || len(params[1].Names) != 1 {
				panic(fn.Name())
			}
			// a named parameter may be unused, as in parsePKIApp
			param := params[1].Names[0].Name
			if param != "_" {
				ast.Inspect(f.Body, func(node ast.Node) bool {
					if id, ok := node.(*ast.Ident); ok && id.Name == param {
						previous = true
					}
					return !previous
				})
			}
		}
		return map[string]any{
			"handler": handler, "callback": fn.Name(), "body": body, "previous": previous,
			"path": path, "line": line, "last": fs.Position(f.End()).Line,
		}
	}
	panic(fn.Name())
}

func main() {
	for _, path := range []string{
		"caddyconfig/httpcaddyfile/httptype.go",
		"caddyconfig/httpcaddyfile/directives.go",
		"caddyconfig/caddyfile/dispenser.go",
		"caddyconfig/caddyfile/parse.go",
		"caddyconfig/caddyfile/lexer.go",
	} {
		read(path)
	}
	dirs := map[string]any{}
	for name, setup := range h.ProbeDirectives {
		if handler, ok := h.ProbeHandlers[name]; ok {
			dirs[name] = callback(handler, true, false)
		} else {
			dirs[name] = callback(setup, false, false)
		}
	}
	opts := map[string]any{}
	for name, setup := range h.ProbeOptions {
		opts[name] = callback(setup, false, true)
	}
	check(json.NewEncoder(os.Stdout).Encode(map[string]any{
		"modules": caddy.Modules(), "directives": dirs, "options": opts,
		"order": h.ProbeOrder(), "files": files,
	}))
}
