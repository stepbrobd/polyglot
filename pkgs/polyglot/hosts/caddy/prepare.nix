{ caddy }:
caddy.overrideAttrs (old: {
  pname = "caddy-registry";
  inherit (caddy) goModules;
  subPackages = [ "cmd/probe" ];
  postConfigure = old.postConfigure + ''
    install -Dm644 ${./probe.go} cmd/probe/main.go
    file=caddyconfig/httpcaddyfile/directives.go
    entry='func RegisterHandlerDirective(dir string, setupFunc UnmarshalHandlerFunc) {'
    substituteInPlace "$file" --replace-fail "$entry" "$entry ProbeHandlers[dir] = setupFunc;"
    cat >> "$file" <<'EOF'
    var ProbeHandlers = make(map[string]UnmarshalHandlerFunc)
    var ProbeDirectives = registeredDirectives
    var ProbeOptions = registeredGlobalOptions
    func ProbeOrder() []string { return directiveOrder }
    EOF
  '';
  doCheck = false;
  doInstallCheck = false;
  installPhase = ''
    mkdir "$out"
    "$GOPATH/bin/probe" > "$out/registry.json"
    cp -R caddyconfig modules "$out/"
    echo ${caddy.version} > "$out/VERSION"
  '';
})
