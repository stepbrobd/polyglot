{ lib, eval, evalOnly, rejects, documents, ... }:
let
  edge = (import ../../../../examples/caddy/edge.nix).services.caddy;
  early.settings.site."http://edge.example.test" = lib.mkBefore [
    { header.args = [ "X-Role" "edge" ]; }
  ];
  traditional.virtualHosts."http://static.example.test".extraConfig = "respond 204";
  sys = eval [ edge traditional early ];
  cfg = sys.config.services.caddy;
  gateway = (settings [ (import ../../../../examples/caddy/gateway.nix) ]).configFile;
  # `caddy fmt` would add spaces to this body
  literal = (settings [{
    settings.site."http://literal.example.test" = [
      { header.args = [ "X-Unit" "it`s" ]; }
      { respond.args = [ "`{\"a\":  {\"b\": 1}}`" ]; }
    ];
  }]).configFile;
  settings = defs: (evalOnly "services/web-servers/caddy/default.nix" defs).config.services.caddy;
  file = defs: let s = settings defs; in [ (toString s.configFile) s.globalConfig s.extraConfig s.adapter ];
  conflicts = [
    { configFile = "/etc/caddy/alternate"; }
    { extraConfig = "http://localhost"; }
    { globalConfig = "debug"; }
    { globalConfig = lib.mkForce "debug"; }
    { logFormat = "level INFO"; }
    { email = "a@example.test"; }
    { acmeCA = "https://acme.example.test"; }
    { adapter = null; }
    { adapter = "json"; }
    { resume = true; }
    { httpPort = 8081; settings.global.http_port = 8080; }
    { httpPort = 80; settings.global.http_port = 8080; }
    { httpsPort = 444; settings.global.https_port = 8443; }
    { openFirewall = true; settings.global.https_port = 8443; }
    { openFirewall = true; settings.global.http_port = 8080; }
    { settings.global.admin.args = [ "\"off\"" ]; }
    { settings.global.admin.args = [ "`off`" ]; }
    { settings.global.admin.args = [ "off" ]; }
    { virtualHosts."http://edge.example.test" = { }; }
    { virtualHosts.alt.hostName = "http://edge.example.test"; }
    { virtualHosts.alt.serverAliases = [ "http://edge.example.test" ]; }
  ];
  accepted = [
    { }
    { adapter = "caddyfile"; resume = false; }
    { extraConfig = ""; globalConfig = ""; acmeCA = null; }
    { extraConfig = lib.mkMerge [ "" "" ]; globalConfig = lib.mkMerge [ "" "" ]; }
    { globalConfig = lib.mkForce ""; }
    { openFirewall = true; settings.global.http_port = 80; }
    { openFirewall = true; httpPort = null; settings.global.http_port = 8080; }
    { openFirewall = true; httpPort = 8080; settings.global.http_port = 8080; }
    { enableReload = false; settings.global.admin.args = [ "off" ]; }
  ];
  # the stock module writes these lines only from its own options
  raw = settings [{ extraConfig = "localhost"; email = "a@example.test"; }];
  json = settings [{ configFile = "/etc/caddy/caddy.json"; adapter = null; }];
  global = defs: lib.trim (settings defs).globalConfig;
in
assert lib.all (other: rejects (file [ edge other ])) conflicts;
assert lib.all (other: !rejects (file [ edge other ])) accepted;
# an option that is reset has no text to lose
assert file [ edge { email = "a@example.test"; } { email = lib.mkForce null; } ] == file [ edge ];
# without settings the stock module keeps its file
assert raw.extraConfig == "localhost" && lib.hasInfix "email a@example.test" raw.globalConfig;
assert json.adapter == null && json.configFile == "/etc/caddy/caddy.json";
# the option has no JSON
assert rejects (settings [{ settings.apps.http = { }; }]).settings;
# the settings own the global options, and the ports of the service reach the file
assert global [{ settings = { }; }] == "" && global [{ settings.global.email = "a@example.test"; }] == "email a@example.test";
assert global [{ httpPort = 8080; httpsPort = 8443; settings.global.https_port = 8443; }] == "http_port 8080\nhttps_port 8443";
assert global [{ settings.global.log = [{ block = [{ name = "level"; args = [ "INFO" ]; }]; }]; }] == "log {\nlevel INFO\n}";
assert cfg.adapter == "caddyfile";
# only the settings are checked, since the stock options never were
assert lib.hasInfix "Caddyfile-checked" cfg.configFile;
assert lib.all (defs: !lib.hasInfix "checked" (toString (settings defs).configFile))
  [ [ edge { checkConfig = false; } ] [{ extraConfig = "localhost"; }] ];
assert cfg.extraConfig == (settings [ early edge ]).extraConfig;
assert documents sys "global.grace_period" "global.grace_period" "httpcaddyfile/options.go";
assert documents sys "site.<name>.*.route" "directive.route" "httpcaddyfile/builtins.go";
[
  (sys.pkgs.runCommand "caddy-service.json" { nativeBuildInputs = [ cfg.package sys.pkgs.jq ]; } ''
    export HOME=$TMPDIR
    caddy adapt --config ${cfg.configFile} --adapter caddyfile > "$out"
    jq -e '
      .apps.http.grace_period == 10000000000 and
      (.logging.logs.default | has("level") | not) and
      .apps.http.servers.srv0.protocols == ["h1","h2"] and
      ([.. | objects | .host? // empty | .[]] | sort == ["edge.example.test","static.example.test"]) and
      any(.. | objects; .body? == "service ready") and
      any(.. | objects; .dial? == "127.0.0.1:8080")
    ' "$out"
  '')
  (sys.pkgs.runCommand "caddy-gateway.json" { nativeBuildInputs = [ cfg.package sys.pkgs.jq ]; } ''
    export HOME=$TMPDIR
    caddy adapt --config ${gateway} --adapter caddyfile > "$out"
    # the virtual host of another module uses the snippets of the settings
    jq -e '
      [.apps.http.servers[].routes[] | select(.match[0].host == ["metrics.example.test"]) | .. | .uri? // empty]
        == ["/verify?group=operators"]
    ' "$out"
  '')
  (sys.pkgs.runCommand "caddy-literal.json" { nativeBuildInputs = [ cfg.package sys.pkgs.jq ]; } ''
    export HOME=$TMPDIR
    caddy adapt --config ${literal} --adapter caddyfile > "$out"
    jq -e '[.. | objects | .body? // empty] == ["{\"a\":  {\"b\": 1}}"]' "$out"
  '')
]
