{ lib, eval, evalOnly, rejects, documents, ... }:
let
  edge = (import ../../../../examples/caddy/edge.nix).services.caddy;
  early.caddyfile.site."http://edge.example.test" = lib.mkBefore [
    { header.args = [ "X-Role" "edge" ]; }
  ];
  traditional.virtualHosts."http://static.example.test".extraConfig = "respond 204";
  sys = eval [ edge traditional early ];
  cfg = sys.config.services.caddy;
  settings = defs: (evalOnly "services/web-servers/caddy" defs).config.services.caddy;
  file = defs: let s = settings defs; in [ (toString s.configFile) s.globalConfig s.extraConfig s.adapter ];
  conflicts = [
    { settings.apps.http = { }; }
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
    { httpPort = 8081; caddyfile.global.http_port = 8080; }
    { httpPort = 80; caddyfile.global.http_port = 8080; }
    { httpsPort = 444; caddyfile.global.https_port = 8443; }
    { openFirewall = true; caddyfile.global.https_port = 8443; }
    { openFirewall = true; caddyfile.global.http_port = 8080; }
    { caddyfile.global.admin.args = [ "\"off\"" ]; }
    { caddyfile.global.admin.args = [ "off" ]; }
    { virtualHosts."http://edge.example.test" = { }; }
    { virtualHosts.alt.hostName = "http://edge.example.test"; }
    { virtualHosts.alt.serverAliases = [ "http://edge.example.test" ]; }
  ];
  accepted = [
    { }
    { adapter = "caddyfile"; resume = false; }
    { settings = { }; extraConfig = ""; globalConfig = ""; acmeCA = null; }
    { globalConfig = lib.mkForce ""; }
    { openFirewall = true; caddyfile.global.http_port = 80; }
    { openFirewall = true; httpPort = null; caddyfile.global.http_port = 8080; }
    { openFirewall = true; httpPort = 8080; caddyfile.global.http_port = 8080; }
    { enableReload = false; caddyfile.global.admin.args = [ "off" ]; }
  ];
  # the stock module writes these lines only from its own options
  raw = settings [{ extraConfig = "localhost"; email = "a@example.test"; }];
  json = settings [{ settings.apps.http = { }; }];
  global = defs: lib.trim (settings defs).globalConfig;
in
assert lib.all (other: rejects (file [ edge other ])) conflicts;
assert lib.all (other: !rejects (file [ edge other ])) accepted;
# an option that is reset has no text to lose
assert file [ edge { email = "a@example.test"; } { email = lib.mkForce null; } ] == file [ edge ];
# without settings the stock module keeps its file
assert raw.extraConfig == "localhost" && lib.hasInfix "email a@example.test" raw.globalConfig;
assert json.adapter == null && lib.hasSuffix "caddy.json" (toString json.configFile);
# the settings own the global options, and the ports of the service reach the file
assert global [{ caddyfile = { }; }] == "" && global [{ caddyfile.global.email = "a@example.test"; }] == "email a@example.test";
assert global [{ httpPort = 8080; httpsPort = 8443; caddyfile.global.https_port = 8443; }] == "http_port 8080\nhttps_port 8443";
assert global [{ caddyfile.global.log = [{ block = [{ name = "level"; args = [ "INFO" ]; }]; }]; }] == "log {\nlevel INFO\n}";
assert cfg.adapter == "caddyfile";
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
]
