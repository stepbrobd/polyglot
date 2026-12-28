{ lib, eval, rejects, documents, ... }:
let
  edge = (import ../../../../examples/caddy/edge.nix).services.caddy;
  early.caddyfile.site."http://edge.example.test" = lib.mkBefore [
    { header.args = [ "X-Role" "edge" ]; }
  ];
  traditional.virtualHosts."http://static.example.test".extraConfig = "respond 204";
  sys = eval [ edge traditional early ];
  cfg = sys.config.services.caddy;
  settings = defs: (eval defs).config.services.caddy;
  site = [{ respond.args = [ "200" ]; }];
  conflicts = [
    { settings.apps.http = { }; }
    { configFile = "/etc/caddy/alternate"; }
    { extraConfig = "http://localhost"; }
    { adapter = null; }
    { adapter = "json"; }
    { resume = true; }
    { email = "a@example.test"; caddyfile.global.email = "b@example.test"; }
    { httpPort = 8081; caddyfile.global.http_port = 8080; }
    { httpsPort = 444; caddyfile.global.https_port = 8443; }
    { openFirewall = true; caddyfile.global.https_port = 8443; }
    { openFirewall = true; caddyfile.global.http_port = 8080; }
    { caddyfile.global.log = [{ block = [ ]; }]; }
    { caddyfile.global.log = [{ args = [ "\"default\"" ]; }]; }
    { caddyfile.global.admin.args = [ "\"off\"" ]; }
    { caddyfile.global.admin.args = [ "off" ]; }
    { virtualHosts."http://edge.example.test" = { }; }
    { virtualHosts.alt.hostName = "http://edge.example.test"; }
    { virtualHosts.alt.serverAliases = [ "http://edge.example.test" ]; }
  ];
  rejectsOverride = other:
    let s = settings [ edge other ]; in
    rejects [ (toString s.configFile) s.globalConfig s.extraConfig s.adapter ];
  raw = settings [{ extraConfig = "localhost"; }];
  json = settings [{ settings.apps.http = { }; }];
  off = settings [ edge { enable = lib.mkForce false; extraConfig = "localhost"; } ];
  custom = settings [
    edge
    {
      enableReload = false;
      openFirewall = true;
      httpPort = null;
      caddyfile.global = {
        http_port = 8080;
        log = [{ args = [ "events" ]; }];
        admin.args = [ "off" ];
      };
    }
  ];
  mixed = settings [{ caddyfile.site."http://static.example.test" = site; email = "a@example.test"; }];
in
assert lib.all rejectsOverride conflicts;
assert off.extraConfig == "localhost" && raw.extraConfig == "localhost";
assert json.adapter == null && lib.hasSuffix "caddy.json" (toString json.configFile);
assert lib.hasInfix "log events" custom.globalConfig && lib.hasInfix "admin off" custom.globalConfig;
assert cfg.adapter == "caddyfile";
assert lib.hasInfix "email a@example.test" mixed.globalConfig;
assert cfg.extraConfig == (settings [ early edge ]).extraConfig;
assert documents sys "global.grace_period" "global.grace_period" "httpcaddyfile/options.go";
assert documents sys "site.<name>.*.route" "directive.route" "httpcaddyfile/builtins.go";
[
  (sys.pkgs.runCommand "caddy-service.json" { nativeBuildInputs = [ cfg.package sys.pkgs.jq ]; } ''
    export HOME=$TMPDIR
    caddy adapt --config ${cfg.configFile} --adapter caddyfile > "$out"
    jq -e '
      .apps.http.grace_period == 10000000000 and
      .apps.http.servers.srv0.protocols == ["h1","h2"] and
      ([.. | objects | .host? // empty | .[]] | sort == ["edge.example.test","static.example.test"]) and
      any(.. | objects; .body? == "service ready") and
      any(.. | objects; .dial? == "127.0.0.1:8080")
    ' "$out"
  '')
]
