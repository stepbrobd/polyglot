{ lib, eval, evalOnly, rejects, documents, ... }:
let
  edge = (import ../../../../examples/nginx/edge.nix).services.nginx;
  traditional.virtualHosts."static.example.test" = {
    root = "/srv/static";
    locations."/".proxyWebsockets = true;
    locations."/".proxyPass = "http://app";
  };
  sys = eval [ edge traditional ];
  # the options outside the service that its file reads or defines
  outside = _: {
    options.environment.etc = lib.mkOption { type = lib.types.lazyAttrsOf lib.types.raw; };
    options.networking.enableIPv6 = lib.mkOption { type = lib.types.bool; default = true; };
  };
  settings = defs: (evalOnly "services/web-servers/nginx/default.nix"
    ([ outside { checkConfig.enable = lib.mkDefault false; } ] ++ defs)).config;
  file = defs: (settings defs).environment.etc."nginx/nginx.conf".source;
  text = defs: (file defs).text;
  # a statement on a line of its own
  has = line: defs: lib.any (l: lib.trim l == line) (lib.splitString "\n" (text defs));
  count = name: defs: lib.count (l: lib.hasPrefix "${name} " (lib.trim l)) (lib.splitString "\n" (text defs));
  # the formatter of the stock module would change this word
  literal = [{
    settings.http.server.literal = {
      listen = [ [ "127.0.0.1:18080" ] ];
      return = [ 200 "a  ;b { c }  # d ;" ];
    };
  }];
  conflicts = [
    { config = "events {}"; }
    { httpConfig = "server_tokens on;"; }
    { settings.daemon = true; }
    { settings.pid = "/run/other.pid"; }
    { settings.http.server_token = false; }
    { settings.http.server.edge.location."/a b" = { }; }
  ];
  accepted = [
    { }
    { config = ""; httpConfig = lib.mkForce ""; }
    { recommendedOptimisation = true; recommendedGzipSettings = true; recommendedProxySettings = true; }
    { enableReload = true; prependConfig = "# } note"; appendConfig = "worker_shutdown_timeout 5s;"; }
    { upstreams.other.servers."127.0.0.1:1" = { }; upstreams.other.extraConfig = "keepalive_timeout 5s;"; }
  ];
  gateway = eval [ (import ../../../../examples/nginx/gateway.nix) ];
in
assert lib.all (other: rejects (text [ edge other ])) conflicts;
assert lib.all (other: !rejects (text [ edge other ])) accepted;
# without settings the stock module keeps its file
assert text [ traditional ] == text [ traditional { settings = null; } ] && !lib.hasInfix "log_format timed" (text [ traditional ]);
# the stock file stays around the settings, and a directive replaces its line there
assert lib.all (line: has line [ edge ]) [ "daemon off;" "pid /run/nginx/nginx.pid;" "default_type application/octet-stream;" ];
assert has "server_tokens off;" [{ settings = { }; }];
assert has "server_tokens on;" [{ settings.http.server_tokens = true; }] && count "server_tokens" [{ settings.http.server_tokens = true; }] == 1;
assert count "worker_processes" [{ settings.worker_processes = 4; }] == 1 && has "worker_processes 4;" [{ settings.worker_processes = 4; }];
assert count "gzip_types" [{ recommendedGzipSettings = true; settings.http.gzip_types = [ "text/css" ]; }] == 1;
# a line of another block with the same name stays
assert
let defs = [{ upstreams.other = { servers."127.0.0.1:1" = { }; extraConfig = "keepalive_timeout 5s;"; }; settings.http.keepalive_timeout = 65; }]; in
has "keepalive_timeout 5s;" defs && has "keepalive_timeout 65;" defs;
# a directive that nginx accepts several times does not replace the stock line
assert count "error_log" [{ settings.error_log = [ [ "/var/log/nginx/debug.log" "debug" ] ]; }] == 2;
assert has "worker_connections 64;" [{ eventsConfig = "multi_accept on;"; settings.events.worker_connections = 64; }]
  && has "multi_accept on;" [{ eventsConfig = "multi_accept on;"; settings.events.worker_connections = 64; }];
assert documents sys "http.gzip" "http.gzip" "ngx_http_gzip_filter_module.c";
assert documents sys "http.server.<name>.location.<name>.proxy_set_header" "http.location.proxy_set_header" "ngx_http_proxy_module.c";
[
  (sys.pkgs.runCommand "nginx-literal.conf" { } ''
    cp ${file (literal ++ [{ checkConfig.enable = true; }])} "$out"
    grep -Fx 'return 200 "a  ;b { c }  # d ;";' "$out"
  '')
] ++ map
  (system: system.pkgs.runCommand "nginx-service.conf"
    { nativeBuildInputs = [ system.config.services.nginx.package system.pkgs.openssl ]; } ''
    mkdir run cache
    openssl req -x509 -newkey rsa:2048 -nodes -subj /CN=example.test -keyout key.pem -out cert.pem 2> /dev/null
    # the paths of the target do not exist here
    sed "s#/var/lib/acme/example.test/fullchain.pem#$PWD/cert.pem#; s#/var/lib/acme/example.test/key.pem#$PWD/key.pem#
      s#/run/nginx/#$PWD/run/#; s#/var/cache/nginx/#$PWD/cache/#" \
      ${system.config.environment.etc."nginx/nginx.conf".source} > "$out"
    # the test itself then fails on a port below 1024 or the log file
    nginx -t -e stderr -p "$PWD" -c "$out" 2> log || cat log
    grep -F 'syntax is ok' log
  '') [ sys gateway ]
