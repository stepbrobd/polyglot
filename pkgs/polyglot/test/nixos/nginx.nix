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
  lines = defs: map lib.trim (lib.splitString "\n" (text defs));
  # a statement on a line of its own
  has = line: defs: builtins.elem line (lines defs);
  # the first line comes before the second one
  before = first: second: defs:
    let place = line: lib.lists.findFirstIndex (l: l == line) null (lines defs); in
    place first != null && place second != null && place first < place second;
  count = name: defs: lib.count (lib.hasPrefix "${name} ") (lines defs);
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
  # nginx refuses these in the text alone
  broken = [
    { http.server.a = { listen = [ [ "127.0.0.1:18080" ] ]; access_log = [ [ "/dev/null" "missing" ] ]; }; }
    { http.statements = [ "no_such_directive on;" ]; }
    { http.server.a = { listen = [ [ "127.0.0.1:18080" ] ]; return = [ 200 "$no_such_variable" ]; }; }
  ];
  checked = settings': file [{ checkConfig.enable = true; settings = settings'; }];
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
# a definition of the administrator is no line of the stock module
assert has "worker_rlimit_nofile 1000;" [{ prependConfig = "worker_rlimit_nofile 1000;"; settings.worker_rlimit_nofile = 2000; }];
# the settings use what 'commonHttpConfig' defines, and virtual hosts what the settings define
assert before "log_format json '{}';" "log_format timed x;" [{ commonHttpConfig = "log_format json '{}';"; settings.http.log_format = [ [ "timed" "x" ] ]; }];
assert before "log_format timed x;" "server_name static.example.test ;" [ traditional { settings.http.log_format = [ [ "timed" "x" ] ]; } ];
# the first map of the stock module already fixes these sizes
assert before "map_hash_bucket_size 128;" "map $http_upgrade $connection_upgrade {" [{ settings.http.map_hash_bucket_size = 128; }]
  && count "map_hash_bucket_size" [{ settings.http.map_hash_bucket_size = 128; }] == 1;
# another block of the stock file or of the settings appears only if it is used
assert count "stream" [{ appendConfig = "stream { }"; settings.http.gzip = true; }] == 1;
assert before "http {" "mail {" [{ settings.mail.auth_http = [ "127.0.0.1:1" ]; }]
  && before "worker_rlimit_nofile 2000;" "events {" [{ settings.worker_rlimit_nofile = 2000; settings.statements = [ "x { }" ]; }];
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
] ++ map (settings': sys.pkgs.testers.testBuildFailure (checked settings')) broken ++ map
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
