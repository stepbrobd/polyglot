{ lib, eval, evalOnly, evalStock, rejects, documents, ... }:
let
  edge = (import ../../../../examples/nginx/edge.nix).services.nginx;
  traditional.virtualHosts."static.example.test" = {
    root = "/srv/static";
    locations."/".proxyWebsockets = true;
    locations."/".proxyPass = "http://app";
  };
  sys = eval [ edge traditional ];
  dynamic = [{ additionalModules = [ sys.pkgs.nginxModules.brotli ]; settings.mail.auth_http = [ "127.0.0.1:1" ]; }];
  # the options outside the service that its file reads or defines
  outside = _: {
    options.environment.etc = lib.mkOption { type = lib.types.lazyAttrsOf lib.types.raw; };
    options.networking.enableIPv6 = lib.mkOption { type = lib.types.bool; default = true; };
    options.security.pki.caBundle = lib.mkOption { type = lib.types.path; default = "/etc/ssl/certs/ca-bundle.crt"; };
  };
  using = evaluate: defs: evaluate "services/web-servers/nginx/default.nix"
    ([ outside { checkConfig.enable = lib.mkDefault false; } ] ++ defs);
  only = using evalOnly;
  settings = defs: (only defs).config;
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
  # the settings have the place for what these options write
  replaced = {
    appendConfig = "worker_shutdown_timeout 5s;";
    appendHttpConfig = "charset utf-8;";
    clientMaxBodySize = "20m";
    commonHttpConfig = "log_format json '{}';";
    config = "events {}";
    defaultMimeTypes = "/etc/mime.types";
    eventsConfig = "multi_accept on;";
    experimentalZstdSettings = true;
    httpConfig = "server_tokens on;";
    logError = "stderr debug";
    lua.enable = true;
    mapHashBucketSize = 128;
    mapHashMaxSize = 4096;
    prependConfig = "worker_priority 1;";
    proxyCachePath.app.enable = true;
    proxyTimeout = "20s";
    recommendedBrotliSettings = true;
    recommendedGzipSettings = true;
    recommendedOptimisation = true;
    recommendedTlsSettings = lib.mkDefault true;
    recommendedUwsgiSettings = true;
    resolver.addresses = [ "127.0.0.1" ];
    serverNamesHashBucketSize = 128;
    serverNamesHashMaxSize = 4096;
    serverTokens = true;
    sslCiphers = null;
    sslProtocols = "TLSv1.3";
    streamConfig = "tcp_nodelay on;";
    typesHashMaxSize = 4096;
    uwsgiTimeout = "20s";
    workerProcesses = 2;
  };
  # these belong to the service or to its virtual hosts, or are former names
  kept = [
    "additionalModules"
    "checkConfig"
    "enable"
    "enableQuicBPF"
    "enableReload"
    "group"
    "package"
    "preStart"
    "settings"
    "user"
    "defaultHTTPListenPort"
    "defaultListen"
    "defaultListenAddresses"
    "defaultSSLListenPort"
    "echConfigurations"
    "proxyResolveWhileRunning"
    "recommendedProxySettings"
    "statusPage"
    "upstreams"
    "uwsgiResolveWhileRunning"
    "virtualHosts"
    "encryptedClientHello"
    "proxyCache"
    "recommendedZstdSettings"
    "sslDhparam"
    "stateDir"
    "validateConfigFile"
  ];
  conflicts = lib.mapAttrsToList (name: value: [{ ${name} = value; }]) replaced;
  invalid = [
    { daemon = true; }
    { pid = "/run/other.pid"; }
    { quic_bpf = true; }
    { user = [ "other" ]; }
    { http.server_token = false; }
    { http.server.edge.location."/a b" = { }; }
  ];
  accepted = [
    { }
    { config = "\n"; httpConfig = lib.mkMerge [ "" "" ]; recommendedOptimisation = false; }
    { enableReload = true; virtualHosts.other.default = true; }
  ];
  # another module can define an option that the settings replace
  reset = [
    { recommendedTlsSettings = true; clientMaxBodySize = "1g"; proxyTimeout = "20s"; }
    { recommendedTlsSettings = lib.mkForce false; clientMaxBodySize = lib.mkForce "10m"; proxyTimeout = lib.mkForce "60s"; }
  ];
  # what a site of another module needs beside its virtual host
  site = {
    recommendedProxySettings = true;
    upstreams.app = {
      servers."unix:/run/app.sock" = { };
      servers."127.0.0.1:81" = { weight = 5; fail_timeout = "0"; backup = true; down = false; };
      extraConfig = "least_conn;\nkeepalive 16;";
    };
    virtualHosts.site.locations = {
      "/".proxyPass = "http://app";
      "/".extraConfig = "proxy_set_header X-Site 1;";
      "/plain".proxyPass = "http://app";
      "/plain".recommendedProxySettings = false;
    };
  };
  own.settings.http.server.own.location."/".proxy_pass = "http://app";
  words = defs: lib.replaceStrings [ " ;" ] [ ";" ]
    (lib.concatStringsSep " " (builtins.filter (word: builtins.isString word && word != "") (builtins.split "[ \n]+" (text defs))));
  # from the start of a block to the next closing brace
  block = start: defs: builtins.head (lib.splitString "}" (builtins.elemAt (lib.splitString start (words defs)) 1));
  headers = defs: lib.count (lib.hasInfix "proxy_set_header-headers.conf") (lines defs);
  upgrade = "map $http_upgrade $connection_upgrade { default upgrade; '' close; }";
  tables.settings.http = { order = [ "gzip" "map_hash_max_size" ]; gzip = true; map_hash_max_size = 4096; };
  page = builtins.toFile "page.conf" "";
  # nginx refuses these on every system
  broken = [
    { http.server.a = { listen = [ [ "127.0.0.1:18080" ] ]; access_log = [ [ "/dev/null" "missing" ] ]; }; }
    { http.statements = [ "no_such_directive on;" ]; }
    { http.include = [ "${builtins.storeDir}/${lib.fixedWidthString 32 "0" ""}-missing.conf" ]; }
    { http.server.a = { listen = [ [ "127.0.0.1:18080" ] ]; return = [ 200 "$no_such_variable" ]; }; }
    # it reports these after "syntax is ok"
    { http.server.a = { listen = [ [ "0.0.0.0:80" ] ]; limit_req = [ [ "zone=missing" ] ]; }; }
    { http.server.a = { listen = [ [ "0.0.0.0:80" ] ]; access_log = [ [ "logs/a.log" ] ]; }; }
  ];
  checked = settings': file [{ checkConfig.enable = true; settings = settings'; }];
  # the target can have the file beside its nginx.conf
  beside = file [{ checkConfig.enable = true; enableReload = true; settings.http.include = [ "extra.conf" ]; }];
  gateway = eval [ (import ../../../../examples/nginx/gateway.nix) ];
in
assert lib.all (other: rejects (text ([ edge ] ++ other)) && !rejects (text other)) conflicts;
assert lib.all (settings: rejects (text [ edge { inherit settings; } ])) invalid;
# a new option of the stock module has to be in one of the two lists
assert lib.naturalSort (builtins.attrNames replaced ++ kept) == lib.naturalSort (builtins.attrNames (only [ ]).options.services.nginx);
assert lib.all (other: !rejects (text [ edge other ])) accepted;
assert !rejects (text ([ edge ] ++ reset)) && rejects (text ([ edge ] ++ lib.take 1 reset));
# without settings the stock module keeps its file
assert lib.all (defs: text defs == (using evalStock defs).config.environment.etc."nginx/nginx.conf".source.text)
  ([ [ traditional site ] [ (removeAttrs replaced [ "config" "httpConfig" ]) ] ] ++ conflicts);
# the file has only the settings and what the service needs
assert text [{ settings = { }; }] == "daemon off;\npid /run/nginx/nginx.pid;\nerror_log stderr;\nworker_processes auto;\nevents { }\n";
assert text [{ settings = { worker_processes = 2; error_log = [ [ "/dev/null" ] ]; events.worker_connections = 64; http.gzip = true; }; }]
  == "daemon off;\npid /run/nginx/nginx.pid;\nworker_processes 2;\nerror_log /dev/null;\nevents {\nworker_connections 64;\n}\nhttp {\nserver_tokens off;\ngzip on;\n}\n";
assert !has "server_tokens off;" [{ settings.http.server_tokens = true; }];
assert has "quic_bpf on;" [{ enableQuicBPF = true; settings = { }; }];
assert has "ssl_ech_file /run/ech.pem;" [{ echConfigurations = [{ configFile = "/run/ech.pem"; }]; settings = { }; }];
# the virtual hosts of other modules follow the servers of the settings and can use what those define
assert before "# edge" "server_name static.example.test ;" [ edge traditional ];
assert before "http {" "server_name static.example.test ;" [ traditional { settings = { }; } ];
assert count "map" [ edge traditional ] == 1 && count "map" [ edge ] == 0;
# nginx uses the last map of a variable, and the first one fixes the size of the tables
assert before upgrade "include /run/map.conf;" [ traditional { settings.http.include = [ "/run/map.conf" ]; } ];
assert before "map_hash_max_size 4096;" upgrade [ traditional tables ] && before upgrade "gzip on;" [ traditional tables ];
# their locations inherit the parameters that the stock file has
assert lib.all (name: before "include ${(settings [ ]).services.nginx.package}/conf/${name};" "gzip on;" [ traditional { settings.http.gzip = true; } ])
  [ "fastcgi.conf" "uwsgi_params" ];
# their upstreams and proxied locations are those of the stock file
assert lib.all (start: block start [ site own ] == block start [ site ]) [ "upstream app {" "location / { proxy_pass http://app; proxy_set_header" "location /plain {" ];
assert headers [ site ] == 2 && headers [ site own ] == 1 && count "proxy_redirect" [ site own ] == 0;
assert rejects (text [ site own { settings.http.upstream.app.server = [ [ "127.0.0.1:82" ] ]; } ]);
assert !rejects (text [ site own { settings.http.upstream.other.server = [ [ "127.0.0.1:82" ] ]; } ]);
# the system needs the store paths in either part
assert lib.all (defs: builtins.getContext (text defs) ? ${builtins.unsafeDiscardStringContext page}) [
  [{ settings = { }; virtualHosts.a.locations."/".extraConfig = "include ${page};"; }]
  [{ settings.http.include = [ page ]; }]
  [{ settings.http.statements = [ "include ${page};" ]; }]
];
# modules load before any block
assert before "include ${(settings dynamic).services.nginx.package}/etc/nginx/dynamic-modules.conf;" "mail {" dynamic;
assert before "load_module /run/example.so;" "events { }" [{ settings.load_module = [ "/run/example.so" ]; }];
assert documents sys "http.gzip" "http.gzip" "ngx_http_gzip_filter_module.c";
assert documents sys "http.server.<name>.location.<name>.proxy_set_header" "http.location.proxy_set_header" "ngx_http_proxy_module.c";
[
  (sys.pkgs.runCommand "nginx-literal.conf" { } ''
    cp ${file (literal ++ [{ checkConfig.enable = true; }])} "$out"
    grep -Fx 'return 200 "a  ;b { c }  # d ;";' "$out"
  '')
  beside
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
