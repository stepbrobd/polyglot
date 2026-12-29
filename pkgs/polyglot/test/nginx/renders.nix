{ lib, runtime, schema }:
let
  scopes = lib.mapAttrs (scope: _: runtime { inherit lib schema scope; }) schema.scopes;
  check = scope: modules:
    let result = scopes.${scope}.eval modules; in
    assert (scopes.${scope}.eval [{ settings = result.declared; }]).document == result.document;
    { inherit (result) text document; };
  sample = settings: check "main" [{ inherit settings; }];
  server = fields: { http.server.a = fields; };
  location = fields: server { location."/" = fields; };
  rejects = settings: !(builtins.tryEval (builtins.deepSeq (scopes.main.render settings) true)).success;
  text = scope: scopes.${scope}.render;

  # one value for each form, which nginx reads without other statements
  scalar = arg:
    if arg.kind == "boolean" then true
    else if arg.kind == "integer" then lib.max 1 (builtins.head (builtins.head arg.ranges))
    else if arg.kind == "enum" then builtins.head arg.tokens
    else if arg.kind == "lexeme" then lib.findFirst (word: builtins.match arg.pattern word != null) null [ "1k" "1s" "/a" ]
    else "x";
  value = arg:
    if arg.kind == "block" then { }
    else if arg.kind == "series" && arg.scope == "statement" then [ [ "x" "y" ] ]
    else if arg.kind == "series" then
      lib.replicate (lib.max 1 (arg.length.min or 1)) (scalar (builtins.head (builtins.head schema.scopes.${arg.scope}).args))
    else scalar arg;
  payload = form:
    let args = builtins.filter (arg: arg.name != form.identity or null) form.args; in
    if args == [ ] then true
    else if builtins.length args == 1 then value (builtins.head args)
    else lib.foldl' (all: arg: all // (if arg.kind == "block" then value arg else { ${arg.name} = value arg; })) { } args;
  sequences = { codes = "rewrites"; rules = "access"; };
  define = form:
    if sequences ? ${form.assigns or ""} then { ${sequences.${form.assigns}} = [{ ${form.name} = payload form; }]; }
    else if form ? identity then { ${form.name}.x = payload form; }
    else if form.cardinality == "many" then { ${form.name} = [ (payload form) ]; }
    else { ${form.name} = payload form; };
  configurations = lib.filterAttrs (_: lib.any (form: form.name == "statements")) schema.scopes;
  # another directive for the same field needs its own document
  other = form: form ? assigns && !(sequences ? ${form.assigns}) && form.name != form.assigns;
  every = lib.concatMapAttrs
    (scope: forms:
      let
        apart = lib.partition other forms;
        document = forms: check scope (map (form: { settings = define form; }) forms);
      in
      { ${scope} = document apart.wrong; }
      // lib.listToAttrs (map (form: lib.nameValuePair "${scope}.${form.name}" (document [ form ])) apart.right))
    configurations;

  native = {
    edge = sample (import ../../../../examples/nginx/edge.nix).services.nginx.settings;
    # nginx would stop at the file of another package
    gateway = sample (lib.recursiveUpdate (import ../../../../examples/nginx/gateway.nix { inherit lib; pkgs.mailcap = ""; }).services.nginx.settings {
      http.include = [ "/dev/null" ];
    });
    minimal = sample { events = { }; };
    text = sample {
      events = { };
      statements = [ "worker_shutdown_timeout 5s; # note" ];
      http.server.a = {
        listen = [ [ "127.0.0.1:18080" ] ];
        location = {
          "~ \"^/[0-9]{2}/(.*)$\"" = { statements = [ "set $a \"} ; {\";\nif ($a = \"x\") { return 204; }" [ "return" 200 "a  ;b" ] ]; };
          "^~ '/a b/'".return = 204;
          "/a/".location."= /a/b".return = [ "200" "nested" ];
        };
      };
    };
  };

  invalid = [
    { http.gzip = "on"; }
    { http.gzip_comp_level = 10; }
    { http.client_max_body_size = "10x"; }
    { http.client_max_body_size = "1g\n"; }
    { http.keepalive_time = "1h2d"; }
    { http.ssl_protocols = [ "TLSv1.4" ]; }
    { http.log_format = [ [ "main" ] ]; }
    { http.server_name = [ "a" ]; }
    { http.map = [{ args = [ "$a" ]; rows = [ ]; }]; }
    { http.unknown = true; }
    { events.gzip = true; }
    # each entry is the argument list of one statement
    (server { listen = [ "443" "ssl" ]; })
    (server { listen = [ [ ] ]; })
    (server { try_files = [ "$uri" ]; })
    (server { return = [ 301 "https://a" "b" ]; })
    (location { root = "/a"; alias = "/b"; })
    # nginx reads these in file order, so two spellings need one
    (location { return = 404; set = [ "$a" "b" ]; })
    (location { allow = "10.0.0.0/8"; deny = "all"; })
    { http.server."a\nb" = { }; }
  ]
  ++ map (match: server { location.${match} = { }; }) [ "" "/a b" "/a;" "/a {" "~ ^/[0-9]{2}$" "\"/a" "/a\n" "# a" "= " ]
  # native text holds complete statements and cannot leave its block
  ++ map (statement: server { statements = [ statement ]; }) [
    ""
    "# comment"
    "return 200"
    "return 200; }"
    "} location / {"
    "location / {"
    "return 200 \"open;"
    "return \"a\"b;"
    "{ return 200; }"
    ";"
    "return 200; # ;\n}"
    "content_by_lua_block { ngx.say('}') }"
  ];
  conflicts = [
    [{ http.keepalive_timeout = 65; } { http.keepalive_timeout = 75; }]
    [{ http.open_file_cache = [ "max=1" ]; } { http.open_file_cache = [ "inactive=20s" ]; }]
    # these take any number of arguments, but nginx refuses or replaces a second directive
    [{ http.resolver = [ "192.0.2.1" "valid=30s" ]; } { http.resolver = [ "192.0.2.2" ]; }]
    [{ worker_cpu_affinity = "auto"; } { worker_cpu_affinity = [ "01" "10" ]; }]
  ];
  merged = defs: text "http" (lib.mkMerge defs);
in
assert lib.all rejects invalid;
assert lib.all (defs: rejects (lib.mkMerge defs)) conflicts;
# words of any number join, and equal definitions of one statement agree
assert merged [{ gzip_types = [ "text/css" ]; } { gzip_types = lib.mkAfter [ "text/csv" ]; }] == "gzip_types text/css text/csv;";
assert merged [{ ssl_protocols = [ "TLSv1.2" ]; } { ssl_protocols = lib.mkAfter [ "TLSv1.3" ]; }] == "ssl_protocols TLSv1.2 TLSv1.3;";
assert merged [{ keepalive_timeout = 65; } { keepalive_timeout = [ "65" ]; }] == "keepalive_timeout 65;";
assert merged [{ keepalive_timeout = 65; } { keepalive_timeout = lib.mkForce [ 5 "10" ]; }] == "keepalive_timeout 5 10;";
# a definition with priority also replaces the other directives of an ordered group
assert text "http.location" (lib.mkMerge [{ set = [ "$a" "b" ]; } { return = lib.mkForce 404; }]) == "return 404;";
assert text "http.location"
  {
    rewrites = [{ set = [ "$a" "" ]; } { "if" = { condition = [ "$a" "!=" "x y" ]; "break" = true; }; } { "break" = true; }];
    access = [{ deny = "10.0.0.1"; } { allow = "all"; }];
  } == "deny 10.0.0.1;\nallow all;\nset $a \"\";\nif ( $a != \"x y\" ) {\nbreak;\n}\nbreak;";
# an included file can use what the block defines
assert text "http" { include = [ "/etc/a.conf" ]; log_format = [ [ "a" "b" ] ]; statements = [ "gzip on;" ]; server.a = { }; }
  == "log_format a b;\ninclude /etc/a.conf;\ngzip on;\n# a\nserver {\n\n}";
assert text "http.server" { order = [ "server_name" "listen" ]; listen = [ [ 80 ] ]; server_name = "a"; } == "server_name a;\nlisten 80;";
assert text "http"
  {
    log_format = [ [ "a" "\"\\n\" ; { # } '\n" ] [ "b" "#c" ] [ "c" "d#e" ] [ "d" "$x}" ] ];
  } == "log_format a \"\\\"\\\\n\\\" ; { # } '\n\";\nlog_format b \"#c\";\nlog_format c d#e;\nlog_format d \"$x}\";";
{
  # nginx judges each statement of these alone
  statements = builtins.attrNames every;
  documents = every // native;
  native = builtins.attrNames native;
  # nginx reads the whole text before this
  failures.gateway = "cannot load certificate \"/var/lib/acme/example.test/fullchain.pem\"";
}
