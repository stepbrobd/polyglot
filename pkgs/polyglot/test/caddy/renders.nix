{ lib, runtime, schema }:
let
  api = runtime { inherit lib schema; };
  check = modules:
    let result = api.eval modules; in
    assert (api.eval [{ settings = result.declared; }]).document == result.document;
    { inherit (result) text document; };
  sample = settings: check [{ inherit settings; }];
  cases = scope: excluded: definitions:
    let
      names = map (f: f.name) schema.scopes.${scope};
      selected = builtins.sort builtins.lessThan (lib.subtractLists excluded names);
    in
    assert builtins.attrNames definitions == selected;
    lib.mapAttrs' (name: value: lib.nameValuePair "${scope}_${name}" (sample value)) definitions;

  sequence = [{ method = "GET"; } { fs = "/disk"; } { method = "POST"; } { fs = "@cache"; }];
  site = fields: { site.":8881" = fields; };
  early.settings = site (lib.mkBefore (lib.take 2 sequence));
  late.settings = site (lib.mkAfter (lib.drop 2 sequence));
  rejects = settings: !(builtins.tryEval (builtins.deepSeq (api.render settings) true)).success;
  invalid = [
    { site."import" = [ ]; }
    { site."localhost\n:8881" = [ ]; }
    { global.http_port = 65536; }
    { global.grace_period = "10s\nadmin off"; }
    { global.debug = { }; }
    # a known option keeps its own type
    { global.option = [{ name = "http_port"; args = [ "8082" ]; }]; }
    { global.option = [{ name = "import"; args = [ "base" ]; }]; }
    { snippet."a b" = [ ]; }
    (site [{ directive.name = "import"; }])
    # a file could set a port that the service does not know
    { global.import.args = [ "global.conf" ]; }
    { global.pki = [{ } { }]; }
    (site [{ proxy = { }; }])
    (site [{ respond.args = [ "{$SITE}" ]; }])
    (site [{ respond.args = [ "\"{$SITE}\"" ]; }])
    (site [{ respond.args = [ "`{$SITE}`" ]; }])
    (site [{ respond.args = [ "{" ]; }])
    (site [{ respond.args = [ "<<END" ]; }])
    (site [{ respond.block = [{ name = "}"; }]; }])
    (site [{ route = [{ method = "GET"; fs = "disk"; }]; }])
  ]
  # caddy puts the argument of an import into the snippet without its quotes
  ++ map (arg: site [{ import.args = [ "base" arg ]; }]) [ "\"}\"" "\"{\"" "`{}`" "\"a\nb\"" "`a\nb`" "\"{$SITE}\"" "\"}{$SITE}\"" ]
  # native text holds complete statements and cannot leave its block
  ++ map (text: site [ text ]) [
    ""
    "# comment"
    "respond\n}\n:8882 {"
    "handle {"
    "{\nrespond\n}"
    "{} respond"
    "respond \"open"
    "respond `open"
    "respond <<END\n}\nEND"
    "respond \\"
    "respond {$SITE}"
    "respond \"{$SITE}\""
    "# \\ {\n}\nrespond"
  ]
  ++ map (value: site [{ method = value; }]) [ "" "one two" "one\nfs * two" "{test}" "\\" "#comment" "\"x\"" ];
  global_options = {
    global = {
      debug = true;
      http_port = 8080;
      https_port = 8443;
      grace_period = "5s";
      shutdown_delay = "10s";
      default_sni = "localhost";
      order = [{ args = [ "root" "first" ]; }];
      storage = { args = [ "file_system" ]; block = [{ name = "root"; args = [ "/data" ]; }]; };
      storage_check.args = [ "off" ];
      storage_clean_interval.args = [ "off" ];
      acme_ca = "https://example.com";
      acme_ca_root = "/path/to/ca.crt";
      ocsp_stapling.args = [ "off" ];
      email = "test@example.com";
      admin.args = [ "off" ];
      on_demand_tls.block = [{ name = "ask"; args = [ "https://example.com" ]; }];
      local_certs = true;
      key_type = "ed25519";
    };
    site.":80" = [ ];
  };
in
assert lib.all rejects invalid;
assert check [ late early ] == sample (site sequence);
{
  documents =
    cases "directive" [ "matcher" ] (import ./http.nix { inherit lib; })
    // cases "global" [ ] (import ./global.nix { inherit lib; })
    // {
      example = sample (import ../../../../examples/caddy/edge.nix).services.caddy.settings;
      gateway = sample (import ../../../../examples/caddy/gateway.nix { inherit lib; }).services.caddy.settings;
      # the build of Caddy with these plugins is not part of the tests
      plugins = sample (import ../../../../examples/caddy/plugins.nix { pkgs = { }; }).services.caddy.settings;
      sorted = check [ late early ];
      ordered = sample (site [{ route = sequence; }]);
      explicit = sample {
        global.http_port = 8080;
        site.":8881" = [
          { matcher = { name = "api:v1"; args = [ "path" "/health" ]; }; }
          { directive = { name = "method"; args = [ "@api:v1" "GET" ]; }; }
        ];
      };
      global_options = sample global_options;
      # a snippet can use names, text and arguments that the settings do not know
      snippets = sample {
        snippet.base = [
          { import.args = [ "headers" "`max-age=60; preload`" "\"\"" "\"{a}\"" "\"}{b\"" "`$1 {`" ]; }
          "encode {\n  gzip # } \"\n  zstd\n}"
        ];
        snippet.headers = [{
          header.block = [
            { name = ">Strict-Transport-Security"; args = [ "{args[0]}" ]; }
            { name = "?Referrer-Policy"; args = [ "\"no-referrer\"" ]; }
            "-Server"
          ];
        }];
        global.servers = [{ block = [ "protocols h1 h2" ]; }];
        site.":8881" = lib.mkMerge [
          [{ import.args = [ "base" ]; }]
          (lib.mkAfter [ "respond \"} {\" 200" ])
        ];
      };
      plugin_directive = sample (site [{ directive = { name = "sigsci"; args = [ "unix" "/run/agent.sock" ]; }; }]);
      plugin_option = sample {
        global.option = [{ name = "oidc"; args = [ "staff" ]; block = [ "issuer https://sso.example.test" ]; }];
        site.":8881" = [ ];
      };
      http_only_on_localhost = sample {
        site."localhost:80" = [{
          respond = { args = [ "/version" "200" ]; block = [{ name = "body"; args = [ "\"hello from localhost\"" ]; }]; };
        }];
      };
      handle_nested_in_route = sample (site [{
        route = [
          { handle = { args = [ "/foo/*" ]; block = [{ name = "respond"; args = [ "\"Foo\"" ]; }]; }; }
          { handle.block = [{ name = "respond"; args = [ "\"Bar\"" ]; }]; }
        ];
      }]);
    };
  failures = {
    global_dns = "module not registered: dns.providers.http";
    global_acme_dns = "no provider specified";
    global_filesystem = "module not registered: caddy.fs.os";
    global_option = "unrecognized global option: oidc";
    directive_directive = "unrecognized directive: sigsci";
    plugin_directive = "unrecognized directive: sigsci";
    plugin_option = "unrecognized global option: oidc";
    plugins = "unrecognized global option: oidc";
  };
}
