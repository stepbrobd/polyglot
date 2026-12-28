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
      selected = builtins.filter (s: !(builtins.elem s excluded)) names;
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
    { global.option = [{ name = "http_port"; args = [ "8082" ]; }]; }
    { global.pki = [{ } { }]; }
    (site [{ proxy = { }; }])
    (site [{ respond.args = [ "{$SITE}" ]; }])
    (site [{ respond.block = [{ name = "import"; args = [ "path" ]; }]; }])
    (site [{ route = [{ method = "GET"; fs = "disk"; }]; }])
  ] ++ map (value: site [{ method = value; }]) [ "" "one two" "one\nfs * two" "{test}" "\\" "#comment" "\"x\"" ];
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
    cases "directive" [ "directive" "matcher" ] (import ./http.nix { inherit lib; })
    // cases "global" [ ] (import ./global.nix { inherit lib; })
    // {
      example = sample (import ../../../../examples/caddy/edge.nix).services.caddy.caddyfile;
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
  };
}
