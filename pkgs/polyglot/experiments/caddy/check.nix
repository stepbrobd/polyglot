{ pkgs, polyglot, directory }:
let
  inherit (pkgs) lib caddy jq;
  api = import directory { inherit lib; };
  inventory = lib.importJSON (directory + "/inventory.json");
  entries = kind: lib.filter (e: e.kind == kind) inventory.entries;
  names = map (e: e.name);
  directives = entries "directive";
  callbacks = lib.listToAttrs (map (e: lib.nameValuePair e.name e.facts.callback) directives);
  constructors = lib.filter (e: e.facts.projection.status == "constructor") directives;
  modules = pkgs.writeText "modules.json" (builtins.toJSON (names (entries "module")));
  invalid = method: !(builtins.tryEval
    (builtins.deepSeq (api.render { site = [{ inherit method; }]; }) true)).success;
  check = route:
    let
      # a leading slash or at sign without a wildcard would be a matcher
      sequence = [{ method = "GET"; } { fs = "/disk"; } { method = "POST"; } { fs = "@cache"; }];
      site = if route then [{ route = sequence; }] else sequence;
      result = api.eval [{ settings = { inherit site; }; }];
      document = pkgs.writeText "values.json" (builtins.toJSON result.document);
      expected = map
        (s: s // { handler = if s ? method then "rewrite" else "vars"; })
        (if route then sequence else lib.filter (s: s ? fs) sequence ++ lib.filter (s: s ? method) sequence);
      nested = ".routes[0].handle[0]";
    in
    assert result.declared == { inherit site; };
    ''
      ${polyglot}/bin/polyglot render --schema ${directory}/schema.json --values ${document} > Caddyfile
      printf '%s\n' ${lib.escapeShellArg result.text} | cmp - Caddyfile
      ${caddy}/bin/caddy adapt --config Caddyfile --adapter caddyfile > config.json
      ${jq}/bin/jq -e '.apps.http.servers.srv0${nested}${lib.optionalString route nested}.routes[0].handle
        == ${builtins.toJSON expected}' config.json
    '';
in
assert builtins.length directives == 44 && builtins.length (lib.filter (e: e.facts.wrapped) directives) == 31;
assert callbacks.basic_auth == callbacks.basicauth && callbacks.log_skip == callbacks.skip_log;
assert names constructors == [ "fs" "method" "route" ];
assert lib.all invalid [ "" "one two" "one\nfs * two" "{test}" "\\" "#comment" "\"x\"" ];
pkgs.runCommand "caddyfile-transfer" { } ''
  export HOME=$TMPDIR
  ${caddy}/bin/caddy list-modules --json > modules.json
  ${jq}/bin/jq -e --slurpfile names ${modules} 'map(.module_name) | sort == ($names[0] | sort)' modules.json
  ${check false}
  ${check true}
  touch "$out"
''
