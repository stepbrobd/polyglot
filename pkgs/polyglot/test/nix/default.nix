{ lib }:
let
  evaluate = api: modules: (api.eval modules).text;
  # Synthetic forms use the default field layout.
  plan = schema: builtins.listToAttrs (map
    (f: lib.nameValuePair f.id {
      path = [ f.name ];
      key = null;
      inline = if map (a: a.name) f.args == [ "value" ] then "value" else null;
      delegated = null;
    })
    (lib.concatMap (s: s.forms) (builtins.attrValues schema.scopes)));
  runtime = args: import ../../backends/nix ({ plan = plan args.schema; } // args);
  origin = { path = "grammar"; line = 8; last = 9; };
  form = scope: name: cardinality: args: emit: {
    inherit name cardinality args emit;
    id = "${scope}.${name}";
    docs = null;
    origins = [ origin ];
  };
  slot = arg: { inherit arg; };
  scalar = name: cardinality: type: form "body" name cardinality
    [ (type // { name = "value"; }) ] [ "${name} " (slot "value") ";" ];
  switch = scalar "switch" "optional" { kind = "boolean"; yes = "on"; no = "off"; } // {
    origins = [ origin (origin // { path = "lexer"; last = 8; column = 2; }) ];
    docs.text = "Enable the switch.";
    docs.anchor = "https://example.test/manual#switch";
    review = "Use on and off.";
  };
  word = scalar "item" "many" { kind = "word"; };
  number = { kind = "integer"; ranges = [ [ 0 0 ] [ 3 65535 ] ]; };
  pair = form "body" "pair" "many"
    [ (number // { name = "count"; }) { name = "policy"; kind = "enum"; tokens = [ "a" "b" ]; } ]
    [ "pair " (slot "count") ", " (slot "policy") ";" ];
  name = { name = "name"; kind = "identifier"; max_length = 3; };
  matches = { name = "value"; kind = "series"; scope = "match"; separator = " "; terminator = ";"; };
  schema = {
    format = 1;
    language = "test";
    build.source_url = "https://example.test/release";
    root = "file";
    scopes.body.forms = [ switch word pair ];
    scopes.match.forms = [
      (form "match" "endpoint" "optional" [
        { name = "address"; kind = "ip"; }
        (number // { name = "port"; optional_prefix = " port "; })
      ] [ (slot "address") (slot "port") ])
      (form "match" "network" "optional" [{ name = "value"; kind = "network"; }] [ (slot "value") ])
      (form "match" "negate" "optional" [{ name = "value"; kind = "variant"; scope = "match"; }] [ "!" (slot "value") ])
      (form "match" "group" "optional" [ matches ] [ "{ " (slot "value") " }" ])
    ];
    scopes.file.forms = [
      (scalar "size" "optional" { kind = "lexeme"; pattern = "[0-9]+[KMG]?"; } // { id = "file.size"; })
      (scalar "label" "optional" { kind = "escaped"; } // { id = "file.label"; })
      (scalar "plugin" "optional" { kind = "braced"; } // { id = "file.plugin"; })
      (form "file" "accept" "optional" [ matches ] [ "accept { " (slot "value") " };" ])
      (form "file" "source" "optional" [{ name = "value"; kind = "quoted"; allow_backslash = false; nonempty = true; }] [ (slot "value") ])
      (form "file" "listen" "optional" [
        { name = "address"; kind = "ip"; }
        (number // { name = "port"; optional_prefix = " port "; })
      ] [ "listen " (slot "address") (slot "port") ";" ])
      (form "file" "empty" "many" [ name ] [ "empty " (slot "name") " { }" ])
      (scalar "via" "optional" { kind = "ipv6"; alternatives = [ "*" "none" ]; } // { id = "file.via"; })
      (scalar "mode" "optional" { kind = "boolean"; yes = "yes"; no = "no"; alternatives = [ "auto" ]; } // { id = "file.mode"; })
      (scalar "peer" "optional" { kind = "ip"; } // { id = "file.peer"; })
      (form "file" "address" "optional" [{ name = "value"; kind = "ipv4"; }]
        [ "address " (slot "value") ";" ])
      (form "file" "group" "many" [ name { name = "body"; kind = "block"; scope = "body"; } ]
        [ "group " (slot "name") " {\n" (slot "body") "\n}" ])
    ];
  };
  file = runtime { inherit lib schema; };
  body = runtime { inherit lib schema; scope = "body"; };
  rejects = v: !(builtins.tryEval (builtins.deepSeq v true)).success;
  unsupported = change: rejects (runtime {
    inherit lib;
    schema = schema // { scopes.body.forms = [ (switch // change) ]; root = "body"; };
  }).settings;

  common.settings = { switch = lib.mkDefault false; item = [ "a" ]; };
  local.settings = { switch = true; item = lib.mkBefore [ "b" ]; };
  extra.settings.item = lib.mkAfter [ "a" ];
  merged = modules: (lib.evalModules {
    modules = [{ options.settings = body.settings; }] ++ modules;
  }).config.settings;
  finalize = module: { settings = merged [ module ]; };
  pairs = count: { pair = [{ inherit count; policy = "b"; }]; };
  address = "192.0.2.3";
  group = { name = "g_1"; body = pairs 3; };
  docs = lib.optionAttrSetToDocList (lib.evalModules {
    modules = [{ options.services.test.settings = body.settings; }];
  }).options.services.test;
  variantDocs = map (d: d.name) (lib.optionAttrSetToDocList (lib.evalModules {
    modules = [{ options.settings = file.settings; }];
  }).options);
  switchDoc = lib.findFirst (o: o.name == "services.test.settings.switch") null docs;
in
assert lib.all (format: rejects (runtime { inherit lib; schema = schema // { inherit format; }; }).settings)
  [ 0 2 1.0 "1" ];
assert rejects (runtime { inherit lib schema; scope = "typo"; }).settings;
assert rejects (runtime {
  inherit lib schema;
  plan = lib.recursiveUpdate (plan schema) { "match.network".path = [ "host" ]; };
}).settings;
assert !unsupported { };
assert unsupported { cardinality = "required"; };
assert unsupported { args = [{ name = "value"; kind = "raw"; }]; };
assert unsupported { emit = [{ expression = "value"; }]; };
assert unsupported { emit = [ (slot "missing") ]; };
assert unsupported { emit = [ (slot "value") (slot "value") ]; };
assert unsupported { emit = [ "literal" ]; };
assert unsupported { args = [{ name = "value"; kind = "block"; scope = "missing"; }]; };
assert lib.hasInfix "Enable the switch." switchDoc.description;
assert lib.hasInfix "Use on and off." switchDoc.description;
assert lib.hasInfix "body.switch" switchDoc.description;
assert lib.hasInfix "grammar:8-9" switchDoc.description;
assert lib.hasInfix "lexer:8:2" switchDoc.description;
assert lib.hasInfix "(https://example.test/manual#switch)" switchDoc.description;
assert lib.hasInfix "(https://example.test/release/grammar#L8)" switchDoc.description;
assert merged [ ] == null;
assert (merged [{ settings.item = [ ]; }]).item == [ ];
assert (merged [{ settings.item = null; }]).item == null;
assert file.render { via = "*"; mode = "auto"; } == "via *;\nmode auto;";
assert file.render { via = "::1"; mode = false; } == "via ::1;\nmode no;";
assert rejects (file.render { via = "192.0.2.1"; });
assert rejects (file.render { mode = "no"; });
assert builtins.elem "settings.accept.*.network" variantDocs;
assert builtins.elem "settings.accept.*.group" variantDocs;
assert !(lib.any (s: lib.hasPrefix "settings.accept.*.group." s || lib.hasPrefix "settings.accept.*.negate." s) variantDocs);
assert builtins.elem "settings.accept.*.endpoint.port" variantDocs;
assert file.render
  {
    accept = [{ endpoint = { inherit address; port = 53; }; } { negate.endpoint.address = "::1"; }];
  } == "accept { 192.0.2.3 port 53; !::1; };";
assert file.render { accept = [{ negate.group = [{ network = "::1/128"; }]; } { network = "192.0.2.0/24"; }]; }
  == "accept { !{ ::1/128; }; 192.0.2.0/24; };";
assert lib.all (network: file.render { accept = [{ inherit network; }]; } == "accept { ${network}; };") [
  "::/0"
  "2001:db8:8000::/33"
  "::ffff:192.0.2.0/120"
  "192.0.2.128/25"
  "0.0.0.0/0"
];
assert file.render { accept = [ ]; } == "accept {  };";
assert lib.all (v: rejects (file.render { accept = [ v ]; })) [
  { endpoint = { inherit address; port = 65536; }; }
  { negate.group = [{ network = "::1/129"; }]; }
  { network = "192.0.2.0/033"; }
  { network = "192.0.2.1/24"; }
  { network = "2001:db8::1/32"; }
  { network = "::ffff:192.0.2.1/120"; }
  { network = "2001:db8:8080::/33"; }
  { network = "192.0.2.0/33"; }
  { negate.unknown = true; }
  { network = "192.0.2.1"; group = [ ]; }
];
assert rejects (file.render { source = ""; });
assert rejects (file.render { source = "a\\"; });
assert (body.eval [ ]).declared == null;
assert (body.eval [{ settings = { }; }]).declared == { };
assert (body.eval [{ settings.item = [ ]; }]).declared == { item = [ ]; };
assert (file.eval [{ settings.group = [ group ]; }]).declared == { group = [ group ]; };
assert (file.eval [{ settings.accept = [{ negate.endpoint = { inherit address; }; }]; }]).declared
  == { accept = [{ negate.endpoint = { inherit address; }; }]; };
assert (body.eval [ ]).document == { scope = "body"; items = [ ]; };
assert (body.eval [ common local extra ]).declared.item == [ "b" "a" "a" ];
assert (file.eval [{ settings.listen.address = "::1"; }]).document == {
  scope = "file";
  items = [{ form = "file.listen"; args.address = "::1"; }];
};
assert evaluate body [ ] == "";
assert file.render { label = "text \"value\"\n"; } == "label \"text \\\"value\\\"\n\";";
assert file.render { label = "\\\\"; } == "label \"\\\\\";";
assert file.render { plugin = " x{body}\\} "; } == "plugin { x{body}\\} };";
assert file.render { size = "130M"; } == "size 130M;";
assert lib.all (v: rejects (file.render v)) [
  { label = "\\"; }
  { label = "\\\""; }
  { plugin = "}{"; }
  { plugin = "\\"; }
  { plugin = "{"; }
  { size = "20M;"; }
  { size = "ten"; }
];
assert body.render null == "";
assert evaluate body [ common local extra ] == "switch on;\nitem b;\nitem a;\nitem a;";
assert evaluate body [ common { settings.item = lib.mkForce [ ]; } ] == "switch off;";
assert evaluate body [ common { settings.switch = null; } ] == "item a;";
assert evaluate body [ local { settings.switch = true; } ] == "switch on;\nitem b;";
assert rejects (evaluate body [ local { settings.switch = false; } ]);
assert rejects (evaluate body [ local { settings.switch = null; } ]);
assert rejects (evaluate body [ local { settings.item = null; } ]);
assert body.render (merged [ common local ]) == "switch on;\nitem b;\nitem a;";
assert rejects (evaluate body (map finalize [ common local ]));
assert body.render { pair = [{ count = 0; policy = "a"; } { count = 65535; policy = "b"; }]; }
  == "pair 0, a;\npair 65535, b;";
assert lib.all (n: rejects (body.render (pairs n))) [ (-1) 1 2 65536 "3" ];
assert body.render { item = [ "a-B_4.c" ]; } == "item a-B_4.c;";
assert lib.all (s: rejects (body.render { item = [ s ]; })) [ "" "a b" "a\nb" "a;" ];
assert rejects (body.render { unknown = true; });
assert rejects (body.render { switch = "on"; });
assert rejects (body.render { pair = [{ count = 3; }]; });
assert rejects (body.render { pair = [{ count = 3; policy = "c"; }]; });
assert lib.all (ip: file.render { peer = ip; } == "peer ${ip};")
  [ "192.0.2.1" "::" "::1" "2001:DB8::" "1:2:3:4:5:6:7:8" "::ffff:192.0.2.1" ];
assert lib.all (ip: rejects (file.render { peer = ip; }))
  [ "001.2.3.4" "1:2:3" "1::2::3" ":::1" "1:2:3:4:5:6:7::8" "1::12345" "fe80::1%eth0" "::ffff:192.0.2.300" "::1/128" "2001:db8::1;" ];
assert file.render { listen.address = "::1"; } == "listen ::1;";
assert evaluate file [{ settings.listen.address = "::1"; } { settings.listen.port = 0; }] == "listen ::1 port 0;";
assert rejects (file.render { listen = { address = "::1"; port = 65536; }; });
assert evaluate file [
  { settings = { empty = lib.mkAfter [{ name = "a"; }]; group = [ group ]; }; }
  { settings = { empty = lib.mkBefore [{ name = "b"; }]; inherit address; }; }
] == "empty b { }\nempty a { }\naddress 192.0.2.3;\ngroup g_1 {\npair 3, b;\n}";
assert evaluate file [{ settings.address = address; } { settings = lib.mkForce { }; }] == "";
assert rejects (evaluate file [{ settings.address = address; } { settings.address = "192.0.2.4"; }]);
assert lib.all (s: rejects (file.render { address = s; })) [ "0.0.0.01" "256.0.0.0" "0.0.0" ];
assert lib.all (v: rejects (file.render v)) [
  [{ inherit address; }]
  { switch = true; }
  { empty = "x"; }
  { empty = [{ name = "0x"; }]; }
  { empty = [{ name = "four"; }]; }
  { inherit group; }
  { group = [{ name = "g"; body = pairs 1; }]; }
];
import ./program.nix { inherit lib runtime form slot rejects; }
