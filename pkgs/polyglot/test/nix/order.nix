{ lib, runtime, form, slot, rejects }:
let
  word = name: form name "many" [{ name = "value"; kind = "word"; }] [ "${name} " (slot "value") ";" ];
  spelling = name: word name // { assigns = "word"; };
  written = { sequence = "changes"; inline = "value"; };
  api = runtime {
    inherit lib;
    schema = {
      format = 7;
      host.name = "test";
      identifier.pattern = "[a-z]+";
      root = "file";
      scopes.file = [
        (word "log")
        (spelling "first")
        (spelling "second")
        (form "switch" "optional" [ ] [ "switch;" ])
        (form "plain" "many" [ ] [ "plain;" ] // { assigns = "word"; })
        (form "unit" "many" [{ name = "name"; kind = "identifier"; }] [ "unit " (slot "name") ";" ] // { identity = "name"; })
      ];
    };
    plan.file = {
      order = "place";
      fields = {
        log.inline = "value";
        first = written;
        second = written;
        plain.sequence = "changes";
        switch = { };
        unit = { };
      };
    };
  };
  text = modules: builtins.replaceStrings [ "\n" ] [ " " ]
    (api.eval (map (m: if lib.isFunction m then m else { settings = m; }) modules)).text;
  units.unit = { a = { }; b = { }; };
  logs.log = [ "x" "y" "z" ];
  switch.switch = true;
in
# the listed declarations exchange places and the others stay
assert text [ units logs switch ] == "log x; log y; log z; switch; unit a; unit b;";
assert text [ units logs switch { place = [{ unit = "b"; } "switch"]; } ]
  == "log x; log y; log z; unit b; unit a; switch;";
assert text [ units { place = [ ]; } ] == text [ units ];
# another module can add a declaration to a complete order or extend the order
assert text [ units { place = [{ unit = "b"; } { unit = "a"; }]; } switch { unit.c = { }; } ]
  == "switch; unit b; unit a; unit c;";
assert text [ units { place = [{ unit = "b"; } { unit = "a"; }]; } switch { place = lib.mkBefore [ "switch" ]; } ]
  == "switch; unit b; unit a;";
# the last mention of a path covers its remaining occurrences
assert text [ logs switch { place = [ "switch" "log" ]; } ] == "switch; log x; log y; log z;";
assert text [ logs switch { place = [ "log" "switch" "log" ]; } ] == "log x; switch; log y; log z;";
assert lib.all (place: rejects (text [ units logs { inherit place; } ])) [
  [ "switch" ]
  [ "unit" ]
  [{ unit = "c"; }]
  [{ unit = "a"; } { unit = "a"; }]
  [ "log" "log" "log" "log" ]
  [{ outPath = "log"; }]
];
# a statement without arguments is absent when false, so it replaces no other spelling
assert api.render { switch = false; } == "";
assert (api.eval [{ settings.switch = false; }]).declared == { };
assert text [{ plain = lib.mkForce false; first = "x"; }] == "first x;";
assert text [{ plain = lib.mkForce true; first = "x"; }] == "plain;";
assert text [{ plain = true; first = lib.mkForce "x"; }] == "first x;";
assert text [{ changes = [{ plain = true; } { first = "x"; } { plain = true; }]; }] == "plain; first x; plain;";
assert lib.all (settings: rejects (text [ settings ])) [
  { switch = { }; }
  { changes = [{ plain = false; }]; }
  { plain = true; first = "x"; }
];
# two spellings of one destination need a relative order
assert rejects (text [{ first = "x"; second = "y"; }]);
assert rejects (text [{ first = "x"; second = "y"; place = [ "second" ]; }]);
assert text [ units { first = "x"; second = "y"; place = [ "second" "first" ]; } ]
  == "second y; first x; unit a; unit b;";
assert rejects (text [{ first = "x"; changes = [{ first = "y"; }]; }]);
assert text [ units { first = "x"; changes = [{ first = "y"; } { second = "z"; }]; place = [ "changes" "first" ]; } ]
  == "first y; second z; first x; unit a; unit b;";
# a definition with higher priority replaces every other spelling
assert text [{ first = lib.mkDefault "x"; } { second = "y"; }] == "second y;";
assert text [{ first = lib.mkDefault "x"; } { changes = [{ second = "y"; } { first = "z"; }]; }] == "second y; first z;";
assert text [{ changes = lib.mkDefault [{ second = "y"; }]; } { first = "x"; }] == "first x;";
assert text [{ first = lib.mkDefault "x"; } { second = "y"; } { changes = lib.mkForce [{ first = "z"; }]; }] == "first z;";
assert text [{ first = lib.mkDefault "x"; } { second = null; }] == "first x;";
assert text [{ first = lib.mkDefault "x"; } { second = lib.mkDefault "y"; } { second = lib.mkForce null; }] == "first x;";
assert text [{ first = lib.mkDefault "x"; } { second = lib.mkIf false "y"; }] == "first x;";
assert rejects (text [{ first = lib.mkDefault "x"; } { second = lib.mkDefault "y"; }]);
# an order can name a replaced spelling
assert text [{ log = [ "a" ]; first = lib.mkDefault "x"; place = [ "first" "log" "second" ]; } { second = "y"; }]
  == "log a; second y;";
assert text [{ log = [ "a" ]; first = lib.mkDefault "x"; place = [ "second" "first" "log" ]; } { second = "y"; }]
  == "second y; log a;";
assert rejects (text [{ first = "x"; place = [ "second" ]; }]);
# or a statement that another module turns off
assert text [{ log = [ "a" ]; switch = lib.mkDefault true; place = [ "switch" "log" ]; } { switch = false; }] == "log a;";
# a definition can depend on another spelling of its destination and never evaluates a replaced value
assert text [{ first = "x"; } ({ config, ... }: { settings.changes = lib.mkIf (config.settings.first == null) [{ first = "y"; }]; })]
  == "first x;";
assert text [ ({ config, ... }: { settings.switch = lib.mkIf (config.settings.first == "x") true; }) { first = "x"; } ] == "first x; switch;";
assert text [{ first = lib.mkDefault (throw "replaced"); } { second = "y"; }] == "second y;";
true
