{ lib, runtime, form, slot, origin, rejects }:
let
  rule = symbols: { inherit symbols origin; };
  grammar = {
    tokens = {
      LET = "let";
      "$@" = "";
      "';'" = ";";
      NAME.pattern = "[a-z]+";
      MODE.choices = [ "on" "off" ];
    };
    rules.conf = [
      (rule [ "LET" "NAME" "$@" "mode" "';'" ])
      (rule [ "conf" "conf" ] // { tag = "pair"; })
    ];
    rules.mode = [ (rule [ ]) (rule [ "MODE" ]) ];
  };
  arg = { name = "value"; kind = "syntax"; start = "conf"; };
  declaration = form "declarations" "many" [ arg ] [ (slot "value") ];
  schema = {
    inherit grammar;
    host.name = "test";
    root = "file";
    format = 6;
    scopes.file = [ declaration ];
  };
  names = extra:
    let
      label = { name = "value"; kind = "identifier"; except = "words"; length.max = 4; } // extra;
      named = form "name" "optional" [ label ] [ (slot "value") ];
    in
    runtime {
      inherit lib;
      schema = schema // {
        scopes.file = [ declaration named ];
        identifier.pattern = "[a-z]+";
        grammar = grammar // { rules = grammar.rules // { words = [ (rule [ "LET" ]) ]; }; };
      };
    };
  api = runtime { inherit lib schema; };
  mixed = runtime {
    inherit lib;
    schema = schema // {
      identifier.pattern = "[a-z]+";
      scopes.file = [
        (declaration // { args = [ (arg // { alternatives = [ "default" ]; }) ]; })
        (form "limit" "optional" [{
          name = "value";
          kind = "integer_expr";
          ranges = [ [ 1 4 ] ];
          alternatives = [ "off" ];
        }] [ (slot "value") ])
      ];
    };
  };
  docs = lib.optionAttrSetToDocList (lib.evalModules {
    modules = [{ options.settings = api.settings; }];
  }).options;
  tag = "LET NAME $@ mode ';'";
  entry = name: mode: { ${tag} = [ name mode ]; };
  empty = { "" = [ ]; };
  first = entry "x" empty;
  second = entry "y" { MODE = [ "on" ]; };
  nested = { pair = [ first second ]; };
  deep = builtins.foldl' (tree: leaf: { pair = [ tree leaf ]; }) second (lib.replicate 2048 first);
  merged = api.eval [
    { settings.declarations = lib.mkAfter [ second ]; }
    { settings.declarations = [ nested ]; }
  ];
  declarations = [ nested second ];
  bad = tree: rejects (api.eval [{ settings.declarations = [ tree ]; }]).declared;
  invalid = change: rejects (runtime { inherit lib; schema = schema // change; }).settings.description;
in
assert lib.any
  (o: o.name == "settings.declarations" && lib.hasInfix "conf syntax tree" o.type
    && lib.hasInfix "production tag" o.description)
  docs;
assert merged.declared == { inherit declarations; };
assert merged.document == {
  scope = "file";
  items = map (value: { form = "file.declarations"; args = { inherit value; }; }) declarations;
};
assert merged.text == "let x ; let y on ;\nlet y on ;";
assert api.render { declarations = [ deep ]; } == "let y on ;" + lib.concatStrings (lib.replicate 2048 " let x ;");
assert api.render { inherit declarations; } == merged.text;
assert api.render { declarations = [ ]; } == "";
assert mixed.render { declarations = [ first "default" ]; limit = "off"; } == "let x ;\ndefault\noff";
assert mixed.render { limit = 3; } == "3";
assert mixed.render { limit.symbol = "maximum"; } == "maximum";
assert rejects (mixed.render { limit = 5; });
assert rejects (mixed.render { declarations = [ "unknown" ]; });
assert (names { }).render { name = "city"; } == "city";
assert rejects ((names { }).render { name = "let"; });
assert rejects ((names { }).render { name = "state"; });
assert lib.all (extra: rejects (names extra).settings.description) [
  { except = "missing"; }
  { except = "conf"; }
  { except = "mode"; }
  { length.max = 0; }
];
assert invalid { grammar = null; };
assert lib.all (rules: invalid { grammar = grammar // { rules = grammar.rules // rules; }; }) [
  { mode = [ ]; }
  { mode = [ (rule [ "missing" ]) ]; }
  { mode = [ (rule [ ]) (rule [ ]) ]; }
  { mode = [ (rule [ ] // { tag = "outPath"; }) ]; }
  { mode = [ (rule [ ] // { tag = "__toString"; }) ]; }
];
assert lib.all (extra: invalid { scopes.file = [ (declaration // { args = [ (arg // extra) ]; }) ]; }) [
  { start = "unknown"; }
  { alternatives = [ ]; }
  { alternatives = [ "off" "off" ]; }
  { alternatives = [ "invalid;" ]; }
  { kind = "ip"; prefix = "compact"; alternatives = [ "192.0.2.1" ]; }
  { kind = "integer"; ranges = [ [ 1 4 ] ]; alternatives = [ "2" ]; }
  { kind = "lexeme"; pattern = "[a-z]+"; alternatives = [ "off" ]; }
];
assert lib.all (token: invalid { grammar = grammar // { tokens = grammar.tokens // { NAME = token; }; }; }) [
  { }
  { pattern = "[a-z]+"; choices = [ "x" ]; }
  { pattern = "[a-z]*"; }
  { choices = [ ]; }
  { choices = [ "" ]; }
  { choices = [ "x" "x" ]; }
];
assert lib.all bad [
  "let x ;"
  [ first ]
  { }
  (first // { extra = [ ]; })
  { missing = [ ]; }
  { "conf conf" = [ first second ]; }
  { pair = first; }
  { pair = [ first ]; }
  { pair = [ first second first ]; }
  { pair = [ first "x" ]; }
  { ${tag} = [ "let" "x" empty ]; }
  (entry "x" "on")
  (entry "x" { "" = [ "on" ]; })
  (entry "x" { MODE = [ "other" ]; })
  (entry "x" { MODE = [ true ]; })
  (entry "x;" empty)
  (entry "x y" empty)
  (entry 1 empty)
  (entry first empty)
];
true
