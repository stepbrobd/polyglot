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
    format = 7;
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
  inherit (api.syntax) build;
  extend = alternatives: (runtime {
    inherit lib;
    schema = schema // { grammar = grammar // { rules = grammar.rules // { conf = alternatives; }; }; };
  }).syntax;
  chain = extend [
    (rule [ ] // { tag = "nil"; })
    (rule [ "NAME" ] // { tag = "single"; })
    (rule [ "conf" "';'" "NAME" ] // { tag = "more"; })
  ];
  typed = (runtime {
    inherit lib;
    schema = schema // {
      grammar = grammar // {
        signatures = [
          { symbol = "MODE"; tag = "on"; args = [ "any" ]; result = "bool"; inherit origin; }
          { symbol = "MODE"; tag = "on"; args = [ "int" ]; inherit origin; }
          { symbol = "conf"; tag = "pair"; args = [ "int" "any" ]; inherit origin; }
        ];
      };
    };
  }).syntax;
  wait = name: form name "optional" [{ name = "value"; kind = "enum"; tokens = [ "on" ]; }] [ "${name} " (slot "value") ];
  lined = steps: change: text: runtime {
    inherit lib;
    schema = schema // {
      grammar = grammar // {
        text = { string = "\"[^\"]*\""; comment = "#[^\n]*"; stop = "[$]"; word = "[a-z{}]+"; } // text;
      };
      scopes.file = [
        declaration
        (form "body" "optional" [ ({ name = "value"; kind = "series"; scope = "step"; separator = "\n"; terminator = ""; text = true; } // change) ]
          [ "{\n" (slot "value") "\n}" ])
      ];
      scopes.step = steps;
    };
  };
  steps = [ (wait "wait") (wait "stop") ];
  lines = body: (lined steps { } { }).render { inherit body; };
  statements = body: (lined steps { } { word = "[a-z]+"; terminator = ";"; }).render { inherit body; };
  aliases = extend [
    (rule [ "NAME" ] // { tag = "first"; })
    (rule [ "NAME" ] // { tag = "second"; })
  ];
  mixed = runtime {
    inherit lib;
    schema = schema // {
      identifier.pattern = "[a-z]+";
      scopes.file = [
        (declaration // { args = [ (arg // { alternatives = [ "default" ]; }) ]; })
        (form "limit" "optional" [{
          name = "value";
          kind = "integer";
          symbol = true;
          ranges = [ [ 1 4 ] ];
          alternatives = [ "off" ];
        }] [ (slot "value") ])
      ];
    };
  };
  docs = lib.optionAttrSetToDocList (lib.evalModules {
    modules = [{ options.settings = api.settings; }];
  }).options;
  # `conf` derives a separator outside braces and `block` only inside them
  native = runtime {
    inherit lib;
    schema = schema // {
      grammar = grammar // {
        tokens = grammar.tokens // { "'{'" = "{"; "'}'" = "}"; };
        rules = grammar.rules // { block = [ (rule [ "'{'" "conf" "'}'" ]) ]; };
        text = { string = "\"[^\"\n]*\""; comment = "#[^\n]*\n"; stop = "[\"#]"; };
      };
      scopes.file = [
        declaration
        (form "block" "optional" [ (arg // { start = "block"; }) ] [ (slot "value") ])
      ];
    };
  };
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
assert (builtins.fromJSON (builtins.toJSON api.syntax.rules)) == api.syntax.rules;
assert api.syntax.rules.conf."let" == { inherit tag; args = [ "NAME" "mode" ]; };
assert typed.rules == api.syntax.rules && api.syntax.signatures == { };
assert typed.signatures.conf.pair == [{ args = [ "int" "any" ]; }];
assert typed.signatures.MODE.on == [{ args = [ "any" ]; result = "bool"; } { args = [ "int" ]; }];
assert typed.build.conf.conf first second == nested;
assert build.conf."let" "x" build.mode.empty == first;
assert build.conf."let" "y" (build.mode.mode "on") == second;
assert build.conf.conf first second == nested;
assert api.syntax.render "conf" nested == "let x ; let y on ;";
assert rejects (build.conf."let" "x y" empty);
assert rejects (build.conf."let" "x" first);
assert rejects (build.mode.mode "unknown");
assert aliases.build.conf."@first" "a" == { first = [ "a" ]; };
assert aliases.build.conf."@second" "a" == { second = [ "a" ]; };
assert !(api.syntax.list ? conf);
assert chain.list.conf [ ] == { nil = [ ]; };
assert chain.list.conf [ "a" "b" ] == { more = [{ single = [ "a" ]; } "b"]; };
assert chain.render "conf" (chain.list.conf [ "a" "b" ]) == "a ; b";
assert rejects (chain.list.conf [ "a" "b;" ]);
assert rejects (chain.list.conf "a");
assert rejects (chain.render "absent" empty);
assert rejects (chain.render [ ] empty);
assert rejects (api.syntax.render "conf" (build.conf.conf first (entry "y" { invalid = [ ]; })));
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
assert lines [{ wait = "on"; } "wait off\nloop {\n  \"}\" # {\n}"] == "{\nwait on\nwait off\nloop {\n  \"}\" # {\n}\n}";
assert lines [ "wait \\\n off" ] == "{\nwait \\\n off\n}";
assert lib.all (text: rejects (lines [ text ])) [ "" "# a" "{\na\n}" "{} a" "a {" "a\n}\n{\n" "a \"b" "a $" "a \\" "A" ];
# only a language with a word pattern has such text, and it has no text in trees
assert rejects ((lined steps { text = false; } { }).render { body = [ ]; });
assert rejects ((lined steps { kind = "enum"; tokens = [ "on" ]; } { }).render { });
assert rejects ((lined steps { } { }).render { declarations = [ "let x ;" ]; });
# an entry without a tag could be a string itself
assert rejects ((lined [ (wait "wait") ] { } { }).render { body = [ ]; });
# with a terminator, a line break only separates words
assert lib.all (text: statements [ text ] == "{\n${text}\n}")
  [ "a b;" "a\n b;" "a { b; }" "a { } # note" "a \"}\" ;" "# ;\na;" ];
assert lib.all (text: rejects (statements [ text ]))
  [ "" "# a" ";" "a" "a; }" "a { b }" "{ a; }" "a { b;" "a \"b\"c;" "a $;" "A;" ];
assert native.render { declarations = [ "let x;" { pair = [ "# }\nlet y;" second ]; } ]; block = "{ let x; }"; }
  == "let x;\n# }\nlet y; let y on ;\n{ let x; }";
assert native.syntax.build.conf.conf "let x;" second == { pair = [ "let x;" second ]; };
assert lib.all (text: rejects (native.render { declarations = [ text ]; })) [ "" " " "}{" "{" "\"" "# open" "\"a\nb\"" ];
assert rejects (native.render { block = "{ let x; }; let y"; });
# a list takes several statements, a child takes one
assert native.render { declarations = [ "let x; let y;" ]; } == "let x; let y;";
assert rejects (native.syntax.build.conf.conf "let x; let y;" second);
assert rejects (native.render { declarations = [ (entry "x; let y" empty) ]; });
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
  { outPath = [ (rule [ ]) ]; }
  { __toString = [ (rule [ ]) ]; }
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
