{ base, lib, root, rejects }:
let
  empty = lib.findFirst (rule: rule.symbols == [ ]) null root.schema.grammar.rules.var_list_r;
  parameter = name: { inherit name; type = "int"; };
  result = value: { cmd = [{ "RETURN term ';'" = [ value ]; }]; };
  fn = value: { return = "int"; exec = [ (result value) ]; };
  signature.settings.function.combine.args = lib.mkBefore [ (parameter "left") ];
  implementation.settings.function = {
    combine = fn "left + right" // { args = [ (parameter "right") ]; };
    floor_cost = fn "4";
  };
  caller = { config, ... }:
    let
      inherit (config.settings) function;
      add = function.combine "10";
      term = value: { constant = [{ NUM = [ value ]; }]; };
    in
    {
      settings = base // {
        function = {
          adjust = fn (add (function.floor_cost { }));
          "metric-test" = {
            args = [{ name = "a"; type.INT = [ ]; } { name = "b"; type.INT = [ ]; }];
            return.BOOL = [ ];
            exec = [ (result { constant = [{ TRUE = [ ]; }]; }) ];
          };
          admit_route = {
            return.BOOL = [ ];
            exec = [ (result (function."metric-test" (term "1") (term "2"))) ];
          };
        };
        filter.admit.exec = [
          { cmd = [ (root.syntax.build.cmd.function-call (function."metric-test" (term "3") (term "4"))) ]; }
          {
            cmd = [{
              "IF term THEN cmd" = [
                (function.admit_route { })
                { "break_command var_list_r ';'" = [{ ACCEPT = [ ]; } { ${empty.tag or ""} = [ ]; }]; }
              ];
            }];
          }
        ];
      };
    };
  inherit (root.syntax.build) term constant;
  rendered = root.syntax.render "term";
  a = term.constant (constant.num "1");
  b = term.constant (constant.num "2");
  c = term.constant (constant.num "3");
  modules = [ signature caller implementation ];
  sample = root.eval modules;
  merged = (lib.evalModules { modules = [{ options.settings = root.settings; }] ++ modules; }).config.settings;
  copied = (lib.evalModules {
    modules = [
      { options.settings = root.settings; }
      { settings.function.minimum = merged.function.floor_cost; }
    ];
  }).config.settings.function.minimum;
  ordered = root.eval (modules ++ [ raw ]);
  raw = { config, ... }: {
    settings.declarations = [
      { "';'" = [ ]; }
      {
        definition = [{
          "DEFINE symbol '=' term ';'" = [
            { CF_SYM_UNDEFINED = [ "ADMIT" ]; }
            (config.settings.function.admit_route { })
          ];
        }];
      }
    ];
  };
  capture = arg: rejects (root.eval (modules ++ [
    ({ config, ... }: {
      settings.function.choose = arg // { exec = [ (result (config.settings.function.admit_route { })) ]; };
    })
  ])).document;
  local = { name = "admit_route"; type.BOOL = [ ]; };
  invalid = expression:
    rejects (root.eval (modules ++ [
      ({ config, ... }: { settings.function.invalid = fn (expression config.settings); })
    ])).text;
  recursive = root.eval [
    ({ config, ... }: { settings.function.loop = fn (config.settings.function.loop { }); })
  ];
in
assert rendered (term."*" (term."+" a b) c) == rendered (term."+" a (term."*" b c));
assert rendered (term."*" (term."()" (term."+" a b)) c) == "( 1 + 2 ) * 3";
assert root.render merged == sample.text;
assert rendered (copied { }) == "minimum ( )";
assert capture { args = [ local ]; };
assert capture { vars = [ local ]; };
assert lib.hasInfix "define ADMIT = admit_route ( ) ;" ordered.text;
assert (builtins.filter (id: builtins.elem id [ "root.declarations" "admit_route" ])
  (map (item: item.args.name or item.form) ordered.document.items)) ==
[ "root.declarations" "admit_route" "root.declarations" ];
assert lib.hasInfix "return loop ( ) ;" recursive.text;
assert lib.hasInfix "return combine ( 10 , floor_cost ( ) ) ;" sample.text;
assert lib.hasInfix "return 'metric-test' ( 1 , 2 ) ;" sample.text;
assert lib.hasInfix "'metric-test' ( 3 , 4 ) ;" sample.text;
assert rejects (root.syntax.build.cmd.function-call root.syntax.build.constant.true);
assert (map (item: item.args.name or "") sample.document.items) ==
[ "" "links" "combine" "floor_cost" "adjust" "metric-test" "admit_route" "admit" ];
assert rendered (term."*" "( 1 + 2 )" c) == "( 1 + 2 ) * 3";
assert rejects (root.eval [
  ({ config, ... }: {
    settings.function = {
      import_test.exec = [ (result (config.settings.function.export_test { })) ];
      export_test.exec = [ (result (config.settings.function.import_test { })) ];
    };
  })
]).text;
assert sample.document == (root.eval (lib.reverseList modules)).document;
assert sample.text == root.render (builtins.fromJSON (builtins.toJSON sample.declared));
assert invalid (s: s.function.combine 10);
assert invalid (s: s.function.combine "10");
assert invalid (s: s.function.floor_cost "10");
assert invalid (s: s.filter.admit "10");
assert invalid (s: s.filter.admit { });
{ inherit (sample) document text; }
