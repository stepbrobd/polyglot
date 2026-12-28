{ lib, runtime, form, slot, rejects }:
let
  evaluate = api: modules: (api.eval modules).text;
  binary = op: nonzero: { inherit nonzero; emit = [ "(" (slot "left") op (slot "right") ")" ]; };
  program = {
    scalar.name = "num";
    scalar.minimum = 0;
    scalar.maximum = 4294967295;
    operators.add = binary " + " false;
    operators.ratio = binary " / " true;
    attributes.mark = { optional = true; writable = true; };
    attributes.seen = { optional = false; writable = false; };
    emit.parameter = [ (slot "type") " " (slot "name") ];
    separator.parameter = ", ";
    emit.local = [ (slot "type") " " (slot "name") ";\n" ];
    emit.assign = [ (slot "target") " := " (slot "value") ";" ];
    emit.return = [ "yield " (slot "value") ";" ];
    exits = { yes = "ok;"; no = "stop;"; };
    emit.call = [ (slot "name") "(" (slot "args") ")" ];
    separator.call = "; ";
    separator.statement = "\n";
  };
  name = { name = "name"; kind = "identifier"; };
  inputs = { name = "inputs"; kind = "parameters"; };
  scratch = { name = "scratch"; kind = "locals"; };
  steps = finish: { name = "steps"; kind = "commands"; inherit finish; };
  function = form "fn" "optional"
    [ name inputs { name = "result"; kind = "enum"; tokens = [ "num" ]; } scratch (steps "return") ]
    [
      "fn "
      (slot "name")
      "("
      (slot "inputs")
      "): "
      (slot "result")
      " {\n"
      (slot "scratch")
      (slot "steps")
      "\n}"
    ];
  rule = form "rule" "many" [ name scratch (steps "decision") ]
    [ "rule " (slot "name") " {\n" (slot "scratch") (slot "steps") "\n}" ];
  choice = form "choice" "optional" [{
    name = "value";
    kind = "variant";
    scope = "policy";
    alternatives = [ "always" "never" ];
  }] [ "choose " (slot "value") ";" ];
  schema = {
    inherit program;
    host.name = "test";
    identifier.pattern = "[a-zA-Z_][a-zA-Z0-9_]{0,3}";
    root = "file";
    format = 6;
    scopes.file = [ function rule choice ];
    scopes.policy = [
      (form "use" "optional" [{ name = "value"; kind = "identifier"; }] [ "apply " (slot "value") ])
      (form "deny" "optional" [ ] [ "stop" ])
    ];
  };
  file = runtime { inherit lib schema; };
  docs = lib.optionAttrSetToDocList (lib.evalModules {
    modules = [{ options.test.settings = file.settings; }];
  }).options.test;
  arg = n: { name = n; type = "num"; };
  assign = lhs: rhs: { assign = [ lhs rhs ]; };
  result = return: { inherit return; };
  seen = { attribute = "seen"; };
  mark = { attribute = "mark"; };
  basic = { name = "f"; result = "num"; steps = [ (result 0) ]; };
  read.settings.fn = basic // { scratch.x = "num"; steps = [ (result "x") ]; };
  write = order: { settings.fn.steps = order [ (assign "x" 1) ]; };
  example = basic // {
    inputs = [ (arg "z") (arg "a") ];
    scratch = { y = "num"; c = "num"; };
    steps = [
      (assign "c" { add = [ "z" "a" ]; })
      (assign "c" { add = [ "c" mark ]; })
      (assign mark { call = { name = "fix"; args = [ "c" seen ]; }; })
      (assign "z" "c")
      (result { ratio = [ "z" 2 ]; })
    ];
  };
  invalid = change:
    let sample = file.eval [{ settings.fn = basic // change; }]; in
    rejects sample.text && rejects sample.document;
  programError = change: rejects ((runtime {
    inherit lib;
    schema = schema // { program = program // change; };
  }).eval [ ]);
in
assert lib.any (o: lib.hasSuffix ".fn.steps" o.name && lib.hasInfix "return" o.type) docs;
assert evaluate file [ read (write lib.mkBefore) ] == "fn f(): num {\nnum x;\nx := 1;\nyield x;\n}";
assert rejects (evaluate file [ read (write lib.mkAfter) ]);
assert rejects (evaluate file [ read ]);
assert file.render { fn = basic; } == "fn f(): num {\nyield 0;\n}";
assert rejects (file.render { fn = builtins.removeAttrs basic [ "steps" ]; });
assert evaluate file [
  { settings.rule = [{ name = "r"; steps = [ (assign mark 4294967295) "no" ]; }]; }
  { settings = { fn = example; choice.use = "r"; }; }
] == ''
  fn f(num z, num a): num {
  num c;
  num y;
  c := (z + a);
  c := (c + mark);
  mark := fix(c; seen);
  z := c;
  yield (z / 2);
  }
  rule r {
  mark := 4294967295;
  stop;
  }
  choose apply r;'';
assert lib.any (o: lib.hasSuffix ".choice.use" o.name && lib.hasInfix "policy.use" o.description) docs;
assert rejects (runtime {
  inherit lib;
  schema = lib.recursiveUpdate schema { scopes.policy = [ (builtins.head schema.scopes.policy) ]; };
}).settings.description;
assert file.render { choice.deny = { }; } == "choose stop;";
assert file.render { choice = "always"; } == "choose always;";
assert file.render { rule = [{ name = "r"; steps = [ "yes" ]; }]; } == "rule r {\nok;\n}";
assert !programError { };
assert programError { exits = { }; };
assert programError { operators.call = binary "?" false; };
assert programError { operators.__toString = binary "?" false; };
assert programError { operators.outPath = binary "?" false; };
assert lib.all
  (key:
  let
    bad = arg: rejects (
      (runtime {
        inherit lib;
        schema = schema // { scopes.file = [ (form "bad" "optional" [ arg ] [ (slot arg.name) ]) ]; };
      }).settings
    );
  in
  bad { name = key; kind = "word"; })
  [ "outPath" "__toString" "_module" "_type" ];
assert programError { emit = program.emit // { assign = [ (slot "target") ]; }; };
assert programError { operators.bad = binary "?" false // { emit = [ (slot "right") (slot "right") ]; }; };
assert rejects ((runtime { inherit lib; schema = schema // { program = null; }; }).eval [ ]);
assert lib.all (v: rejects (file.render { choice = v; })) [
  "other"
  { use = "longer"; }
  { use = "a b"; }
  { unknown = "r"; }
  { use = "r"; extra = 1; }
];
assert lib.all invalid [
  { inputs = [ (arg "a") (arg "a") ]; }
  { inputs = [ (arg "a") ]; scratch.a = "num"; }
  { inputs = [ (arg "mark") ]; }
  { inputs = [ (arg "") ]; }
  { inputs = [ (arg "longer") ]; }
  { inputs = [{ name = "x"; type = "bad"; }]; }
  { inputs = [{ name = "x"; }]; }
  { scratch = { "a b" = "num"; }; }
  { scratch.seen = "num"; }
  { scratch.x = "bad"; }
  { scratch.x = "num"; steps = [ (assign "x" "x") (result 1) ]; }
  { scratch.x = "num"; steps = [ (assign mark "x") (assign "x" 1) (result "x") ]; }
  { scratch.x = "num"; steps = [ (assign "x" "bad") (assign "x" 1) (result "x") ]; }
  { steps = [ (assign "bad" 0) (result 1) ]; }
  { steps = [ (assign seen 0) (result 1) ]; }
  { steps = [ (assign { attribute = "bad"; } 1) (result 1) ]; }
  { steps = [ (assign { attribute = "mark"; extra = 1; } 1) (result 1) ]; }
  { steps = [ (assign 0 1) (result 1) ]; }
  { steps = [{ assign = [ mark ]; } (result 1)]; }
  { steps = [ (result 0) (result 1) ]; }
  { steps = [ (assign mark 0) ]; }
  { steps = [ "yes" ]; }
  { steps = [ ]; }
  { steps = [ (lib.mkIf false (result 1)) ]; }
];
assert lib.all (v: invalid { steps = [ (result v) ]; }) [
  (-1)
  4294967296
  true
  null
  "missing"
  { attribute = "bad"; }
  { add = [ 1 ]; }
  { unknown = [ 1 2 ]; }
  { add = [ 1 2 ]; extra = true; }
  { ratio = [ 2 0 ]; }
  { add = [ 1 { ratio = [ 1 0 ]; } ]; }
  { call = { name = "x!"; args = [ ]; }; }
  { call.name = "x"; }
  { call = { name = "x"; args = [ "bad" ]; }; }
];
assert lib.all (s: rejects (file.render { rule = [{ name = "r"; steps = s; }]; })) [
  [ ]
  [ "no" "yes" ]
  [ "maybe" ]
  [ (result 1) ]
  [ (assign mark 1) ]
];
true
