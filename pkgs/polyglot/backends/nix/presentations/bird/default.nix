{ lib, schema, plan, values }:
let
  inherit (builtins) attrNames;

  # calls can occur in either operand and inside other calls
  calls = path: value:
    if builtins.isList value then
      lib.concatLists (lib.imap0 (i: calls "${path}[${toString i}]") value)
    else if !builtins.isAttrs value then [ ]
    else
      lib.optional (value ? call) { inherit path; inherit (value) call; }
      ++ lib.concatMap (field: calls "${path}.${field}" value.${field}) (attrNames value);

  peers = values.protocol-bgp;
  functions = values.function;
  filters = values.filter;
  named = builtins.filter (form: form.identity != null) schema.scopes.root.forms;
  names = lib.concatMap (form: attrNames values.${form.name}) named;
  references = kind: name: body:
    let locals = attrNames body.vars ++ map (p: p.name) (body.args or [ ]); in
    map
      ({ path, call }:
        assert builtins.isString (call.name or null) && builtins.isList (call.args or null)
          || throw "Invalid call at ${path}";
        assert !builtins.elem call.name locals || throw "${path} calls local variable ${call.name}";
        assert functions ? ${call.name} || throw "${path} references unknown function ${call.name}";
        assert builtins.length call.args == builtins.length functions.${call.name}.args
          || throw "${path} calls ${call.name} with the wrong number of arguments";
        { inherit (call) name; path = "${path}.call"; })
      (calls "${kind}.${name}.exec" body.exec);
  constants = builtins.filter
    (f: lib.any (arg: arg.kind == "integer_expr") f.args)
    schema.scopes.bgp.forms;
  reference = name: body: form:
    let
      path = plan.${form.id}.path;
      at = "protocol.bgp.${name}.${lib.concatStringsSep "." path}";
      input = lib.getAttrFromPath path body;
      number = values.define.${input.symbol} or (throw "${at} references undefined constant ${input.symbol}");
      inside = range: builtins.head range <= number && number <= builtins.elemAt range 1;
    in
    !builtins.isAttrs input || lib.any inside (builtins.head form.args).ranges
    || throw "Constant ${input.symbol} is outside the range of ${at}";

  channels = builtins.filter (form: lib.any (arg: arg.kind == "block") form.args) schema.scopes.bgp.forms;
  tables = [ "master4" "master6" ] ++ lib.concatMap (form: attrNames values.${form.name})
    (builtins.filter (form: lib.hasPrefix "table-" form.name) named);
  policies = name: body:
    let
      channel = form:
        let
          options = lib.getAttrFromPath plan.${form.id}.path body;
          at = "protocol.bgp.${name}.${form.name}";
          check = direction:
            let policy = options.${direction} or null; in
            !builtins.isAttrs policy || ((policy ? filter) && filters ? ${policy.filter})
            || throw "${at}.${direction} requires a declared filter";
        in
        options == null || (
          (options.table == null || builtins.elem options.table tables || throw "${at} references unknown table ${options.table}")
          && lib.all check [ "import" "export" ]
        );
    in
    lib.all (reference name body) constants && lib.all channel channels;

  # BIRD binds the function header before parsing its own body
  dependencies = lib.mapAttrs (references "function") functions;
  order = lib.toposort
    (callee: caller: callee != caller && lib.any (ref: ref.name == callee) dependencies.${caller})
    (attrNames functions);
  back = builtins.head order.loops;
  loop = lib.drop (lib.lists.findFirstIndex (name: name == back) null order.cycle) order.cycle;
  cycle = lib.zipListsWith
    (caller: callee: (lib.findFirst (ref: ref.name == callee) null dependencies.${caller}).path)
    loop
    (builtins.tail loop ++ [ back ]);

in
assert lib.allUnique names || throw "Repeated BIRD declaration name";
assert builtins.deepSeq dependencies true;
assert builtins.deepSeq (lib.mapAttrs (references "filter") filters) true;
assert lib.all lib.id (lib.mapAttrsToList policies peers);
assert order ? result || throw "Cyclic BIRD calls: ${lib.concatStringsSep " -> " (cycle ++ [ back ])}";
{ function = order.result; }
