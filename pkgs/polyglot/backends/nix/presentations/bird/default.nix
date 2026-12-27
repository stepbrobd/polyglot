{ lib, schema, plan, values, items }:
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

  named = builtins.filter (item: item.name != null) items;
  names = map (item: item.name) named;
  declarations = builtins.listToAttrs (map (item: lib.nameValuePair item.name item) named);
  devices = builtins.filter (item: lib.hasSuffix "-device" item.form.name) items;
  isPeer = item: lib.hasSuffix "-bgp" item.form.name;
  peers = builtins.filter isPeer items;
  pathOf = item: lib.concatStringsSep "." item.form.path
    + (if item.name == null then "[${toString item.position}]" else ".${item.name}");
  functions = values.function;
  filters = values.filter;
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
  constants = lib.concatMap
    (form: map (arg: { inherit form arg; }) (builtins.filter (arg: arg.kind == "integer_expr") form.args))
    schema.scopes.bgp.forms;
  reference = pathPrefix: body: { form, arg }:
    let
      field = plan.${form.id};
      check = path: input: checkNumber ("${pathPrefix}." + lib.concatStringsSep "." path) input arg;
      path = field.path ++ lib.optional (field.inline != arg.name) arg.name;
      update = i: entry: !(entry ? ${form.name})
        || check [ "${field.sequence}[${toString i}]" form.name ] entry.${form.name};
    in
    check path (lib.attrByPath path null body)
    && (!(field ? sequence) || lib.all lib.id (lib.imap0 update (lib.defaultTo [ ] body.${field.sequence})));
  checkNumber = at: input: arg:
    let
      number = values.define.${input.symbol} or (throw "${at} references undefined constant ${input.symbol}");
      inside = range: builtins.head range <= number && number <= builtins.elemAt range 1;
    in
    !builtins.isAttrs input || lib.any inside arg.ranges
    || throw "Constant ${input.symbol} is outside the range of ${at}";

  # ipa_nonzero tests all 128 bits, including the IPv4 mapping
  address = item: item.value.neighbor.address or null;
  hasAddress = item:
    let ip = address item; in
    if ip != null then !(lib.hasInfix ":" ip && builtins.match "[0:.]+" ip != null)
    else item.value.from != null && hasAddress declarations.${item.value.from};
  validAddress = item:
    address item == null || item.value.from == null || !hasAddress declarations.${item.value.from}
    || throw "${pathOf item}.neighbor.address repeats an inherited address";

  channels = builtins.filter (form: lib.any (arg: arg.kind == "block") form.args) schema.scopes.bgp.forms;
  masters = { master4 = "table-ipv4"; master6 = "table-ipv6"; };
  validName = item: !(masters ? ${item.name}) || item.form.name == masters.${item.name}
    || throw "${pathOf item} conflicts with BIRD table ${item.name}";
  tableKind = name: masters.${name} or (declarations.${name}.form.name or null);
  policies = item:
    let
      body = item.value;
      pathPrefix = pathOf item;
      channel = form:
        let
          options = lib.getAttrFromPath plan.${form.id}.path body;
          at = "${pathPrefix}.${form.name}";
          family = builtins.head (lib.splitString "-" form.name);
          check = direction:
            let policy = options.${direction} or null; in
            !builtins.isAttrs policy || ((policy ? filter) && filters ? ${policy.filter})
            || throw "${at}.${direction} requires a declared filter";
        in
        options == null || (
          (options.table == null || tableKind options.table == "table-${family}"
          || throw "${at} requires a ${family} table, got ${options.table}")
          && lib.all check [ "import" "export" ]
        );
    in
    lib.all (reference pathPrefix body) constants && lib.all channel channels;

  parent = item:
    let
      name = item.value.from;
      arg = lib.findFirst (a: a.name == "from") null item.form.args;
      at = "${pathOf item}.from";
    in
    if name == null then [ ] else
      assert declarations ? ${name} && builtins.elem declarations.${name}.form.id arg.targets
        || throw "${at} requires a named BGP protocol or template, got ${name}";
      assert name != item.name || throw "${at} references itself";
      [{ inherit name; path = at; }];
  # BIRD binds a function before parsing its own body
  dependencies = item:
    if isPeer item then parent item
    else if item.form.name == "function" then
      builtins.filter (ref: ref.name != item.name) (references "function" item.name item.value)
    else [ ];
  edges = map dependencies items;
  before = i: j: lib.any (ref: ref.name == (builtins.elemAt items i).name) (builtins.elemAt edges j);
  order = lib.toposort before (map (item: item.index) items);
  back = builtins.head order.loops;
  loop = lib.drop (lib.lists.findFirstIndex (index: index == back) null order.cycle) order.cycle;
  cycle = lib.zipListsWith
    (caller: callee: (lib.findFirst (ref: ref.name == (builtins.elemAt items callee).name) null
      (builtins.elemAt edges caller)).path)
    loop
    (builtins.tail loop ++ [ back ]);
in
assert lib.allUnique names || throw "Repeated BIRD declaration name";
assert lib.all validName named;
assert builtins.length devices <= 1 || throw "Only one BIRD device declaration is allowed";
assert builtins.deepSeq edges true;
assert builtins.deepSeq (lib.mapAttrs (references "filter") filters) true;
assert lib.all policies peers;
assert order ? result || throw "Cyclic BIRD dependencies: ${lib.concatStringsSep " -> " cycle}";
assert lib.all validAddress peers;
order.result
