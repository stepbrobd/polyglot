{ lib, byId, items, explicit }:
let
  named = builtins.filter (item: item.name != null) items;
  declared = builtins.listToAttrs (map (item: lib.nameValuePair item.name item) named);
  devices = builtins.filter (item: lib.hasSuffix "-device" item.form.name) items;
  peers = builtins.filter (item: lib.hasSuffix "-bgp" item.form.name) items;
  pathOf = item: lib.concatStringsSep "." item.form.path
    + (if item.name == null then "[${toString (item.position or item.index)}]" else ".${item.name}");
  lookup = path: name: declarations.${name} or (throw "${path} requires a declaration of ${name}");
  masters = { master4 = "table-ipv4"; master6 = "table-ipv6"; };
  validName = item: !(masters ? ${item.name}) || item.form.name == masters.${item.name}
    || throw "${pathOf item} conflicts with BIRD table ${item.name}";

  # an earlier anonymous template or protocol can take a later explicit name
  anonymous = builtins.filter (item: lib.hasPrefix "anonymous-" item.form.name) items;
  reserve = { key, counters, ... }:
    if key == builtins.length anonymous then [ ] else
    let
      item = builtins.elemAt anonymous key;
      prefix = lib.last (lib.splitString "-" item.form.name);
      fresh = n:
        let
          name = "${prefix}${toString n}";
          owner = declared.${name} or null;
        in
        if owner == null then n
        else if owner.index < item.index then fresh (n + 1)
        else throw "${pathOf item} would take the name ${name}";
      n = fresh ((counters.${prefix} or 0) + 1);
      name = "${prefix}${toString n}";
      form = byId."root.${lib.removePrefix "anonymous-" item.form.name}";
    in
    builtins.seq n [{
      key = key + 1;
      counters = counters // { ${prefix} = n; };
      inherit name;
      value = item // { inherit form; };
    }];
  allocated = builtins.tail (builtins.genericClosure {
    startSet = [{ key = 0; counters = { }; }];
    operator = reserve;
  });
  # a reference to a generated name needs a fixed declaration order
  declarations = declared // lib.optionalAttrs explicit (builtins.listToAttrs allocated);

  # attribute accesses and calls can occur inside call arguments
  accesses = path: value:
    if builtins.isList value then lib.concatLists (lib.imap0 (i: accesses "${path}[${toString i}]") value)
    else if !builtins.isAttrs value then [ ]
    else if value ? attribute then
      assert builtins.isString value.attribute || throw "Invalid attribute at ${path}";
      literal path value.attribute
    else
      lib.optional (value ? call) { inherit path; inherit (value) call; }
      ++ lib.concatMap (field: accesses "${path}.${field}" value.${field}) (builtins.attrNames value);
  program = item:
    let
      body = item.entry.args;
      locals = map (p: p.name) (body.vars ++ (body.args or [ ]));
      check = access:
        if access ? word then [ access ] else
        let
          inherit (access) path call;
          fn = lookup path call.name;
        in
        assert builtins.isString (call.name or null) && builtins.isList (call.args or null)
          || throw "Invalid call at ${path}";
        assert !builtins.elem call.name locals || throw "${path} calls local variable ${call.name}";
        assert fn.form.name == "function" || throw "${path} requires a function named ${call.name}";
        assert builtins.length call.args == builtins.length fn.entry.args.args
          || throw "${path} calls ${call.name} with the wrong number of arguments";
        # functions bind their own name before the body
        lib.optional (item.name != call.name) { inherit (call) name; path = "${path}.call"; };
    in
    lib.concatMap check (accesses "${pathOf item}.exec" body.exec);

  # inspect the lowered document so path overrides and ordered writes agree
  constants = lib.filterAttrs (_: item: item.form.name == "define") declared;
  literal = path: text:
    if constants == { } then [ ] else
    lib.concatMap
      (word: lib.optional (builtins.isString word && word != "" && constants ? ${word}) { inherit word path; })
      (builtins.split "[^a-zA-Z_0-9]+" text);
  references = path: entry:
    let
      form = byId.${entry.form};
      table = name:
        let
          family = lib.removeSuffix "-mpls" (lib.removeSuffix "-multicast" form.name);
          kind = masters.${name} or ((lookup path name).form.name);
        in
        kind == "table-${family}" || throw "${path} requires a ${family} table, got ${name}";
      child = x:
        assert x.form != "channel.table" || table x.args.value;
        references "${path}.${byId.${x.form}.name}" x;
      slot = arg:
        let
          value = entry.args.${arg.name} or null;
          at = "${path}.${arg.name}";
          ref = name: [{ inherit name; path = at; }];
          number = (lookup at value.symbol).entry.args.value;
          inside = range: builtins.head range <= number && number <= builtins.elemAt range 1;
        in
        if value == null then [ ] else
        literal at (arg.optional.prefix or "") ++ literal at (arg.optional.suffix or "") ++ (
          if arg.kind == "block" then lib.concatMap child value
          else if arg.kind == "boolean" then literal at (if value then arg.yes else arg.no)
          else if arg.kind == "enum" then literal at value
          else if arg.kind == "symbol" then
            let
              # built-in tables exist before their optional configuration
              implicit = masters ? ${value};
              id = if implicit then "root.${masters.${value}}" else (lookup at value).form.id;
            in
            assert value != (entry.args.name or null) || throw "${at} references itself";
            assert builtins.elem id arg.targets || throw "${at} cannot reference ${value}";
            lib.optionals (!implicit) (ref value)
          else if arg.kind == "integer_expr" && builtins.isAttrs value then
            assert (lookup at value.symbol).form.id == "root.define" && lib.any inside arg.ranges
            || throw "Constant ${value.symbol} is invalid for ${at}";
            ref value.symbol
          else if arg.kind == "named_choice" then
            if builtins.isString value then literal at value else
              assert (lookup at value.filter).form.id == "root.filter" || throw "${at} requires a filter";
              literal at arg.prefix ++ ref value.filter
          else [ ]
        );
    in
    lib.concatMap (literal path) (builtins.filter builtins.isString form.emit)
    ++ lib.concatMap slot form.args;
  dependencies = item:
    references (pathOf item) item.entry
    ++ lib.optionals (builtins.elem item.form.name [ "function" "filter" ]) (program item);
  uses = map dependencies items;
  edges = map (builtins.filter (use: use ? name)) uses;
  before = i: j: lib.any (ref: ref.name == (builtins.elemAt items i).name) (builtins.elemAt edges j);
  indices = map (item: item.index) items;
  ready = i: lib.all
    (ref: declarations.${ref.name}.index < i || (explicit && throw "${ref.path} must follow ${ref.name}"))
    (builtins.elemAt edges i);
  order = if lib.all ready indices then { result = indices; } else lib.toposort before indices;
  # a keyword can become a constant after dependency sorting
  rank = builtins.listToAttrs (lib.imap0 (position: i: lib.nameValuePair (toString i) position) order.result);
  unshadowed = i: lib.all
    (use: !(use ? word)
      || rank.${toString i} <= rank.${toString declared.${use.word}.index}
      || throw "${use.path} uses shadowed BIRD keyword ${use.word}")
    (builtins.elemAt uses i);
  back = builtins.head order.loops;
  loop = lib.drop (lib.lists.findFirstIndex (index: index == back) null order.cycle) order.cycle;
  cycle = lib.zipListsWith
    (caller: callee: (lib.findFirst (ref: ref.name == (builtins.elemAt items callee).name) null
      (builtins.elemAt edges caller)).path)
    loop
    (builtins.tail loop ++ [ back ]);

  # ipa_nonzero tests all 128 bits, including the IPv4 mapping
  address = item:
    let entry = lib.findFirst (x: x.form == "bgp.neighbor") null item.entry.args.body;
    in entry.args.address or null;
  hasAddress = item:
    let ip = address item; in
    if ip != null then !(lib.hasInfix ":" ip && builtins.match "[0:.]+" ip != null)
    else item.entry.args ? from && hasAddress declarations.${item.entry.args.from};
  validAddress = item:
    address item == null || !(item.entry.args ? from) || !hasAddress declarations.${item.entry.args.from}
    || throw "${pathOf item}.neighbor.address repeats an inherited address";
in
assert builtins.length named == builtins.length (builtins.attrNames declared) || throw "Repeated BIRD declaration name";
assert lib.all validName named;
assert builtins.seq allocated true;
assert builtins.length devices <= 1 || throw "Only one BIRD device declaration is allowed";
assert builtins.deepSeq edges true;
assert order ? result || throw "Cyclic BIRD dependencies: ${lib.concatStringsSep " -> " cycle}";
assert lib.all unshadowed indices;
assert lib.all validAddress peers;
order.result
