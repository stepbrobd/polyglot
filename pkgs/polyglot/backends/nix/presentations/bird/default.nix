{ lib, byId, items, explicit, syntax, spec, calls }:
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

  # a reference to a generated name needs a fixed declaration order
  ordered = if explicit then items else map (i: builtins.elemAt items i) order.result;
  allocated = import ./names.nix { inherit lib; entries = map (item: item.entry) ordered; };
  alias = { name, index, ... }:
    let
      item = builtins.elemAt ordered index;
      form = byId."root.${lib.removePrefix "anonymous-" item.form.name}";
    in
    lib.nameValuePair name (item // { inherit form; });
  declarations = declared // lib.optionalAttrs explicit (builtins.listToAttrs (map alias allocated));

  # attribute accesses and calls can occur inside call arguments
  accesses = path: value:
    if builtins.isList value then lib.concatLists (lib.imap0 (i: accesses "${path}[${toString i}]") value)
    else if !builtins.isAttrs value then [ ]
    else if value ? attribute then
      assert builtins.isString value.attribute || throw "Invalid attribute at ${path}";
      literal true path value.attribute
    else
      lib.optional (value ? call) { inherit path; inherit (value) call; }
      ++ lib.concatMap (field: accesses "${path}.${field}" value.${field}) (builtins.attrNames value);
  program = item:
    let
      body = item.entry.args;
      terminal = if body.exec == [ ] then null else lib.last body.exec;
      finish =
        if builtins.isString terminal then [ (spec.exits.${terminal} or "") ]
        else if terminal ? return then builtins.filter builtins.isString spec.emit.return
        else [ ];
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
    lib.concatMap check (accesses "${pathOf item}.exec" body.exec)
    ++ lib.concatMap (literal true "${pathOf item}.exec") finish;

  # inspect the lowered document so path overrides and ordered writes agree
  keyword = scoped: path: word:
    lib.optional (builtins.isString word && (scoped || declared ? ${word}) && builtins.match "[A-Za-z_][A-Za-z_0-9]*" word != null)
      { inherit word path; };
  literal = scoped: path: text:
    if !scoped && declared == { } then [ ] else
    lib.concatMap (keyword scoped path) (builtins.split "[^a-zA-Z_0-9]+" text);
  shadowed = builtins.intersectAttrs declared syntax.literals != { };
  # the first word after a dot belongs to the method scope
  phrase = scoped: at: words:
    lib.concatLists (lib.imap0
      (i: word: if i > 0 && builtins.elemAt words (i - 1) == "." then [ ] else keyword scoped at word)
      words);
  functions = lib.filterAttrs (_: item: builtins.elem item.form.name [ "function" "syntax-function" ]) declared;
  applications = path: start: tree:
    let
      use = branch:
        let name = calls."root.syntax-function".reference branch; in
        lib.optional (name != null && functions ? ${name}) { inherit path name; };
    in
    lib.concatMap use (syntax.subtrees "function_call" start tree);
  references = scoped: path: entry:
    let
      form = byId.${entry.form};
      table = x:
        let
          name = x.args.value;
          family = if x.form == "bgp.flow.base-table" then "ipv" + lib.removePrefix "flow" form.name else lib.removeSuffix "-mpls" (lib.removeSuffix "-multicast" form.name);
          kind = masters.${name} or ((lookup path name).form.name);
        in
        kind == "table-${family}" || throw "${path} requires a ${family} table, got ${name}";
      child = x:
        assert !(builtins.elem x.form [ "channel.table" "bgp.channel.table" "bgp.flow.table" "bgp.flow.base-table" ]) || table x;
        references scoped "${path}.${byId.${x.form}.name}" x;
      slot = arg:
        let
          value = entry.args.${arg.name} or null;
          at = "${path}.${arg.name}";
          ref = name: [{ inherit name; path = at; }];
          number = (lookup at value.symbol).entry.args.value;
          inside = range: builtins.head range <= number && number <= builtins.elemAt range 1;
        in
        if value == null then [ ] else
        literal scoped at (arg.optional.prefix or "") ++ literal scoped at (arg.optional.suffix or "") ++ (
          if arg.kind == "block" then lib.concatMap child value
          else if builtins.elem value (arg.alternatives or [ ]) then literal scoped at value
          else if arg.kind == "syntax" then
            lib.optionals (scoped || shadowed) (phrase scoped at (syntax.fixed arg.start value))
            ++ lib.optionals (functions != { }) (applications at arg.start value)
          else if arg.kind == "boolean" then literal scoped at (if value then arg.yes else arg.no)
          else if arg.kind == "enum" then literal scoped at value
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
          else if builtins.elem arg.kind [ "parameters" "locals" ] then
            lib.concatMap (p: literal scoped at p.type ++ [{ bind = p.name; path = at; }]) value
          else if arg.kind == "variant" then child value
          else if arg.kind == "series" then lib.concatMap child value
          else [ ]
        );
    in
    lib.concatMap (literal scoped path) (builtins.filter builtins.isString form.emit)
    ++ lib.concatMap slot form.args
    ++ lib.optional (builtins.elem entry.form [ "parameter.binding" "instruction.var" ]) { inherit path; bind = entry.args.name; };
  dependencies = item:
    let
      typed = builtins.elem item.form.name [ "function" "filter" ];
      scoped = typed || builtins.elem item.form.name [ "syntax-function" "syntax-filter" ];
      events = references scoped (pathOf item) item.entry ++ lib.optionals typed (program item);
      # an initializer precedes its binding in the event stream
      visit = locals: use:
        if use ? bind then
          assert !(locals ? ${use.bind}) || throw "${use.path} repeats local ${use.bind}";
          locals // { ${use.bind} = true; }
        else
          assert !(use ? name && locals ? ${use.name}) || throw "${use.path} calls local variable ${use.name}";
          assert !(use ? word && (locals ? ${use.word} || (item.name == use.word && use.path != pathOf item)))
            || throw "${use.path} uses shadowed BIRD keyword ${use.word}";
          locals;
    in
    if !scoped then events else
      assert builtins.seq (builtins.foldl' visit { } events) true;
      builtins.filter (use: (use ? name && use.name != item.name) || (use ? word && declared ? ${use.word})) events;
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
  # force one result per peer in dependency order, including address-free chains
  addresses = builtins.listToAttrs (map (item: lib.nameValuePair (toString item.index) (assigned item)) peers);
  assigned = item:
    let
      ip = address item;
      parent = declarations.${item.entry.args.from};
      inherited = item.entry.args ? from && addresses.${toString parent.index};
    in
    if ip == null then inherited else
      assert !inherited || throw "${pathOf item}.neighbor.address repeats an inherited address";
      !(lib.hasInfix ":" ip && builtins.match "[0:.]+" ip != null);
in
assert builtins.length named == builtins.length (builtins.attrNames declared) || throw "Repeated BIRD declaration name";
assert lib.all validName named;
assert builtins.length devices <= 1 || throw "Only one BIRD device declaration is allowed";
assert builtins.deepSeq edges true;
assert order ? result || throw "Cyclic BIRD dependencies: ${lib.concatStringsSep " -> " cycle}";
assert lib.all unshadowed indices;
assert builtins.seq allocated true;
assert lib.all (i: builtins.seq (addresses.${toString i} or false) true) order.result;
order.result
