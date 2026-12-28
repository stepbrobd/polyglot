{ lib, byId, items, syntax, spec }:
let
  named = builtins.filter (item: item.name != null) items;
  declared = builtins.listToAttrs (map (item: lib.nameValuePair item.name item) named);
  devices = builtins.filter (item: lib.hasSuffix "-device" item.form.name) items;
  peers = builtins.filter (item: lib.hasSuffix "-bgp" item.form.name) items;
  pathOf = item: lib.concatStringsSep "." item.form.path
    + (if item.name == null then "[${toString (item.position or item.index)}]" else ".${item.name}");
  lookup = path: name: declarations.${name} or (throw "${path} requires a declaration of ${name}");
  names = import ./names.nix { inherit lib; };
  open = names.opaque (map (item: item.entry) items) != [ ];
  foreign = name: open && !(declarations ? ${name});
  masters = { master4 = "table-ipv4"; master6 = "table-ipv6"; };
  validName = item: !(masters ? ${item.name}) || item.form.name == masters.${item.name}
    || throw "${pathOf item} conflicts with BIRD table ${item.name}";

  # a reference to a generated name needs a fixed declaration order
  explicit = lib.all (item: item.listed) items;
  ordered = if explicit then items else map (i: builtins.elemAt items i) order.result;
  generated = names.generated (map (item: item.entry) ordered);
  alias = { name, index, ... }:
    let
      item = builtins.elemAt ordered index;
      form = byId."root.${lib.removePrefix "anonymous-" item.form.name}";
    in
    lib.nameValuePair name (item // { inherit form; });
  declarations = declared // lib.optionalAttrs explicit (builtins.listToAttrs (map alias generated));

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
        assert foreign call.name || fn.form.name == "function" || throw "${path} requires a function named ${call.name}";
        assert foreign call.name || builtins.length call.args == builtins.length fn.entry.args.args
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
  # the first word after a dot belongs to the method scope
  phrase = scoped: at: words:
    let
      fixed = i: word: i >= 0 && i < builtins.length words
        && (builtins.elemAt words i).terminal == null && (builtins.elemAt words i).word == word;
      unquoted = word:
        let name = builtins.match "'(.*)'" word; in if name == null then word else builtins.head name;
      event = i: { word, terminal, ... }:
        if fixed (i - 1) "." then [ ]
        else if terminal == null then keyword scoped at word
        else if terminal == "CF_SYM_UNDEFINED" then [{ fresh = unquoted word; }]
        else if terminal == "CF_SYM_KNOWN" then [{ known = unquoted word; called = fixed (i + 1) "("; path = at; }]
        else [ ];
    in
    lib.concatLists (lib.imap0 event words);
  references = scoped: path: entry:
    let
      form = byId.${entry.form};
      table = x:
        let
          name = x.args.value;
          family = if x.form == "bgp.flow.base-table" then "ipv" + lib.removePrefix "flow" form.name else lib.removeSuffix "-mpls" (lib.removeSuffix "-multicast" form.name);
          kind = masters.${name} or ((lookup path name).form.name);
        in
        foreign name && !(masters ? ${name}) || kind == "table-${family}" || throw "${path} requires a ${family} table, got ${name}";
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
            lib.optionals (declared != { }) (phrase scoped at (syntax.lexemes arg.start value))
          else if arg.kind == "boolean" then literal scoped at (if value then arg.yes else arg.no)
          else if arg.kind == "enum" then literal scoped at value
          else if arg.kind == "symbol" then
            let
              # built-in tables exist before their optional configuration
              implicit = masters ? ${value};
              id = if implicit then "root.${masters.${value}}" else (lookup at value).form.id;
            in
            assert value != (entry.args.name or null) || throw "${at} references itself";
            assert !implicit && foreign value || builtins.elem id arg.targets || throw "${at} cannot reference ${value}";
            lib.optionals (!implicit) (ref value)
          else if arg.kind == "integer_expr" && builtins.isAttrs value then
            assert foreign value.symbol || (lookup at value.symbol).form.id == "root.define" && lib.any inside arg.ranges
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
      # a name enters scope before its body, but after the parent of a protocol and the value of a constant
      inside = path: !builtins.elem item.form.name [ "define" "syntax-define" ]
        && !builtins.elem path [ (pathOf item) "${pathOf item}.from" ];
      own = name: path: name == item.name && inside path;
      # an initializer precedes its binding in the event stream
      visit = { locals, bound, uses }@state: use:
        let
          keep = event: let next = uses ++ [ event ]; in builtins.seq next (state // { uses = next; });
        in
        if use ? bind then
          assert !(locals ? ${use.bind}) || throw "${use.path} repeats local ${use.bind}";
          state // { locals = locals // { ${use.bind} = true; }; }
        # BIRD checks where the scope of a name inside a tree ends. A later use can refer
        # to the global name, which every scope can shadow, so prefer to declare it first
        else if use ? fresh then state // { bound = bound // { ${use.fresh} = true; }; }
        else if use ? known then
          assert !(use.called && locals ? ${use.known}) || throw "${use.path} calls local variable ${use.known}";
          if (locals // masters) ? ${use.known} || !(declared ? ${use.known}) || own use.known use.path then state
          else assert use.known != item.name || throw "${use.path} references itself";
          keep { name = use.known; inherit (use) path; preferred = bound ? ${use.known}; }
        else if use ? name then
          assert !(locals ? ${use.name}) || throw "${use.path} calls local variable ${use.name}";
          if use.name == item.name || foreign use.name then state else keep use
        else
          assert !(locals ? ${use.word} || own use.word use.path) || throw "${use.path} uses shadowed BIRD keyword ${use.word}";
          if declared ? ${use.word} then keep use else state;
    in
    (builtins.foldl' visit { locals = { }; bound = { }; uses = [ ]; } events).uses;
  uses = map dependencies items;
  edges = map (builtins.filter (use: use ? name)) uses;
  # listed declarations and anonymous ones each keep their given order
  tied = i: j:
    let a = builtins.elemAt items i; b = builtins.elemAt items j; in
    i < j && (a.listed && b.listed || a.name == null && b.name == null);
  required = ref: !(ref.preferred or false);
  before = kept: i: j: tied i j
    || lib.any (ref: ref.name == (builtins.elemAt items i).name && (required ref || builtins.elem ref kept)) (builtins.elemAt edges j);
  indices = map (item: item.index) items;
  ready = i: lib.all
    (ref:
      let target = declarations.${ref.name}; in
      target.index < i || (target.listed && (builtins.elemAt items i).listed
      && (!required ref || throw "${ref.path} must follow ${ref.name}")))
    (builtins.elemAt edges i);
  order =
    let
      sorted = kept: lib.toposort (before kept) indices;
      preferences = builtins.filter (ref: !required ref) (lib.concatLists edges);
      # keep each preference that closes no cycle with the previous ones
      extend = kept: ref: if sorted (kept ++ [ ref ]) ? result then kept ++ [ ref ] else kept;
    in
    if lib.all ready indices then { result = indices; }
    else if sorted preferences ? result then sorted preferences
    else sorted (lib.foldl' extend [ ] preferences);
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
    (caller: callee: (lib.findFirst (ref: ref.name == (builtins.elemAt items callee).name)
      { path = "order of ${pathOf (builtins.elemAt items caller)}"; }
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
      inherit (item.entry.args) from;
      inherited = item.entry.args ? from && !(foreign from) && addresses.${toString declarations.${from}.index};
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
assert builtins.seq generated true;
assert lib.all (i: builtins.seq (addresses.${toString i} or false) true) order.result;
order.result
