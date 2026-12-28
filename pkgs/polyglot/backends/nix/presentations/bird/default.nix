{ lib, byId, items, syntax }:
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

  # inspect the lowered document so path overrides and ordered writes agree
  keyword = scoped: path: word:
    lib.optional (builtins.isString word && (scoped || declared ? ${word}) && builtins.match "[A-Za-z_][A-Za-z_0-9]*" word != null)
      { inherit word path; };
  literal = scoped: path: text:
    if !scoped && declared == { } then [ ] else
    lib.concatMap (keyword scoped path) (builtins.split "[^a-zA-Z_0-9]+" text);
  # BIRD parses native text, so its words only suggest an order. A function needs a call
  mention = path: text:
    if declared == { } then [ ] else
    lib.concatMap
      (groups:
        let
          name = unquoted (builtins.elemAt groups 1);
          called = builtins.elemAt groups 3 != null;
        in
        lib.optional (builtins.head groups == null && declared ? ${name} && (called || declared.${name}.form.name != "function"))
          { mentioned = name; inherit path; })
      (builtins.filter builtins.isList
        (lib.concatMap (builtins.split "([.][[:space:]]*)?('[^'\n]*'|[a-zA-Z_0-9]+)([[:space:]]*([(]))?") (syntax.outside text)));
  unquoted = word:
    let name = builtins.match "'(.*)'" word; in if name == null then word else builtins.head name;
  # the first word after a dot belongs to the method scope
  phrase = scoped: at: words:
    let
      fixed = i: word: i >= 0 && i < builtins.length words
        && (builtins.elemAt words i).symbol == null && (builtins.elemAt words i).word == word;
      event = i: { word, symbol, ... }:
        if fixed (i - 1) "." then [ ]
        else if symbol == null then keyword scoped at word
        else if symbol == "CF_SYM_UNDEFINED" then [{ fresh = unquoted word; }]
        else if symbol == "CF_SYM_KNOWN" then [{ known = unquoted word; called = fixed (i + 1) "("; path = at; }]
        else if syntax.rules ? ${symbol} then mention at word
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
          inside = range: builtins.head range <= number && number <= builtins.elemAt range 1;
          definition = lookup at value.symbol;
          number = definition.entry.args.value;
          # BIRD evaluates the term of a text constant and checks its type
          suitable =
            if arg.kind == "integer" then definition.form.id == "root.define" && lib.any inside arg.ranges
            else definition.form.id == "root.syntax-define";
        in
        if value == null then [ ] else
        literal scoped at (arg.optional.prefix or "") ++ literal scoped at (arg.optional.suffix or "") ++ (
          if arg.kind == "block" then lib.concatMap child value
          else if builtins.elem value (arg.alternatives or [ ]) then literal scoped at value
          else if arg.kind == "syntax" then
            lib.optionals (declared != { }) (phrase scoped at (syntax.lexemes arg value))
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
          else if arg.symbol or false && builtins.isAttrs value then
            assert foreign value.symbol || suitable || throw "Constant ${value.symbol} is invalid for ${at}";
            ref value.symbol
          else if arg.kind == "variant" then child value
          else if arg.kind == "series" then lib.concatMap child value
          else [ ]
        );
    in
    lib.concatMap (literal scoped path) (builtins.filter builtins.isString form.emit)
    ++ lib.concatMap slot form.args
    ++ lib.optional (entry.form == "parameter.binding") { inherit path; bind = entry.args.name; };
  dependencies = item:
    let
      scoped = builtins.elem item.form.name [ "function" "filter" ];
      events = references scoped (pathOf item) item.entry;
      # a name enters scope before its body, but after the parent of a protocol and the value of a constant
      inside = path: !builtins.elem item.form.name [ "define" "syntax-define" ]
        && !builtins.elem path [ (pathOf item) "${pathOf item}.from" ];
      own = name: path: name == item.name && inside path;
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
        else if use ? mentioned then
          if (locals // masters) ? ${use.mentioned} || use.mentioned == item.name then state
          else keep { name = use.mentioned; inherit (use) path; preferred = true; }
        else if use ? name then
          if foreign use.name then state else keep use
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
  # the declarations that each one needs or prefers first
  targets = select: map (uses: map (ref: declared.${ref.name}.index) (builtins.filter (ref: select ref && declared ? ${ref.name}) uses)) edges;
  needs = targets required;
  wants = targets (ref: !required ref);
  after = kept: i: builtins.elemAt needs i ++ kept.${toString i} or [ ];
  before = kept: i: j: tied i j || builtins.elem i (after kept j);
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
      all = builtins.listToAttrs (lib.imap0 (i: lib.nameValuePair (toString i)) wants);
      # the previous declaration with a given order
      chain = select:
        let rows = builtins.filter (i: select (builtins.elemAt items i)) indices; in
        builtins.listToAttrs (lib.zipListsWith (i: j: lib.nameValuePair (toString j) [ i ]) rows (lib.drop 1 rows));
      listed = chain (item: item.listed);
      unnamed = chain (item: item.name == null);
      earlier = kept: i: map (step: step.key) (builtins.genericClosure {
        startSet = [{ key = i; }];
        operator = { key }: map (key: { inherit key; })
          (after kept key ++ listed.${toString key} or [ ] ++ unnamed.${toString key} or [ ]);
      });
      # keep each preference that closes no cycle with the previous ones
      extend = kept: { user, target }:
        if builtins.elem user (earlier kept target) then kept
        else kept // { ${toString user} = kept.${toString user} or [ ] ++ [ target ]; };
      preferences = lib.concatLists (lib.imap0 (user: map (target: { inherit user target; })) wants);
    in
    if lib.all ready indices then { result = indices; }
    else if sorted all ? result then sorted all
    else sorted (lib.foldl' extend { } preferences);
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
