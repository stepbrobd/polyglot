{ lib, document, byId, ipv6Words }:
let
  absent = { state = "absent"; };
  unknown = { state = "unknown"; reason = "unmodeled BGP write"; };
  known = value: origin: { state = "known"; inherit value origin; };
  zero = ip: lib.hasInfix ":" ip && builtins.match "[0:.]+" ip != null;
  # BIRD maps IPv4 to ::ffff: internally and prints it as dotted decimal
  canonical = address:
    let
      words = ipv6Words address;
      high = builtins.elemAt words 6;
      dotted = lib.concatMapStringsSep "." toString
        (lib.concatMap (n: [ (n / 256) (lib.mod n 256) ]) (lib.drop 6 words));
      run = best: i:
        let n = if builtins.elemAt words i == 0 then best.n + 1 else 0; in
        if n > best.size then { inherit n; start = i + 1 - n; size = n; }
        else best // { inherit n; };
      longest = lib.foldl' run { n = 0; size = 1; } (lib.range 0 7);
      hex = lib.concatMapStringsSep ":" (w: lib.toLower (lib.toHexString w));
    in
    if !lib.hasInfix ":" address then address
    else if lib.take 6 words == [ 0 0 0 0 0 65535 ] then dotted
    else if lib.take 6 words == [ 0 0 0 0 0 0 ] && high != 0 then "::" + dotted
    else if longest.size == 1 then hex words
    else hex (lib.take longest.start words) + "::" + hex (lib.drop (longest.start + longest.size) words);
  normalized = fact:
    if fact.state == "known" then fact // { value = canonical fact.value; } else fact;
  empty = lib.genAttrs [
    "local_ip"
    "local_as"
    "local_port"
    "remote_ip"
    "remote_as"
    "remote_port"
    "peer_type"
    "hold_time"
    "multihop"
    "connect_delay_time"
    "disabled"
  ]
    (_: absent);

  initial = declaration:
    let set = value: known value { inherit declaration; phase = "initial"; }; in
    empty // {
      local_port = set 179;
      remote_port = set 179;
      hold_time = set 240;
      connect_delay_time = set 5;
      disabled = set false;
    };

  field = declaration: index: item:
    let
      inherit (item) args form;
      spec = byId.${form};
      key = spec.assigns or null;
      at = argument: value: known value { inherit declaration index form argument; };
      value = key: if builtins.isAttrs args.${key} then constants.${args.${key}.symbol} else args.${key};
      read = key: at key (value key);
      address = key: if zero args.${key} then absent else read key;
      put = key: dest: lib.optionalAttrs (args ? ${key}) { ${dest} = read key; };
    in
    if form == "bgp.statements" then lib.mapAttrs (_: _: unknown) empty
    else if form == "bgp.neighbor" then
      lib.optionalAttrs (args ? address) { remote_ip = address "address"; }
      // put "port" "remote_port" // put "as" "remote_as" // put "peer-type" "peer_type"
    else if key == "local_ip" then { local_ip = address "value"; }
    else if form == "bgp.direct" then { multihop = at "direct" 0; }
    else if form == "bgp.multihop-default" then { multihop = at "multihop" 64; }
    else if builtins.elem key [ "remote_ip" "remote_as" "remote_port" "peer_type" ] then
      throw "Unsupported peer assignment in ${form}"
    else if key != null then lib.optionalAttrs (empty ? ${key}) { ${key} = read "value"; }
    else if form == "bgp.error-wait-time" || lib.any (arg: (arg.scope or null) == "channel") spec.args
    then { }
    else throw "Unsupported BGP effect in ${form}";

  postconfig = declaration: v:
    let
      set = value: known value { inherit declaration; phase = "postconfig"; };
      local = v.local_as.value or 0;
      remote = v.remote_as.value or 0;
      mode = v.peer_type.value or null;
      fill = mode == "internal" && remote == 0;
      same = fill || local == remote;
    in
    assert v.remote_ip.state != "absent" || throw "${declaration} requires a neighbor address";
    assert v.local_as.state == "unknown" || local != 0 || throw "${declaration} requires a nonzero local AS";
    if lib.any (f: f.state == "unknown") [ v.local_as v.remote_as v.peer_type ]
    then v // lib.optionalAttrs (remote == 0) { remote_as = unknown; }
      // lib.optionalAttrs (v.multihop.state == "absent") { multihop = unknown; }
    else
      assert mode != null || remote != 0 || throw "${declaration} requires a remote AS or peer type";
      assert mode != "internal" || same || throw "${declaration} has different internal ASNs";
      assert mode != "external" || !same || throw "${declaration} has equal external ASNs";
      v // lib.optionalAttrs fill { remote_as = set local; }
      // lib.optionalAttrs (v.multihop.state == "absent") { multihop = set (if same then 64 else 0); };

  # the public paths describe observed fields, independent of the last spelling
  project = address: v: {
    local = { address = address v.local_ip; as = v.local_as; port = v.local_port; };
    neighbor = { address = address v.remote_ip; as = v.remote_as; port = v.remote_port; peer-type = v.peer_type; };
    inherit (v) disabled multihop;
    hold-time = v.hold_time;
    connect-delay-time = v.connect_delay_time;
  };
  constants = builtins.listToAttrs (map (i: lib.nameValuePair i.args.name i.args.value)
    (builtins.filter (i: i.form == "root.define") document.items));
  bgp = form: builtins.elem form [
    "root.protocol-bgp"
    "root.template-bgp"
    "root.anonymous-protocol-bgp"
    "root.anonymous-template-bgp"
  ];
  closed = form: bgp form
    || lib.hasPrefix "root.table-" form
    || lib.hasPrefix "root.protocol-" form
    || lib.hasPrefix "root.template-" form
    || builtins.elem form [
    "root.define"
    "root.router-id"
    "root.function"
    "root.filter"
    "root.anonymous-protocol-device"
    "root.anonymous-template-device"
  ];
  gaps = builtins.filter (f: !(closed f)) (map (i: i.form) document.items);
  # BIRD allocates a name even for anonymous templates
  fresh = used: n: if used ? "bgp${toString n}" then fresh used (n + 1) else n;
  step = state: item:
    let
      inherit (item) args;
      anonymous = !(args ? name);
      counter = if anonymous then fresh state.used (state.counter + 1) else state.counter;
      name = args.name or "bgp${toString counter}";
      used = state.used // { ${name} = true; };
      template = lib.hasSuffix "template-bgp" item.form;
      parent =
        if args ? from then state.peers.${args.from}
        else { explicit = empty; parsed = initial name; };
      writes = lib.foldl' (acc: v: acc // v) { } (lib.imap0 (field name) args.body);
      explicit = parent.explicit // writes;
      values = parent.parsed // writes;
      parsed = if template then values else postconfig name values;
      result = project lib.id explicit // { inherit anonymous; parsed = project normalized parsed; };
      group = if template then "template" else "protocol";
    in
    if !(bgp item.form) then
      if args ? name then state // { inherit used; } else state
    else
      builtins.seq parsed (state // {
        inherit counter used;
        peers = state.peers // { ${name} = { inherit explicit parsed; }; };
        ${group} = state.${group} // { ${name} = result; };
        names = lib.optional (!template) name ++ state.names;
      });
  result = lib.foldl' step
    {
      counter = 0;
      used = { };
      peers = { };
      template = { };
      protocol = { };
      names = [ ];
    }
    document.items;
in
# check structured declarations even when the file has more unknown peers
builtins.seq result (if gaps != [ ] then {
  membership = { state = "unknown"; reason = "unmodeled root effects"; forms = gaps; };
} else {
  membership = { state = "known"; value = lib.reverseList result.names; };
  protocol.bgp = result.protocol;
  template.bgp = result.template;
})
