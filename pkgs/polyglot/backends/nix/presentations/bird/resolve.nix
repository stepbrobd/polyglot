{ lib, document, byId, ipv6Words }:
let
  absent = { state = "absent"; };
  unknown = { state = "unknown"; reason = "set outside the named options"; };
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
  every = lib.genAttrs [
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
  ];
  empty = every (_: absent);
  hidden = every (_: unknown);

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
      # only an opaque form can declare a missing constant
      read = key:
        let value = args.${key}; in
        if !builtins.isAttrs value then at key value
        else if constants ? ${value.symbol} then at key constants.${value.symbol}
        else unknown;
      address = key: if zero args.${key} then absent else read key;
      put = key: dest: lib.optionalAttrs (args ? ${key}) { ${dest} = read key; };
    in
    if form == "bgp.statements" then hidden
    else if form == "bgp.neighbor" then
      lib.optionalAttrs (args ? address) { remote_ip = address "address"; }
      // put "port" "remote_port" // put "as" "remote_as" // put "peer-type" "peer_type"
    else if key == "local_ip" then { local_ip = address "value"; }
    else if form == "bgp.direct" then { multihop = at "direct" 0; }
    else if form == "bgp.multihop" && args == { } then { multihop = at "multihop" 64; }
    else lib.optionalAttrs (key != null && empty ? ${key}) { ${key} = read "value"; };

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
  names = import ./names.nix { inherit lib; };
  opaque = names.opaque document.items;
  generated = builtins.listToAttrs
    (map (a: lib.nameValuePair (toString a.index) a.name) (names.generated document.items));
  peers = lib.concatLists (lib.imap0
    (i: item:
      let
        name = item.args.name or generated.${toString i} or null;
        template = lib.hasSuffix "template-bgp" item.form;
        label = if name == null then "${item.form}[${toString i}]" else name;
      in
      lib.optional (bgp item.form) { inherit name template; state = evaluate label template item.args; })
    document.items);

  # share parsed and explicit fields across all descendants
  evaluate = label: template: args:
    let
      parent =
        if args ? from then states.${args.from} or { explicit = hidden; parsed = hidden; }
        else { explicit = empty; parsed = initial label; };
      writes = lib.foldl' (acc: v: acc // v) { } (lib.imap0 (field label) args.body);
      explicit = parent.explicit // writes;
      values = parent.parsed // writes;
      parsed = if template then values else postconfig label values;
      result = project lib.id explicit // { anonymous = !(args ? name); parsed = project normalized parsed; };
    in
    builtins.seq explicit (builtins.seq parsed { inherit explicit parsed result; });
  named = builtins.filter (peer: peer.name != null) peers;
  states = builtins.listToAttrs (map (peer: lib.nameValuePair peer.name peer.state) named);
  group = template: builtins.listToAttrs (map (peer: lib.nameValuePair peer.name peer.state.result)
    (builtins.filter (peer: peer.template == template) named));
  # a fact becomes its value, and an unknown one fails when it is read
  plain = path: fact:
    if !(fact ? state) then lib.mapAttrs (key: plain "${path}.${key}") fact
    else if fact.state == "known" then fact.value
    else if fact.state == "absent" then null
    else throw "${path} is unknown (${fact.reason})";
in
# check every structured declaration in parser order even when membership is unknown
assert lib.all (peer: builtins.seq peer.state true) peers;
rec {
  resolved = {
    membership =
      if opaque != [ ] then { state = "unknown"; reason = "unmodeled root effects"; forms = opaque; }
      else { state = "known"; value = map (p: p.name) (builtins.filter (p: !p.template) named); };
    protocol.bgp = group false;
    template.bgp = group true;
  };
  peers = lib.mapAttrs (name: peer: plain name peer.parsed) resolved.protocol.bgp;
}
