{ lib, runtime, schema }:
let
  evaluate = api: modules: (api.eval modules).text;
  root = runtime { inherit lib schema; };
  bgp = runtime { inherit lib schema; scope = "bgp"; };
  routing = (import ../../../../examples/bird/routing.nix { inherit lib; }).services.bird;
  transit = (import ../../../../examples/bird/transit.nix).services.bird;
  upstream = (import ../../../../examples/bird/upstream.nix { inherit lib; }).services.bird;
  transit6 = (import ../../../../examples/bird/transit6.nix).services.bird;
  inspect = modules:
    let sample = root.eval modules; in
    { inherit (sample) document text; };
  inherited = evaluate root [ upstream transit6 ];
  named = evaluate root [ routing transit ];
  peers = lib.evalModules {
    modules = [
      { options.peers = lib.mkOption { type = lib.types.attrsOf bgp.type; }; }
      { peers.transit4.neighbor.address = "192.0.2.11"; }
      { peers.transit4.neighbor.as = 64513; }
    ];
  };
  example = { config, ... }: (import ../../../../examples/bird/import-med.nix { config.services.bird = config; }).services.bird;
  program = root.eval [ example ];
  inherit (program.declared.function) adjusted_med;
  symbolic = n: evaluate root [
    { settings = base; }
    { settings.define.SESSION_HOLD = n; }
    { settings.define.RETRY_MAX = 90; }
    {
      settings.protocol.bgp.transit4 = session // {
        hold-time.symbol = "SESSION_HOLD";
        error-wait-time = {
          lower.symbol = "SESSION_HOLD";
          upper.symbol = "RETRY_MAX";
        };
      };
    }
  ];
  routeId = token: { rtrid = [{ "ROUTER ID idval ';'" = [ token ]; }]; };
  derivation = query [
    { settings.declarations = [ (routeId { IP4 = [ "192.0.2.10" ]; }) ]; }
    { settings.protocol.device.links = { }; }
  ];
  fragment = map (token: { inherit token; });
  splice = query [{
    settings.splice = [{
      before = [{ declaration = routeId { IP4 = [ "192.0.2.10" ]; }; }] ++ fragment [ "ipv6" "table" ];
      file = "middle.conf";
      after = fragment [ "8" ";" "}" ];
    }];
  }];
  invalid = exec:
    let sample = root.eval [{ settings.function.adjusted_med = adjusted_med // { inherit exec; }; }]; in
    rejects sample.text && rejects sample.document && rejects sample.resolved.membership;
  base = {
    router-id = "192.0.2.10";
    protocol.device.links = { };
  };
  peer = body: evaluate root [{ settings = base; } { settings.protocol.bgp.transit4 = body; }];
  channel = {
    local.as = 64512;
    ipv4 = { import = "all"; export = "none"; };
  };
  session = channel // { neighbor = { address = "192.0.2.11"; as = 64513; }; };
  timers = {
    passive = true;
    hold-time = 30;
    error-wait-time = { lower = 5; upper = 60; };
  };
  call = name: args: { call = { inherit name args; }; };
  unary = result: {
    return = "int";
    args = [{ name = "link_cost"; type = "int"; }];
    exec = [{ return = result; }];
  };
  identifiers = root.eval [
    { settings = base; }
    {
      settings = {
        define."as-local" = 64512;
        table.ipv4."edge.4" = { };
        function."med-offset" = {
          return = "int";
          args = [{ name = "base-med"; type = "int"; }];
          vars."next-med" = "int";
          exec = [
            { assign = [ "next-med" { plus = [ "base-med" 4 ]; } ]; }
            { return = "next-med"; }
          ];
        };
        filter."policy:in".exec = [
          { assign = [{ attribute = "bgp_med"; } (call "med-offset" [ 8 ])]; }
          "accept"
        ];
        template.bgp."aaaaaaaaaaaaaaaaaaaa" = {
          local.as.symbol = "as-local";
          ipv4 = { table = "edge.4"; import.filter = "policy:in"; export = "none"; };
        };
        protocol.bgp."peer-1" = { from = "aaaaaaaaaaaaaaaaaaaa"; neighbor.as = 64513; };
      };
    }
    { settings.protocol.bgp."peer-1".neighbor.address = "192.0.2.11"; }
  ];
  caller = unary { plus = [ (call "transit_cost" [ "link_cost" ]) 10 ]; };
  placed = root.eval [
    { settings = base; }
    { settings.include = [ "templates.conf" "peers.conf" ]; }
    { settings.order = [ "router-id" { protocol.device = "links"; } "include" "include" ]; }
  ];
  chained = {
    define.INTERVAL = 30;
    template.bgp = { base.hold-time.symbol = "INTERVAL"; middle.from = "base"; };
    protocol.bgp.edge = { from = "middle"; local.as = 64512; neighbor = { address = "192.0.2.11"; as = 64513; }; };
    filter.discard.exec = [ "reject" ];
  };
  # every typed name below comes from the included file
  borrowed = {
    include = [ "names.conf" ];
    define.LIMIT = 40;
    function.adjusted_med = unary (call "transit_cost" [ "link_cost" 1 ]);
    protocol.bgp = {
      transit4 = {
        from = "core";
        inherit (session) neighbor;
        hold-time.symbol = "INTERVAL";
        ipv4 = { table = "edge_routes"; import.filter = "discard"; export = "none"; };
      };
      transit5 = session // { local.as.symbol = "AS_INTERNAL"; hold-time.symbol = "LIMIT"; neighbor = { address = "192.0.2.12"; as = 64514; }; };
    };
  };
  functions.settings.function = {
    adjusted_med = caller;
    transit_cost = unary { plus = [ "link_cost" 1 ]; };
  };
  policy.settings = {
    filter.set_med.exec = [
      { assign = [{ attribute = "bgp_med"; } (call "adjusted_med" [ 4 ])]; }
      "accept"
    ];
    protocol.bgp.transit4 = program.declared.protocol.bgp.transit4;
  };
  families = [
    "ipv4"
    "ipv6"
    "ipv4-multicast"
    "ipv6-multicast"
    "ipv4-mpls"
    "ipv6-mpls"
    "vpn4-mpls"
    "vpn6-mpls"
    "vpn4-multicast"
    "vpn6-multicast"
    "flow4"
    "flow6"
    "evpn"
  ];
  routes = family: root.render (base // {
    table.${builtins.head (lib.splitString "-" family)}.routes_a = { };
    protocol = base.protocol // {
      bgp.transit6 = {
        local.as = 64512;
        neighbor = { address = "2001:db8::1"; as = 64513; };
        ${family} = { table = "routes_a"; import = "none"; export = "none"; };
      };
    };
  });
  dependencies = evaluate root [{ settings = base; } policy functions];
  query = modules: let e = root.eval modules; in { inherit (e) document text resolved; };
  copyAs = kind: query [{ settings = base; }
    {
      settings.define.AS_INTERNAL = 64512;
      settings.${kind}.bgp.original = {
        local = { address = "2001:db8::2"; as.symbol = "AS_INTERNAL"; port = 179; };
        neighbor = { address = "2001:db8::1"; port = 179; as = 64513; };
        hold-time = 30;
        ipv6 = { import = "none"; export = "none"; };
      };
    }
    {
      settings.protocol.bgp.transit6 = {
        from = "original";
        neighbor = { as.symbol = "AS_INTERNAL"; peer-type = "internal"; };
      };
    }];
  limit = import ../../../../examples/bird/med-limit.nix { inherit (root) syntax; };
  filters = import ./filters.nix { inherit lib; inherit (root) syntax; };
  conditional = root.eval filters;
  boolean = { name = "true"; type.BOOL = [ ]; };
  literal = { constant = [{ TRUE = [ ]; }]; };
  readTrue.command."RETURN term ';'" = [ literal ];
  globals = import ./globals.nix { inherit base lib query rejects root schema session; };
  queries = (import ./queries.nix { inherit lib root query copyAs upstream transit6 base session; }) // {
    inherit (globals) global;
  };
  changes = [
    { hold-time = 31; }
    { hold-time = 32; }
    { direct = { }; }
    { multihop = 3; }
    { start-delay-time = 10; }
    { connect-delay-time = 20; }
  ];
  updates = writes: peer (session // { updates = writes; });
  plan = lib.importJSON (../../../../generated + "/bird${lib.versions.major schema.host.version}/nix.json");
  relocated = import ../../backends/nix {
    inherit lib schema;
    plan = lib.recursiveUpdate plan { "bgp.channel".fields.import.path = [ "policy" ]; };
  };
  relocatedPolicy = value: relocated.render { protocol.bgp.transit4 = session // { ipv4 = { inherit (session.ipv4) export; policy = value; }; }; };
  malformed = change:
    let
      api = import ../../backends/nix/runtime.nix ({
        inherit lib schema plan;
        presentation.order = import ../../backends/nix/presentations/bird;
        resolvers.bgp = import ../../backends/nix/presentations/bird/resolve.nix;
      } // change);
    in
    rejects (api.render { protocol.device.links = { }; });
  applications = api: import ./calls.nix { inherit base lib rejects; root = api; };
  retagged = runtime {
    inherit lib;
    schema = lib.recursiveUpdate schema {
      grammar.rules = lib.mapAttrs
        (name: rules: lib.imap0
          (i: rule:
            if builtins.elem name [ "function_call" "symbol_known" "var_list" "var_list_r" ] ||
              (name == "term" && rule.symbols == [ "function_call" ]) then rule // { tag = "${name}-${toString i}"; } else rule)
          rules)
        schema.grammar.rules;
    };
  };
  rejects = v: !(builtins.tryEval (builtins.deepSeq v true)).success;
in
assert lib.all (n: rejects (bgp.render { hold-time = n; })) [ 1 2 65536 ];
assert rejects (bgp.render { error-wait-time = { lower = 5; }; });
assert rejects (bgp.render { neighbor = { address = "192.0.2.256"; as = 64513; }; });
assert rejects (root.render [{ router-id = "192.0.2.10"; }]);
assert rejects (root.render { protocol.static.backup.ipv4.statements = [{ "NEXT HOP SELF bgp_nh" = [{ IBGP = [ ]; }]; }]; });
assert !malformed { };
assert malformed { plan = lib.recursiveUpdate plan { channel.fields.export.path = [ "import" ]; }; };
assert malformed { plan = lib.recursiveUpdate plan { bgp.fields.direct.sequence = "extra"; }; };
assert lib.hasInfix "import all;" (relocatedPolicy "all");
assert rejects (relocatedPolicy { filter = "absent"; });
assert malformed { presentation.order = _: [ ]; };
assert malformed { presentation.order = _: [ 0 0 ]; };
assert malformed { plan = lib.recursiveUpdate plan { bgp.fields.neighbor.path = [ "from" ]; }; };
assert rejects (symbolic 2);
assert bgp.render { start-delay-time = 10; } == "start delay time 10;";
assert (root.eval [{ settings = base; }]).declared == base;
assert (root.eval [
  { settings.protocol.bgp.transit6 = session; }
  { settings.protocol.bgp.transit6.updates = [ ]; }
  { settings.protocol.bgp.unused = lib.mkIf false { }; }
]).declared == { protocol.bgp.transit6 = session // { updates = [ ]; }; };
assert (bgp.eval [{ settings.neighbor.port = 179; }]).declared == { neighbor.port = 179; };
assert root.render (root.eval [ upstream transit6 ]).declared == inherited;
assert bgp.render { connect-delay-time = 20; } == "connect delay time 20;";
assert rejects (evaluate bgp [{ settings.start-delay-time = 10; } { settings.connect-delay-time = 20; }]);
assert rejects (peer { start-delay-time = 10; connect-delay-time = 20; });
assert rejects (peer { direct = { }; multihop = 2; });
assert rejects (peer { direct = { }; updates = [{ multihop = 3; }]; });
assert rejects (peer { updates = [{ hold-time = 2; }]; });
assert rejects (peer { updates = [{ hold-time.symbol = "MISSING"; }]; });
assert rejects (peer { updates = [{ hold-time = 10; multihop = 3; }]; });
assert rejects (peer { updates = [{ ipv4 = { }; }]; });
assert evaluate bgp [
  { settings.updates = [{ multihop = 3; }]; }
  { settings.updates = lib.mkBefore [{ direct = { }; }]; }
] == "direct;\nmultihop 3;";
assert bgp.render { multihop-default = { }; } == "multihop;";
assert bgp.render { updates = [{ local-as = 64512; } { local-as = 64513; }]; }
  == "local as 64512;\nlocal as 64513;";
assert bgp.render { send-hold-time = 2147483647; } == "send hold time 2147483647;";
assert bgp.render { allow-local-as = 2147483646; } == "allow local as 2147483646;";
assert rejects (bgp.render { send-hold-time = 2147483648; });
assert rejects (bgp.render { allow-local-as = 2147483647; });
assert rejects (peer (session // { hold-time.symbol = "MISSING"; }));
assert rejects (peer (session // { error-wait-time = { lower.symbol = "MISSING"; upper = 90; }; }));
assert rejects (peer (session // { error-wait-time = { lower = 30; upper.symbol = "MISSING"; }; }));
assert rejects (bgp.render { hold-time = "SESSION_HOLD"; });
assert rejects (bgp.render { hold-time.symbol = "invalid;"; });
assert rejects (bgp.render { interface = "uplink\"; passive on;"; });
assert rejects (bgp.render { interface = "uplink\n"; });
assert rejects (bgp.render { interface = "abcdefghijklmnop"; });
assert rejects (bgp.render { dynamic-name = "peer%"; });
assert rejects (bgp.render { dynamic-name = lib.concatStrings (lib.replicate 49 "x"); });
assert bgp.render { interface = "abcdefghijklmno"; } == ''interface "abcdefghijklmno";'';
assert bgp.render { dynamic-name = lib.concatStrings (lib.replicate 48 "x"); } != "";
assert rejects (root.render { define.links = 30; protocol.device.links = { }; });
assert if lib.versions.major schema.host.version == "3" then bgp.render { tx-size-warning = 2048; } == "tx size warning 2048;"
else rejects (bgp.render { tx-size-warning = 2048; });
assert peers.config.peers.transit4.neighbor == session.neighbor // { port = null; peer-type = null; };
assert bgp.render { neighbor.as = 64513; } == "neighbor as 64513;";
assert bgp.render { neighbor.address = "2001:db8::1"; } == "neighbor 2001:db8::1;";
assert bgp.render { neighbor = { port = 179; peer-type = "internal"; }; } == "neighbor port 179 internal;";
assert bgp.render { local = { address = "2001:db8::2"; as = 64512; port = 179; }; }
  == "local 2001:db8::2;\nlocal port 179;\nlocal as 64512;";
assert inherited == evaluate root [ transit6 upstream ];
assert inherited == evaluate root [ transit6 upstream { settings.template.bgp.deactivated = lib.mkIf false { }; } ];
assert root.render { table = { ipv4.master4 = { }; ipv6.master6 = { }; }; }
  == "ipv4 table master4 {\n\n};\nipv6 table master6 {\n\n};";
assert named == evaluate root [ transit routing ];
assert named == evaluate root [ routing transit { settings.protocol.bgp.inactive = lib.mkIf false { }; } ];
assert dependencies == evaluate root [ functions policy { settings = base; } ];
assert root.render { function.transit_cost = unary (call "transit_cost" [ "link_cost" ]); }
  == "function transit_cost(int link_cost) -> int {\nreturn transit_cost(link_cost);\n}";
assert root.render { protocol.device.links = { }; } == "protocol device links {\n\n}";
assert root.render { } == "";
assert root.render placed.declared == placed.text;
assert lib.all (v: rejects (root.render (v.settings // { order = v.order; }))) [
  { settings = base; order = [ "router-id" "router-id" ]; }
  { settings = base; order = [ "router-id" { protocol.device = "missing"; } ]; }
  {
    settings = functions.settings;
    order = [{ function = "adjusted_med"; } { function = "transit_cost"; }];
  }
  {
    settings = functions.settings // { inherit (policy.settings) filter; };
    order = [{ function = "transit_cost"; } { filter = "set_med"; } { function = "adjusted_med"; }];
  }
  {
    settings = { template.bgp.base = { }; protocol.bgp.edge.from = "base"; };
    order = [{ protocol.bgp = "edge"; } { template.bgp = "base"; }];
  }
  {
    settings = { define.INTERVAL = 30; protocol.bgp.edge.hold-time.symbol = "INTERVAL"; };
    order = [{ protocol.bgp = "edge"; } { define = "INTERVAL"; }];
  }
  {
    settings = { filter.discard.exec = [ "reject" ]; protocol.bgp.edge.ipv4.import.filter = "discard"; };
    order = [{ protocol.bgp = "edge"; } { filter = "discard"; }];
  }
  {
    settings = { table.ipv4.edge_routes = { }; protocol.bgp.edge.ipv4.table = "edge_routes"; };
    order = [{ protocol.bgp = "edge"; } { table.ipv4 = "edge_routes"; }];
  }
  {
    settings = { anonymous.template.bgp = [{ }]; protocol.bgp.campus.from = "bgp1"; };
    order = [{ protocol.bgp = "campus"; } "anonymous.template.bgp"];
  }
  {
    settings = { anonymous.template.bgp = [{ }]; protocol.bgp.bgp1 = { }; };
    order = [ "anonymous.template.bgp" { protocol.bgp = "bgp1"; } ];
  }
];
assert root.render (base // { order = [ "router-id" ]; }) == root.render base;
# an unlisted constant still moves before its listed user
assert root.render (chained // { order = [{ protocol.bgp = "edge"; } { filter = "discard"; }]; })
  == "define INTERVAL = 30;\ntemplate bgp base {\nhold time INTERVAL;\n}\ntemplate bgp middle from base {\n\n}\n"
  + "protocol bgp edge from middle {\nlocal as 64512;\nneighbor 192.0.2.11 as 64513;\n}\nfilter discard {\nreject;\n}";
assert rejects (root.render (chained // { order = [{ protocol.bgp = "edge"; } { template.bgp = "base"; }]; }));
assert evaluate bgp [{ settings.multihop = lib.mkDefault 2; } { settings.direct = { }; }] == "direct;";
assert conditional.document == (root.eval (lib.reverseList filters)).document;
assert rejects (root.render (removeAttrs borrowed [ "include" ]));
# a declaration in the document still has to precede its users and have the right kind
assert lib.all (settings: rejects (root.render (lib.recursiveUpdate borrowed settings))) [
  { template.bgp.core = { }; order = [{ protocol.bgp = "transit4"; } { template.bgp = "core"; }]; }
  { filter.transit_cost.exec = [ "reject" ]; }
  { define.INTERVAL = 2; }
  { table.ipv6.edge_routes = { }; }
];
assert rejects (evaluate root (filters ++ [{ settings.syntax.function.is_allowed.vars = [ boolean ]; }]));
assert builtins.isString (root.render { syntax.filter.local.exec = [{ var = boolean // { value = literal; }; }]; });
assert conditional.document == (root.eval [{ settings = conditional.declared; }]).document;
assert conditional.resolved.membership == { state = "known"; value = [ "transit4" ]; };
assert conditional.resolved.protocol.bgp.transit4.parsed.local.as.value == 64512;
assert lib.all (settings: rejects (root.render settings)) [
  { syntax.filter.policy.exec = [ ]; filter.policy.exec = [ "reject" ]; }
  { syntax.define.off.constant = [{ NUM = [ "1" ]; }]; protocol.bgp.transit4.disabled = false; }
  { syntax.define.LIMIT.constant = [{ NUM = [ "31" ]; }]; protocol.bgp.transit4.hold-time.symbol = "LIMIT"; }
  { syntax.filter.example.exec = [{ command."RETURN term ';'" = [ ]; }]; }
  { syntax.function.test = { args = [ boolean ]; exec = [ readTrue ]; }; }
  { syntax.function.test = { vars = [ boolean ]; exec = [ readTrue ]; }; }
  { syntax.function.test.exec = [{ var = boolean; } readTrue]; }
  { syntax.function.test.exec = [{ var = boolean; } { var = boolean; }]; }
  { syntax.define.accept.constant = [{ NUM = [ "2" ]; }]; filter.test.exec = [ "accept" ]; }
  { define.return = 23; function.test = { return = "int"; exec = [{ return = 1; }]; }; }
  { define.int = 23; filter.test = { vars.metric = "int"; exec = [ "reject" ]; }; }
  { filter.test = { vars.reject = "int"; exec = [ "reject" ]; }; }
  { syntax.function.route_class.exec = [ ]; protocol.bgp.transit4.ipv4.import.filter = "route_class"; }
  {
    syntax.filter.example.exec = [ ];
    protocol.bgp.transit4.ipv4.import.filter = "example";
    order = [{ protocol.bgp = "transit4"; } { syntax.filter = "example"; }];
  }
];
assert splice.resolved.membership.state == "unknown";
assert lib.all (v: rejects (root.render { splice = [ v ]; })) [
  { before = fragment [ "two tokens" ]; file = "middle.conf"; }
  { before = fragment [ "ipv6" "table" ]; }
  { file = "bad\";"; }
  { file = ""; }
];
assert derivation.resolved.membership.state == "unknown";
assert lib.all (v: rejects (root.render { declarations = [ v ]; })) [
  { rtrid = [ ]; }
  (routeId { IP4 = [ "192.0.2.256" ]; })
  (routeId { IP4 = [ "192.0.2.10; log syslog all" ]; })
  (routeId { IP6 = [ "2001:db8::1" ]; })
];
assert rejects (root.render { include = [ "" ]; });
assert rejects (root.render { include = [ "invalid\nfile" ]; });
assert root.render { protocol.bgp = { west = { }; east = { }; }; }
  == "protocol bgp east {\n\n}\nprotocol bgp west {\n\n}";
assert lib.all (v: rejects (root.render v) || throw "Accepted invalid BIRD settings ${builtins.toJSON v}") [
  { hold-time = 30; }
  { define.on = 0; protocol.bgp.campus.disabled = true; }
  { define.off = 1; anonymous.template.bgp = [{ updates = [{ disabled = false; }]; }]; }
  { define.off = 1; template.ospf.core.ecmp-limit = { enabled = false; limit = 22; }; }
  { define.aware = 0; template.bgp.edge.graceful-restart-aware = { }; }
  { define.aware = 1; template.ospf.core.graceful-restart-aware = { }; }
  { define.graceful = 0; template.bgp.edge.bfd-graceful = { }; }
  { define.base_cost = 9; function.metric = { return = "int"; exec = [{ return.attribute = 13; }]; }; }
  { define.bgp_med = 23; function.read_metric = { return = "int"; exec = [{ return.attribute = "bgp_med"; }]; }; }
  { define.bgp_med = 23; filter.set_metric.exec = [{ assign = [{ attribute = "bgp_med"; } 5]; } "accept"]; }
  { protocol.device.links = { }; anonymous.protocol.device = { }; }
  { template.device.links = { }; protocol.device.ports = { }; }
  { protocol.bgp.transit6.from = "unknown"; }
  { protocol.device.links = { }; protocol.bgp.transit6.from = "links"; }
  { protocol.bgp.transit6.from = "transit6"; }
  { protocol.bgp.transit6.from = "core"; template.bgp.core.from = "transit6"; }
  { template.bgp.core.from = "edge"; template.bgp.edge.from = "core"; }
  { template.bgp.upstream.ipv6.import.filter = "absent"; }
  { anonymous.protocol.bgp = [{ from = "unknown"; }]; }
  { anonymous.template.bgp = [{ ipv6.table = "missing"; }]; }
  { protocol.bgp.transit4.router-id = "2001:db8::10"; }
  { protocol.device."bad ;" = { }; }
  { protocol.device."'peer'" = { }; }
  { protocol.device."" = { }; }
  { protocol.device."${lib.concatStrings (lib.replicate 65 "a")}" = { }; }
  { protocol.device.links.unknown = true; }
  { protocol.bgp.transit4.local.as = 4294967296; }
  { protocol.bgp.transit4.neighbor.as.symbol = "MISSING"; }
  { protocol.bgp.transit4.neighbor.port = 0; }
  { protocol.bgp.transit4.local.port = 65536; }
  { protocol.bgp.transit4.neighbor.peer-type = "unknown"; }
  { protocol.bgp.transit4.neighbor.port.symbol = "PORT_N"; define.PORT_N = 65536; }
  { protocol.bgp.transit4.local.as.symbol = "MISSING"; }
  { protocol.bgp.transit4 = { local.address = "::1"; source-address = "::2"; }; }
  {
    template.bgp.upstream.neighbor.address = "0.0.0.0";
    template.bgp.northern.from = "upstream";
    protocol.bgp.transit4 = { from = "northern"; neighbor.address = "192.0.2.11"; };
  }
  { protocol.bgp.transit4.local-as = 64512; }
  { protocol.device.links = { }; protocol.bgp.links = { }; }
  { function."bad ;" = adjusted_med; }
  { filter."bad ;".exec = [ "reject" ]; }
  { function.adjusted_med = adjusted_med // { name = "alternate"; }; }
  { filter.set_med = { name = "alternate"; exec = [ "accept" ]; }; }
  { function.adjusted_med = caller; }
  { function.adjusted_med = unary (call 42 [ ]); }
  { function.link_cost = unary (call "link_cost" [ 1 ]); }
  { function.adjusted_med = caller; filter.transit_cost.exec = [ "reject" ]; }
  { function.adjusted_med = caller; function.transit_cost = unary (call "adjusted_med" [ "link_cost" ]); }
  { function.transit_cost = unary (call "transit_cost" [ ]); }
  { function.transit_cost = unary (call "transit_cost" [ (call "unknown" [ ]) ]); }
  { filter.set_med.exec = [{ assign = [{ attribute = "bgp_med"; } (call "unknown" [ ])]; } "accept"]; }
  { protocol.bgp.transit4.ipv4.import.filter = "unknown"; }
  { protocol.bgp.transit4.ipv6.import.filter = "unknown"; }
  { protocol.bgp.transit4.flow6.table = "missing"; }
  { template.bgp.master4 = { }; }
  { define.master4 = 123; protocol.bgp.p.ipv4.table = "master4"; }
  { table.ipv6.master4 = { }; }
  { table.ipv6.routes_a = { }; protocol.bgp.transit4.ipv4.table = "routes_a"; }
  { template.bgp.transit6.ipv6.table = "master4"; }
  { router-id = "2001:db8::1"; }
  { table.ipv6.transit4 = { }; protocol.bgp.transit4 = { }; }
  { protocol.bgp.transit4.ipv4.export.filter = "adjusted_med"; function = { inherit adjusted_med; }; }
];
assert lib.all invalid [
  (lib.reverseList adjusted_med.exec)
  [ (builtins.elemAt adjusted_med.exec 1) (lib.last adjusted_med.exec) ]
  [{ return.divide = [ "base_med" 0 ]; }]
  [{ return.attribute = "missing"; }]
  [{ return = "base_med + link_cost"; }]
];
{
  inherit named dependencies inherited queries;
  binding = import ./binding.nix { inherit base lib root rejects; };
  syntax = derivation.text;
  restricted = lib.versions.major schema.host.version == "3";
  input = derivation.document;
  prelude = evaluate root [
    { settings = base; }
    { settings.include = [ "peers.conf" ]; }
    { settings.include = lib.mkBefore [ "templates.conf" ]; }
  ];
  documents = (import ./protocols.nix { inherit lib root schema plan inspect rejects; }) // globals // {
    inherit splice placed;
    borrowed = inspect [{ settings = base; } { settings = borrowed; }];
    conditional = { inherit (conditional) text document resolved; };
    limit = inspect [ ({ config, ... }: (limit { config.services.bird = config; }).services.bird) ];
    applications = assert (applications retagged).text == (applications root).text; applications root;
    lexical = import ./lexical.nix { inherit base schema root inspect rejects; };
    inherit (queries) forwarding directives tables;
    special =
      let
        result = query [{ settings = base; }
          {
            settings.protocol.bgp.outPath = session;
            settings.protocol.bgp.__toString = session // { disabled = true; };
          }];
      in
      assert result.resolved.membership.value == [ "__toString" "outPath" ];
      assert result.resolved.protocol.bgp.__toString.parsed.disabled.value;
      assert !result.resolved.protocol.bgp.outPath.parsed.disabled.value;
      # maps with user names can trigger Nix coercion when encoded as JSON
      { inherit (result) document text; };
    switches = inspect [{ settings = base; }
      {
        settings = {
          define.on = 0;
          protocol.bgp.campus = session // { disabled = true; };
          order = [ "router-id" { protocol.device = "links"; } { protocol.bgp = "campus"; } { define = "on"; } ];
        };
      }];
    names =
      assert identifiers.declared.protocol.bgp.peer-1.neighbor.as == 64513;
      assert identifiers.resolved.protocol.bgp.peer-1.parsed.local.as.value == 64512;
      assert lib.hasInfix "protocol bgp 'peer-1' from 'aaaaaaaaaaaaaaaaaaaa'" identifiers.text;
      { inherit (identifiers) text document; };
    late = inspect [
      { settings = base; }
      {
        settings = {
          template.bgp.transit4.ipv4.table = "master4";
          table.ipv4.master4 = { };
          order = [ "router-id" { protocol.device = "links"; } { template.bgp = "transit4"; } { table.ipv4 = "master4"; } ];
        };
      }
    ];
    inherit (queries) numbered;
    aliases = inspect [
      { settings = base; }
      {
        settings.template.ospf.core = {
          area = [ 0 ];
          ecmp = false;
          ecmp-limit = { enabled = true; limit = 22; };
          order = [ "area" "ecmp" "ecmp-limit" ];
        };
        settings.template.direct.local_net = {
          vrf = "lab";
          vrf-default = { };
          order = [ "vrf" "vrf-default" ];
        };
      }
    ];
    locals = inspect [{
      settings = base // {
        function.default_metric = {
          return = "int";
          vars = { __toString = "int"; outPath = "int"; };
          exec = [
            { assign = [ "__toString" 10 ]; }
            { assign = [ "outPath" "__toString" ]; }
            { return = "outPath"; }
          ];
        };
      };
    }];
    program = { inherit (program) text document; };
    copy = inspect [ transit6 upstream ];
    calls = inspect [{ settings = base; } policy functions];
    ordered = inspect [{ settings = base; }
      { settings.protocol.bgp.transit4 = session // { updates = changes; }; }];
  };
  writes = updates changes;
  reverseWrites = updates (lib.reverseList changes);
  keywords = evaluate root [{ settings = base; }
    {
      settings.template.bgp.edge_session.updates = [
        { direct = { }; }
        { multihop-default = { }; }
        { allow-local-as-default = { }; }
        { graceful-restart-aware = { }; }
        { long-lived-graceful-restart-aware = { }; }
        { bfd-graceful = { }; }
      ];
    }];
  copyTemplate = (copyAs "template").text;
  copyProtocol = (copyAs "protocol").text;
  chain = evaluate root [
    upstream
    transit6
    {
      settings = {
        template.bgp.core.from = "transit6";
        protocol.bgp.backup.from = "core";
      };
    }
  ];
  anonymous = root.render {
    inherit (base) router-id;
    template.bgp.upstream = session;
    anonymous = {
      protocol.device = { };
      protocol.bgp = [{ from = "upstream"; } session];
      template.bgp = [{ } { from = "upstream"; }];
    };
  };
  channels = lib.genAttrs families routes;
  symbolic = symbolic 30;
  adjusted_med = program.text;
  adjustedMedInput = lib.importJSON ../../../../examples/bird/import-med.json;
  constant = root.render (base // {
    function.maxval = { return = "int"; exec = [{ return = 4294967295; }]; };
    filter.drop_route.exec = [ "reject" ];
  });
  full = peer (session // timers);
  omitted = peer session;
  missing = peer channel;
  disabled = evaluate bgp [
    { settings = timers; }
    { settings.passive = lib.mkForce false; }
  ];
  zero = bgp.render { hold-time = 0; };
  minimum = bgp.render { hold-time = 3; };
  maximum = bgp.render { hold-time = 65535; };
}
