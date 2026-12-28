{ lib, root, copyAs, upstream, transit6, base, session }:
let
  sides = result: import ../../../../examples/bird/peers.nix { inherit lib; } result.peers;
  query = modules: { inherit (root.eval modules) document text resolved peers; };
  run = settings: query [{ settings = base; } { inherit settings; }];
  template = copyAs "template";
  protocol = copyAs "protocol";
  inherited = query [ upstream transit6 ];
  receive = limit: { channel_item = [{ channel_item_ = [{ "RECEIVE LIMIT limit_spec" = [ limit ]; }]; }]; };
  # this symbol deliberately has the spelling of a switch keyword
  reference.conf_expr = [{ symbol_known = [{ CF_SYM_KNOWN = [ "off" ]; }]; }];
  directives = query [
    { settings = base; }
    {
      settings = {
        table.ipv4.core_routes = { };
        define.ROUTE_PREF = 300;
        define.off = 24;
        protocol.bgp.transit4 = session // {
          ipv4 = session.ipv4 // {
            igp-table.ipv4 = "core_routes";
            gateway = "recursive";
            extended-next-hop = true;
            preference.symbol = "ROUTE_PREF";
            next-hop-self = "ibgp";
            add-paths = "rx";
            statements = [ (receive { "expr limit_action" = [ reference { "" = [ ]; } ]; }) ];
          };
        };
      };
    }
    {
      settings = {
        table.ipv6.backbone = { };
        protocol.bgp.transit4.ipv4.igp-table.ipv6 = "backbone";
      };
    }
  ];
  tables = query [
    { settings = base; }
    {
      settings = {
        table.ipv4.best_routes.sorted = true;
        table.ipv4.base_routes.gc-threshold.symbol = "GC_LIMIT";
        table.flow4.flow_routes = { };
        protocol.bgp.transit4 = session // {
          ipv4 = session.ipv4 // { table = "best_routes"; secondary = true; gateway = "direct"; };
          flow4 = { table = "flow_routes"; base-table = "base_routes"; validate = true; import = "none"; export = "none"; };
        };
      };
    }
    {
      settings = {
        table.ipv4.base_routes.trie = true;
        define.GC_LIMIT = 8000;
      };
    }
  ];
  forwarding = query [
    upstream
    transit6
    {
      settings.protocol.bgp.transit6.ipv6 = {
        statements = [{ "NEXT HOP SELF bgp_nh" = [{ IBGP = [ ]; }]; }];
        order = [ "import" "statements" "export" ];
      };
    }
  ];
  direct = inherited.resolved.protocol.bgp.transit6;
  # exercise allocation and copying beyond the evaluator's default call depth
  chain = import ../../backends/nix/presentations/bird/resolve.nix {
    inherit lib;
    byId = { };
    ipv6Words = _: throw "Unexpected address";
    document.items =
      builtins.genList (n: { form = "root.define"; args = { name = "bgp${toString (n + 1)}"; value = 0; }; }) 10000
      ++ builtins.genList
        (n: {
          form = "root.anonymous-template-bgp";
          args = { body = [ ]; } // lib.optionalAttrs (n != 0) { from = "bgp${toString (n + 10000)}"; };
        })
        5000;
  };
  withRoutes = query [
    upstream
    transit6
    { settings.template.static.base_routes.ipv4 = { }; }
    { settings.protocol.static.backup.from = "base_routes"; }
  ];
  anonymous = run {
    define.bgp1 = 1;
    anonymous.template.bgp = [{ disabled = true; }];
    anonymous.protocol.bgp = [ session (session // { disabled = true; }) ];
  };
  numbered = run {
    define.bgp1 = 1;
    anonymous.template.bgp = [ (session // { hold-time = 15; }) ];
    protocol.bgp.campus = {
      from = "bgp2";
      connect-delay-time = 10;
      start-delay-time = 20;
      order = [ "start-delay-time" "connect-delay-time" ];
    };
    order = [ "router-id" { protocol.device = "links"; } { define = "bgp1"; } "anonymous.template.bgp" { protocol.bgp = "campus"; } ];
  };
  ordered = run {
    define.HOLD_INTERVAL = 45;
    template.bgp.upstream = {
      inherit (session) neighbor local ipv4;
      source-address = "192.0.2.9";
      disabled = true;
      hold-time.symbol = "HOLD_INTERVAL";
      connect-delay-time = 4;
    };
    protocol.bgp.transit4 = {
      from = "upstream";
      updates = [
        { disabled = false; }
        { start-delay-time = 19; }
        { connect-delay-time = 10; }
        { multihop-default = true; }
        { direct = true; }
        { local-port = 180; }
      ];
    };
    template.bgp.core.from = "transit4";
    protocol.bgp.reserve = {
      from = "core";
      neighbor = { port = 181; as = 64514; };
      local.address = "::";
      disabled = true;
    };
  };
  number = n: { constant = [{ NUM = [ n ]; }]; };
  mixed = run {
    template.bgp.timings = {
      statements = [
        {
          "HOLD TIME expr ';'" = [{
            conf_expr = [{
              "'(' term ')'" = [
                { "term '*' term" = [ (number "12") (number "3") ]; }
              ];
            }];
          }];
        }
        { "MULTIHOP ';'" = [ ]; }
      ];
      updates = [{ hold-time = 40; } { disabled = false; }];
      order = [ "statements" "updates" "statements" "updates" ];
    };
    protocol.bgp.transit4 = session // { from = "timings"; };
  };
  partial = mixed.resolved.protocol.bgp.transit4.parsed;
  wideTimer = run { protocol.bgp.transit4 = session // { connect-delay-time = 65536; }; };
  addresses = run {
    protocol.bgp = lib.mapAttrs
      (_: address: session // { neighbor = session.neighbor // { inherit address; }; })
      {
        mapped = "::ffff:c000:20b";
        similar = "::ffff:0:1:2";
        v4 = "192.0.2.11";
        v6 = "2001:0DB8:0000:0000:0000:0000:0000:0001";
        compressed = "2001:db8::1";
        mixed = "2001:db8::192.0.2.1";
        equal = "2001:0:0:1234:0:0:f:1";
      };
  };
  external = run {
    protocol.bgp.route_server = {
      inherit (session) local ipv4;
      neighbor = { address = "192.0.2.11"; peer-type = "external"; };
    };
  };
  internal = run {
    protocol.bgp.reflector = {
      inherit (session) local ipv4;
      neighbor = { address = "192.0.2.11"; peer-type = "internal"; };
    };
  };
  openFile = query [ upstream transit6 { settings.include = [ "peers.conf" ]; } ];
  borrowed = run {
    include = [ "peers.conf" ];
    anonymous.template.bgp = [{ hold-time = 20; }];
    protocol.bgp.transit4 = { from = "core"; inherit (session) neighbor; hold-time.symbol = "INTERVAL"; };
    protocol.bgp.transit5 = session // { from = "bgp1"; };
  };
  outside = borrowed.resolved.protocol.bgp.transit4;
  invalid = { protocol.bgp.transit4 = { }; };
  rejected = s: !(builtins.tryEval (builtins.deepSeq (root.resolve s) true)).success;
in
assert root.resolve { } == { membership = { state = "known"; value = [ ]; }; protocol.bgp = { }; template.bgp = { }; };
assert rejected invalid;
assert rejected
{
  define.off = 24;
  protocol.bgp.transit4 = session // {
    ipv4 = session.ipv4 // { statements = [ (receive { OFF = [ ]; }) ]; };
  };
};
assert rejected (invalid // { include = [ "peers.conf" ]; });
assert !(builtins.tryEval (root.resolve invalid).membership.state).success;
assert rejected { protocol.bgp.invalid = session // { neighbor = session.neighbor // { peer-type = "internal"; }; }; };
assert rejected { protocol.bgp.invalid = session // { neighbor = session.neighbor // { as = 64512; peer-type = "external"; }; }; };
assert openFile.resolved.membership.state == "unknown";
assert openFile.resolved.protocol == inherited.resolved.protocol && openFile.resolved.template == inherited.resolved.template;
# an included file can declare the parent and the constant, or take a generated name first
assert outside.neighbor.as.value == 64513 && outside.parsed.local.as.state == "unknown" && outside.hold-time.state == "unknown";
assert builtins.attrNames borrowed.resolved.protocol.bgp == [ "transit4" "transit5" ];
assert borrowed.resolved.template.bgp == { };
assert borrowed.resolved.protocol.bgp.transit5.parsed.hold-time.state == "unknown";
assert borrowed.resolved.protocol.bgp.transit5.parsed.local.as.value == 64512;
assert inherited.resolved == withRoutes.resolved;
assert directives.resolved.protocol.bgp.transit4.local.as.value == 64512;
assert directives.resolved.protocol.bgp.transit4.neighbor.address.value == "192.0.2.11";
assert forwarding.resolved == inherited.resolved;
assert lib.hasInfix "import none;\nnext hop self ibgp;\nexport none;" forwarding.text;
assert mixed.resolved.membership.value == [ "transit4" ];
assert partial.hold-time.state == "unknown" && partial.multihop.state == "unknown";
assert mixed.peers.transit4.neighbor.as == 64513 && !(builtins.tryEval mixed.peers.transit4.hold-time).success;
assert inherited.peers.transit6.local == { address = null; as = 64512; port = 179; };
assert partial.disabled.value == false && partial.disabled.origin.index == 3;
assert partial.local.as.value == 64512 && partial.neighbor.address.value == "192.0.2.11";
assert !(builtins.tryEval (builtins.deepSeq (sides mixed) true)).success;
assert direct.local.as.value == 64512 && direct.local.as.origin.declaration == "upstream";
assert direct.hold-time.value == 30 && direct.neighbor.as.value == 64513;
assert direct.multihop.state == "absent" && direct.parsed.multihop.value == 0;
assert (sides inherited).sources == [ ];
assert addresses.resolved.protocol.bgp.mapped.neighbor.address.value == "::ffff:c000:20b";
assert addresses.resolved.protocol.bgp.mapped.parsed.neighbor.address.value == "192.0.2.11";
assert (sides addresses).neighbors == [
  "2001:db8::1"
  "2001::1234:0:0:f:1"
  "192.0.2.11"
  "2001:db8::c000:201"
  "::ffff:0:1:2"
];
assert template.resolved.protocol.bgp.transit6.parsed.multihop.value == 64;
assert protocol.resolved.protocol.bgp.transit6.parsed.multihop.value == 0;
assert internal.resolved.protocol.bgp.reflector.parsed.neighbor.as.value == 64512;
assert internal.resolved.protocol.bgp.reflector.neighbor.as.state == "absent";
assert ordered.resolved.protocol.bgp.reserve.local.address.state == "absent";
assert ordered.resolved.protocol.bgp.transit4.connect-delay-time.value == 10;
assert ordered.resolved.protocol.bgp.transit4.disabled.value == false;
assert ordered.resolved.protocol.bgp.transit4.hold-time.value == 45;
assert (sides ordered) == { neighbors = [ "192.0.2.11" ]; sources = [ "192.0.2.9" ]; };
assert numbered.resolved.protocol.bgp.campus.hold-time.value == 15;
assert numbered.resolved.protocol.bgp.campus.connect-delay-time.value == 10;
assert anonymous.resolved.membership.value == [ "bgp3" "bgp4" ];
assert chain.resolved.template.bgp.bgp15000.parsed.hold-time.origin.declaration == "bgp10001";
assert anonymous.resolved.protocol.bgp.bgp3.anonymous;
assert (sides anonymous).neighbors == [ "192.0.2.11" ];
# an unknown field makes the plain view fail, so publish only the facts
lib.mapAttrs (_: result: removeAttrs result [ "peers" ]) {
  inherit tables directives forwarding withRoutes mixed wideTimer addresses anonymous numbered external inherited internal ordered protocol template openFile borrowed;
}
