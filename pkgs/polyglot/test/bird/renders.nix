{ lib, runtime, schema }:
let
  root = runtime { inherit lib schema; };
  bgp = runtime { inherit lib schema; scope = "bgp"; };
  routing = (import ../../../../examples/bird/routing.nix { inherit lib; }).services.bird;
  transit = (import ../../../../examples/bird/transit.nix).services.bird;
  named = root.eval [ routing transit ];
  peers = lib.evalModules {
    modules = [
      { options.peers = lib.mkOption { type = lib.types.attrsOf bgp.type; }; }
      { peers.transit4.neighbor.address = "192.0.2.11"; }
      { peers.transit4.neighbor.as = 64513; }
    ];
  };
  example = (import ../../../../examples/bird/import-med.nix).services.bird;
  adjusted_med = (builtins.elemAt example.settings 2).function;
  invalid = exec: rejects (root.render [{ function = adjusted_med // { inherit exec; }; }]);
  router = { router-id = "192.0.2.10"; };
  device = { protocol-device.name = "links"; };
  peer = body: { protocol-bgp = { inherit body; name = "transit4"; }; };
  channel = {
    local-as = 64512;
    ipv4 = { import = "all"; export = "none"; };
  };
  session = channel // { neighbor = { address = "192.0.2.11"; as = 64513; }; };
  timers = {
    passive = true;
    hold-time = 30;
    error-wait-time = { lower = 5; upper = 60; };
  };
  rejects = v: !(builtins.tryEval (builtins.deepSeq v true)).success;
in
assert lib.all (n: rejects (bgp.render { hold-time = n; })) [ 1 2 65536 ];
assert rejects (bgp.render { error-wait-time = { lower = 5; }; });
assert rejects (bgp.render { neighbor = { address = "192.0.2.256"; as = 64513; }; });
assert lib.all (v: rejects (root.render [ v ])) [
  { hold-time = 30; }
  { protocol-device.name = "bad ;"; }
  (router // device)
  (peer { router-id = "192.0.2.10"; })
];
assert rejects (root.render [ router router ]);
assert peers.config.peers.transit4.neighbor == session.neighbor;
assert named == root.eval [ transit routing ];
assert named == root.eval [ routing transit { settings.protocol.bgp.inactive = lib.mkIf false { }; } ];
assert root.render { protocol.device.links = { }; } == "protocol device links { }";
assert root.render { } == "";
assert root.render { protocol.bgp = { west = { }; east = { }; }; }
  == "protocol bgp east {\n\n}\nprotocol bgp west {\n\n}";
assert lib.all (v: rejects (root.render v)) [
  { protocol.device."bad ;" = { }; }
  { protocol.device.links.unknown = true; }
  { protocol.bgp.transit4.local.as = 4294967296; }
  { protocol.bgp.transit4.neighbor.address = "192.0.2.11"; }
  { protocol.bgp.transit4.local-as = 64512; }
  { protocol.device.links = { }; protocol.bgp.links = { }; }
];
assert lib.all invalid [
  (lib.reverseList adjusted_med.exec)
  [ (builtins.elemAt adjusted_med.exec 1) (lib.last adjusted_med.exec) ]
  [{ return.divide = [ "base_med" 0 ]; }]
  [{ return.attribute = "missing"; }]
  [{ return = "base_med + link_cost"; }]
];
{
  inherit named;
  adjusted_med = root.eval [ example ];
  adjustedMedInput = lib.importJSON ../../../../examples/bird/import-med.json;
  constant = root.render [
    router
    device
    { function = { name = "maxval"; return = "int"; exec = [{ return = 4294967295; }]; }; }
    { filter = { name = "drop_route"; exec = [ "reject" ]; }; }
  ];
  full = root.eval [
    { settings = lib.mkAfter [ (peer (session // timers)) ]; }
    { settings = lib.mkBefore [ router device ]; }
  ];
  omitted = root.render [ router (peer session) device ];
  missing = root.render [ router device (peer channel) ];
  disabled = bgp.eval [
    { settings = timers; }
    { settings.passive = lib.mkForce false; }
  ];
  zero = bgp.render { hold-time = 0; };
  minimum = bgp.render { hold-time = 3; };
  maximum = bgp.render { hold-time = 65535; };
}
