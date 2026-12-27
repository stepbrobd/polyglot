{ lib, runtime, schema }:
let
  root = runtime { inherit lib schema; };
  bgp = runtime { inherit lib schema; scope = "bgp"; };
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
{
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
