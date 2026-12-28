{ lib, root, schema, inspect, rejects }:
let
  evaluate = settings: inspect [{ settings = { router-id = "192.0.2.10"; } // settings; }];
  template = {
    device.interfaces.disabled = true;
    direct.connected.disabled = true;
    aggregator.summary = { table = "master4"; peer-table = "backup"; };
    bfd.monitor.disabled = true;
    babel.mesh.disabled = true;
    bgp.upstream.hold-time = 30;
    bmp.collector.disabled = true;
    bridge.fabric = { eth.table = "ethernet"; bridge-device = "br0"; };
    mrt.archive = { table = "master4"; filename = "routes.dump"; period = 60; };
    ospf.backbone.area = [ 0 ];
    ospfv2.core_v4.area = [ 0 1 ];
    ospfv3.core_v6 = { rfc5838 = true; area = [ 0 ]; };
    pipe.transfer = { table = "master4"; peer-table = "backup"; };
    radv.advertisements.disabled = true;
    rip.distance_v4 = { ipv4 = { }; infinity = 16; };
    ripng.distance_v6 = { ipv6 = { }; ecmp-limit = { enabled = true; limit = 4; }; };
    rpki.validator.roa4.table = "authorizations";
    static.fixed_routes.ipv4 = { };
    kernel.system_routes.disabled = true;
  } // lib.optionalAttrs (schema.scopes ? perf) { perf.measurement.disabled = true; };
in
assert lib.all (v: rejects (root.render v)) [
  { protocol.device.links.scan-time = false; }
  { protocol.device.links.scan-time.symbol = "MISSING"; }
  { protocol.static.backup.from = "missing"; }
  { protocol.static.local_routes.from = "base_routes"; template.direct.base_routes = { }; }
  { template.direct.campus.from = "branch"; protocol.direct.branch.from = "campus"; }
  { template.ospfv2.core_v4.from = "upstream"; }
  { protocol.static.fixed_routes = { vrf = "lab"; vrf-default = { }; }; }
  { protocol.static.fixed_routes.ipv6-sadr.table = "master6"; }
];
{
  families = evaluate {
    inherit template;
    protocol.static.baseline.ipv4 = { };
    table = {
      ipv4.backup = { };
      eth.ethernet = { };
      roa4.authorizations = { };
    };
  };
  interfaces = inspect [
    {
      settings = {
        router-id = "192.0.2.10";
        protocol.device.links.scan-time.symbol = "SCAN";
        protocol.kernel.system_routes = { ipv4 = { }; persist = true; scan-time = 90; };
      };
    }
    {
      settings = {
        define.SCAN = 15;
        protocol.device.links.description = "External interfaces";
        protocol.direct.connected = { ipv4 = { }; ipv6 = { }; check-link = true; };
      };
    }
  ];
  copies = evaluate {
    template.static.base_routes.ipv4 = { };
    protocol.static.fixed_routes = { from = "base_routes"; check-link = true; };
  };
}
