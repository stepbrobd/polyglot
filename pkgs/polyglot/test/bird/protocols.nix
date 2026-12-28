{ lib, root, schema, plan, inspect, rejects }:
let
  evaluate = settings: inspect [{ settings = { router-id = "192.0.2.10"; } // settings; }];
  empty = { "" = [ ]; };
  restricted = lib.versions.major schema.host.version == "3";
  repeat = n: lib.concatStrings (lib.replicate n "r");
  domain = [
    {
      mpls_domain = [{
        "mpls_domain_start mpls_domain_opt_list mpls_domain_end" = [
          { "MPLS DOMAIN symbol" = [{ CF_SYM_UNDEFINED = [ "mdom" ]; }]; }
          empty
          empty
        ];
      }];
    }
    { "';'" = [ ]; }
  ];
  routes = kind:
    let number = { term = [{ constant = [{ NUM = [ "10" ]; }]; }]; }; in
    [
      { "RD VPN_RD" = [ "10:12" ]; }
      {
        "ROUTE TARGET ${kind}_targets" = [{
          ec_item = [
            { "'(' ec_kind ',' cnum ',' cnum ')'" = [{ RT = [ ]; } number number]; }
          ];
        }];
      }
    ];
  vxlan.evpn_encap = [{
    "evpn_encap_start evpn_encap_opt_list evpn_encap_end" = [
      { "ENCAPSULATION VXLAN" = [ ]; }
      {
        "'{' evpn_encap_opts '}'" = [{
          "evpn_encap_opts evpn_encap_opt ';'" = [
            empty
            { "TUNNEL DEVICE text" = [{ TEXT = [ "\"vxlan0\"" ]; }]; }
          ];
        }];
      }
      empty
    ];
  }];
  mpls.mpls_channel = [{
    "mpls_channel_start mpls_channel_opt_list mpls_channel_end" = [
      { MPLS = [ ]; }
      {
        "'{' mpls_channel_opts '}'" = [{
          "mpls_channel_opts mpls_channel_opt ';'" = [
            empty
            { channel_item = [{ channel_item_ = [{ "TABLE rtable" = [{ CF_SYM_KNOWN = [ "labels" ]; }]; }]; }]; }
          ];
        }];
      }
      { "$@ channel_end" = [ empty ]; }
    ];
  }];
  template = {
    device.interfaces.disabled = true;
    direct.connected.disabled = true;
    aggregator.summary = { table = "master4"; peer-table = "backup"; };
    bfd.monitor.disabled = true;
    babel.mesh.disabled = true;
    bgp.upstream.hold-time = 30;
    bmp.collector.disabled = true;
    bridge.fabric = { eth.table = "ethernet"; bridge-device = "br0"; };
    evpn.overlay = {
      eth.table = "ethernet";
      evpn.table = "evpn_routes";
      statements = routes "evpn" ++ [ vxlan ];
    };
    l3vpn.private_routes = {
      ipv4 = { };
      vpn4.table = "vpn_routes";
      statements = [ mpls ] ++ routes "l3vpn";
    };
    mrt.archive = { table = "master4"; filename = "routes.dump"; period = 60; };
    ospf.backbone.area = [ 0 ];
    ospfv2.core_v4 = { area = [ 0 1 ]; ipv4-multicast.table = "master4"; };
    ospfv3.core_v6 = { rfc5838 = true; area = [ 0 ]; ipv6.table = "master6"; };
    pipe.transfer = { table = "master4"; peer-table = "backup"; };
    radv.advertisements.disabled = true;
    rip.distance_v4 = { ipv4 = { }; infinity = 16; };
    ripng.distance_v6 = { ipv6 = { }; ecmp-limit = { enabled = true; limit = 4; }; };
    rpki.validator.roa4.table = "authorizations";
    static.fixed_routes = { ipv4 = { }; igp-table = { ipv4 = "backup"; ipv6 = "master6"; }; };
    kernel.system_routes.disabled = true;
  } // lib.optionalAttrs (schema.scopes ? perf) { perf.measurement.disabled = true; };
  network = {
    declarations = domain;
    protocol.static.baseline.ipv4 = { };
    table = {
      ipv4.backup = { };
      eth.ethernet = { };
      evpn.evpn_routes = { };
      mpls.labels = { };
      vpn4.vpn_routes = { };
      vpn6.vpn_routes6 = { };
      roa4.authorizations = { };
    };
  };
in
assert rejects
  (inspect [
    { settings.template.static.defaults.igp-table.ipv4 = "master4"; }
    { settings.template.static.defaults.igp-table.ipv4 = "backup"; settings.table.ipv4.backup = { }; }
  ]);
assert lib.all (v: rejects (root.render v)) [
  { protocol.device.links.scan-time = false; }
  { template.ripng.distance_v6.ipv4 = { }; }
  { template.rip.distance_v4.infinity = 272; }
  { template.ripng.distance_v6.ecmp-limit = { enabled = true; limit = 260; }; }
  { template.rip.distance_v4.infinity.symbol = "RIP_HIGH"; define.RIP_HIGH = 272; }
  { template.ospfv2.core_v4.ecmp-limit = { enabled = true; limit = 260; }; }
  { template.ospfv3.core_v6.ecmp-limit = { enabled = true; limit.symbol = "PATHS_HIGH"; }; define.PATHS_HIGH = 256; }
  { template.bmp.collector.tx-buffer-limit = 4194304; }
  { template.evpn.overlay.vni = 16777216; }
  { template.evpn.overlay.vni.symbol = "VNI_HIGH"; define.VNI_HIGH = 16777217; }
  { template.bmp.collector.system-name = ""; }
  { template.bmp.collector.system-description = lib.concatStrings (lib.replicate 256 "a"); }
  { protocol.device.links.description = lib.concatStrings (lib.replicate 4096 "a"); }
  { template.direct.campus.vrf = "abcdefghijklmnop"; }
  { template.bridge.fabric.bridge-device = "abcdefghijklmnop"; }
  { template.bmp.collector.tx-buffer-limit.symbol = "HUGE_LIMIT"; define.HUGE_LIMIT = 16777216; }
  { template.ospfv3.core_v6.instance-id = 256; }
  { template.ospf.backbone.graceful-restart-time = 0; }
  { template.ospfv2.core_v4.tick = 0; }
  { template.evpn.overlay.vid = 4096; }
  { template.pipe.transfer.max-generation = 255; }
  { template.rpki.validator.port = 65536; }
  { template.rip.distance_v4.ipv6 = { }; }
  { template.bridge.fabric.ipv6 = { }; }
  { template.ospf.backbone.rfc5838 = true; }
  { template.ospfv2.core_v4.rfc5838 = false; }
  { template.static.defaults.statements = [{ "HOLD TIME expr ';'" = [{ NUM = [ "45" ]; }]; }]; }
  { table.flow4.invalid.trie = false; }
  { table.ipv4.backup.gc-threshold.symbol = "MISSING"; }
  { template.bgp.test_peer.flow4.base-table = "master6"; }
  { template.bgp.test_peer.flow6.igp-table.ipv6 = "master6"; }
  { template.bgp.test_peer.ipv4.validate = true; }
  { template.bgp.test_peer.ipv4.next-hop-self = "nonsense"; }
  { template.bgp.test_peer.ipv4.cost = 0; }
  { template.bgp.test_peer.ipv4.long-lived-stale-time = 16777216; }
  { template.bgp.test_peer.ipv4.preference.symbol = "HIGH_PREF"; define.HIGH_PREF = 65536; }
  { template.bgp.test_peer.ipv4.add-paths = "rx"; define.rx = 0; }
  { template.bgp.test_peer.statements = [{ "HOLD TIME expr ';'" = [ ]; }]; }
  { protocol.device.links = { scan-time = 10; order = [ "statements" ]; }; }
  { protocol.device.links.scan-time.symbol = "MISSING"; }
  { protocol.static.backup.from = "missing"; }
  { protocol.pipe.transfer.peer-table = "unknown"; }
  { protocol.static.backup.igp-table.ipv4 = "base"; define.base = 33; }
  { protocol.static.backup.igp-table.ipv4 = "authorizations"; table.roa4.authorizations = { }; }
  { protocol.static.backup.igp-table.ipv6 = "master4"; }
  { template.bgp.test_peer.ipv4.igp-table.ipv4 = "master6"; }
  { template.ospfv2.core_v4.ipv6 = { }; }
  { template.ospfv3.core_v6.ipv4-multicast.table = "master6"; }
  {
    template.aggregator.report.table = "backup";
    table.ipv4.backup = { };
    order = [{ template.aggregator = "report"; } { table.ipv4 = "backup"; }];
  }
  { protocol.static.local_routes.from = "base_routes"; template.direct.base_routes = { }; }
  { template.direct.campus.from = "branch"; protocol.direct.branch.from = "campus"; }
  { template.ospfv2.core_v4.from = "upstream"; }
  { protocol.static.fixed_routes = { vrf = "lab"; vrf-default = true; }; }
  { template.bgp.edge = { vrf = "lab"; vrf-default = true; }; }
  { template.direct.campus.router-id = "2001:db8::1"; }
  { protocol.static.fixed_routes.ipv6-sadr.table = "master6"; }
];
(import ./fields.nix { inherit lib schema plan evaluate network template; })
// (import ./channels.nix { inherit lib schema plan evaluate; }) // {
  fields-names = evaluate {
    protocol.device.links = { };
    table = {
      ipv4.${repeat 64} = { };
      roa4.${repeat (if restricted then 60 else 63)}.trie = true;
    } // lib.optionalAttrs (!restricted) { ipv6.local = { }; };
  };
  families = evaluate (network // { inherit template; });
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
  routes = evaluate {
    protocol.static.discard = {
      ipv4.statements = [{ channel_item_ = [{ "PREFERENCE expr" = [{ NUM = [ "50" ]; }]; }]; }];
      statements = [
        {
          "stat_route stat_route_opt_list ';'" = [
            {
              "stat_route0 BLACKHOLE" = [{
                "ROUTE net_any $@ stat_mpls" = [
                  { net_ = [{ net_ip_ = [{ net_ip4_ = [{ "IP4 pxlen4" = [ "192.0.2.0" { "'/' NUM" = [ "24" ]; } ]; }]; }]; }]; }
                  empty
                ];
              }];
            }
            empty
          ];
        }
      ];
    };
  };
  # peers share these settings and can change an inherited one
  shared = evaluate (network // {
    template.bgp.edge = {
      debug = "all";
      mrtdump.${"'{' mrtdump_list '}'"} = [{ mrtdump_flag = [{ MESSAGES = [ ]; }]; }];
      router-id = "192.0.2.20";
      hostname = "edge";
      description = "Shared peer settings";
      vrf = "blue";
    } // lib.optionalAttrs restricted {
      restart-time.s = 30;
      thread-group.CF_SYM_KNOWN = [ "worker" ];
    };
    protocol.bgp.transit = {
      from = "edge";
      local.as = 64512;
      neighbor = { address = "192.0.2.21"; as = 64513; };
      debug = "off";
      vrf-default = true;
    };
    template.bgp.fabric = {
      strict-bind = true;
      interface-range.iface_patt_list = [{
        iface_patt_node = [{
          "iface_patt_node_init iface_negate iface_patt_node_body" = [ empty empty { TEXT = [ "\"eth*\"" ]; } ];
        }];
      }];
      disable-after-cease."'{' bgp_cease_list '}'" = [{ bgp_cease_flag = [{ "PREFIX LIMIT HIT" = [ ]; }]; }];
    };
  });
  copies = evaluate {
    template.static.base_routes.ipv4 = { };
    protocol.static.fixed_routes = { from = "base_routes"; check-link = true; };
  };
}
