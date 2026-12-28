# An edge router with two transits, a route server and a customer. One list of neighbors
# gives the sessions, their filters and the community that records where a route came from.
{ config, lib, ... }:
let
  inherit (config.services.bird) peers;
  inherit (config.services.bird.settings) filter;

  # the last part of the large community, the preference of the routes and how many to take.
  # the IPv6 table has about 250000 routes
  kinds = {
    transit = { mark = 1; preference = 100; limit = 500000; };
    peer = { mark = 2; preference = 200; limit = 100000; };
    customer = { mark = 3; preference = 300; limit = 100; };
  };

  neighbors = {
    transit_east = { kind = "transit"; as = 64501; address = "2001:db8:1::1"; };
    transit_west = { kind = "transit"; as = 64502; address = "2001:db8:2::1"; session.multihop = 2; };
    route_server = { kind = "peer"; as = 64510; address = "2001:db8:3::1"; session.enforce-first-as = false; }; # it leaves its own AS out of the path
    customer_a = { kind = "customer"; as = 64520; address = "2001:db8:4::2"; routes = [ "2001:db8:4000::/36{36,48}" ]; };
  };

  # the route reflectors of this network, which have this router as a client
  reflectors = { core_east = "2001:db8:ffff::2"; core_west = "2001:db8:ffff::3"; };

  policy = neighbor: with kinds.${neighbor.kind}; {
    exec = [
      "refuse_unusable();"
    ] ++ lib.optional (neighbor ? routes) "if net !~ [ ${lib.concatStringsSep ", " neighbor.routes} ] then reject;"
    ++ [
      # only this router can write its own communities
      "bgp_large_community.delete([(LOCAL_AS, *, *)]);"
      "bgp_large_community.add((LOCAL_AS, 1, ${toString mark}));"
      "bgp_local_pref = ${toString preference};"
      "accept;"
    ];
  };
in
{
  services.bird.settings = {
    router-id = "192.0.2.1";
    log = [{ destination = "syslog"; mask = "all"; }];

    define = { LOCAL_AS = 64496; OWN = 0; CUSTOMER = 3; };

    table.roa6.validated = { };
    protocol.rpki.validator = {
      roa6.table = "validated";
      statements = [
        ''remote "rpki.example.test" port 3323''
        "retry keep 90"
        "refresh keep 900"
      ];
    };

    protocol.device.links.scan-time = 10;
    protocol.direct.connected = { ipv6 = { }; statements = [ ''interface "lo", "backbone*";'' ]; };
    # the core sessions run between loopback addresses
    protocol.bfd.liveness.statements = [ "multihop { min rx interval 300 ms; min tx interval 300 ms; }" ];

    # the prefixes of this network, held even when nothing inside uses them
    protocol.static.originated = {
      ipv6.import = filter.own_routes { };
      statements = [ "route 2001:db8:5000::/36 blackhole;" "route 2001:db8:6000::/36 blackhole;" ];
    };

    protocol.kernel.kernel6.ipv6 = { import = "none"; export = filter.install { }; };

    function = {
      # a filter that calls this ends here for a route that no neighbor should send
      refuse_unusable.exec = [
        "if net ~ [ ::/0, fc00::/7+, fe80::/10+, ff00::/8+, 2001:db8:5000::/36+, 2001:db8:6000::/36+ ] then reject;"
        "if net.len > 48 then reject;"
        "if bgp_path.len > 32 then reject;"
        "if roa_check(validated, net, bgp_path.last) = ROA_INVALID then reject;"
      ];
      marked = {
        args = [{ name = "mark"; type = "int"; }];
        return = "bool";
        exec = [ "return (LOCAL_AS, 1, mark) ~ bgp_large_community;" ];
      };
    };

    filter = {
      own_routes.exec = [ "bgp_large_community.add((LOCAL_AS, 1, OWN));" "accept;" ];
      # the source address must exist on this router
      install.exec = [ "if source = RTS_DEVICE then reject;" "krt_prefsrc = 2001:db8:5000::1;" "accept;" ];
      # transits and peers get this network and its customers, a customer gets everything
      announce.exec = [ "if marked(OWN) || marked(CUSTOMER) then accept;" "reject;" ];
      announce_all.exec = [ "if source ~ [ RTS_BGP, RTS_STATIC ] then accept;" "reject;" ];
    } // lib.mapAttrs' (name: neighbor: lib.nameValuePair "import_${name}" (policy neighbor)) neighbors;

    template.bgp.edge = {
      local.as = 64496;
      hold-time = 90;
      graceful-restart = true;
      enforce-first-as = true;
      ipv6 = {
        import-keep-filtered = true;
        export = lib.mkDefault (filter.announce { });
      };
    };

    template.bgp.core = {
      local = { as = 64496; address = "2001:db8:ffff::1"; };
      multihop = true;
      bfd = true;
      ipv6 = { import = "all"; export = filter.announce_all { }; next-hop-self = true; };
    };

    protocol.bgp = lib.mapAttrs
      (name: neighbor: lib.recursiveUpdate
        {
          from = "edge";
          description = "${neighbor.kind} AS${toString neighbor.as}";
          neighbor = { inherit (neighbor) address as; };
          ipv6 = {
            import = filter."import_${name}" { };
            # rejected routes stay in memory and count too
            receive-limit = "${toString kinds.${neighbor.kind}.limit} action restart";
          } // lib.optionalAttrs (neighbor.kind == "customer") { export = filter.announce_all { }; };
        }
        (neighbor.session or { }))
      neighbors
    // lib.mapAttrs
      (_: address: {
        from = "core";
        neighbor = { inherit address; as = 64496; };
      })
      reflectors;
  };

  # the firewall admits exactly the configured neighbors, and BFD from the core
  networking.firewall.extraInputRules = ''
    ip6 saddr { ${lib.concatMapStringsSep ", " (peer: peer.neighbor.address) (builtins.attrValues peers)} } tcp dport 179 accept
    ip6 saddr { ${lib.concatStringsSep ", " (builtins.attrValues reflectors)} } udp dport 4784 accept
  '';
}
