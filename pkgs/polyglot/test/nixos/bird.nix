{ lib, name, eval, evalOnly, rejects, documents, ... }:
let
  routing = (import ../../../../examples/bird/routing.nix { inherit lib; }).services.bird;
  transit = (import ../../../../examples/bird/transit.nix).services.bird;
  upstream = (import ../../../../examples/bird/upstream.nix { inherit lib; }).services.bird;
  transit6 = (import ../../../../examples/bird/transit6.nix).services.bird;
  inherited = eval [ upstream transit6 ];
  named = eval [ routing transit ];
  channel = eval [
    transit6
    upstream
    (import ../../../../examples/bird/defaults.nix).services.bird
    {
      settings = {
        table.ipv6.selected_routes.sorted = true;
        protocol.bgp.transit6.ipv6 = { table = "selected_routes"; gateway = "direct"; secondary = true; next-hop-self = true; };
      };
    }
  ];
  example = import ../../../../examples/bird/import-med.nix;
  # the example also reads its peers for the firewall
  edge = (evalOnly "services/networking/bird.nix" [
    (import ../../../../examples/bird/edge.nix)
    ({ lib, ... }: {
      options.networking.firewall.extraInputRules = lib.mkOption { type = lib.types.lines; };
      options.environment.etc = lib.mkOption { type = lib.types.attrsOf lib.types.raw; };
    })
  ]).config;
  program = eval [ example ];
  inherit ((import ../../../../lib/polyglot.nix { inherit lib; }).${name}) syntax;
  limit = eval [ (import ../../../../examples/bird/med-limit.nix { inherit syntax; }) ];
  conditional = eval (map
    (layer:
      if builtins.isFunction layer
      then { config, ... }: { services.bird = layer { config = config.services.bird; }; }
      else layer)
    (import ../bird/filters.nix { inherit lib syntax; }));
  declarations = { config, ... }: {
    services.bird.settings = removeAttrs (example { inherit config; }).services.bird.settings [ "function" ];
  };
  inherit (program.config.services.bird.settings.function) adjusted_med;
  signature.settings.function.adjusted_med = { inherit (adjusted_med) return args vars; };
  body.settings.function.adjusted_med = { inherit (adjusted_med) exec; };
  cfg = named.config.services.bird;
  service = defs: (evalOnly "services/networking/bird.nix" defs).config.services.bird;
  query = defs: (service defs).resolved;
  addresses = defs: import ../../../../examples/bird/peers.nix { inherit lib; } (service defs).peers;
  fromTemplate = [
    upstream
    transit6
    { settings.template.bgp.upstream.source-address = "2001:db8::2"; }
    { settings.protocol.bgp.standby = { from = "transit6"; disabled = true; }; }
  ];
  inherit (query fromTemplate) protocol;
  expected = lib.concatStringsSep "\n" [
    "router id 192.0.2.10;"
    "protocol device links {\n\n}"
    "protocol bgp transit4 {"
    "local as 64512;"
    "neighbor 192.0.2.11 as 64513;"
    "hold time 30;"
    "passive on;"
    "ipv4 {"
    "import none;"
    "export none;"
    "};"
    "}"
  ];
  get = defs: (service defs).config;
  handwritten.config = "router id 192.0.2.1;";
  other.package = if name == "bird2" then named.pkgs.bird3 else named.pkgs.bird2;
in
assert protocol.bgp.transit6.local.as.value == 64512;
assert protocol.bgp.transit6.hold-time.value == 30;
assert addresses fromTemplate == { neighbors = [ "2001:db8::1" ]; sources = [ "2001:db8::2" ]; };
assert (service fromTemplate).peers.transit6.neighbor == { address = "2001:db8::1"; as = 64513; port = 179; peer-type = null; };
assert (query [ handwritten ]).membership.state == "unknown";
assert rejects (addresses [ handwritten ]);
# an included file can add peers but does not hide the declared ones
assert (addresses [ upstream transit6 { settings.include = [ "peers.conf" ]; } ]).neighbors == [ "2001:db8::1" ];
assert rejects (addresses [ upstream transit6 { settings = { include = [ "names.conf" ]; protocol.bgp.edge.from = "core"; }; } ]);
assert cfg.package == named.pkgs.${name};
assert cfg.checkConfig;
assert inherited.config.services.bird.config == get [ transit6 upstream ];
assert inherited.config.services.bird.config == lib.concatStringsSep "\n" [
  "router id 192.0.2.10;"
  "protocol device links {\n\n}"
  "template bgp upstream {"
  "local as 64512;"
  "hold time 30;"
  "}"
  "protocol bgp transit6 from upstream {"
  "neighbor 2001:db8::1 as 64513;"
  "ipv4 {"
  "import none;"
  "export none;"
  "};"
  "ipv6 {"
  "import none;"
  "export none;"
  "};"
  "}"
];
assert rejects (get [ transit6 upstream { settings.template.bgp.upstream.from = "transit6"; } ]);
assert lib.hasInfix "next hop self on;" channel.config.services.bird.config;
assert lib.hasInfix "graceful restart wait RESTART_WAIT;" channel.config.services.bird.config;
assert channel.config.services.bird.resolved.membership.value == [ "transit6" ];
assert documents channel "log" "root.global-log" "sysdep/unix/config.Y:";
assert documents channel "debug.protocols" "root.global-debug-protocols" "nest/config.Y:";
assert documents channel "table.ipv6.<name>.sorted" "table.prefix.sorted" "nest/config.Y:";
assert documents channel "protocol.bgp.<name>.ipv6.next-hop-self" "bgp.channel.next-hop-self" "proto/bgp/config.Y:";
assert documents inherited "template.bgp.<name>.hold-time" "bgp.hold-time" "proto/bgp/config.Y:";
assert documents inherited "protocol.bgp.<name>.from" "from" "root.protocol-bgp";
assert cfg.config == expected;
assert cfg.settings.protocol.bgp.transit4.neighbor.address == "192.0.2.11";
assert cfg.settings.protocol.bgp.transit4.neighbor.as == 64513;
assert (get [ transit routing ]) == expected;
assert rejects (get [ routing transit { settings.protocol.bgp.transit4.hold-time = 10; } ]);
assert rejects (get [ routing transit handwritten ]);
assert rejects (get [ routing transit other ]);
assert rejects (get [{ settings = [{ router-id = "192.0.2.10"; }]; }]);
assert rejects (get [ routing transit { settings.protocol.device.transit4 = { }; } ]);
assert documents named "protocol.bgp.<name>.password" "Nix store" "build logs";
assert documents named "protocol.bgp.<name>.updates.*.direct" "bgp.direct" "proto/bgp/config.Y:";
assert documents named "protocol.bgp.<name>.local.as" "bgp.local-as" "proto/bgp/config.Y:";
assert documents named "protocol.bgp.<name>.hold-time" "bgp.hold-time" "proto/bgp/config.Y:";
assert (get [ handwritten ]) == handwritten.config;
assert (get [ handwritten { settings.function.adjusted_med = lib.mkIf false { }; } ]) == handwritten.config;
assert rejects (get [ example { settings.protocol.device.adjusted_med = { }; } ]);
assert rejects (get [ example { settings.protocol.device.set_med = { }; } ]);
assert lib.hasInfix "import filter set_med;" program.config.services.bird.config;
assert syntax.render "term" (adjusted_med "10" "4") == "adjusted_med ( 10 , 4 )";
assert (program.config.services.bird.settings.filter.set_med { }) == { filter = "set_med"; };
assert get [ declarations signature body ] == program.config.services.bird.config;
assert get [ body signature declarations ] == program.config.services.bird.config;
assert documents program "function" "root.function" "filter/config.Y:";
assert documents program "filter" "root.filter" "filter/config.Y:";
assert conditional.config.services.bird.resolved.membership.value == [ "transit4" ];
assert edge.services.bird.resolved.membership.state == "known";
assert edge.services.bird.peers.transit_west.multihop == 2 && edge.services.bird.peers.core_east.multihop == 64;
assert lib.hasInfix "2001:db8:ffff::2, 2001:db8:ffff::3, 2001:db8:4::2" edge.networking.firewall.extraInputRules;
map (config: config.environment.etc."bird/bird.conf".source)
  ([ edge ] ++ map (system: system.config) [ program named inherited channel conditional limit ])
