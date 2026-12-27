{ lib, name, eval, rejects, documents }:
let
  router.router-id = "192.0.2.10";
  device = name: { protocol-device = { inherit name; }; };
  peer.protocol-bgp = {
    name = "transit4";
    body = {
      local-as = 64512;
      neighbor = { address = "192.0.2.11"; as = 64513; };
      hold-time = 30;
      passive = true;
      ipv4 = { import = "none"; export = "none"; };
    };
  };
  first.settings = lib.mkBefore [ router (device "links") ];
  last.settings = [ peer ];
  sys = eval [ last first ];
  example = (import ../../../../examples/bird/import-med.nix).services.bird;
  program = eval [ example ];
  cfg = sys.config.services.bird;
  expected = lib.concatStringsSep "\n" [
    "router id 192.0.2.10;"
    "protocol device links { }"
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
  get = defs: (eval defs).config.services.bird.config;
  handwritten.config = "router id 192.0.2.1;";
  other.package = if name == "bird2" then sys.pkgs.bird3 else sys.pkgs.bird2;
in
assert cfg.package == sys.pkgs.${name};
assert rejects (get [ first other ]);
assert cfg.checkConfig;
assert cfg.config == expected;
assert (get [ handwritten ]) == handwritten.config;
assert rejects (get [ first handwritten ]);
assert rejects (get [ last last ]);
assert rejects (get [ last { settings = [ (device "transit4") ]; } ]);
assert rejects (get [ first { settings = [ router ]; } ]);
assert rejects (get [ example { settings = [ (device "adjusted_med") ]; } ]);
assert rejects (get [ example { settings = [ (device "set_med") ]; } ]);
assert lib.hasInfix "import filter set_med;" program.config.services.bird.config;
assert documents program "*.function" "root.function" "filter/config.Y:";
assert documents sys "*.protocol-bgp.body.hold-time" "bgp.hold-time" "proto/bgp/config.Y:";
program.config.environment.etc."bird/bird.conf".source
