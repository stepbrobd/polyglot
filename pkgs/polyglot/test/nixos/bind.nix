{ lib, eval, rejects, documents, ... }:
let
  common.settings.options = {
    check-mx = "warn";
    disable-empty-zone = [ "a.example" ];
    recursion = lib.mkDefault true;
  };
  local.settings.options = {
    recursion = false;
    disable-empty-zone = lib.mkBefore [ "b.example" ];
  };
  sys = eval [ common local ];
  cfg = sys.config.services.bind;
  expected = lib.concatStringsSep "\n" [
    "check-mx warn;"
    "disable-empty-zone \"b.example\";"
    "disable-empty-zone \"a.example\";"
    "recursion no;"
  ];
  staff.settings = import ../../../../examples/bind/staff.nix;
  nested = eval [ staff ];
  composed = nested.config.services.bind;
  zone.settings.zone.primary."example.test".file = "${../../../../examples/bind/example.test.zone}";
  hints = builtins.toFile "root.hints" ''
    . 3600 NS a.root-servers.net.
    a.root-servers.net. 3600 A 192.0.2.53
  '';
  hint.settings.zone.block = lib.mkBefore [{
    name = ".";
    include = [ (builtins.toFile "hint.conf" ''type hint; file "${hints}";'') ];
  }];
  root = builtins.toFile "redirect.zone" ''
    $TTL 300
    @ IN SOA ns.example.test. hostmaster.example.test. ( 1 3600 900 604800 300 )
    @ IN NS ns.example.test.
    ns.example.test. IN A 192.0.2.53
  '';
  redirect.settings.zone.block = [{
    name = ".";
    include = [ (builtins.toFile "redirect.conf" ''type redirect; file "${root}";'') ];
  }];
  original.zones."public.test" = { master = true; file = "db.public"; };
  upstream.settings = import ../../../../examples/bind/secondary.nix;
  secondary.settings.view = lib.mkAfter [{
    name = "public";
    match-clients = [{ acl = "any"; }];
    zone.in-view."example.test" = {
      view = "staff";
      forward = "only";
      forwarders.addresses = [{ address = "192.0.2.53"; }];
    };
  }];
  dlz.settings.dlz = [
    { name = "zebra"; database = "test-driver first"; }
    { name = "apple"; database = "test-driver second"; }
  ];
  mutable.settings.zone.primary."example.test".file = "/var/lib/zones/db.test";
  prefix.settings.view = lib.mkBefore [{
    name = "blocked";
    zone-statistics = "full";
    match-clients = [{ network = "192.0.2.9"; }];
  }];
  get = defs: (eval defs).config.services.bind;
  handwritten = { extraOptions = "version none;"; };
  custom = { configFile = "/etc/custom-named.conf"; };
in
assert cfg.checkConfig;
assert cfg.extraOptions == expected;
assert lib.hasInfix "pid-file \"/run/named/named.pid\";\n  ${expected}\n};" cfg.configFile.text;
assert lib.hasInfix "forward ${cfg.forward};" cfg.configFile.text;
assert (get [ handwritten ]).extraOptions == handwritten.extraOptions;
assert (get [ handwritten { settings = { }; } ]).extraOptions == handwritten.extraOptions;
assert (get [ custom ]).configFile == custom.configFile;
assert rejects (get [ common custom ]).configFile;
assert (get [{ extraArgs = [ "-c" "/etc/second.conf" ]; }]).extraArgs == [ "-c" "/etc/second.conf" ];
assert (get [ common { extraArgs = [ "-n" "4" ]; } ]).extraArgs == [ "-n" "4" ];
assert lib.all (extraArgs: rejects (get [ common { inherit extraArgs; } ]).extraArgs) [
  [ "-c" "/etc/second.conf" ]
  [ "-4c/etc/second.conf" ]
  [ "-n 4 -c /etc/second.conf" ]
  [ "'-c'" "/etc/second.conf" ]
];
assert rejects (get [ common handwritten ]).extraOptions;
assert rejects (get [{ settings.options.forward = "first"; }]).extraOptions;
assert rejects (get [{ settings.options.pid-file.keyword = "none"; }]).extraOptions;
assert rejects (get [{ settings.options.blackhole = [ ]; }]).extraOptions;
assert rejects (get [{ settings.options.allow-query-cache = [ ]; }]).extraOptions;
assert rejects (get [{ settings.options.forwarders.addresses = [ ]; }]).extraOptions;
assert rejects (get [{ settings.zone.stub."example.test".primaries.addresses = [{ server = { address = "::1"; port = 65536; }; }]; }]).extraConfig;
assert rejects (get [{ settings.zone.primary."example.test".allow-transfer = { port = 65536; aml = [ ]; }; }]).extraConfig;
assert rejects (get [{ settings.zone.stub."example.test".primaries = { port = 70000; addresses = [ ]; }; }]).extraConfig;
assert rejects (get [{ settings.options.transfer-source-v6.address = "192.0.2.1"; }]).extraOptions;
assert rejects (get [ staff custom ]).configFile;
assert rejects (get [ staff { extraConfig = "view \"other\" { };"; } ]).extraConfig;
assert rejects (get [ staff zone ]).extraConfig;
assert rejects (get [ staff hint ]).extraConfig;
assert rejects (get [ original redirect ]).extraConfig;
assert (get [ staff { settings.zone.block = [ ]; } ]).extraConfig == composed.extraConfig;
assert (get [ redirect hint ]).extraConfig == (get [ hint redirect ]).extraConfig;
assert rejects (get [ original staff ]).extraConfig;
assert rejects (get [ original zone ]).extraConfig;
assert rejects (get [{ settings.acl.CacheNetworks = [ ]; }]).extraConfig;
assert rejects (get [{ settings.acl = { OFFICE = [ ]; office = [ ]; }; }]).extraConfig;
assert (get [ original common ]).extraConfig == "";
assert (get [ zone handwritten ]).extraOptions == handwritten.extraOptions;
assert lib.hasPrefix "acl \"branch\"" composed.extraConfig;
assert lib.hasInfix "view \"staff\"" composed.extraConfig;
assert lib.hasInfix "zone \"example.test\"" composed.extraConfig;
assert lib.hasInfix "responses-per-second 10;" composed.extraOptions;
assert composed.checkConfig;
assert builtins.hasContext composed.extraConfig;
assert lib.hasInfix (builtins.unsafeDiscardStringContext composed.extraConfig) composed.configFile.text;
assert lib.hasInfix composed.extraOptions composed.configFile.text;
assert lib.hasInfix "view \"blocked\" {\nmatch-clients { 192.0.2.9; };\nzone-statistics full;\n};\nview \"staff\"" (get [ staff prefix ]).extraConfig;
assert lib.hasPrefix "dlz \"zebra\"" (get [ dlz ]).extraConfig;
assert !builtins.elem "-/var/lib/zones" (lib.flatten (eval [ mutable ]).config.systemd.services.bind.serviceConfig.ReadWritePaths);
assert documents nested "acl.<name>.*.network" "match.network" "Match this IP address";
assert !(documents nested "acl.<name>.*.network" "match.network" "Assigns a symbolic name");
assert documents nested "view.*.zone.primary.<name>.file" "zone.primary.file" "doc/misc/primary.zoneopt";
assert documents sys "options.check-names" "options.check-names" "doc/misc/options:98";
[ cfg.configFile composed.configFile (get [ zone ]).configFile (get [ staff prefix ]).configFile (get [ staff secondary ]).configFile (get [ upstream ]).configFile (get [ hint redirect ]).configFile ]
