{ lib, eval, evalOnly, rejects, documents, ... }:
let
  inherit (import ../../../../lib/polyglot.nix { inherit lib; }) bind;
  nameservers = { lib, ... }: { options.networking.nameservers = lib.mkOption { default = [ ]; }; };
  get = defs: (evalOnly "services/networking/bind.nix" ([ nameservers ] ++ defs)).config.services.bind;
  text = defs: (get defs).configFile.text;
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
  prefix.settings.view = lib.mkBefore [{
    name = "blocked";
    zone-statistics = "full";
    match-clients = [{ network = "192.0.2.9"; }];
  }];

  directory = "/var/lib/named";
  # the check runs on a copy, so its edits do not reach the published file
  listeners = { config, ... }: {
    services.bind = {
      inherit directory;
      preCheckConfig = ''
        grep -Fxq 'directory "work";' "$target"
        grep -Fxq 'pid-file none;' "$target"
        printf '\n// only for the check\n' >> "$target"
      '';
      settings.options = {
        inherit (config.services.bind) directory;
        order = [ "recursion" "directory" "listen-on" "listen-on" "rate-limit" "allow-query-cache" "pid-file" ];
        pid-file.keyword = "none";
        listen-on = [
          { port = 5300; acl = [{ network = "127.0.0.1"; }]; }
          { port = 5400; acl = [{ network = "127.0.0.2"; }]; }
        ];
        allow-query-cache = [{ acl = "none"; }];
      };
    };
  };
  custom = eval [
    staff
    listeners
    {
      settings = {
        order = [{ acl = "branch"; } "include" "controls" "options" "view"];
        include = [ "/etc/bind/rndc.key" ];
        controls = [{
          inet = [{
            address = "127.0.0.1";
            port = 9954;
            allow = [{ acl = "localhost"; }];
            keys = [ "rndc-key" ];
            read-only = true;
          }];
        }];
      };
    }
  ];
  boundary = {
    settings = {
      order = [ "include" "options" "include" ];
      include = [ "before.inc" "after.inc" ];
      options.recursion = false;
    };
    preCheckConfig = "touch before.inc work/after.inc";
  };
  implicit.settings = { order = [ "include" ]; include = [ (builtins.toFile "empty.conf" "") ]; };
  # structured endpoints, which the stock listener options cannot express
  encrypted.settings = {
    tls.local = { cert-file = "/run/named/cert.pem"; key-file = "/run/named/key.pem"; };
    http.local.endpoints = [ "/dns-query" ];
    options.listen-on = [{ port = 443; tls = "local"; http = "local"; acl = [{ acl = "any"; }]; }];
  };

  handwritten = { extraOptions = "version none;"; zones."public.test" = { master = true; file = "db.public"; }; };
  stock = {
    configFile = lib.mkForce "/other.conf";
    extraOptions = "version none;";
    extraConfig = "acl staff { none; };";
    zones."public.test" = { master = true; file = "db.public"; };
    listenOn = [ "any" ];
    listenOnPort = 53;
    listenOnIpv6 = [ "any" ];
    listenOnIpv6Port = 53;
    cacheNetworks = lib.mkDefault [ ];
    blockedNetworks = [ "192.0.2.0/24" ];
    forward = "first";
    forwarders = [ "192.0.2.53" ];
  };
  resolvers = _: {
    networking.nameservers = [ "192.0.2.53" ];
    services.bind.forwarders = lib.mkForce [ "192.0.2.53" ];
  };
  unit = system: system.config.systemd.services.bind;
in
# without settings the stock module keeps its file
assert lib.hasInfix "version none;" (text [ handwritten ]) && lib.hasInfix "public.test" (text [ handwritten ]);
assert (get [{ configFile = "/etc/custom-named.conf"; }]).configFile == "/etc/custom-named.conf";
assert (get [{ extraArgs = [ "-c" "/etc/second.conf" ]; }]).extraArgs == [ "-c" "/etc/second.conf" ];
# an option of the stock file would have no effect
assert lib.all (name: rejects (text [ staff { ${name} = stock.${name}; } ])) (builtins.attrNames stock);
# a forced value is lost as well when it is the default that comes from another option
assert rejects (text [ staff resolvers ]) && !rejects (text [ resolvers ]);
# an option that is reset has no text to lose
assert text [ staff handwritten { extraOptions = lib.mkForce ""; zones = lib.mkForce { }; forwarders = [ ]; } ] == text [ staff ];
assert lib.all (extraArgs: rejects (text [ common { inherit extraArgs; } ])) [
  [ "-c" "/etc/second.conf" ]
  [ "-4c/etc/second.conf" ]
  [ "-n 4 -c /etc/second.conf" ]
  [ "'-c'" "/etc/second.conf" ]
];
assert text [ common { extraArgs = [ "-n" "4" ]; } ] == text [ common ];
assert text [ common local ] == lib.concatStringsSep "\n" [
  "include \"/etc/bind/rndc.key\";"
  "controls {"
  "inet 127.0.0.1 allow { \"localhost\"; } keys { \"rndc-key\"; };"
  "};"
  "options {"
  "allow-query-cache { \"localhost\"; };"
  "check-mx warn;"
  "directory \"/run/named\";"
  "disable-empty-zone \"b.example\";"
  "disable-empty-zone \"a.example\";"
  "pid-file \"/run/named/named.pid\";"
  "recursion no;"
  "};"
];
# the settings can replace each default
assert custom.config.services.bind.configFile.text == (bind.eval [{ inherit (custom.config.services.bind) settings; }]).text;
assert lib.hasInfix "port 9954" custom.config.services.bind.configFile.text;
assert !lib.hasInfix "rndc.key" (text [{ settings.controls = [{ }]; }]);
assert lib.hasInfix "rndc.key" (text [{ settings.controls = [ ]; }]);
# BIND would apply an added cache list to the clients that the settings admit
assert lib.all (settings: !lib.hasInfix "localhost" (lib.last (lib.splitString "options {" (text [{ inherit settings; }])))) [
  { options.allow-recursion = [{ network = "192.0.2.0/24"; }]; }
  { options.allow-query-cache = [{ network = "192.0.2.0/24"; }]; }
  { options.recursion = true; view = [{ name = "staff"; allow-recursion = [{ network = "192.0.2.0/24"; }]; }]; }
];
# an order can mention a clause that only the service adds
assert lib.hasInfix "options {" (text [{ settings = { order = [ "include" "options" ]; include = [ "/etc/named.d/local.conf" ]; }; }]);
# one directory for the file and the service
assert (get [ listeners ]).directory == directory;
assert (unit custom).serviceConfig.ReadWritePaths == [ [ ] directory ];
assert rejects (text [{ settings.options.directory = "/srv/named"; }]);
assert rejects (text [ staff { directory = ''/var/lib/"broken"''; } ]);
assert lib.hasInfix "directory \"/srv/named\";" (text [ staff { directory = "/srv/named"; } ]);
# the service still creates the key that the file includes
assert lib.hasInfix "-c /etc/bind/rndc.key" (unit sys).preStart;
assert lib.hasInfix (builtins.unsafeDiscardStringContext "-c ${composed.configFile}") (unit nested).serviceConfig.ExecStart;
assert composed.checkConfig && (get [ staff { checkConfig = false; } ]).configFile.checkPhase == "";
assert builtins.hasContext composed.configFile.text;
assert lib.all (settings: rejects (text [{ inherit settings; }])) [
  { zone.stub."example.test".primaries.addresses = [{ server = { address = "::1"; port = 65536; }; }]; }
  { zone.primary."example.test".allow-transfer = { port = 65536; aml = [ ]; }; }
  { zone.stub."example.test".primaries = { port = 70000; addresses = [ ]; }; }
  { options.transfer-source-v6.address = "192.0.2.1"; }
  { order = [ "view" "view" ]; }
];
assert text [ redirect hint ] == text [ hint redirect ];
assert lib.hasInfix "view \"blocked\" {\nmatch-clients { 192.0.2.9; };\nzone-statistics full;\n};\nview \"staff\"" (text [ staff prefix ]);
assert lib.hasInfix "dlz \"zebra\"" (text [ dlz ]);
assert lib.hasInfix "listen-on port 443 tls \"local\" http \"local\" { \"any\"; };" (text [ encrypted ]);
assert documents nested "acl.<name>.*.network" "match.network" "Match this IP address";
assert !(documents nested "acl.<name>.*.network" "match.network" "Assigns a symbolic name");
assert documents nested "view.*.zone.primary.<name>.file" "zone.primary.file" "doc/misc/primary.zoneopt";
assert documents sys "options.check-names" "options.check-names" "doc/misc/options:98";
assert documents sys "options.listen-on" "options.listen-on" "doc/misc/options";
map (defs: (get defs).configFile) [
  [ common local ]
  [ staff ]
  [ zone ]
  [ staff prefix ]
  [ staff secondary ]
  [ upstream ]
  [ hint redirect ]
  [ boundary ]
  [ implicit ]
  [ staff listeners ]
  [ (import ../../../../examples/bind/split.nix) ]
] ++ [ custom.config.services.bind.configFile ]
