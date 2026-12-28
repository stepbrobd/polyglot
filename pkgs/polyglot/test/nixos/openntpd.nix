{ lib, eval, rejects, documents, ... }:
let
  peers = (import ../../../../examples/openntpd/peers.nix).services.openntpd;
  listener.settings.directives = lib.mkBefore [{ listen.address = "127.0.0.1"; }];
  sys = eval [ peers listener { extraOptions = "-v"; } ];
  file = system: system.config.environment.etc."ntpd.conf";
  check = opts: (eval [ peers { extraOptions = opts; } ]).config.systemd.services.openntpd.serviceConfig.ExecStart;
  stock = eval [{ servers = [ "192.0.2.15" ]; extraConfig = "listen on ::1"; }];
  triggers = system: system.config.systemd.services.openntpd.restartTriggers;
  empty = eval [{ settings.directives = [ ]; }];
  disabled = (eval [
    peers
    { enable = lib.mkForce false; servers = [ "192.0.2.15" ]; extraConfig = "listen on ::1"; }
  ]).config;
  expected = ''

    listen on "127.0.0.1"
    query from "192.0.2.1"
    server "192.0.2.10" weight 3 trusted
    query from "2001:db8::1"
    servers "2001:db8::10"
  '';
in
assert (file sys).text == expected;
assert triggers sys == [ (file sys).source ];
assert triggers sys != triggers empty;
assert (file empty).text == "\n\n";
assert triggers stock == [ ];
assert !(disabled.systemd.services ? openntpd);
assert disabled.services.openntpd.servers == [ "192.0.2.15" ];
assert disabled.services.openntpd.extraConfig == "listen on ::1";
assert (file stock).text == "server 192.0.2.15\nlisten on ::1\n";
assert rejects (file (eval [ peers { servers = [ "192.0.2.15" ]; } ])).text;
assert rejects (file (eval [ peers { extraConfig = "listen on ::1"; } ])).text;
assert lib.all (arg: rejects (check arg)) [ "-f /tmp/test" "-v -sf/etc/ntpd.conf" ''"-f" /tmp/test'' ];
assert lib.hasSuffix " -v" (check "-v");
assert documents sys "directives.*.server" "directive.server" "uses the first address";
assert documents sys "directives.*.servers" "directive.servers" "synchronize to all of them";
assert documents sys "directives.*.server.options.*.weight" "server.weight" "src/parse.y";
[
  (sys.pkgs.runCommand "openntpd-service.conf" { } ''
    cp ${(file sys).source} "$out"
    ${sys.pkgs.openntpd_nixos}/bin/ntpd -n -f "$out"
  '')
]
