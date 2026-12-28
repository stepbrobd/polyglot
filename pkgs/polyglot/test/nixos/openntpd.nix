{ lib, eval, rejects, documents, ... }:
let
  peers = (import ../../../../examples/openntpd/peers.nix).services.openntpd;
  listener.settings.directives = lib.mkBefore [{ listen.address = "127.0.0.1"; }];
  sys = eval [ peers listener { extraOptions = "-v"; } ];
  file = system: system.config.environment.etc."ntpd.conf";
  text = defs: (file (eval defs)).source.text;
  handwritten = { servers = [ "192.0.2.15" ]; extraConfig = "listen on ::1"; };
  stock = eval [ handwritten { extraOptions = "-f /etc/other.conf"; } ];
  unit = system: system.config.systemd.services.openntpd;
  # a build cannot resolve names
  named = eval [{ settings.directives = [{ listen.address = "ntp.example.test"; } { listen.address = "*"; }]; }];
  forced = eval [ peers (_: { environment.etc."ntpd.conf".source = lib.mkForce "/etc/other.conf"; }) ];
  disabled = (eval [ peers handwritten { enable = lib.mkForce false; } ]).config;
in
assert (file sys).source.text == ''
  listen on "127.0.0.1"
  query from "192.0.2.1"
  server "192.0.2.10" weight 3 trusted
  query from "2001:db8::1"
  servers "2001:db8::10"
'';
assert (unit sys).restartTriggers == [ (file sys).source ];
assert lib.hasSuffix " -v" (unit sys).serviceConfig.ExecStart;
# empty settings are still the whole file, so the default servers do not apply
assert text [{ settings = { }; }] == "" && text [{ settings.directives = [ ]; }] == "";
# without settings the stock module keeps its file
assert (file stock).text == "server 192.0.2.15\nlisten on ::1\n" && (unit stock).restartTriggers == [ ];
assert !(disabled.systemd.services ? openntpd) && !(disabled.environment.etc ? "ntpd.conf");
# an option of the stock file would have no effect
assert lib.all (other: rejects (text [ peers other ])) [
  { servers = [ ]; }
  { extraConfig = "listen on ::1"; }
  { extraOptions = "-f /tmp/test"; }
  { extraOptions = "-v -sf/etc/ntpd.conf"; }
  { extraOptions = ''"-f" /tmp/test''; }
];
# an option that is reset has no text to lose
assert text [ peers { extraConfig = "listen on ::1"; } { extraConfig = lib.mkForce ""; } ] == text [ peers ];
assert (unit forced).restartTriggers == [ "/etc/other.conf" ];
assert documents sys "directives.*.server" "directive.server" "uses the first address";
assert documents sys "directives.*.servers" "directive.servers" "synchronize to all of them";
assert documents sys "directives.*.server.options.*.weight" "server.weight" "src/parse.y";
# the build of each file runs ntpd on it
map (system: (file system).source) [ sys named (eval [ (import ../../../../examples/openntpd/gateway.nix) ]) ]
