{ nixpkgs, system ? "x86_64-linux" }:
let
  lib = import (nixpkgs + "/lib");
  api = (import ../../../../lib/polyglot.nix { inherit lib; }).bind;
  systemWith = module: import (nixpkgs + "/nixos/lib/eval-config.nix") {
    inherit system;
    modules = [ module { system.stateVersion = "26.11"; services.bind.enable = true; } ];
  };
  base = systemWith ./module.nix;
  configured = defs: (base.extendModules {
    modules = map (d: { services.bind = d; }) defs;
  }).config;
  file = defs: (configured defs).services.bind.configFile;
  staff.settings = import ../../../../examples/bind/staff.nix;
  directory = "/var/lib/named";
  listeners = {
    inherit directory;
    preCheckConfig = ''
      grep -Fxq 'directory "work";' "$target"
      grep -Fxq 'pid-file none;' "$target"
      printf '\n// only for the check\n' >> "$target"
    '';
    settings.options = {
      inherit directory;
      order = [ "recursion" "directory" "listen-on" "listen-on" "rate-limit" "allow-query-cache" "pid-file" ];
      pid-file.keyword = "none";
      listen-on = [
        { port = 5300; acl = [{ network = "127.0.0.1"; }]; }
        { port = 5400; acl = [{ network = "127.0.0.2"; }]; }
      ];
      allow-query-cache = [{ acl = "none"; }];
    };
  };
  custom = configured [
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
      preCheckConfig = ''
        ${lib.getExe' base.config.services.bind.package "rndc-confgen"} -a -c fixture.key -A hmac-sha256
        substituteInPlace "$target" --replace-fail /etc/bind/rndc.key "$TMPDIR/fixture.key"
      '';
    }
  ];
  cfg = custom.services.bind;
  unit = custom.systemd.services.bind;
  local = file [ staff ];
  boundary = file [{
    settings = {
      order = [ "include" "options" "include" ];
      include = [ "before.inc" "after.inc" ];
      options.recursion = false;
    };
    preCheckConfig = "touch before.inc work/after.inc";
  }];
  implicit = file [{ settings = { order = [ "include" ]; include = [ (builtins.toFile "empty.conf" "") ]; }; }];
  conflicts = {
    configFile = lib.mkForce "/other.conf";
    extraArgs = [ "-c" "/etc/other.conf" ];
    extraOptions = "";
    extraConfig = "";
    zones = { };
    listenOn = [ "any" ];
    listenOnPort = 53;
    listenOnIpv6 = [ "any" ];
    listenOnIpv6Port = 53;
    cacheNetworks = lib.mkDefault [ ];
    blockedNetworks = [ ];
    forward = "first";
    forwarders = [ ];
  };
  rejected = d: !(builtins.tryEval (file [ staff d ]).text).success;
in
assert lib.all lib.id (lib.mapAttrsToList (name: v: rejected { ${name} = v; }) conflicts);
assert rejected { settings.options.directory = directory; };
assert rejected { directory = ''/var/lib/"broken"''; };
assert rejected { settings.order = [ "view" "view" ]; };
assert (file [{ configFile = "/etc/elsewhere"; }]) == "/etc/elsewhere";
assert (file [ staff { checkConfig = false; } ]).checkPhase == "";
assert lib.hasInfix ''include "/etc/bind/rndc.key";'' local.text;
assert !lib.hasInfix "rndc.key" (file [{ settings.controls = [{ }]; }]).text;
assert lib.hasInfix "port 9954" cfg.configFile.text;
assert lib.hasInfix "rndc.key" (file [{ settings.controls = [ ]; }]).text;
assert lib.hasInfix ''pid-file "/run/named/named.pid";'' local.text;
assert lib.hasInfix "allow-query-cache { 127.0.0.0/24; ::1/128; };" local.text;
assert cfg.configFile.text == api.render cfg.settings;
assert unit.preStart == (systemWith api.nixosModule).config.systemd.services.bind.preStart;
assert lib.hasInfix (builtins.unsafeDiscardStringContext "-c ${cfg.configFile}") unit.serviceConfig.ExecStart;
assert unit.serviceConfig.ReadWritePaths == [ [ ] directory ];
[ local implicit boundary (file [ staff listeners ]) cfg.configFile ]
