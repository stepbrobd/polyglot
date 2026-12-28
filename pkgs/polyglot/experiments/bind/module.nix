{ config, lib, options, pkgs, ... }:
let
  inherit (import ../../../../lib/polyglot.nix { inherit lib; }) bind;
  # keep service diagnostics while giving this module every field
  api = import ../../backends/nix {
    inherit lib;
    inherit (bind) schema;
    plan = lib.mapAttrs
      (_: scope: scope // {
        fields = lib.mapAttrs (_: field: removeAttrs field [ "delegated" ]) scope.fields;
      })
      bind.plan;
    service = true;
  };
  cfg = config.services.bind;
  settings = cfg.settings;
  value = x: fallback: if x == null then fallback else x;
  global = value settings.options { };
  directory = global.directory or null;
  explicit = name:
    let option = options.services.bind.${name}; in
    option.highestPrio != (lib.mkOptionDefault null).priority
    || builtins.length option.definitions != 1;
  conflicts = builtins.filter explicit [
    "configFile"
    "extraOptions"
    "extraConfig"
    "zones"
    "listenOn"
    "listenOnPort"
    "listenOnIpv6"
    "listenOnIpv6Port"
    "cacheNetworks"
    "blockedNetworks"
    "forward"
    "forwarders"
  ];

  local = value settings.controls [ ] == [ ];
  controls = key: lib.optionalString local (
    api.render
      {
        order = [ "include" "controls" ];
        include = [ key ];
        controls = [{
          inet = [{
            address = "127.0.0.1";
            allow = [{ acl = "localhost"; }];
            keys = [ "rndc-key" ];
          }];
        }];
      } + "\n"
  );

  # prepend only the missing clauses to a user-supplied permutation
  extend = fields: base:
    let defaults = lib.filterAttrs (name: _: (base.${name} or null) == null) fields; in
    base // defaults // lib.optionalAttrs ((base.order or null) != null) {
      order = builtins.attrNames defaults ++ base.order;
    };
  text = dir: key:
    let
      opts = extend
        {
          directory = dir;
          pid-file.text = "/run/named/named.pid";
          allow-query-cache = map (network: { inherit network; }) cfg.cacheNetworks;
        }
        global;
      root = extend { options = { }; } settings;
    in
    controls key + api.render (root // { options = opts // { directory = dir; }; });

  checked =
    assert cfg.extraArgs == [ ] || throw "Complete BIND settings require an unmodified named command line";
    assert conflicts == [ ] || throw "Complete BIND settings conflict with services.bind options ${lib.concatStringsSep ", " conflicts}";
    assert directory == null || cfg.directory == directory
      || throw "Set services.bind.directory to match services.bind.settings.options.directory";
    assert builtins.match "/[^\n\r\"\\]*" cfg.directory != null || throw "Invalid services.bind.directory";
    pkgs.writeTextFile {
      name = "named.conf";
      text = text cfg.directory "/etc/bind/rndc.key";
      checkPhase = lib.optionalString cfg.checkConfig ''
        cd "$TMPDIR"
        mkdir work
        target="$TMPDIR/check.conf"
        cp ${pkgs.writeText "check.conf" (text "work" "rndc.key")} "$target"
        chmod +w "$target"
        ${lib.optionalString local ''
          ${lib.getExe' cfg.package "rndc-confgen"} -a -c rndc.key -A hmac-sha256
        ''}
        ${cfg.preCheckConfig}
        ${lib.getExe' cfg.package "named-checkconf"} -z "$target"
      '';
    };
in
{
  options.services.bind = {
    settings = api.settings // {
      description = ''
        Experimental whole-file binding for named.conf. Import this module by itself. Setting this option replaces the stock configuration and requires an empty services.bind.extraArgs. The service still owns the working directory. Supply listeners, views, forwarders and zones here.

        By default the service provides local RNDC controls, the PID path and a local cache ACL. A controls block replaces the local controls and their key include. Supply any required key includes and their check fixtures explicitly. Keep credentials out of the Nix store.
      '';
    };
    configFile = lib.mkOption {
      apply = file: if settings == null then file else checked;
    };
  };
}
