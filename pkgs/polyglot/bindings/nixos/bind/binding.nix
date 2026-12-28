{ runtime, schema }:
{ config, lib, options, pkgs, ... }:
let
  api = runtime { inherit lib schema; service = true; };
  cfg = config.services.bind;
  inherit (cfg) settings;
  value = x: fallback: if x == null then fallback else x;
  global = value settings.options { };

  # the settings are the whole file, so an option that only shapes the stock file has no effect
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
  # named accepts -c after other switches in the same argument
  selectsFile = arg: builtins.match ''(.*[[:space:]])?['"]?-[46CfFgsvV]*c.*'' arg != null;

  # the service creates this key and its reload command needs local controls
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

  # an explicit order starts with the clauses it does not mention
  extend = fields: base:
    let defaults = lib.filterAttrs (name: _: (base.${name} or null) == null) fields; in
    base // defaults // lib.optionalAttrs ((base.order or null) != null) {
      order = builtins.attrNames defaults ++ base.order;
    };
  text = directory: key:
    let
      clauses = extend
        {
          inherit directory;
          pid-file.text = "/run/named/named.pid";
          allow-query-cache = map (network: { inherit network; }) cfg.cacheNetworks;
        }
        global;
    in
    controls key + api.render (extend { options = { }; } settings // { options = clauses // { inherit directory; }; });

  file =
    assert conflicts == [ ]
      || throw "services.bind.settings replaces the file that services.bind.{${lib.concatStringsSep "," conflicts}} configures";
    assert !lib.any selectsFile cfg.extraArgs
      || throw "services.bind.extraArgs selects another configuration with -c";
    assert builtins.elem (global.directory or null) [ null cfg.directory ]
      || throw "services.bind.directory differs from services.bind.settings.options.directory";
    assert builtins.match "/[^\n\r\"\\]*" cfg.directory != null || throw "Invalid services.bind.directory";
    pkgs.writeTextFile {
      name = "named.conf";
      text = text cfg.directory "/etc/bind/rndc.key";
      # check a copy that uses a writable directory and a temporary key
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
assert schema.host.name == "bind" && schema.root == "named";
{
  options.services.bind = {
    settings = api.settings // {
      description = api.settings.description + "\n\n" + ''
        These settings are the complete named.conf. They replace the file of the stock module, so its options for listeners, forwarders, networks, zones and extra text cannot be set as well.

        Unless the settings provide them, the file contains the working directory, the PID path, local controls with the key that the service creates and a query cache restricted to `services.bind.cacheNetworks`. The build checks the file with `named-checkconf`. Use `services.bind.preCheckConfig` for files that exist only at runtime. The service can write to its working directory. Keep credentials out of the Nix store.
      '';
    };
    configFile = lib.mkOption {
      apply = stock: if settings == null then stock else file;
    };
  };
  config = lib.mkIf (settings != null && (global.directory or null) != null) {
    services.bind.directory = lib.mkDefault global.directory;
  };
}
