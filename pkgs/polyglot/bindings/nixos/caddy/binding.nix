{ runtime, schema }:
{ config, lib, options, ... }:
let
  cfg = config.services.caddy;
  stock = options.services.caddy;
  api = scope: runtime { inherit lib schema scope; service = true; };
  root = api "root";
  global = api "global";
  input = cfg.caddyfile;
  globals = global.fromMerged (input.global or null);
  sites = root.fromMerged (if input == null then null else input // { global = null; });
  declared = lib.defaultTo { } globals.declared;

  # the ports of the service also open the firewall
  ports = { http_port = "httpPort"; https_port = "httpsPort"; };
  changed = lib.filterAttrs (_: name: !builtins.elem cfg.${name} [ null stock.${name}.default ]) ports;
  opened = if cfg.openFirewall then lib.filterAttrs (_: name: cfg.${name} != null) ports else changed;
  mismatched = builtins.attrNames (lib.filterAttrs (key: name: declared ? ${key} && declared.${key} != cfg.${name}) opened);
  missing = lib.filterAttrs (key: _: !declared ? ${key}) changed;

  # the stock module defines globalConfig itself
  extended = builtins.length stock.globalConfig.definitions != 1
    || stock.globalConfig.highestPrio < lib.modules.defaultOverridePriority;
  addresses = lib.concatMap (host: [ host.hostName ] ++ host.serverAliases) (builtins.attrValues cfg.virtualHosts);
  repeated = builtins.filter (name: sites.declared ? site.${name}) addresses;
  check =
    assert !extended || throw "services.caddy.caddyfile.global replaces services.caddy.globalConfig";
    assert mismatched == [ ]
      || throw "services.caddy.caddyfile.global.${builtins.head mismatched} differs from services.caddy.${ports.${builtins.head mismatched}}";
    assert repeated == [ ] || throw "services.caddy.caddyfile.site repeats the virtual host ${builtins.head repeated}";
    assert !cfg.resume || throw "services.caddy.resume can bypass the settings";
    assert !cfg.enableReload || !builtins.elem (declared.admin.args or null) [ [ "off" ] [ ''"off"'' ] ]
      || throw "Set services.caddy.enableReload to false when disabling the admin API";
    root.owns stock [ "settings" "configFile" "extraConfig" "email" "acmeCA" "logFormat" ];
  replace = change: lib.mkOption { apply = value: if input == null then value else change value; };
in
assert schema.host.name == "caddy" && schema.root == "root";
{
  options.services.caddy = {
    caddyfile = root.settings // {
      description = root.settings.description + "\n\n" + ''
        These settings are the Caddyfile, apart from the `virtualHosts` of the service, which follow them because other modules declare their sites there. The options for JSON settings, another file, global or extra text, the email address, the ACME CA and the default logger cannot be set as well.

        The stock module limits the default logger to errors. With these settings it keeps the level of Caddy unless `global.log` changes it. The file contains `httpPort` and `httpsPort` when they differ from their defaults and `global` does not set them.

        Caddy sorts handlers outside routes. Keep secrets out of the Nix store.
      '';
    };
    globalConfig = replace (_: global.render (lib.mapAttrs (_: name: cfg.${name}) missing) + "\n" + globals.text);
    extraConfig = replace (_: sites.text);
    configFile = replace check;
    adapter = replace (name: if name == "caddyfile" then name else throw "services.caddy.caddyfile requires the Caddyfile adapter");
  };
}
