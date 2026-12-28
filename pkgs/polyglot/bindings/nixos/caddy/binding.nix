{ runtime, schema }:
let path = "services/web-servers/caddy/default.nix"; in
{ config, lib, options, modulesPath, pkgs, ... }:
let
  # NixOS uses settings for the JSON of Caddy. Load its module without that option
  module = { config, lib, options, pkgs, ... }@args:
    let
      _file = "${modulesPath}/${path}";
      caddy = config.services.caddy // { settings = { }; };
      # it formats the file unless it builds for another platform. `caddy fmt` reads quotes and
      # braces inside a word differently from Caddy and can change the meaning of the settings
      stdenv = pkgs.stdenv // lib.optionalAttrs (config.services.caddy.settings != null) { hostPlatform = null; };
      stock = import _file (args // {
        config = config // { services = config.services // { inherit caddy; }; };
        pkgs = pkgs // { inherit stdenv; };
      });
    in
    stock // { inherit _file; options.services.caddy = removeAttrs stock.options.services.caddy [ "settings" ]; };

  cfg = config.services.caddy;
  stock = options.services.caddy;
  api = scope: runtime { inherit lib schema scope; service = true; };
  root = api "root";
  global = api "global";
  input = cfg.settings;
  globals = global.fromMerged (input.global or null);
  sites = root.fromMerged (if input == null then null else input // { global = null; });
  declared = lib.defaultTo { } globals.declared;

  # the ports of the service also open the firewall
  ports = { http_port = "httpPort"; https_port = "httpsPort"; };
  known = lib.filterAttrs (_: name: cfg.${name} != null) ports;
  changed = lib.filterAttrs (_: name: stock.${name}.highestPrio < (lib.mkOptionDefault null).priority) known;
  opened = if cfg.openFirewall then known else changed;
  mismatched = builtins.attrNames (lib.filterAttrs (key: name: declared ? ${key} && declared.${key} != cfg.${name}) opened);
  missing = lib.filterAttrs (key: _: !declared ? ${key}) changed;

  # the stock module defines globalConfig itself
  extended = builtins.length (builtins.filter (text: lib.trim text != "") stock.globalConfig.definitions)
    > (if stock.globalConfig.highestPrio < lib.modules.defaultOverridePriority then 0 else 1);
  addresses = lib.concatMap (host: [ host.hostName ] ++ host.serverAliases) (builtins.attrValues cfg.virtualHosts);
  repeated = builtins.filter (name: sites.declared ? site.${name}) addresses;
  # Caddy knows the directives of its plugins and reads the file without starting a server
  adapted = file:
    if !cfg.checkConfig || !(pkgs.stdenv.buildPlatform.canExecute pkgs.stdenv.hostPlatform) then file
    else
      let
        checked = pkgs.runCommand "Caddyfile-checked" { } ''
          if ! ${lib.getExe cfg.package} adapt --config ${file} --adapter caddyfile > /dev/null; then
            echo "Set services.caddy.checkConfig to false if the file needs variables or other files that only exist at runtime" >&2
            exit 1
          fi
          install -Dm644 ${file} $out/Caddyfile
        '';
      in
      "${checked}/Caddyfile";
  check = file:
    assert !extended || throw "services.caddy.settings.global replaces services.caddy.globalConfig";
    assert mismatched == [ ]
      || throw "services.caddy.settings.global.${builtins.head mismatched} differs from services.caddy.${ports.${builtins.head mismatched}}";
    assert repeated == [ ] || throw "services.caddy.settings.site repeats the virtual host ${builtins.head repeated}";
    assert !cfg.resume || throw "services.caddy.resume can bypass the settings";
    assert !cfg.enableReload || !builtins.elem (declared.admin.args or null) [ [ "off" ] [ ''"off"'' ] [ "`off`" ] ]
      || throw "Set services.caddy.enableReload to false when disabling the admin API";
    root.owns stock [ "configFile" "extraConfig" "email" "acmeCA" "logFormat" ] (adapted file);
  replace = change: lib.mkOption { apply = value: if input == null then value else change value; };
in
assert schema.host.name == "caddy" && schema.root == "root";
{
  disabledModules = [ path ];
  imports = [ module ];
  options.services.caddy = {
    settings = root.settings // {
      description = root.settings.description + "\n\n" + ''
        These settings are the Caddyfile, apart from the `virtualHosts` of the service, which follow them because other modules declare their sites there. The options for another file, global or extra text, the email address, the ACME CA and the default logger cannot be set as well. NixOS itself uses this option for the JSON format of Caddy. With this module, set `configFile` to a JSON file and `adapter` to `null` instead.

        The stock module limits the default logger to errors. With these settings it keeps the level of Caddy unless `global.log` changes it. The file contains `httpPort` and `httpsPort` when they are defined and `global` does not set them.

        Give a directive of a plugin by name with `directive`, and its global option with `option`. Native text cannot use heredocs or `{$NAME}`, which Caddy replaces before it reads the file. Use `{env.NAME}` instead.

        The build runs `caddy adapt` with the package of the service, which knows the directives of its plugins. Set `checkConfig` to false when that needs something that only exists at runtime, such as a relative path, the file of an `import` or `trusted_ca_cert_file`, or `{$NAME}` in a virtual host.

        Caddy sorts handlers outside routes. Keep secrets out of the Nix store.
      '';
    };
    checkConfig = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Whether the build checks the Caddyfile from `settings` with `caddy adapt`. It starts no server.";
    };
    globalConfig = replace (_: global.render (lib.mapAttrs (_: name: cfg.${name}) missing) + "\n" + globals.text);
    extraConfig = replace (_: sites.text);
    configFile = replace check;
    adapter = replace (name: if name == "caddyfile" then name else throw "services.caddy.settings requires the Caddyfile adapter");
  };
}
