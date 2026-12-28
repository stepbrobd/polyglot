{ runtime, schema }:
{ config, lib, options, ... }:
let
  cfg = config.services.caddy;
  stock = options.services.caddy;
  api = scope: runtime { inherit lib schema scope; service = true; };
  root = api "root";
  input = cfg.caddyfile;
  globals = (api "global").fromMerged (input.global or null);
  sites = root.fromMerged (if input == null then null else input // { global = null; });
  active = cfg.enable && (sites.text != "" || globals.text != "");
  global = globals.declared;
  portConflict = key: option:
    global ? ${key} && cfg.${option} != null &&
    (cfg.${option} != stock.${option}.default || (cfg.openFirewall && global.${key} != cfg.${option}));
  overlaps =
    (cfg.email != null && global ? email)
    || (cfg.acmeCA != null && global ? acme_ca)
    || portConflict "http_port" "httpPort"
    || portConflict "https_port" "httpsPort";
  first = field:
    let args = field.args or [ ]; in
    if args == [ ] then "" else lib.removeSuffix "\"" (lib.removePrefix "\"" (builtins.head args));
  defaultLog = lib.any (log: builtins.elem (first log) [ "" "default" ]) (global.log or [ ]);
  addresses = lib.concatMap (host: [ host.hostName ] ++ host.serverAliases) (builtins.attrValues cfg.virtualHosts);
  duplicate = lib.any (name: sites.declared ? site.${name}) addresses;
in
assert schema.host.name == "caddy" && schema.root == "root";
{
  options.services.caddy = {
    caddyfile = root.settings // {
      description = root.settings.description + ''

        Configure Caddyfile globals and named sites. The stock module supplies the
        default logger and appends its virtual hosts. Caddy sorts handlers outside routes.
        Global options follow raw globalConfig. Use the stock httpPort and httpsPort
        when openFirewall manages those ports. Use logFormat for the default logger.
        Keep secrets outside the Nix store.
      '';
    };
    globalConfig = lib.mkOption {
      apply = raw:
        if !active || globals.text == "" then raw
        else if overlaps then throw "Use the services.caddy option for stock email, ACME or managed ports"
        else if defaultLog then throw "Use services.caddy.logFormat to configure the default logger"
        else if cfg.enableReload && first (global.admin or { }) == "off"
        then throw "Set services.caddy.enableReload to false when disabling the admin API"
        else raw + "\n" + globals.text;
    };
    extraConfig = lib.mkOption {
      apply = raw:
        if !active || sites.text == "" then raw
        else if raw != "" then throw "services.caddy.extraConfig conflicts with caddyfile.site"
        else if duplicate then throw "services.caddy.caddyfile.site repeats a virtual host address"
        else sites.text;
    };
    configFile = lib.mkOption {
      apply = file:
        if !active then file
        else if cfg.settings != { } then throw "services.caddy.settings selects JSON instead of the Caddyfile"
        else if cfg.resume then throw "services.caddy.resume can bypass the generated Caddyfile"
        else if file != stock.configFile.default then throw "services.caddy.configFile would discard the generated Caddyfile"
        else file;
    };
    adapter = lib.mkOption {
      apply = adapter:
        if active && adapter != "caddyfile" then throw "services.caddy.caddyfile requires the Caddyfile adapter"
        else adapter;
    };
  };
}
