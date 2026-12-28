{ runtime, schema }:
{ config, lib, ... }:
let
  cfg = config.services.openntpd;
  api = runtime { inherit lib schema; service = true; };
  result = api.fromMerged cfg.settings;
  active = cfg.enable && result.document.items != [ ];
in
assert schema.host.name == "openntpd" && schema.root == "root";
{
  options.services.openntpd = {
    settings = api.settings // {
      description = api.settings.description + ''

        Use `directives` in file order. A query source applies to subsequent servers.
        When enabled, providing directives or a file tree replaces the default server list, even for an empty list.
      '';
    };
    servers = lib.mkOption {
      apply = servers:
        if active && servers != [ ] then throw "Use either services.openntpd.servers or settings"
        else servers;
    };
    extraConfig = lib.mkOption {
      apply = raw:
        if !active then raw
        else if raw != "" then throw "Use either services.openntpd.extraConfig or settings"
        else lib.removeSuffix "\n" result.text;
    };
    extraOptions = lib.mkOption {
      apply = flags:
        if active && builtins.match ''(.*[[:space:]])?['"]?-[dnsSv]*f.*'' flags != null
        then throw "services.openntpd.extraOptions cannot select another configuration with settings"
        else flags;
    };
  };
  config = lib.mkIf active {
    services.openntpd.servers = lib.mkDefault [ ];
    systemd.services.openntpd.restartTriggers = [ config.environment.etc."ntpd.conf".source ];
  };
}
