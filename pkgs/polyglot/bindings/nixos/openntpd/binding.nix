{ runtime, schema }:
{ config, lib, options, pkgs, ... }:
let
  cfg = config.services.openntpd;
  api = runtime { inherit lib schema; service = true; };
  # ntpd accepts -f after other switches in the same argument
  selectsFile = builtins.match ''(.*[[:space:]])?['"]?-[dnsSv]*f.*'' cfg.extraOptions != null;
  file =
    assert !selectsFile || throw "services.openntpd.extraOptions selects another configuration with -f";
    api.owns options.services.openntpd [ "servers" "extraConfig" ] (pkgs.writeTextFile {
      name = "ntpd.conf";
      inherit (api.fromMerged cfg.settings) text;
      # ntpd resolves a name to listen on while it parses, which a build cannot
      checkPhase = ''
        sed 's/listen on "[^":]*[A-Za-z][^":]*"/listen on "127.0.0.1"/' "$target" > "$TMPDIR/check.conf"
        ${pkgs.buildPackages.openntpd_nixos}/bin/ntpd -n -f "$TMPDIR/check.conf"
      '';
    });
in
assert schema.host.name == "openntpd" && schema.root == "root";
{
  options.services.openntpd.settings = api.settings // {
    description = api.settings.description + "\n\n" + ''
      These settings are the complete ntpd.conf, which the build checks with `ntpd -n`, except for host names after `listen on`. They replace the file of the stock module, so its default servers do not apply and `servers` and `extraConfig` cannot be set as well. Text in `environment.etc."ntpd.conf"` has no effect.

      Use `directives` in file order. A query source applies to subsequent servers.
    '';
  };
  config = lib.mkIf (cfg.enable && cfg.settings != null) {
    environment.etc."ntpd.conf" = { text = lib.mkForce null; source = file; };
    systemd.services.openntpd.restartTriggers = [ config.environment.etc."ntpd.conf".source ];
  };
}
