{ runtime, schema }:
{ config, lib, pkgs, ... }:
let
  cfg = config.services.bird;
  api = runtime { inherit lib schema; service = true; };
  evaluation = api.fromMerged cfg.settings;
  rendered = evaluation.text;
  active = rendered != "";
  major = lib.versions.major schema.host.version;
in
assert schema.host.name == "bird" && schema.root == "root" && builtins.elem major [ "2" "3" ];
{
  options.services.bird = {
    settings = api.settings // {
      description = api.settings.description + "\n\n" + ''
        Includes precede other declarations by default. Use `order` to place them explicitly.
        Supply included files at check time and at runtime.
      '';
    };
    config = lib.mkOption {
      apply = raw:
        if !active then raw
        else if lib.versions.major (lib.getVersion cfg.package) != major then
          throw "services.bird.package must match the BIRD ${major} settings"
        else if raw != "" then throw "services.bird.settings conflicts with services.bird.config"
        else rendered;
    };
  } // lib.optionalAttrs (api ? resolve) {
    resolved = lib.mkOption {
      type = lib.types.raw;
      readOnly = true;
      description = ''
        Inherited BGP fields and expected parser defaults for the structured settings.
        Membership is unknown for hand-written configurations and files with includes.
        Named peers keep their fields beside an include. A field is unknown when its value
        comes from the included file.
        These observations describe declarations before protocol startup.
      '';
    };
    peers = lib.mkOption {
      type = lib.types.raw;
      readOnly = true;
      description = ''
        The fields of each BGP peer in the structured settings, by name, with inherited values
        and parser defaults. An absent field is null. Reading a field with an unknown value fails.
        An included file can declare other peers, which only `resolved.membership` reports.
      '';
    };
  };

  config.services.bird = {
    package = lib.mkDefault pkgs."bird${major}";
    config = lib.mkIf active (lib.mkOptionDefault "");
  } // lib.optionalAttrs (api ? resolve) {
    # the raw service file may itself depend on settings
    resolved =
      if evaluation.document.items == [ ] then {
        membership = { state = "unknown"; reason = "no structured BIRD configuration"; };
      } else evaluation.resolved;
    peers =
      if evaluation.document.items == [ ] then throw "services.bird.peers requires services.bird.settings"
      else evaluation.peers;
  };
}
