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
      description = api.settings.description + ''
        Includes precede other declarations by default. Use `order` to place them explicitly.
        Supply its files at check time and at runtime.
      '';
    };
    resolved = lib.mkOption {
      type = lib.types.raw;
      readOnly = true;
      description = ''
        Inherited BGP fields and expected parser defaults for the structured settings.
        Membership is unknown for hand-written configurations and files with includes.
        These observations describe declarations before protocol startup.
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
  };

  config.services.bird = {
    # the raw service file may itself depend on settings
    resolved =
      if !(evaluation ? resolved) then {
        membership = { state = "unknown"; reason = "unsupported BIRD peer query schema"; };
      } else if evaluation.document.items == [ ] then {
        membership = { state = "unknown"; reason = "no structured BIRD configuration"; };
      } else evaluation.resolved;
    package = lib.mkDefault pkgs."bird${major}";
    config = lib.mkIf active (lib.mkOptionDefault "");
  };
}
