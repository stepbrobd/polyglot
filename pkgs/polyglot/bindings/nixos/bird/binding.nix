{ runtime, schema }:
{ config, lib, pkgs, ... }:
let
  cfg = config.services.bird;
  api = runtime { inherit lib schema; };
  active = cfg.settings != null;
  major = lib.versions.major schema.version;
  names = lib.concatMap
    (item:
      if item ? protocol-device then [ item.protocol-device.name ]
      else if item ? protocol-bgp then [ item.protocol-bgp.name ]
      else if item ? function then [ item.function.name ]
      else if item ? filter then [ item.filter.name ]
      else [ ])
    cfg.settings;
in
assert schema.language == "bird" && schema.root == "root" && builtins.elem major [ "2" "3" ];
{
  options.services.bird = {
    settings = api.settings;
    config = lib.mkOption {
      apply = raw:
        if !active then raw
        else if lib.versions.major (lib.getVersion cfg.package) != major then
          throw "services.bird.package must match the BIRD ${major} settings"
        else if raw != "" then throw "services.bird.settings conflicts with services.bird.config"
        else if !lib.allUnique names then throw "Repeated declaration name in services.bird.settings"
        else api.render cfg.settings;
    };
  };

  config.services.bird = {
    package = lib.mkDefault pkgs."bird${major}";
    config = lib.mkIf active (lib.mkOptionDefault "");
  };
}
