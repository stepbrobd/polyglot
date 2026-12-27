{ runtime, schema }:
{ config, lib, ... }:
let
  cfg = config.services.bird;
  api = runtime { inherit lib schema; };
  active = cfg.settings != null;
  names = lib.concatMap
    (item:
      if item ? protocol-device then [ item.protocol-device.name ]
      else if item ? protocol-bgp then [ item.protocol-bgp.name ]
      else [ ])
    cfg.settings;
in
assert schema.language == "bird" && schema.root == "root";
{
  options.services.bird = {
    settings = api.settings;
    config = lib.mkOption {
      apply = raw:
        if !active then raw
        else if raw != "" then throw "services.bird.settings conflicts with services.bird.config"
        else if !lib.allUnique names then throw "Repeated protocol name in services.bird.settings"
        else api.render cfg.settings;
    };
  };

  config.services.bird.config = lib.mkIf active (lib.mkOptionDefault "");
}
