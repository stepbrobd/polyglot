{ runtime, schema }:
{ config, lib, options, ... }:
let
  cfg = config.services.bind;
  api = runtime { inherit lib schema; service = true; };
  fragment = api.render cfg.settings;
  # these directives are already in the options block emitted by nixpkgs
  reserved = [
    "listen-on"
    "listen-on-v6"
    "allow-query-cache"
    "blackhole"
    "forward"
    "forwarders"
    "directory"
    "pid-file"
  ];
in
assert schema.language == "bind" && schema.root == "options";
assert lib.all (name: !(builtins.hasAttr name (api.type.getSubOptions [ ]))) reserved
  || throw "Polyglot cannot redefine an option owned by services.bind";
{
  options.services.bind = {
    settings = api.settings;
    extraOptions = lib.mkOption {
      apply = raw:
        if fragment == "" then raw
        else if raw != "" then throw "services.bind.settings conflicts with services.bind.extraOptions"
        else fragment;
    };
    configFile = lib.mkOption {
      apply = file:
        if fragment != "" && file != options.services.bind.configFile.default then
          throw "services.bind.configFile would discard services.bind.settings"
        else file;
    };
  };
}
