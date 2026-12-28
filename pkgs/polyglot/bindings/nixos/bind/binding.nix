{ runtime, schema }:
{ config, lib, options, ... }:
let
  cfg = config.services.bind;
  api = scope: runtime { inherit lib schema scope; service = true; };
  named = api "named";
  global = api "options";
  settings = cfg.settings;
  optionText = (global.fromMerged (settings.options or null)).text;
  declarations =
    if settings == null then ""
    else (named.fromMerged (settings // { options = null; })).text;
  active = optionText != "" || declarations != "";
  hasViews = (settings.view or null) != null && settings.view != [ ];
  hasZones = lib.any (zones: zones != null && zones != { } && zones != [ ]) (builtins.attrValues (settings.zone or { }));
  acls = map lib.toLower (builtins.attrNames (settings.acl or { }));
  reserved = [ "any" "none" "localhost" "localnets" "cachenetworks" "badnetworks" ];

  fragment = name: text: lib.mkOption {
    apply = raw:
      if text == "" then raw
      else if raw != "" then throw "services.bind.settings conflicts with services.bind.${name}"
      else text;
  };

  # nixpkgs supplies these in the same options block
  owned = [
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
assert schema.host.name == "bind" && schema.root == "named";
assert lib.all (name: !(builtins.hasAttr name (global.type.getSubOptions [ ]))) owned
  || throw "Polyglot cannot redefine an option owned by services.bind";
{
  options.services.bind = {
    settings = named.settings // {
      description = named.settings.description + "\n\n" + ''
        At the top level, `order` schedules the extra declarations. Omit `options` from it since the service supplies that block separately. Use `options.order` inside the block.
        The service keeps its standard controls, directory and check phase. Use read-only zone files or the service's writable directory. Generated zones do not grant the daemon write access to additional files or journals.
      '';
    };
    extraOptions = fragment "extraOptions" optionText;
    extraConfig = fragment "extraConfig" (
      assert lib.unique acls == acls && lib.intersectLists acls reserved == [ ]
        || throw "Duplicate or reserved services.bind.settings.acl name";
      assert !hasViews || !hasZones
        || throw "Declare zones inside services.bind.settings.view when using views";
      assert cfg.zones == { } || !(hasViews || hasZones)
        || throw "services.bind.zones conflicts with generated zones or views";
      declarations
    );
    configFile = lib.mkOption {
      apply = file:
        if active && file != options.services.bind.configFile.default then
          throw "services.bind.configFile would discard services.bind.settings"
        else file;
    };
  };
}
