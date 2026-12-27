{ lib, scopes }:
let
  root = scopes.root;
  bgp = scopes.bgp.options;
  peer = lib.types.submodule {
    options = removeAttrs bgp [ "local-as" ] // {
      local.as = bgp.local-as;
    };
  };
  protocols = form: type:
    let identifier = (form.type.getSubOptions [ ]).name.type; in
    lib.mkOption {
      inherit (form) description;
      type = lib.types.attrsOf type;
      default = { };
      apply = instances:
        let invalid = lib.findFirst (name: !identifier.check name) null (builtins.attrNames instances); in
        if invalid == null then instances else throw "Invalid BIRD protocol name '${invalid}'";
    };
  named = lib.types.submodule {
    options = {
      router-id = root.options.router-id // {
        type = lib.types.nullOr root.options.router-id.type;
        default = null;
      };
      protocol.device = protocols root.options.protocol-device (lib.types.submodule { });
      protocol.bgp = protocols root.options.protocol-bgp peer;
    };
  };

  declarations = values:
    lib.optional (values.router-id != null) { inherit (values) router-id; }
    ++ lib.mapAttrsToList
      (name: body: { protocol-device = body // { inherit name; }; })
      values.protocol.device
    ++ lib.mapAttrsToList
      (name: body: {
        protocol-bgp = {
          inherit name;
          body = removeAttrs body [ "local" ] // { local-as = body.local.as; };
        };
      })
      values.protocol.bgp;
in
{
  type = lib.types.either named root.type // {
    getSubOptions = prefix: (named.getSubOptions prefix) // {
      "*" = root.type.getSubOptions prefix;
    };
  };
  render = values:
    let
      items = if builtins.isList values then values else declarations values;
      names = lib.concatMap
        (item:
          let value = builtins.head (builtins.attrValues item); in
          lib.optional (value ? name) value.name)
        items;
    in
    assert lib.allUnique names || throw "Repeated BIRD declaration name";
    root.render items;
}
