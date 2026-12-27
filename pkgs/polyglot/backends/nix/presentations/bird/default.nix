{ lib, scopes }:
let
  inherit (builtins) attrNames;
  root = scopes.root;
  bgp = scopes.bgp.options;

  instances = form: options:
    let identifier = root.fields.${form}.name.type; in
    lib.mkOption {
      inherit (root.options.${form}) description;
      type = lib.types.attrsOf (lib.types.submodule { inherit options; });
      default = { };
      apply = values:
        let invalid = lib.findFirst (name: !identifier.check name) null (attrNames values); in
        if invalid == null then values else throw "Invalid BIRD ${form} name '${invalid}'";
    };

  type = lib.types.submodule {
    options = {
      router-id = root.options.router-id // {
        type = lib.types.nullOr root.options.router-id.type;
        default = null;
      };
      function = instances "function" (removeAttrs root.fields.function [ "name" ]);
      filter = instances "filter" (removeAttrs root.fields.filter [ "name" ]);
      protocol.device = instances "protocol-device" { };
      protocol.bgp = instances "protocol-bgp" (removeAttrs bgp [ "local-as" ] // {
        local.as = bgp.local-as;
      });
    };
  };

  # calls can occur in either operand and inside other calls
  calls = path: value:
    if builtins.isList value then
      lib.concatLists (lib.imap0 (i: calls "${path}[${toString i}]") value)
    else if !builtins.isAttrs value then [ ]
    else
      lib.optional (value ? call) { inherit path; inherit (value) call; }
      ++ lib.concatMap (field: calls "${path}.${field}" value.${field}) (attrNames value);

  declarations = values:
    let
      inherit (values) protocol;
      functions = values.function;
      filters = values.filter;
      names = lib.concatMap attrNames [ protocol.device functions filters protocol.bgp ];
      references = kind: name: body:
        let locals = attrNames body.vars ++ map (p: p.name) (body.args or [ ]); in
        map
          ({ path, call }:
            assert builtins.isString (call.name or null) && builtins.isList (call.args or null)
              || throw "Invalid call at ${path}";
            assert !builtins.elem call.name locals || throw "${path} calls local variable ${call.name}";
            assert functions ? ${call.name} || throw "${path} references unknown function ${call.name}";
            assert builtins.length call.args == builtins.length functions.${call.name}.args
              || throw "${path} calls ${call.name} with the wrong number of arguments";
            { inherit (call) name; path = "${path}.call"; })
          (calls "${kind}.${name}.exec" body.exec);
      policies = name: body:
        builtins.all
          (direction:
            let policy = body.ipv4.${direction} or null; in
            !(policy ? filter) || filters ? ${policy.filter}
            || throw "protocol.bgp.${name}.ipv4.${direction} references unknown filter ${policy.filter}")
          [ "import" "export" ];

      # BIRD binds the function header before parsing its own body
      dependencies = lib.mapAttrs (references "function") functions;
      order = lib.toposort
        (callee: caller: callee != caller && lib.any (ref: ref.name == callee) dependencies.${caller})
        (attrNames functions);
      back = builtins.head order.loops;
      loop = lib.drop (lib.lists.findFirstIndex (name: name == back) null order.cycle) order.cycle;
      cycle = lib.zipListsWith
        (caller: callee: (lib.findFirst (ref: ref.name == callee) null dependencies.${caller}).path)
        loop
        (builtins.tail loop ++ [ back ]);

      peer = name: body:
        {
          protocol-bgp = {
            inherit name;
            body = removeAttrs body [ "local" ] // { local-as = body.local.as; };
          };
        };
    in
    assert lib.allUnique names || throw "Repeated BIRD declaration name";
    assert builtins.deepSeq dependencies true;
    assert builtins.deepSeq (lib.mapAttrs (references "filter") filters) true;
    assert lib.all lib.id (lib.mapAttrsToList policies protocol.bgp);
    assert order ? result || throw "Cyclic BIRD calls: ${lib.concatStringsSep " -> " (cycle ++ [ back ])}";
    lib.optional (values.router-id != null) { inherit (values) router-id; }
    ++ lib.mapAttrsToList (name: body: { protocol-device = body // { inherit name; }; }) protocol.device
    ++ map (name: { function = functions.${name} // { inherit name; }; }) order.result
    ++ lib.mapAttrsToList (name: body: { filter = body // { inherit name; }; }) filters
    ++ lib.mapAttrsToList peer protocol.bgp;
in
{
  inherit type;
  render = values: root.render (declarations values);
}
