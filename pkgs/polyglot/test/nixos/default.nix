{ nixpkgs, system, modules }:
let
  lib = import (nixpkgs + "/lib");
  eval = name: host: definitions: import (nixpkgs + "/nixos/lib/eval-config.nix") {
    inherit system;
    modules = [
      modules.${name}
      {
        system.stateVersion = "26.11";
        services.${host}.enable = true;
      }
    ] ++ map (value: { services.${host} = value; }) definitions;
  };
  rejects = v: !(builtins.tryEval (builtins.deepSeq v true)).success;
  documents = sys: host: path: id: origin:
    let
      docs = lib.optionAttrSetToDocList {
        services.${host}.settings = sys.options.services.${host}.settings;
      };
      field = lib.findFirst (o: o.name == "services.${host}.settings.${path}") null docs;
    in
    field != null && lib.hasInfix id field.description && lib.hasInfix origin field.description;
  run = name:
    let host = if name == "bind" then name else "bird"; in
    import (./. + "/${host}.nix") {
      inherit lib name rejects;
      eval = eval name host;
      documents = sys: documents sys host;
    };
in
lib.mapAttrs (name: _: run name) modules
