{ nixpkgs, system, modules }:
let
  lib = import (nixpkgs + "/lib");
  eval = host: definitions: import (nixpkgs + "/nixos/lib/eval-config.nix") {
    inherit system;
    modules = [
      modules.${host}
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
  run = name: import (./. + "/${name}.nix") {
    inherit lib rejects;
    eval = eval name;
    documents = sys: documents sys name;
  };
in
lib.genAttrs [ "bind" "bird" ] run
