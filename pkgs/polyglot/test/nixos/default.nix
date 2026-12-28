{ nixpkgs, system, name, host, module, option ? "settings" }:
let
  lib = import (nixpkgs + "/lib");
  eval = definitions: import (nixpkgs + "/nixos/lib/eval-config.nix") {
    inherit system;
    modules = [
      module
      {
        system.stateVersion = "26.11";
        services.${host}.enable = true;
      }
    ] ++ map (value: if builtins.isFunction value then value else { services.${host} = value; }) definitions;
  };
  rejects = v: !(builtins.tryEval (builtins.deepSeq v true)).success;
  documents = sys: path: id: origin:
    let
      docs = lib.optionAttrSetToDocList {
        services.${host}.${option} = sys.options.services.${host}.${option};
      };
      field = lib.findFirst (o: o.name == "services.${host}.${option}.${path}") null docs;
    in
    field != null && lib.hasInfix id field.description && lib.hasInfix origin field.description;
in
import (./. + "/${host}.nix") {
  inherit lib name rejects eval documents;
}
