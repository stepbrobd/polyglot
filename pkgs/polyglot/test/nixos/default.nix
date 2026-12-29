{ nixpkgs, system, name, host, module }:
let
  lib = import (nixpkgs + "/lib");
  pkgs = import nixpkgs { inherit system; };
  modules = definitions: [ module { services.${host}.enable = true; } ]
    ++ map (value: if builtins.isFunction value then value else { services.${host} = value; }) definitions;
  eval = definitions: import (nixpkgs + "/nixos/lib/eval-config.nix") {
    inherit system;
    modules = [{ system.stateVersion = "26.11"; nixpkgs = { inherit pkgs; }; }] ++ modules definitions;
  };
  # a complete system takes five times the memory, which CI limits. Cases that only read the
  # options of the service evaluate its stock module and ignore what that sets elsewhere
  evalWith = modules: stock: definitions: lib.evalModules {
    specialArgs.modulesPath = nixpkgs + "/nixos/modules";
    modules = [ (nixpkgs + "/nixos/modules/${stock}") { _module = { args = { inherit pkgs; }; check = false; }; } ]
      ++ modules definitions;
  };
  evalOnly = evalWith modules;
  # the module of nixpkgs without the binding
  evalStock = evalWith (definitions: builtins.tail (modules definitions));
  rejects = v: !(builtins.tryEval (builtins.deepSeq v true)).success;
  documents = sys: path: id: origin:
    let
      docs = lib.optionAttrSetToDocList {
        services.${host}.settings = sys.options.services.${host}.settings;
      };
      field = lib.findFirst (o: o.name == "services.${host}.settings.${path}") null docs;
    in
    field != null && lib.hasInfix id field.description && lib.hasInfix origin field.description;
in
import (./. + "/${host}.nix") {
  inherit lib name rejects eval evalOnly evalStock documents;
}
