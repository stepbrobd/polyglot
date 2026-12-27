{ lib, ... }:

let
  runtime = import ../../pkgs/polyglot/backends/nix/runtime.nix;
  module = name:
    let
      schema = lib.importJSON (../../generated + "/${name}/schema.json");
      binding = import (../../pkgs/polyglot/bindings/nixos + "/${schema.language}/binding.nix");
    in
    binding { inherit runtime schema; };
in
{
  flake.nixosModules = lib.genAttrs [ "bind" "bird2" "bird3" ] module;
}
