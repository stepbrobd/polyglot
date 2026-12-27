{ lib, ... }:

let
  runtime = import ../../pkgs/polyglot/backends/nix/runtime.nix;
  module = host: import (../../pkgs/polyglot/bindings/nixos + "/${host}/binding.nix") {
    inherit runtime;
    schema = lib.importJSON (../../generated + "/${host}/schema.json");
  };
in
{
  flake.nixosModules = lib.genAttrs [ "bind" "bird" ] module;
}
