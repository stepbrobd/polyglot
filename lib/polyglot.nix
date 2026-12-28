{ lib }:

let
  profile = name:
    let
      dir = ../generated + "/${name}";
      schema = lib.importJSON (dir + "/schema.json");
      plan = lib.importJSON (dir + "/nix.json");
      runtime = args: import ../pkgs/polyglot/backends/nix (args // { inherit plan; });
      binding = import (../pkgs/polyglot/bindings/nixos + "/${schema.host.name}/binding.nix");
    in
    runtime { inherit lib schema; } // { nixosModule = binding { inherit runtime schema; }; };
in
lib.genAttrs [ "bind" "bird2" "bird3" "caddy" "nginx" "openntpd" ] profile
