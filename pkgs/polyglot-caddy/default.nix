{ lib, pkgsFinal, polyglot }:

import ../polyglot/test/integration.nix {
  inherit lib pkgsFinal polyglot;
  host = "caddy";
  package = pkgsFinal.caddy;
  src = pkgsFinal.callPackage ../polyglot/hosts/caddy/prepare.nix { };
}
