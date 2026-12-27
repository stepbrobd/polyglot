{ lib, pkgsFinal, polyglot }:

import ../polyglot/hosts/bird/package.nix {
  inherit lib pkgsFinal polyglot;
  bird = pkgsFinal.bird2;
}
