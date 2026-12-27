{ inputs, lib, ... }:

{
  flake.overlays.default = pkgsFinal: pkgsPrev: {
    ocamlPackages = pkgsPrev.ocamlPackages.overrideScope (ocamlPackagesFinal: ocamlPackagesPrev:
      lib.importPackagesTree {
        dir = ../../pkgs;

        currentFinal = ocamlPackagesFinal;
        currentPrev = ocamlPackagesPrev;

        inheritedArgs = {
          inherit
            inputs
            lib
            pkgsFinal
            pkgsPrev
            ocamlPackagesFinal
            ocamlPackagesPrev
            ;
        };
      });
  };
}
