{ lib, pkgsFinal, polyglot }:

let
  package = pkgsFinal.openntpd_nixos.overrideAttrs (final: _: {
    version = "7.9p1";
    src = pkgsFinal.fetchurl {
      url = "mirror://openbsd/OpenNTPD/openntpd-${final.version}.tar.gz";
      hash = "sha256-CR7rP041jijDqy6lj5PXoLV1iiDXyKBBjhYumywnrdw=";
    };
  });
  src = pkgsFinal.applyPatches {
    inherit (package) src;
    name = "polyglot-openntpd-source-${package.version}";
    patches = package.patches or [ ];
    nativeBuildInputs = [ pkgsFinal.bison ];
    postPatch = (package.postPatch or "") + ''
      bison --xml=src/parse.xml --output=src/parse.c src/parse.y
    '';
  };
in
import ../polyglot/test/integration.nix {
  inherit lib pkgsFinal polyglot package src;
  host = "openntpd";
}
