{ lib, pkgsFinal, polyglot }:

let
  # with every module of the source that Linux has
  package = (pkgsFinal.nginxStable.override {
    modules = [ ];
    withGeoIP = true;
    withImageFilter = true;
    withMail = true;
    withPerl = true;
    withSlice = true;
  }).overrideAttrs (old: {
    buildInputs = old.buildInputs ++ [ pkgsFinal.gperftools ];
    configureFlags = old.configureFlags ++ [ "--with-google_perftools_module" ];
    meta = old.meta // { platforms = lib.platforms.linux; };
  });
in
import ../polyglot/test/integration.nix {
  inherit lib pkgsFinal polyglot package;
  host = "nginx";
  src = pkgsFinal.callPackage ../polyglot/hosts/nginx/prepare.nix { nginx = package; };
}
