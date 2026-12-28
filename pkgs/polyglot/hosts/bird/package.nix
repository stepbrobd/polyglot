{ lib, pkgsFinal, polyglot, bird }:

let
  name = "bird${lib.versions.major bird.version}";

  # inventory and generation read the same configured grammar
  src = bird.overrideAttrs (old: {
    pname = "polyglot-${name}-source";
    # keep configure logs and their build dependencies out of the source tree
    postPatch = (old.postPatch or "") + ''
      cp -R . "$out"
    '';
    preConfigure = (old.preConfigure or "") + ''
      export BISONFLAGS="--xml=obj/conf/cf-parse.xml"
    '';
    buildPhase = "make prepare obj/filter/inst-gen.c";
    installPhase = ''
      mkdir -p "$out/obj/conf" "$out/obj/filter"
      cp obj/conf/{cf-parse.y,cf-parse.xml,keywords.h} "$out/obj/conf/"
      cp obj/filter/inst-gen.c "$out/obj/filter/"
    '';
    dontFixup = true;
    doCheck = false;
  });
in
import ../../test/integration.nix {
  inherit lib pkgsFinal polyglot name src;
  host = "bird";
  package = bird;
}
