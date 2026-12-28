{ lib, pkgsFinal, polyglot, bird }:

let
  name = "bird${lib.versions.major bird.version}";

  # inventory and generation read the same configured grammar
  prepared = bird.overrideAttrs (old: {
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
  withoutBgp = prepared.overrideAttrs (old: {
    configureFlags = old.configureFlags ++ [ "--with-protocols=static" ];
  });

  observer = bird.overrideAttrs (_: {
    pname = "polyglot-${name}-observer";
    buildPhase = ''
      runHook preBuild
      cp ${../../test/bird/observe.c} test/observe.c
      cat ${../../test/bird/trace.c} >> conf/cf-lex.l
      make prepare
      substituteInPlace obj/conf/cf-parse.tab.c \
        --replace-fail 'YY_SYMBOL_PRINT ("Shifting", yytoken,' \
          'extern int trace; extern void trace_shift(int); if (trace) trace_shift(yychar); YY_SYMBOL_PRINT ("Shifting", yytoken,' \
        --replace-fail 'YY_REDUCE_PRINT (yyn);' \
          'YY_REDUCE_PRINT (yyn); if (trace) printf("r%d\n", yyn - 1);'
      make -j"$NIX_BUILD_CORES" tests_targets=obj/test/observe obj/test/observe
      runHook postBuild
    '';
    doCheck = false;
    installPhase = ''
      install -Dm755 obj/test/observe "$out/bin/bird-observe"
    '';
  });
in
import ../../test/integration.nix {
  inherit lib pkgsFinal polyglot name;
  host = "bird";
  package = bird;
  scope = "bgp";
  src = prepared;
  nativeInstallCheckInputs = [ observer pkgsFinal.bison ];
  postInstallCheck = ''
    profile=${name}
    staticSource=${withoutBgp}
    medExample=${../../../../examples/bird/import-med.json}
    source ${../../test/bird/check.sh}
  '';
}
